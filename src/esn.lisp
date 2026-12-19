;;;; esn.lisp
;;;; Echo state network (Jaeger 2001, 2002 ; Jaeger & Haas 2004) : un reseau
;;;; recurrent dont seule la lecture est apprise.
;;;;
;;;;   x(n+1) = (1 - fuite) x(n) + fuite tanh( W-in [1 ; u(n+1)] + W x(n) )
;;;;   y(n)   = W-out [1 ; u(n) ; x(n)]
;;;;
;;;; W-in et W (le RESERVOIR, creux) sont tires au hasard une fois pour toutes ;
;;;; W est ramenee a un rayon spectral voisin de 1 (au plus 1 pour que l'etat
;;;; oublie sa condition initiale : l'« echo »). Seule W-out est apprise, par
;;;; regression lineaire regularisee (ridge), en une resolution : pas de
;;;; retropropagation a travers le temps, a la difference de RMLP.
;;;;
;;;; Conventions de la bibliotheque :
;;;;   - LEARN fait un pas, sur (INPUT SELF) et (GOAL SELF), et rend SELF. Ici un
;;;;     pas fait avancer le reservoir et ACCUMULE les statistiques de la
;;;;     regression (A = sum z z', B = sum z y') ; RESOUDRE en tire W-out. Ces
;;;;     accumulateurs sont une memoire temporaire, pas sauvegardee ; les donnees
;;;;     d'apprentissage restent hors du reseau.
;;;;   - RUN-ESN fait avancer le reservoir sur (INPUT SELF) et met la lecture
;;;;     dans (OUTPUT SELF).
;;;;   - TRAIN-ESN est le pilote (sequences, remise a zero de l'etat entre deux).
;;;;   - GENERER fait tourner le reseau en boucle fermee (sa sortie devient son
;;;;     entree) : prediction libre d'une serie.
;;;;
;;;;   - Hasard (doc/temperature.md), a chaque pas de RUN-ESN et de LEARN : TEMPERATURE
;;;;     sur les connexions (chaque poids de W-IN, chaque connexion existante de W,
;;;;     et W-OUT a la lecture, recoit un tirage uniforme entre -TEMPERATURE et
;;;;     +TEMPERATURE, pour ce pas seulement) ; NOISE sur la sortie (chaque valeur lue
;;;;     recoit un bruit gaussien d'ecart type NOISE : la lecture est lineaire).
;;;;     Nuls par defaut : rien n'est tire.
;;;;
;;;; Non fait : SAVE, vue GUI, serveurs UDP/OSC, retour de la sortie vers le
;;;; reservoir (W-back de Jaeger 2001), lecture sur des etats d'ordre 2.

(in-package :neuromuse)

(deftype esn-vecteur () '(simple-array double-float (*)))
(deftype esn-matrice () '(simple-array double-float (* *)))

(defclass esn (ann)
  ((name :initform 'esn :initarg :name :accessor name :type symbol)
   (in-size :initform 1 :initarg :in-size :accessor in-size :type integer)
   (out-size :initform 1 :initarg :out-size :accessor out-size :type integer)
   (taille :initform 100 :initarg :taille :accessor taille :type integer
           :documentation "Nombre de neurones du reservoir.")
   (rayon-spectral :initform 0.9 :initarg :rayon-spectral :accessor rayon-spectral
                   :documentation "Rayon spectral voulu de W : regle la duree de la memoire.")
   (creux :initform 0.1 :initarg :creux :accessor creux
          :documentation "Part de connexions non nulles de W, entre 0 et 1.")
   (fuite :initform 1.0 :initarg :fuite :accessor fuite
          :documentation "Taux de fuite entre 0 (etat fige) et 1 (pas de fuite).")
   (echelle-entree :initform 1.0 :initarg :echelle-entree :accessor echelle-entree
                   :documentation "W-in est tire uniformement dans [-echelle, echelle].")
   (regularisation :initform 1d-6 :initarg :regularisation :accessor regularisation
                   :documentation "Terme ridge ajoute a la diagonale.")
   (lavage :initform 0 :initarg :lavage :accessor lavage :type integer
           :documentation "Nombre de premiers pas de chaque sequence ecartes de la regression.")
   (goal :initform '() :initarg :goal :accessor goal)
   (w-in :initform nil :accessor w-in)
   (w-res :initform nil :accessor w-res
          :documentation "Reservoir : vecteur, par neurone, de (colonnes . poids).")
   (w-out :initform nil :accessor w-out)
   (etat-reservoir :initform nil :accessor etat-reservoir)
   ;; memoire temporaire de l'apprentissage, non sauvegardee
   (ata :initform nil :accessor ata)
   (atb :initform nil :accessor atb)
   (syy :initform nil :accessor syy)
   (n-vus :initform 0 :accessor n-vus :type integer)
   (pas :initform 0 :accessor pas :type integer
        :documentation "Pas depuis le dernier VIDER-ETAT, pour le lavage."))
  (:documentation
   "Echo state network (Jaeger 2001-2002). Voir le commentaire en tete de esn.lisp.
NET vaut (W-IN W-RES W-OUT) ; seule W-OUT est apprise. Les caracteristiques lues
par W-OUT sont [1 ; entree ; etat du reservoir], soit 1 + IN-SIZE + TAILLE valeurs."))

(defun esn-dimension (self)
  (+ 1 (in-size self) (taille self)))

(defun esn-uniforme (amplitude)
  (* amplitude (- (random 2d0) 1d0)))

(defun esn-estimer-rayon (res n)
  "Rayon spectral de RES (vecteur de (colonnes . poids)), N neurones : moyenne
geometrique de la croissance d'un vecteur sous des iterations de W apres
rechauffement. Sans hypothese de valeur propre reelle dominante (les paires
complexes comptent en moyenne)."
  (let ((v (make-array n :element-type 'double-float))
        (w (make-array n :element-type 'double-float))
        (somme 0d0))
    (dotimes (i n) (setf (aref v i) (esn-uniforme 1d0)))
    (dotimes (it 300)
      (dotimes (i n)
        (let ((s 0d0) (ligne (aref res i)))
          (loop for j across (car ligne) for p across (cdr ligne)
                do (incf s (* p (aref v j))))
          (setf (aref w i) s)))
      (let ((norme (sqrt (loop for x across w sum (* x x)))))
        (when (zerop norme) (return-from esn-estimer-rayon 0d0))
        (dotimes (i n) (setf (aref v i) (/ (aref w i) norme)))
        (when (>= it 100) (incf somme (log norme)))))
    (exp (/ somme 200d0))))

(defun esn-construire-reservoir (self)
  (let* ((n (taille self))
         (k (max 1 (round (* (creux self) n))))
         (res (make-array n)))
    (dotimes (i n)
      (let ((cols (make-array k :element-type 'fixnum))
            (poids (make-array k :element-type 'double-float))
            (choisies '()))
        (loop while (< (length choisies) k)
              do (pushnew (random n) choisies))
        (loop for j in choisies for m from 0
              do (setf (aref cols m) j (aref poids m) (esn-uniforme 1d0)))
        (setf (aref res i) (cons cols poids))))
    (let ((rho (esn-estimer-rayon res n)))
      (when (plusp rho)
        (let ((facteur (/ (rayon-spectral self) rho)))
          (dotimes (i n)
            (let ((poids (cdr (aref res i))))
              (dotimes (m (length poids)) (setf (aref poids m) (* facteur (aref poids m)))))))))
    res))

(defmethod init ((self esn) &key size input)
  (when size (setf (taille self) size))
  (when input (setf (in-size self) input))
  (let ((n (taille self)) (d (esn-dimension self)))
    (setf (w-in self) (make-array (list n (1+ (in-size self))) :element-type 'double-float)
          (w-res self) (esn-construire-reservoir self)
          (w-out self) (make-array (list (out-size self) d) :element-type 'double-float
                                                            :initial-element 0d0)
          (net self) (list (w-in self) (w-res self) (w-out self)))
    (dotimes (i n)
      (dotimes (j (1+ (in-size self)))
        (setf (aref (w-in self) i j) (esn-uniforme (coerce (echelle-entree self) 'double-float))))))
  (clear self)
  self)

(defmethod initialize-instance :after ((self esn) &key name)
  (unless name
    (let ((n (make-new-symbol 'esn)))
      (setf (slot-value self 'name) n
            (symbol-value n) self)))
  (init self))

(defmethod print-object ((self esn) stream)
  (format stream "<ESN ~S: ~D -> ~D neurones -> ~D>"
          (name self) (in-size self) (taille self) (out-size self))
  (values))

(defmethod check-shape ((self esn) &key input goal)
  (when input
    (assert (= (length input) (in-size self)) ()
            "~S attend une entree de longueur ~D, recue ~D." self (in-size self) (length input)))
  (when goal
    (assert (= (length goal) (out-size self)) ()
            "~S attend un but de longueur ~D, recu ~D." self (out-size self) (length goal)))
  self)

(defun vider-etat (self &optional etat-initial)
  "Remet l'etat du reservoir a zero (ou a ETAT-INITIAL, un vecteur) : a faire
entre deux sequences independantes. Les poids et les statistiques accumulees
ne bougent pas."
  (setf (etat-reservoir self) (make-array (taille self) :element-type 'double-float :initial-element 0d0)
        (pas self) 0)
  (when etat-initial
    (replace (etat-reservoir self) etat-initial))
  self)

(defmethod clear ((self esn))
  "Oublie l'etat du reservoir, la memoire d'apprentissage et la sortie ; garde
les poids (W-IN, W, et W-OUT)."
  (let ((d (esn-dimension self)))
    (vider-etat self)
    (setf (ata self) (make-array (list d d) :element-type 'double-float :initial-element 0d0)
          (atb self) (make-array (list d (out-size self)) :element-type 'double-float
                                                           :initial-element 0d0)
          (syy self) (make-array (out-size self) :element-type 'double-float :initial-element 0d0)
          (n-vus self) 0
          (output self) (make-list (out-size self) :initial-element 0.0)
          (epoch self) 0))
  self)

(defun esn-temperature (self)
  "TEMPERATURE, l'agitation des connexions, en double ; 0 si nul ou NIL."
  (let ((p (temperature self)))
    (if (and p (plusp p)) (coerce p 'double-float) 0d0)))

(defun esn-avancer (self entree)
  "Un pas du reservoir sur ENTREE (liste ou vecteur de IN-SIZE nombres). Avec
TEMPERATURE, chaque poids de W-IN et chaque connexion de W recoit, pour ce pas, un
tirage uniforme entre -TEMPERATURE et +TEMPERATURE."
  (let* ((n (taille self))
         (x (etat-reservoir self))
         (win (w-in self))
         (res (w-res self))
         (a (coerce (fuite self) 'double-float))
         (b (esn-temperature self))
         (nouveau (make-array n :element-type 'double-float)))
    (declare (type esn-vecteur x nouveau) (type esn-matrice win) (type double-float a b))
    (flet ((w (p) (declare (type double-float p))
             (if (zerop b) p (+ p (* b (- (random 2d0) 1d0))))))
     (dotimes (i n)
      (let ((s (w (aref win i 0))))
        (declare (type double-float s))
        (loop for k from 0 below (in-size self)
              do (incf s (* (w (aref win i (1+ k))) (coerce (elt entree k) 'double-float))))
        (let ((ligne (aref res i)))
          (loop for j across (the (simple-array fixnum (*)) (car ligne))
                for p across (the esn-vecteur (cdr ligne))
                do (incf s (* (w p) (aref x j)))))
        (setf (aref nouveau i) (+ (* (- 1d0 a) (aref x i)) (* a (tanh s)))))))
    (setf (etat-reservoir self) nouveau)
    (incf (pas self))
    nouveau))

(defun esn-caracteristiques (self entree)
  "Le vecteur lu par W-OUT : [1 ; entree ; etat]."
  (let* ((d (esn-dimension self))
         (z (make-array d :element-type 'double-float))
         (n-in (in-size self)))
    (setf (aref z 0) 1d0)
    (dotimes (k n-in) (setf (aref z (1+ k)) (coerce (elt entree k) 'double-float)))
    (replace z (etat-reservoir self) :start1 (1+ n-in))
    z))

(defun esn-lire (self z)
  "W-OUT . Z, en liste. Avec TEMPERATURE, chaque poids de W-OUT recoit pour ce pas
un tirage uniforme entre -TEMPERATURE et +TEMPERATURE ; avec NOISE, chaque valeur lue un
bruit gaussien d'ecart type NOISE."
  (let ((wo (w-out self)) (d (esn-dimension self)) (b (esn-temperature self))
        (bruit (noise self)))
    (declare (type esn-matrice wo) (type esn-vecteur z) (type double-float b))
    (loop for k from 0 below (out-size self)
          collect (let ((s 0d0))
                    (declare (type double-float s))
                    (if (zerop b)
                        (dotimes (j d) (incf s (* (aref wo k j) (aref z j))))
                        (dotimes (j d) (incf s (* (+ (aref wo k j) (* b (- (random 2d0) 1d0))) (aref z j)))))
                    (if (and bruit (plusp bruit))
                        (+ s (* (coerce bruit 'double-float) (tirage-normal)))
                        s)))))

(defgeneric run-esn (self &key in)
  (:documentation "Fait avancer le reservoir d'un pas sur IN (defaut (INPUT SELF)) et met la lecture dans (OUTPUT SELF). Rend SELF."))

(defmethod run-esn ((self esn) &key in)
  (let ((entree (or in (input self))))
    (check-shape self :input entree)
    (esn-avancer self entree)
    (setf (output self) (esn-lire self (esn-caracteristiques self entree)))
    (values self)))

(defmethod learn ((self esn))
  "Un pas : fait avancer le reservoir sur (INPUT SELF) et, une fois le lavage
passe, accumule les statistiques de la regression vers (GOAL SELF). Ne touche
pas a W-OUT : voir RESOUDRE. Rend SELF."
  (check-shape self :input (input self) :goal (goal self))
  (esn-avancer self (input self))
  (let ((z (esn-caracteristiques self (input self))))
    (declare (type esn-vecteur z))
    (setf (output self) (esn-lire self z))
    (when (and (goal self) (>= (pas self) (lavage self)))
      (let ((ata (ata self)) (atb (atb self)) (syy (syy self)) (d (esn-dimension self))
            (but (map 'esn-vecteur (lambda (y) (coerce y 'double-float)) (goal self))))
        (declare (type esn-matrice ata atb) (type esn-vecteur syy but))
        (dotimes (i d)
          (let ((zi (aref z i)))
            (dotimes (j d) (incf (aref ata i j) (* zi (aref z j))))
            (dotimes (k (out-size self)) (incf (aref atb i k) (* zi (aref but k))))))
        (dotimes (k (out-size self)) (incf (aref syy k) (* (aref but k) (aref but k))))
        (incf (n-vus self)))))
  (incf (epoch self))
  (values self))

(defun esn-cholesky-resoudre (a b)
  "Resout A X = B pour A symetrique definie positive (D x D) et B (D x M), par
Cholesky. A et B sont detruites ; rend B, devenue X."
  (declare (type esn-matrice a b))
  (let ((d (array-dimension a 0)) (m (array-dimension b 1)))
    (dotimes (j d)
      (let ((s (aref a j j)))
        (dotimes (k j) (decf s (expt (aref a j k) 2)))
        (assert (plusp s) () "Matrice non definie positive : augmenter la regularisation.")
        (setf (aref a j j) (sqrt s)))
      (loop for i from (1+ j) below d
            do (let ((s (aref a i j)))
                 (dotimes (k j) (decf s (* (aref a i k) (aref a j k))))
                 (setf (aref a i j) (/ s (aref a j j))))))
    (dotimes (c m)
      (dotimes (i d)                       ; L y = b
        (let ((s (aref b i c)))
          (dotimes (k i) (decf s (* (aref a i k) (aref b k c))))
          (setf (aref b i c) (/ s (aref a i i)))))
      (loop for i from (1- d) downto 0     ; L' x = y
            do (let ((s (aref b i c)))
                 (loop for k from (1+ i) below d do (decf s (* (aref a k i) (aref b k c))))
                 (setf (aref b i c) (/ s (aref a i i))))))
    b))

(defgeneric resoudre (self)
  (:documentation "Calcule W-OUT par regression ridge sur les statistiques accumulees par LEARN ; met l'erreur quadratique moyenne (racine) d'apprentissage dans (CURRENT-ERROR SELF). Rend SELF."))

(defmethod resoudre ((self esn))
  (assert (plusp (n-vus self)) () "~S : rien d'appris (LEARN avec un but d'abord)." self)
  (let* ((d (esn-dimension self)) (m (out-size self))
         (a (make-array (list d d) :element-type 'double-float))
         (b (make-array (list d m) :element-type 'double-float))
         (lambda-r (coerce (regularisation self) 'double-float)))
    (dotimes (i d)
      (dotimes (j d) (setf (aref a i j) (aref (ata self) i j)))
      (incf (aref a i i) lambda-r)
      (dotimes (k m) (setf (aref b i k) (aref (atb self) i k))))
    (esn-cholesky-resoudre a b)
    (dotimes (k m)
      (dotimes (j d) (setf (aref (w-out self) k j) (aref b j k))))
    ;; erreur d'apprentissage : sum (y - W z)^2 = syy - 2 W.B + W' A W, par sortie
    (let ((total 0d0))
      (dotimes (k m)
        (let ((wb 0d0) (waw 0d0))
          (dotimes (i d)
            (incf wb (* (aref b i k) (aref (atb self) i k)))
            (dotimes (j d) (incf waw (* (aref b i k) (aref (ata self) i j) (aref b j k)))))
          (incf total (+ (aref (syy self) k) (* -2 wb) waw))))
      (setf (current-error self) (sqrt (max 0d0 (/ total (* (n-vus self) m)))))))
  (values self))

(defmethod train-esn ((self esn) entrees buts &key verbose)
  "ENTREES et BUTS : listes de sequences (chacune une liste de trames, une trame
etant une liste de nombres). Remet l'etat a zero avant chaque sequence, accumule,
puis RESOUDRE. Rend SELF ; l'erreur d'apprentissage est dans (CURRENT-ERROR SELF)."
  (clear self)
  (loop for sequence in entrees for buts-sequence in buts
        do (vider-etat self)
           (loop for trame in sequence for but in buts-sequence
                 do (setf (input self) trame (goal self) but)
                    (learn self)))
  (resoudre self)
  (when verbose
    (format t "~&~S : ~D echantillons, erreur ~,5F~%" (name self) (n-vus self) (current-error self)))
  (setf (goal self) '())
  self)

(defgeneric generer (self n &key amorce)
  (:documentation "Boucle fermee : apres AMORCE (liste de trames, entrees reelles), la sortie de SELF est reinjectee comme entree, N fois. Exige OUT-SIZE = IN-SIZE. Rend la liste des N trames produites."))

(defmethod generer ((self esn) n &key amorce)
  (assert (= (in-size self) (out-size self)) () "~S : GENERER exige OUT-SIZE = IN-SIZE." self)
  (dolist (trame amorce) (run-esn self :in trame))
  ;; (OUTPUT SELF) est la prediction de la trame suivante : on la garde, puis on la reinjecte.
  (loop repeat n
        collect (let ((trame (copy-list (output self))))
                  (run-esn self :in trame)
                  trame)))

(defmacro make-esn (name in out &key (taille 100) (rayon-spectral 0.9) (creux 0.1) (fuite 1.0)
                                  (echelle-entree 1.0) (regularisation 1d-6) (lavage 0))
  ;; comme make-MLP (mlp.lisp) : l'expansion est du CODE qui construit l'instance.
  (cond ((not (boundp name))
         `(defvar ,name
            (make-instance 'esn :name ',name :in-size ,in :out-size ,out :taille ,taille
                                :rayon-spectral ,rayon-spectral :creux ,creux :fuite ,fuite
                                :echelle-entree ,echelle-entree :regularisation ,regularisation
                                :lavage ,lavage :creation-date (get-universal-time))))
        ((ann-p (symbol-value name))
         (warning-msg (format nil "~S already exists ! ~S" name (type-of (symbol-value name)))))
        (t
         `(setf ,name
                (make-instance 'esn :name ',name :in-size ,in :out-size ,out :taille ,taille
                                    :rayon-spectral ,rayon-spectral :creux ,creux :fuite ,fuite
                                    :echelle-entree ,echelle-entree :regularisation ,regularisation
                                    :lavage ,lavage :creation-date (get-universal-time))))))

;;; exemple (voir examples/esn-mso.lisp) :
;(make-esn mon-esn 1 1 :taille 200 :rayon-spectral .95 :lavage 100)
;(train-esn mon-esn (list (loop for n below 2000 collect (list (sin (* .2 n))))) (list ...buts...))
;(generer mon-esn 100 :amorce (list (list 0.3)))
