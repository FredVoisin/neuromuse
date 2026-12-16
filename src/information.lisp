;;;; information.lisp -- theorie de l'information, fonctions pures
;;;;
;;;; 1. La dynamique de l'information d'une suite de symboles (Abdallah & Plumbley
;;;;    2009) : entropie, taux d'entropie, taux d'information predictive, la
;;;;    structure OBSERVER (surprise, incertitude, information predictive a chaque
;;;;    evenement). Documentation : doc/dynamique-information.md. La classe
;;;;    OBSERVATEUR (observateur.lisp) en fait un agent.
;;;; 2-3. Les mesures de l'etat d'une couche de neurones (entropie binaire,
;;;;    repartition, activite, saturation), fonctions de (DOMAINE VALEURS).
;;;;    Documentation : doc/info-etat.md. Info.lisp les applique a chaque pas
;;;;    aux couches de chaque classe de reseau (slots INFO, INFO-MESURES).
;;;; 4. SYMBOLISER : un evenement ramene a un symbole, pour un observateur.
;;;;
;;;; Rien ici ne lit les slots d'un ANN : charge juste apres maths.lisp (dont il
;;;; reprend TRANSITION-MATRIX, MULTIPLY-TWO-MATRICES, INVENTAIRE-H, et les
;;;; fonctions de transfert pour DOMAINE-FONCTION). Section 1 sortie de maths.lisp,
;;;; sections 2-3 de info.lisp, le 16 decembre 2026.

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; 1. Dynamique de l'information (Abdallah & Plumbley 2009)
;;;
;;; S. A. Abdallah & M. D. Plumbley, « Information Dynamics and the Perception
;;; of Temporal Structure », dans Mayor, Ruh & Plunkett (ed.), Connectionist
;;; Models of Behaviour and Cognition II, World Scientific, 2009, p. 179-190.
;;; Un observateur suit une suite de symboles (entiers 0..N-1) avec un modele
;;; de Markov qu'il apprend en ecoutant ; a chaque evenement x, apres z :
;;;   incertitude       H(X|z)              entropie de sa prediction,
;;;   surprise          -log p(x|z),
;;;   info predictive   KL( p(Y|x) || p(Y|z) ), Y l'evenement suivant : ce que
;;;                     x apprend sur la suite ;
;;; et pour un modele stationnaire P : le taux d'entropie H(P) et le taux
;;; d'information predictive PIR = H(P^2) - H(P), nul pour une suite
;;; parfaitement previsible comme pour un bruit blanc, maximal entre les deux.
;;; En nats. Fonctions pures : rien ici ne lit les slots d'un ANN (voir
;;; ETAT-SYMBOLIQUE dans read-write.lisp et la classe OBSERVATEUR pour suivre un reseau). Reprend
;;; TRANSITION-MATRIX (comptes), MULTIPLY-TWO-MATRICES (P^2) et INVENTAIRE-H
;;; (coder une suite quelconque).

(defun normaliser-comptes (comptes &optional (alpha 0))
  "La distribution de probabilite de COMPTES (liste de nombres >= 0), lissee
par ALPHA (Dirichlet : ALPHA ajoute a chaque compte). Uniforme si tout est nul."
  (let* ((c (mapcar (lambda (x) (+ x alpha)) comptes))
         (s (reduce #'+ c)))
    (if (zerop s)
        (make-list (length c) :initial-element (/ 1.0 (length c)))
        (mapcar (lambda (x) (/ x (float s))) c))))

(defun entropie (distribution)
  "Entropie de Shannon de DISTRIBUTION (liste de probabilites), en nats."
  (- (loop for p in distribution when (plusp p) sum (* p (log p)))))

(defun ligne-matrice (m i)
  (loop for j below (array-dimension m 1) collect (aref m i j)))

(defun probabilites-transition (comptes &optional (alpha 0))
  "P[a][b] = p(b|a), tableau N x N, depuis les COMPTES de transition (tableau
N x N, cf. TRANSITION-MATRIX), lisses par ALPHA."
  (let* ((n (array-dimension comptes 0))
         (p (make-array (list n n))))
    (dotimes (a n p)
      (loop for x in (normaliser-comptes (ligne-matrice comptes a) alpha)
            for b from 0 do (setf (aref p a b) x)))))

(defun distribution-stationnaire (p &key (iterations 500))
  "La distribution pi telle que pi = pi P : iteration de la puissance, depuis
l'uniforme, de la chaine paresseuse (P + I) / 2, qui a la meme distribution
stationnaire mais converge aussi quand P est periodique (a -> b ou c -> a :
l'iteration de P elle-meme oscille, et donnait un PIR faux)."
  (let* ((n (array-dimension p 0))
         (pi* (make-list n :initial-element (/ 1.0 n))))
    (dotimes (k iterations pi*)
      (setf pi* (loop for b below n for pb in pi*
                      collect (* 0.5 (+ pb (loop for a below n for pa in pi* sum (* pa (aref p a b))))))))))

(defun poids-etats (comptes)
  "Le poids de chaque etat : la frequence de ses transitions sortantes dans
COMPTES (les paires (z x) observees). Un etat jamais suivi de rien, comme un
symbole vu seulement a la fin, pese 0 : sa ligne de P n'est pas estimee. Avec
ces poids, le taux d'entropie est l'entropie conditionnelle de la suite (comme
CONDITIONAL-ENTROPY et MARKOV-INFORMATION de refrains)."
  (normaliser-comptes (loop for a below (array-dimension comptes 0)
                            collect (reduce #'+ (ligne-matrice comptes a)))))

(defun taux-entropie (p &optional poids)
  "Taux d'entropie d'une chaine de Markov de matrice P : somme_a w_a
H(P[a,.]), en nats, w = POIDS (une liste, cf. POIDS-ETATS), par defaut la
distribution stationnaire pi de P."
  (loop for pa in (or poids (distribution-stationnaire p))
        for a from 0
        sum (* pa (entropie (ligne-matrice p a)))))

(defun taux-information-predictive (p &optional poids)
  "PIR (Abdallah & Plumbley 2009) : l'information que le present apporte sur
l'avenir, connaissant le passe. Nul pour une suite deterministe ou sans
memoire, maximal entre les deux. Avec w la distribution stationnaire de P,
PIR = H(P^2) - H(P) ; calcule ici sous sa forme equivalente

  somme_z w_z somme_x P(x|z) somme_y [a log(a/b) - a + b],
  a = P(y|x), b = P^2(y|z)

(une somme de divergences de Kullback-Leibler, les termes -a + b s'annulant
puisque chaque ligne somme a 1), en double precision. Chaque terme
a (r - 1 - log r), r = b/a, est >= 0 : le resultat ne peut plus sortir negatif.
La difference de deux entropies voisines, en simple precision, perdait ses
derniers chiffres (cancellation : PIR d'une chaine sans memoire entre -6e-8 et
1e-7 au lieu de 0, mesure en dec. 2026). Rendu en simple precision, sauf si P
est en double. POIDS : les w_z, par defaut la distribution stationnaire de P."
  (let* ((n (array-dimension p 0))
         (pd (let ((m (make-array (list n n) :element-type 'double-float)))
               (dotimes (i n m) (dotimes (j n) (setf (aref m i j) (float (aref p i j) 1d0))))))
         (p2 (multiply-two-matrices pd pd))
         (w (or poids (distribution-stationnaire pd)))
         (pir (loop for wz in w for z from 0
                    when (plusp wz)
                      sum (* (float wz 1d0)
                             (loop for x below n
                                   for pxz = (aref pd z x)
                                   when (plusp pxz)
                                     sum (* pxz (loop for y below n
                                                      for a = (aref pd x y)
                                                      for b = (max (aref p2 z y) least-positive-normalized-double-float)
                                                      sum (if (plusp a)
                                                              (let ((r (/ b a))) (max 0d0 (* a (- r 1 (log r)))))
                                                              b))))))))
    (if (and (plusp n) (typep (aref p 0 0) 'double-float)) pir (float pir 1.0))))

(defun coder-sequence (sequence &key (test #'equal))
  "SEQUENCE (elements quelconques : symboles, listes, motifs...) codee en
entiers 0..N-1, dans l'ordre de premiere apparition (INVENTAIRE-H). Rend les
codes et l'alphabet (la liste des elements distincts)."
  (let* ((alphabet (mapcar #'first (inventaire-h sequence :test test)))
         (h (make-hash-table :test test)))
    (loop for x in alphabet for k from 0 do (setf (gethash x h) k))
    (values (mapcar (lambda (x) (gethash x h)) sequence) alphabet)))

(defun completer-lignes-non-observees (p comptes codes)
  "P, ses lignes jamais observees dans COMPTES (un etat jamais suivi de rien,
comme un symbole vu seulement a la fin) remplacees par la frequence des
symboles dans CODES : la suite repart. Sans cela, une telle ligne est uniforme,
et depend de la taille de l'alphabet."
  (let* ((n (array-dimension p 0))
         (freq (normaliser-comptes (loop for a below n collect (count a codes)))))
    (dotimes (a n p)
      (when (zerop (reduce #'+ (ligne-matrice comptes a)))
        (loop for f in freq for b from 0 do (setf (aref p a b) f))))))

(defun information-sequence (sequence &key (alpha 0) taille)
  "Taux d'entropie et taux d'information predictive (PIR) du modele de Markov P
estime sur toute SEQUENCE (elements quelconques, codes par CODER-SEQUENCE ;
TAILLE : nombre d'etats, par defaut celui de l'alphabet). Rend (values H PIR).
H pese chaque etat par la frequence de ses transitions sortantes (POIDS-ETATS) :
c'est l'entropie conditionnelle de la suite. Le PIR les pese par la distribution
stationnaire de P, comme Abdallah & Plumbley, ce qui le rend >= 0 ; les lignes
de P jamais observees sont d'abord completees (COMPLETER-LIGNES-NON-OBSERVEES).
Memes valeurs que MARKOV-INFORMATION de refrains, en nats."
  (let* ((codes (coder-sequence sequence))
         (n (or taille (1+ (reduce #'max codes))))
         (comptes (transition-matrix codes n))
         (p (probabilites-transition comptes alpha))
         (q (completer-lignes-non-observees (probabilites-transition comptes alpha) comptes codes)))
    (values (taux-entropie p (poids-etats comptes))
            (max 0 (taux-information-predictive q)))))

;;; OBSERVER : le modele appris en ecoutant, evenement par evenement --
;;; utilisable en temps reel (un evenement a la fois). La classe ANN
;;; OBSERVATEUR (observateur.lisp) en fait un agent, qui l'enveloppe.

(defstruct (observer (:constructor %make-observer))
  taille (alpha 1) (oubli 1.0) comptes precedent)

(defun make-observer (taille &key (alpha 1) (oubli 1.0))
  "Un observer de suites de TAILLE symboles (0..TAILLE-1) : ALPHA lisse ses
probabilites (au debut, tout est possible), OUBLI (<= 1) multiplie ses
comptes a chaque evenement (1 : il n'oublie rien ; < 1 : il s'adapte aux
changements)."
  (%make-observer :taille taille :alpha alpha :oubli oubli
                  :comptes (make-array (list taille taille) :initial-element 0)))

(defun ecouter (obs x)
  "Presente le symbole X a l'observer OBS. Rend (values surprise incertitude
info-predictive), en nats, mesurees avec le modele d'AVANT X, puis apprend la
transition. Au premier symbole, rien n'est mesurable : NIL."
  (let ((z (observer-precedent obs))
        (c (observer-comptes obs))
        (n (observer-taille obs)))
    (multiple-value-prog1
        (if (null z)
            (values nil nil nil)
            (let* ((p (probabilites-transition c (observer-alpha obs)))
                   (pz (ligne-matrice p z))
                   (px (ligne-matrice p x))
                   ;; p(Y|z) = somme_y p(y|z) p(Y|y) : la prediction a deux pas
                   (pyz (loop for b below n
                              collect (loop for y below n for py in pz sum (* py (aref p y b))))))
              (values (- (log (max 1e-12 (nth x pz))))
                      (entropie pz)
                      (loop for a in px for b in pyz
                            when (plusp a) sum (* a (log (/ a (max 1e-12 b))))))))
      (when (< (observer-oubli obs) 1)
        (dotimes (i (array-total-size c))
          (setf (row-major-aref c i) (* (row-major-aref c i) (observer-oubli obs)))))
      (when z (incf (aref c z x)))
      (setf (observer-precedent obs) x))))

(defun dynamique-information (sequence &key (alpha 1) (oubli 1.0) taille)
  "La dynamique de l'information de SEQUENCE (elements quelconques, codes par
CODER-SEQUENCE) pour un observateur qui l'apprend en l'ecoutant : une liste
(surprise incertitude info-predictive) par evenement, a partir du deuxieme.
Rend aussi l'OBSERVER (son modele final)."
  (let* ((codes (coder-sequence sequence))
         (obs (make-observer (or taille (1+ (reduce #'max codes))) :alpha alpha :oubli oubli)))
    (values (loop for x in codes
                  for mesure = (multiple-value-list (ecouter obs x))
                  when (first mesure) collect mesure)
            obs)))

(defun surprise-prediction (prediction reel)
  "La surprise -log p(REEL) d'un reseau qui predit lui-meme la suite :
PREDICTION ses sorties (une par symbole possible, >= 0, normalisees ici),
REEL l'indice du symbole qui arrive vraiment. Le reseau est alors son propre
observateur."
  (let ((p (normaliser-comptes (mapcar (lambda (x) (max 0 x)) (coerce prediction 'list)))))
    (- (log (max 1e-12 (nth reel p))))))

;;; ------------------------------------------------------------------
;;; 2. Le domaine d'une couche, d'apres sa fonction de transfert
;;;
;;; :unite       valeurs dans [0, 1] (logistic, binary, boltzmann) : lues comme des
;;;              probabilites d'etre allumee ;
;;; :bipolaire   valeurs dans [-1, 1] (sigmoide, sign, tanh), ramenees a [0, 1] par
;;;              (x + 1)/2 ;
;;; :distribution  une distribution de probabilite (poids d'attention) ;
;;; :reel        le reste (relu, softplus, linear...) : ni entropie binaire ni
;;;              saturation.

(defun domaine-fonction (f)
  "Le domaine des valeurs que rend la fonction de transfert F (fonction ou symbole)."
  (let ((fn (cond ((functionp f) f)
                  ((and f (symbolp f) (fboundp f)) (fdefinition f)))))
    (cond ((null fn) :reel)
          ((member fn (list #'logistic #'binary #'boltzmann)) :unite)
          ((member fn (list #'sigmoide #'sign #'tanh)) :bipolaire)
          (t :reel))))

(defun probabilites-couche (domaine valeurs)
  "Les VALEURS lues comme probabilites d'etre allumee, dans [0, 1], ou NIL si le
DOMAINE ne s'y prete pas."
  (flet ((borner (x) (min 1.0 (max 0.0 (float x 1.0)))))
    (case domaine
      (:unite (mapcar #'borner valeurs))
      (:bipolaire (mapcar #'(lambda (x) (borner (/ (+ x 1) 2))) valeurs))
      (t nil))))

;;; ------------------------------------------------------------------
;;; 3. Les mesures d'une couche : (nom . fonction), la fonction appelee
;;; (DOMAINE VALEURS) sur une couche, et rendant un nombre ou NIL

(defparameter *mesures-info* '()
  "Les mesures connues, (NOM . FONCTION) dans l'ordre de leur definition ;
FONCTION est appelee (DOMAINE VALEURS) pour chaque couche (voir COUCHES-INFO, info.lisp)
et rend un nombre, ou NIL si la mesure n'a pas de sens pour cette couche.
Ajouter une mesure : DEFINIR-MESURE-INFO.")

(defun definir-mesure-info (nom fonction)
  "Declare (ou remplace) la mesure NOM (un mot-cle) : FONCTION, de (DOMAINE
VALEURS), rend un nombre ou NIL. Rend NOM."
  (let ((e (assoc nom *mesures-info*)))
    (if e
        (setf (cdr e) fonction)
        (setf *mesures-info* (append *mesures-info* (list (cons nom fonction))))))
  nom)

(defun entropie-binaire (p)
  "Entropie, en bits, d'une cellule allumee avec la probabilite P."
  (if (< 0.0 p 1.0)
      (/ (- (+ (* p (log p)) (* (- 1 p) (log (- 1 p))))) (log 2.0))
      0.0))

(defun moyenne-info (valeurs)
  (when valeurs (/ (reduce #'+ valeurs) (float (length valeurs)))))

(definir-mesure-info
 :h-binaire
 (lambda (domaine valeurs)
   "Entropie binaire moyenne des cellules, en bits par cellule : 0 quand toutes sont
saturees (a 0 ou 1), 1 quand toutes sont a 1/2. NIL pour une couche :REEL ou une
distribution."
   (let ((p (probabilites-couche domaine valeurs)))
     (when p (moyenne-info (mapcar #'entropie-binaire p))))))

(definir-mesure-info
 :h-repartition
 (lambda (domaine valeurs)
   "Entropie de la repartition de l'activite sur les cellules, divisee par log n :
0 = toute l'activite sur une cellule, 1 = egalement repartie. Sur les
probabilites pour :UNITE et :BIPOLAIRE, sur les valeurs absolues pour :REEL,
sur la distribution elle-meme pour :DISTRIBUTION. NIL sous deux cellules."
   (let ((q (case domaine
              (:distribution (mapcar #'(lambda (x) (max 0.0 (float x 1.0))) valeurs))
              ((:unite :bipolaire) (probabilites-couche domaine valeurs))
              (t (mapcar #'(lambda (x) (abs (float x 1.0))) valeurs))))
         (n (length valeurs)))
     (when (>= n 2)
       (let ((h (/ (entropie (normaliser-comptes q)) (log (float n)))))
         (if (zerop h) 0.0 h))))))     ; pas de -0.0

(definir-mesure-info
 :activite
 (lambda (domaine valeurs)
   "Moyenne des activations (des probabilites pour :UNITE et :BIPOLAIRE)."
   (moyenne-info (or (probabilites-couche domaine valeurs)
                     (mapcar #'(lambda (x) (float x 1.0)) valeurs)))))

(definir-mesure-info
 :saturation
 (lambda (domaine valeurs)
   "Part des cellules a moins de 0,05 de 0 ou de 1. NIL pour une couche :REEL ou une
distribution."
   (let ((p (probabilites-couche domaine valeurs)))
     (when p (/ (count-if #'(lambda (x) (or (< x 0.05) (> x 0.95))) p) (float (length p)))))))

;;; ------------------------------------------------------------------
;;; 4. Un evenement ramene a un symbole : SYMBOLISER
;;;
;;; Ce qu'un observateur (observateur.lisp) ecoute est d'abord ramene a un
;;; symbole, comparable par EQUAL. Une methode par sorte d'evenement : un
;;; nombre, une trame ; un reseau a la sienne dans read-write.lisp (son
;;; ETAT-SYMBOLIQUE), un observateur dans observateur.lisp.

(defun indice-max (l)
  "Le rang de la plus grande valeur de L (liste ou vecteur)."
  (let ((l (coerce l 'list)))
    (position (reduce #'max l) l)))

(defgeneric symboliser (evenement)
  (:documentation "EVENEMENT ramene a un symbole, comparable par EQUAL : un nombre,
arrondi ; une suite d'un seul element, le symbole de cet element ; une suite
plus longue de nombres (une trame), le rang de sa plus grande valeur ; un
reseau, son ETAT-SYMBOLIQUE ; tout autre objet, lui-meme."))

(defmethod symboliser ((evenement t))
  evenement)

(defmethod symboliser ((evenement number))
  (round evenement))

(defmethod symboliser ((evenement sequence))
  (cond ((= 1 (length evenement)) (symboliser (elt evenement 0)))
        ((and (plusp (length evenement)) (every #'numberp evenement)) (indice-max evenement))
        (t evenement)))

; eof
