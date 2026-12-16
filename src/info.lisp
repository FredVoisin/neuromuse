;;;; info.lisp -- mesures de l'etat d'un ANN a chaque pas (slots INFO, INFO-MESURES,
;;;; INFO-MAX de la classe ANN, neuromuse-main.lisp). Documentation : doc/info-etat.md.
;;;;
;;;; Quand (INFO-MESURES ann) n'est pas NIL, chaque pas de jeu (RUN-MLP,
;;;; RUN-TRANSFORMER, FIND-WINNER...) et chaque pas d'apprentissage (LEARN,
;;;; BACKPROPAGATE) ajoute en tete de (INFO ann) un enregistrement, une plist :
;;;;   (:moment :run :epoque 12 :temps 1234.5d0 :couches ("cachee-1" "sortie")
;;;;    :h-binaire (0.13 0.4) :h-repartition (0.86 0.7) ...)
;;;; une valeur par couche pour chaque mesure (NIL quand la mesure n'a pas de sens
;;;; pour la couche). INFO garde au plus INFO-MAX enregistrements (1 par defaut :
;;;; l'etat du dernier pas ; NIL = sans limite). INFO-MESURES : NIL (defaut, rien
;;;; n'est calcule, INFO reste NIL ; le remettre a NIL vide INFO), T (toutes les
;;;; mesures de *MESURES-INFO*) ou une liste de leurs noms.
;;;;
;;;; Les mesures ne font que lire l'etat du reseau (aucun tirage au hasard) : avec ou
;;;; sans elles, apprentissage et jeu sont identiques au bit pres. Un LEARN compte pour
;;;; un seul pas : les RUN-* qu'il appelle lui-meme ne sont pas enregistres a part.

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; 1. Le domaine d'une couche, d'apres sa fonction de transfert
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
;;; 2. Les mesures : (nom . fonction), la fonction appelee (DOMAINE VALEURS) sur une
;;; couche, et rendant un nombre ou NIL

(defparameter *mesures-info* '()
  "Les mesures connues, (NOM . FONCTION) dans l'ordre de leur definition ;
FONCTION est appelee (DOMAINE VALEURS) pour chaque couche (voir COUCHES-INFO)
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
;;; 3. Les couches de chaque classe : (NOM DOMAINE VALEURS), VALEURS une liste de
;;; nombres. Seulement ce que le reseau garde deja de son dernier pas : rien n'est
;;; recalcule.

(defgeneric couches-info (ann)
  (:documentation "Les couches de ANN a mesurer, au dernier pas : une liste de
(NOM DOMAINE VALEURS)."))

(defgeneric domaine-sortie (ann)
  (:documentation "Le domaine de (OUTPUT ann) (voir DOMAINE-FONCTION)."))

(defmethod domaine-sortie ((ann ann)) :reel)
(defmethod domaine-sortie ((ann perceptron)) (domaine-fonction (out-fun ann)))
(defmethod domaine-sortie ((ann hopfield)) :unite)      ; 0/1, ou 0..1 (hopfield-continu)
(defmethod domaine-sortie ((ann auto-assoc)) :bipolaire) ; tanh

(defun liste-de-nombres (x)
  "X en liste s'il n'est fait que de nombres, sinon NIL."
  (when (typep x 'sequence)
    (let ((l (coerce x 'list)))
      (when (and l (every #'realp l)) l))))

(defun couche-sortie (ann domaine)
  (let ((o (liste-de-nombres (output ann))))
    (when o (list (list "sortie" domaine o)))))

(defmethod couches-info ((ann ann))
  "Par defaut : la sortie, c'est-a-dire l'etat des cellules (perceptron,
auto-assoc, hopfield et ses variantes, observateur)."
  (couche-sortie ann (domaine-sortie ann)))

(defmethod couches-info ((ann mlp))
  "Les couches cachees (COUCHES-CACHEES, gardees par RUN-MLP et LEARN), puis la sortie."
  (append (loop for c in (couches-cachees ann) for k from 1
                collect (list (format nil "cachee-~D" k) (domaine-fonction (hidden-fun ann)) c))
          (couche-sortie ann (domaine-fonction (out-fun ann)))))

(defmethod couches-info ((ann transformer))
  "A la derniere position (l'instant present) : la couche cachee du FFN de chaque
bloc, les poids d'attention de chaque tete (une distribution), puis la sortie."
  (append (loop for h in (couches-cachees ann) for b from 1
                collect (list (format nil "bloc-~D" b) (domaine-fonction (hidden-fun ann)) h))
          (loop for a in (attention-map ann) for b from 1
                append (loop for tete in a for k from 1
                             collect (list (format nil "attention-~D-~D" b k) :distribution (car (last tete)))))
          (couche-sortie ann (domaine-fonction (out-fun ann)))))

(defgeneric domaine-couche-cnn (ann spec precedent)
  (:documentation "Le domaine des valeurs de la couche SPEC ; PRECEDENT, celui de la couche d'avant."))

(defmethod domaine-couche-cnn ((ann lenet) spec precedent)
  (case (car spec)
    (:conv (domaine-fonction (or (getf (cdddr spec) :fonction) (hidden-fun ann))))
    (t precedent)))                     ; :pool, :global : le domaine de leur entree

(defmethod domaine-couche-cnn ((ann neocognitron) spec precedent)
  (declare (ignore precedent))
  (case (car spec)
    (:c :unite)                         ; psi = phi/(alpha + phi), dans [0, 1[
    (t :reel)))                         ; cellules S : r phi[...], >= 0

(defmethod couches-info ((ann cnn))
  "Les cartes du dernier passage (CARTES), l'entree exceptee, une couche par module
de COUCHES-EFFECTIVES : en dimension 1 les canaux de la derniere position (l'instant
present), en dimension 2 toute la grille."
  (let ((domaine :reel))
    (loop for carte in (rest (cartes ann))
          for spec in (couches-effectives ann)
          for k from 1
          do (setf domaine (domaine-couche-cnn ann spec domaine))
          collect (list (format nil "~(~A~)-~D" (car spec) k)
                        domaine
                        (let ((positions (carte-positions carte)))
                          (if (= (dimension ann) 1)
                              (car (last positions))
                              (apply #'append positions)))))))

(defmethod couches-info ((ann som))
  "L'activite de la carte, normalisee comme dans la fenetre Ltk : 1 pour le
gagnant (distance minimale), 0 pour la cellule la plus loin, d'apres les
distances que FIND-WINNER (ou LEARN) a laissees dans les neurones (pour une rsom,
|y|). NIL avant le premier FIND-WINNER."
  (let ((d (liste-de-nombres (mapcar #'distance (net ann)))))
    (when d
      (let* ((dmin (reduce #'min d)) (dmax (reduce #'max d)) (e (- dmax dmin)))
        (list (list "carte" :unite
                    (mapcar #'(lambda (x) (if (zerop e) 1.0 (- 1.0 (/ (- x dmin) e)))) d)))))))

(defmethod couches-info ((ann rosom))
  "Le contexte de chaque cellule (troisieme element de INPUT-CONTEXT) : les
reponses des cellules ne sont pas gardees, et les recalculer tirerait le bruit
de TEMP-SOM / TEMP-ROSOM."
  (let ((c (liste-de-nombres (mapcar #'third (input-context ann)))))
    (when c (list (list "contexte" :reel c)))))

;;; ------------------------------------------------------------------
;;; 4. L'enregistrement

(defun mesures-info-actives (ann)
  (let ((m (info-mesures ann)))
    (if (eq m t) (mapcar #'car *mesures-info*) m)))

(defun enregistrer-info (ann moment)
  "Ajoute en tete de (INFO ANN) l'enregistrement du pas qui vient d'avoir lieu
(MOMENT :run ou :learn), si (INFO-MESURES ANN) le demande ; garde au plus
(INFO-MAX ANN) enregistrements. Une erreur dans une mesure ne casse pas le pas :
elle est notee sous :erreur. Rend ANN."
  (let ((noms (mesures-info-actives ann)))
    (when noms
      (let ((e (handler-case
                   (let ((couches (couches-info ann)))
                     (list* :moment moment
                            :epoque (epoch ann)
                            :temps (/ (get-internal-real-time) (float internal-time-units-per-second 1d0))
                            :couches (mapcar #'first couches)
                            (loop for nom in noms
                                  for f = (cdr (assoc nom *mesures-info*))
                                  append (list nom (mapcar #'(lambda (c) (funcall f (second c) (third c)))
                                                           couches)))))
                 (error (c) (list :moment moment :epoque (epoch ann) :erreur (princ-to-string c)))))
            (max (info-max ann)))
        (push e (info ann))
        (when (and max (> (length (info ann)) max))
          (setf (info ann) (subseq (info ann) 0 max))))))
  ann)

(defmethod (setf info-mesures) :before (valeur (self ann))
  (unless (or (null valeur) (eq valeur t)
              (and (listp valeur) (every #'(lambda (m) (assoc m *mesures-info*)) valeur)))
    (error "~S : INFO-MESURES vaut NIL, T ou une liste de mesures parmi ~S, pas ~S."
           (name self) (mapcar #'car *mesures-info*) valeur)))

(defmethod (setf info-mesures) :after (valeur (self ann))
  "Desactiver les mesures vide INFO."
  (unless valeur (setf (info self) nil)))

;;; ------------------------------------------------------------------
;;; 5. Les moments : une methode :AROUND par fonction de pas. Un pas qui en appelle
;;; un autre sur le meme reseau (LEARN qui appelle RUN-MLP, FIND-WINNER,
;;; BACKPROPAGATE ; RAPPELER qui itere RUN-HOPFIELD) ne compte qu'une fois : le
;;; reseau est dans *INFO-PAS-EN-COURS* pendant son pas.

(defvar *info-pas-en-cours* '()
  "Les reseaux dont un pas mesure est en cours (dans ce fil).")

(defmacro moment-info (generique moment classe &rest suite-lambda)
  "Enregistre l'etat de tout reseau de CLASSE apres chaque appel de GENERIQUE, sous
:moment MOMENT. SUITE-LAMBDA : la lambda-liste de GENERIQUE apres le reseau."
  (let ((vars (remove-if #'(lambda (x) (member x lambda-list-keywords)) suite-lambda)))
    `(defmethod ,generique :around ((self ,classe) ,@suite-lambda)
       (declare (ignorable ,@vars))
       (if (or (null (info-mesures self)) (member self *info-pas-en-cours*))
           (call-next-method)
           (multiple-value-prog1
               (let ((*info-pas-en-cours* (cons self *info-pas-en-cours*)))
                 (call-next-method))
             (enregistrer-info self ,moment))))))

(moment-info learn :learn ann)
(moment-info backpropagate :learn transformer &optional in)
(moment-info backpropagate :learn lenet &optional in)
(moment-info run-mlp :run mlp &rest args)
(moment-info run-perceptron :run perceptron &rest args)
(moment-info run-auto-assoc :run auto-assoc &rest args)
(moment-info run-hopfield :run hopfield &rest args)
(moment-info rappeler :run hopfield motif &rest args)
(moment-info run-transformer :run transformer &rest args)
(moment-info run-lenet :run lenet &rest args)
(moment-info run-neocognitron :run neocognitron &rest args)
(moment-info find-winner :run som &rest args)

;;; ------------------------------------------------------------------
;;; 6. Lecture

(defun derniere-info (ann &optional mesure)
  "Le dernier enregistrement de ANN, ou seulement la valeur de MESURE (une liste,
une valeur par couche) ; NIL si rien n'est enregistre."
  (let ((e (first (info ann))))
    (if mesure (getf e mesure) e)))

(defun serie-info (ann mesure &optional (couche 0))
  "Les valeurs de MESURE pour COUCHE (un rang ou un nom, voir :couches) dans les
enregistrements de ANN, du plus ancien au plus recent."
  (loop for e in (reverse (info ann))
        for k = (if (integerp couche) couche (position couche (getf e :couches) :test #'equal))
        collect (and k (nth k (getf e mesure)))))

(defun info-reseaux (agent &optional (motif t))
  "Le dernier enregistrement de chaque reseau d'AGENT qui correspond a MOTIF (voir
CHEMIN-CORRESPOND-P) : une liste de (CHEMIN . enregistrement)."
  (loop for (chemin . reseau) in (reseaux agent) for i from 0
        when (chemin-correspond-p motif chemin reseau i)
          collect (cons chemin (derniere-info reseau))))
