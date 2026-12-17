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
;;;;
;;;; Les mesures elles-memes (DOMAINE-FONCTION, *MESURES-INFO*, DEFINIR-MESURE-INFO,
;;;; :H-BINAIRE...) sont des fonctions pures, dans information.lisp ; ce fichier-ci
;;;; dit quelles couches mesurer pour chaque classe, et quand.

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; 1. Les couches de chaque classe : (NOM DOMAINE VALEURS), VALEURS une liste de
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
auto-assoc, hopfield et ses variantes)."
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
;;; 2. L'enregistrement

(defun mesures-info-actives (ann)
  (let ((m (info-mesures ann)))
    (if (eq m t) (mapcar #'car *mesures-info*) m)))

(defparameter *mesures-observateurs* '(:surprise :incertitude :info-predictive)
  "Les cles des mesures des observateurs d'un reseau dans ses enregistrements, une
valeur par observateur (voir :OBSERVATEURS), dans l'ordre de leur OUTPUT.")

(defun valeurs-observateurs (ecoutes)
  "ECOUTES, une liste de (OBSERVATEUR . A-ECOUTE) : les cles :observateurs (leurs
noms) et *MESURES-OBSERVATEURS* (NIL pour un observateur qui n'a pas ecoute a ce
pas, ou n'avait encore rien a mesurer), en plist."
  (when ecoutes
    (list* :observateurs (mapcar #'(lambda (e) (string (name (car e)))) ecoutes)
           (loop for cle in *mesures-observateurs* for k from 0
                 append (list cle (mapcar #'(lambda (e) (and (cdr e) (nth k (output (car e)))))
                                          ecoutes))))))

(defun enregistrer-info (ann moment &optional ecoutes)
  "Ajoute en tete de (INFO ANN) l'enregistrement du pas qui vient d'avoir lieu
(MOMENT :run ou :learn), si (INFO-MESURES ANN) le demande, avec les mesures de
ses observateurs (ECOUTES, voir VALEURS-OBSERVATEURS) ; garde au plus
(INFO-MAX ANN) enregistrements. Une erreur dans une mesure ne casse pas le pas :
elle est notee sous :erreur. Rend ANN."
  (let ((noms (mesures-info-actives ann)))
    (when noms
      (let ((e (handler-case
                   (let ((couches (couches-info ann)))
                     (append
                      (list* :moment moment
                             :epoque (epoch ann)
                             :temps (/ (get-internal-real-time) (float internal-time-units-per-second 1d0))
                             :couches (mapcar #'first couches)
                             (loop for nom in noms
                                   for f = (cdr (assoc nom *mesures-info*))
                                   append (list nom (mapcar #'(lambda (c) (funcall f (second c) (third c)))
                                                            couches))))
                      (valeurs-observateurs ecoutes)))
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
;;; 3. Les moments : une methode :AROUND par fonction de pas. Un pas qui en appelle
;;; un autre sur le meme reseau (LEARN qui appelle RUN-MLP, FIND-WINNER,
;;; BACKPROPAGATE ; RAPPELER qui itere RUN-HOPFIELD) ne compte qu'une fois : le
;;; reseau est dans *INFO-PAS-EN-COURS* pendant son pas. Avant le pas, son
;;; programme de bruit (NOISER-FCT, bruit.lisp) regle son bruit ; apres le pas, ses
;;; observateurs (slot OBSERVATEURS, observateur.lisp) l'ecoutent, puis l'etat est
;;; enregistre. Sans INFO-MESURES, observateur ni programme de bruit, le pas est
;;; appele tel quel.

(defun faire-ecouter (ann moment)
  "Les observateurs de ANN dont MOMENTS contient MOMENT (ou vaut T) ecoutent ;
une erreur ne casse pas le pas : elle est gardee dans (ERREUR observateur).
Rend une liste de (OBSERVATEUR . A-ECOUTE)."
  (loop for o in (observateurs ann)
        for ecoute = (let ((m (moments o))) (or (eq m t) (member moment m)))
        when ecoute
          do (handler-case (progn (learn o) (setf (erreur o) nil))
               (error (c) (setf (output o) nil (erreur o) (princ-to-string c))))
        collect (cons o (and ecoute (null (erreur o))))))

(defvar *info-pas-en-cours* '()
  "Les reseaux dont un pas mesure est en cours (dans ce fil).")

(defmacro moment-info (generique moment classe &rest suite-lambda)
  "Enregistre l'etat de tout reseau de CLASSE apres chaque appel de GENERIQUE, sous
:moment MOMENT. SUITE-LAMBDA : la lambda-liste de GENERIQUE apres le reseau."
  (let ((vars (remove-if #'(lambda (x) (member x lambda-list-keywords)) suite-lambda)))
    `(defmethod ,generique :around ((self ,classe) ,@suite-lambda)
       (declare (ignorable ,@vars))
       (if (or (and (null (info-mesures self)) (null (observateurs self)) (null (noiser-fct self)))
               (member self *info-pas-en-cours*))
           (call-next-method)
           (let (ecoutes)
             (when (noiser-fct self) (appliquer-noiser-fct self))
             (multiple-value-prog1
                 (let ((*info-pas-en-cours* (cons self *info-pas-en-cours*)))
                   (multiple-value-prog1 (call-next-method)
                     (setf ecoutes (faire-ecouter self ,moment))))
               (enregistrer-info self ,moment ecoutes)))))))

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
(moment-info run-esn :run esn &rest args)

;;; ------------------------------------------------------------------
;;; 4. Lecture

(defun derniere-info (ann &optional mesure)
  "Le dernier enregistrement de ANN, ou seulement la valeur de MESURE (une liste,
une valeur par couche) ; NIL si rien n'est enregistre."
  (let ((e (first (info ann))))
    (if mesure (getf e mesure) e)))

(defun serie-info (ann mesure &optional (couche 0))
  "Les valeurs de MESURE pour COUCHE (un rang ou un nom, voir :couches ; pour une
mesure d'observateur, :surprise..., un rang ou un nom d'observateur, voir
:observateurs) dans les enregistrements de ANN, du plus ancien au plus recent."
  (let ((cle (if (member mesure *mesures-observateurs*) :observateurs :couches)))
    (loop for e in (reverse (info ann))
          for k = (if (integerp couche)
                      couche
                      (position (string couche) (getf e cle) :test #'string-equal))
          collect (and k (nth k (getf e mesure))))))

(defun info-reseaux (agent &optional (motif t))
  "Le dernier enregistrement de chaque reseau d'AGENT qui correspond a MOTIF (voir
CHEMIN-CORRESPOND-P) : une liste de (CHEMIN . enregistrement)."
  (loop for (chemin . reseau) in (reseaux agent) for i from 0
        when (and (typep reseau 'ann) (chemin-correspond-p motif chemin reseau i))
          collect (cons chemin (derniere-info reseau))))
