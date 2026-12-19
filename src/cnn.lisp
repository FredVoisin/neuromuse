;;;; cnn.lisp
;;;; Réseaux convolutionnels (CNN) : LENET, appris par rétropropagation (LeCun
;;;; et al. 1989 ; en 1D causal dilaté, le TCN de Bai et al. 2018) et le
;;;; NEOCOGNITRON de Fukushima (1980), son ancêtre auto-organisé, sans
;;;; professeur. Deux classes soeurs, LENET et NEOCOGNITRON, sous-classes de
;;;; CNN, elle-même sous-classe de ANN : ce qu'elles partagent (cartes, fenêtres, géométrie
;;;; des couches, entrée, fenêtre glissante, sauvegarde, outils pour la GP)
;;;; est écrit une fois ; ce qui les distingue (les couches et la manière
;;;; d'apprendre) est spécialisé.
;;;;
;;;; Une couche convolutionnelle est une matrice de poids de MLP appliquée à
;;;; chaque fenêtre de l'entrée. Repris de l'existant, sans redéfinition :
;;;;   maths.lisp : MATRIX-VECTOR, RETROPROPAGATE-SIGNAL, TRANSFER-SIGNAL-ERROR,
;;;;     ACCUMULATE-WEIGHTS (qui somme déjà les corrections sur plusieurs
;;;;     positions : c'est exactement le partage des poids), WITH-BIAS (biais
;;;;     = entrée constante à 1, comme PERCEPTRON), DOT-PRODUCT,
;;;;     ADD-TWO-VECTORS, SUBSTRACT-2-VECTORS, MULTIPLY-2-VECTORS,
;;;;     MULTIPLY-VECTOR, MAKE-LISTARRAY, TEMPERATURE (poids agités), NOISE-VALUE (bruit des sorties),
;;;;     CHECK-ERROR, RANDOM-LISTARRAY (initialisation, comme le transformer),
;;;;     LOGISTIC/LINEAR/RELU (RELU ajoutée pour ce fichier : la
;;;;     fonction phi de Fukushima), GAUSSIAN-HAT et EUCLIDIAN (poids fixes
;;;;     du neocognitron, même chapeau gaussien que le voisinage d'un SOM).
;;;;   transformer.lisp : le protocole
;;;;     des réseaux à séquences : (input self) une liste de trames, (goal
;;;;     self) une trame de but par position, OUTPUTS/OUTPUT, PUSH-INPUT
;;;;     (fenêtre glissante de WINDOW trames), BACKPROPAGATE/LEARN/TRAIN-...
;;;;   read-write.lisp : STRUCTURE-SLOT-NAMES et FUNCTION-DESIGNATOR (SAVE).
;;;;
;;;; Convention de signe, celle de mlp.lisp : un « signal d'erreur » est
;;;; l'opposé du gradient de 1/2 |but - sortie|^2, et l'apprentissage AJOUTE
;;;; learn-fact * signal (x) entrée aux poids.
;;;;
;;;; ENTRÉE. DIMENSION 1 : une séquence, liste de trames de IN-SIZE nombres
;;;; (les canaux), comme pour le transformer. DIMENSION 2 : une grille, liste
;;;; de rangées de même longueur ; chaque case est un nombre (IN-SIZE = 1) ou
;;;; une liste de IN-SIZE canaux. Une suite de trames de bandes (un
;;;; spectrogramme) ou un piano-roll est ainsi aussi une grille temps x
;;;; hauteur à un canal : en 2D, un motif est reconnu où qu'il soit dans le
;;;; temps ET transposé.
;;;;
;;;; ARCHITECTURE MODULAIRE (en vue de la programmation génétique, GP).
;;;; L'architecture n'est pas codée dans la classe : c'est une donnée, la
;;;; liste COUCHES de modules, de simples listes lisibles (READ/PRINT) qu'une
;;;; GP peut engendrer, muter, croiser :
;;;;   LENET :
;;;;     (:conv FILTRES NOYAU &key DILATATION PAS REMPLISSAGE FONCTION)
;;;;     (:pool TAILLE &key PAS MODE)        MODE :max (défaut) ou :moyenne
;;;;     (:global &key MODE)                 MODE :moyenne (défaut) ou :max
;;;;   NEOCOGNITRON :
;;;;     (:s PLANS NOYAU &key R Q COLONNE DILATATION PAS REMPLISSAGE)  cellules S
;;;;     (:c NOYAU &key PAS ALPHA REMPLISSAGE)                  cellules C
;;;; NOYAU : un entier, ou en 2D une liste (hauteur largeur). REMPLISSAGE :
;;;; :causal (la sortie à la position t ne voit que t et avant ; défaut de LENET
;;;; en 1D, pour jouer trame par trame), :same (fenêtre centrée, même taille
;;;; de sortie ; défaut en 2D et du neocognitron ; en 2D, :causal = causal sur
;;;; le premier axe, le temps, centré sur l'autre) ou :valid (sans bord). Les
;;;; poids ne dépendent que des canaux et des noyaux, jamais de la longueur de
;;;; l'entrée. Outils pour la GP, pour toutes les classes de ce fichier :
;;;;   (make-instance 'lenet :in-size n :out-size m :couches c) construit le
;;;;     réseau et ses poids (pas besoin de :net, comme pour SOM) ;
;;;;   FORMES-COUCHES / FORME-SORTIE : la forme de chaque carte pour une
;;;;     entrée donnée, NIL si une couche n'en laisse rien -- pour rejeter une
;;;;     architecture impossible avant d'apprendre ;
;;;;   NOMBRE-POIDS, SIGNATURE-POIDS (deux réseaux de même signature peuvent
;;;;     échanger leurs poids, par exemple pour l'hérédité lamarckienne),
;;;;     TRANSFERER-POIDS (reprend les poids des couches de même forme quand
;;;;     une mutation n'a changé qu'une partie de l'architecture) ;
;;;;   NET reste en listes de nombres (et NIL pour une couche sans poids) :
;;;;     COPY-TREE, NOISE, une banque de poids et leurs mutations marchent tels
;;;;     quels.

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; 1. Cartes et fenêtres (pures, communes aux deux classes)

(defstruct (carte (:constructor %make-carte (forme valeurs)))
  "Une carte de caractéristiques : FORME, (n) en 1D ou (h w) en 2D, et
VALEURS, un vecteur d'une liste de canaux par position (rangée par rangée
en 2D)."
  (forme '(0) :type list)
  (valeurs #() :type simple-vector))

(defun carte-taille (carte)
  (length (carte-valeurs carte)))

(defun carte-canaux (carte)
  (if (zerop (carte-taille carte)) 0 (length (aref (carte-valeurs carte) 0))))

(defun carte-positions (carte)
  "Les canaux de chaque position de CARTE, en liste."
  (coerce (carte-valeurs carte) 'list))

(defun carte-depuis-entree (input dimension)
  "La carte d'une entrée de neuromuse : en DIMENSION 1, une liste de trames ;
en DIMENSION 2, une liste de rangées dont chaque case est un nombre ou une
liste de canaux."
  (ecase dimension
    (1 (let ((trames (mapcar #'(lambda (f) (coerce f 'list)) (coerce input 'list))))
         (%make-carte (list (length trames)) (coerce trames 'vector))))
    (2 (let ((rangees (mapcar #'(lambda (r) (coerce r 'list)) (coerce input 'list))))
         (%make-carte (list (length rangees) (length (first rangees)))
                      (coerce (loop for r in rangees
                                    append (mapcar #'(lambda (x) (if (numberp x) (list x) (coerce x 'list)))
                                                   r))
                              'vector))))))

(defun noyau-axes (noyau dimension)
  "NOYAU, un entier ou une liste, en une taille par axe."
  (if (listp noyau) noyau (make-list dimension :initial-element noyau)))

(defun volume-noyau (noyau dimension)
  "Nombre de positions d'une fenêtre de taille NOYAU."
  (reduce #'* (noyau-axes noyau dimension)))

(defun remplissage-axe (remplissage axe)
  "En 2D, :causal ne vaut que pour le premier axe (le temps), les autres
sont centrés."
  (if (and (eq remplissage :causal) (plusp axe)) :same remplissage))

(defun taille-sortie-axe (n k dilatation pas remplissage)
  (if (eq remplissage :valid)
      (max 0 (1+ (floor (- n (1+ (* (1- k) dilatation))) pas)))
      (ceiling n pas)))

(defun origine-fenetre (p k dilatation pas remplissage)
  "Première coordonnée d'entrée (éventuellement hors de la carte) de la
fenêtre de la position de sortie P, sur un axe."
  (ecase remplissage
    (:valid (* p pas))
    (:causal (- (* p pas) (* (1- k) dilatation)))
    (:same (- (* p pas) (floor (* (1- k) dilatation) 2)))))

(defun plan-fenetres (forme noyaux dilatation pas remplissage)
  "La géométrie d'une couche sur une carte de FORME : rend la forme de sortie
et, pour chaque position de sortie (rangée par rangée), la liste des indices
d'entrée de sa fenêtre, dans l'ordre des décalages (rangée par rangée en
2D), NIL pour une case hors de la carte (remplissage à zéro)."
  (let* ((rs (loop for axe below (length forme) collect (remplissage-axe remplissage axe)))
         (sortie (mapcar #'(lambda (n k r) (taille-sortie-axe n k dilatation pas r)) forme noyaux rs))
         (axes (loop for n in forme
                     for k in noyaux
                     for r in rs
                     for ns in sortie
                     collect (loop for p below ns
                                   collect (let ((o (origine-fenetre p k dilatation pas r)))
                                             (loop for i below k
                                                   collect (let ((c (+ o (* i dilatation))))
                                                             (and (< -1 c n) c))))))))
    (values sortie
            (if (= (length forme) 1)
                (first axes)
                (let ((w (second forme)))
                  (loop for lignes in (first axes)
                        append (loop for colonnes in (second axes)
                                     collect (loop for r in lignes
                                                   append (loop for c in colonnes
                                                                collect (and r c (+ (* r w) c)))))))))))

(defun fenetre (carte sources &optional (zero (make-list (carte-canaux carte) :initial-element 0.0)))
  "Les canaux des positions SOURCES de CARTE mis bout à bout (ZERO pour une
case hors de la carte) : l'entrée de la matrice de la couche."
  (let ((v (carte-valeurs carte)))
    (loop for i in sources append (if i (aref v i) zero))))

(defun decalages (noyaux dilatation)
  "Les décalages d'une fenêtre par rapport à son centre, une liste de
coordonnées par position, dans l'ordre de FENETRE."
  (let ((axes (mapcar #'(lambda (k) (loop for i below k collect (* dilatation (- i (/ (1- k) 2)))))
                      noyaux)))
    (if (= (length axes) 1)
        (mapcar #'list (first axes))
        (loop for a in (first axes) append (loop for b in (second axes) collect (list a b))))))

(defun poids-gaussiens (noyaux dilatation &key (canaux 1))
  "Poids fixes décroissant avec la distance au centre de la fenêtre
(GAUSSIAN-HAT, comme le voisinage d'un SOM), de somme 1, répétés pour
chacun des CANAUX dans l'ordre de FENETRE : les c(nu) et d(nu) de Fukushima."
  (let* ((sigma (max 0.25 (/ (* (reduce #'max noyaux) dilatation) 4.0)))
         (g (mapcar #'(lambda (o) (gaussian-hat 1 sigma (euclidian o (make-list (length o) :initial-element 0))))
                    (decalages noyaux dilatation)))
         (total (* canaux (reduce #'+ g))))
    (loop for x in g append (make-list canaux :initial-element (/ x total)))))

(defun resoudre-fonction (f)
  "F, un objet fonction ou son nom (ce qu'on écrit dans COUCHES)."
  (if (functionp f) f (fdefinition f)))

;;; ------------------------------------------------------------------
;;; 2. Géométrie des couches (pure : utilisable par une GP sans instance)

(defun geometrie-couche (spec forme canaux dimension remplissage-defaut)
  "Rend la forme de sortie, le nombre de canaux de sortie et les sources de
chaque position de sortie (cf. PLAN-FENETRES) de la couche SPEC appliquée à
une carte de FORME et CANAUX."
  (flet ((fenetres-axes (noyau dilatation pas remplissage)
           (plan-fenetres forme (noyau-axes noyau dimension) dilatation pas remplissage)))
    (ecase (car spec)
      ((:conv :s)
       (destructuring-bind (n noyau &key (dilatation 1) (pas 1) remplissage &allow-other-keys) (cdr spec)
         (multiple-value-bind (fs src) (fenetres-axes noyau dilatation pas (or remplissage remplissage-defaut))
           (values fs n src))))
      (:pool
       (destructuring-bind (taille &key pas &allow-other-keys) (cdr spec)
         (multiple-value-bind (fs src) (fenetres-axes taille 1 (or pas (reduce #'min (noyau-axes taille dimension))) :valid)
           (values fs canaux src))))
      (:c
       (destructuring-bind (noyau &key (pas 1) remplissage &allow-other-keys) (cdr spec)
         (multiple-value-bind (fs src) (fenetres-axes noyau 1 pas (or remplissage remplissage-defaut))
           (values fs canaux src))))
      (:global
       (values (make-list (length forme) :initial-element 1)
               canaux
               (list (loop for i below (reduce #'* forme) collect i)))))))

(defun formes-couches (couches forme canaux dimension remplissage-defaut)
  "Les (FORME CANAUX) des cartes successives, de l'entrée (FORME CANAUX) à la
sortie de la dernière des COUCHES ; NIL si une couche ne laisse aucune
position. Pure : une GP peut ainsi rejeter une architecture impossible sans
construire de réseau."
  (let ((resultat (list (list forme canaux))))
    (dolist (spec couches (nreverse resultat))
      (multiple-value-bind (f c) (geometrie-couche spec forme canaux dimension remplissage-defaut)
        (when (zerop (reduce #'* f)) (return nil))
        (setf forme f canaux c)
        (push (list f c) resultat)))))

;;; ------------------------------------------------------------------
;;; 3. La classe commune

(defclass cnn (ann)
  ((name :initform 'cnn :initarg :name :accessor name :type symbol)
   (in-size :initform 1 :initarg :in-size :accessor in-size :type integer
            :documentation "Nombre de canaux de l'entrée.")
   (dimension :initform 1 :initarg :dimension :accessor dimension :type integer
              :documentation "1 : une séquence de trames ; 2 : une grille.")
   (couches :initform '() :initarg :couches :accessor couches :type list
            :documentation "L'architecture, une liste de modules (cf. l'en-tête du fichier).")
   (remplissage :initform nil :initarg :remplissage :accessor remplissage
                :documentation "Remplissage des couches qui n'en donnent pas : :causal,
:same ou :valid ; NIL : le défaut de la classe (REMPLISSAGE-EFFECTIF).")
   (window :initform 32 :initarg :window :accessor window :type integer
           :documentation "Longueur de la fenêtre glissante de PUSH-INPUT (dimension 1).")
   (goal :initform '() :initarg :goal :accessor goal :type list)
   (outputs :initform '() :initarg :outputs :accessor outputs :type list
            :documentation "Les canaux de chaque position de la dernière carte.")
   (cartes :initform '() :initarg :cartes :accessor cartes :type list
           :documentation "Toutes les cartes du dernier passage, de l'entrée à la sortie.")
   (previous :initform '() :initarg :previous :accessor previous :type list)
   (threshold :initform .001 :initarg :threshold :accessor threshold :type float)
   (stop :initform 1000 :initarg :stop :accessor stop :type integer))
  (:documentation "Ce qu'ont en commun LENET et NEOCOGNITRON : une pile de
couches qui appliquent chacune le même petit détecteur à toutes les
positions d'une carte. NET : une entrée par couche (NIL si elle n'a pas de
poids appris)."))

(defgeneric couches-effectives (self)
  (:documentation "Les couches réellement propagées, une par élément de NET."))

(defmethod couches-effectives ((self cnn))
  (couches self))

(defgeneric remplissage-effectif (self)
  (:documentation "Le remplissage des couches qui n'en précisent pas."))

(defmethod remplissage-effectif ((self cnn))
  (or (remplissage self) :same))

(defgeneric types-couches (self)
  (:documentation "Les types de modules que la classe sait propager."))

(defgeneric init-cnn-net (self)
  (:documentation "Des poids neufs pour (couches self)."))

(defgeneric propager-couche (self spec poids carte forme sources)
  (:documentation "Propage CARTE dans la couche SPEC de poids POIDS, de forme
de sortie FORME et de fenêtres SOURCES (GEOMETRIE-COUCHE). Rend la carte de
sortie et ce qu'il faut garder pour apprendre."))

(defgeneric conclure-sortie (self carte)
  (:documentation "Range la dernière CARTE dans OUTPUTS et OUTPUT ; rend OUTPUT."))

(defun verifier-couches (self)
  "Erreur claire si un module de (couches self) n'est pas connu de la classe
ou si ses tailles ne sont pas des entiers positifs."
  (loop for spec in (couches self)
        for k from 0
        do (unless (and (consp spec) (member (car spec) (types-couches self)))
             (error "~S : couche ~D, ~S : module inconnu (attendu : ~{~S~^, ~})."
                    (type-of self) k spec (types-couches self)))
           (let ((tailles (case (car spec)
                            (:global '())
                            ((:conv :s) (cons (second spec) (noyau-axes (third spec) (dimension self))))
                            (t (noyau-axes (second spec) (dimension self))))))
             (unless (and (every #'(lambda (x) (and (integerp x) (plusp x))) tailles)
                          (or (eq (car spec) :global)
                              (= (length tailles)
                                 (+ (dimension self) (if (member (car spec) '(:conv :s)) 1 0)))))
               (error "~S : couche ~D, ~S : tailles invalides en dimension ~D."
                      (type-of self) k spec (dimension self))))))

(defun canaux-mot (n)
  (if (= n 1) "canal" "canaux"))

(defmethod initialize-instance :after ((self cnn) &key name)
  ;; le nommage est fait par la methode :after de ANN ; comme pour SOM, on ne
  ;; le refait que sans :NAME (sinon ANN-n), jamais avec (cf. CLAUDE.md) ;
  ;; puis les poids, comme INIT pour un SOM, quand ils ne sont pas donnes
  (unless name
    (let ((n (make-new-symbol (type-of self))))
      (setf (slot-value self 'name) n
            (symbol-value n) self)))
  (verifier-couches self)
  (unless (net self)
    (setf (net self) (init-cnn-net self))))

(defun propager-couches (self net carte)
  "Propage CARTE dans toutes les couches de SELF avec les poids NET. Rend la
liste des cartes (de l'entrée à la sortie) et celle des caches des couches."
  (let ((cartes (list carte))
        (caches '()))
    (loop for spec in (couches-effectives self)
          for poids in net
          for k from 0
          do (let ((entree (first cartes)))
               (multiple-value-bind (forme canaux sources)
                   (geometrie-couche spec (carte-forme entree) (carte-canaux entree)
                                     (dimension self) (remplissage-effectif self))
                 (declare (ignore canaux))
                 (when (zerop (reduce #'* forme))
                   (error "~S : la couche ~D, ~S, ne laisse aucune position (carte d'entree de forme ~S)."
                          self k spec (carte-forme entree)))
                 (multiple-value-bind (sortie cache) (propager-couche self spec poids entree forme sources)
                   (push sortie cartes)
                   (push cache caches)))))
    (values (nreverse cartes) (nreverse caches))))

(defmethod check-shape ((self cnn) &key input goal)
  "INPUT : une séquence de trames de IN-SIZE canaux (dimension 1), ou une
grille de rangées de même longueur dont chaque case a IN-SIZE canaux
(dimension 2). Le but est vérifié par la méthode de LENET."
  (declare (ignore goal))
  (when input
    (ecase (dimension self)
      (1 (loop for frame in (coerce input 'list)
               for i from 0
               unless (= (length frame) (in-size self))
                 do (error "~S attend des trames de ~D canaux ; la trame ~D en a ~D."
                           self (in-size self) i (length frame))))
      (2 (let ((w (length (first input))))
           (loop for row in (coerce input 'list)
                 for i from 0
                 do (unless (= (length row) w)
                      (error "~S : la rangee ~D a ~D cases, la premiere ~D." self i (length row) w))
                    (loop for x in (coerce row 'list)
                          for j from 0
                          unless (= (if (numberp x) 1 (length x)) (in-size self))
                            do (error "~S attend des cases de ~D canaux ; la case (~D ~D) en a ~D."
                                      self (in-size self) i j (if (numberp x) 1 (length x)))))))))
  self)

(defun executer (self in)
  "Propage IN (défaut (input self)) avec les poids agités par TEMPERATURE,
garde les cartes et rend (output self)."
  (let ((entree (or in (input self))))
    (check-shape self :input entree)
    (let ((cartes (propager-couches self (temperature self (temperature self))
                            (carte-depuis-entree entree (dimension self)))))
      (setf (cartes self) cartes)
      (conclure-sortie self (car (last cartes))))))

(defmethod activation ((self cnn) &key neuron n)
  ;; &key n : lambda-liste du defgeneric de som.lisp (cf. transformer)
  (declare (ignore neuron n))
  (executer self (input self)))

(defmethod push-input ((self cnn) frame)
  "Ajoute FRAME à la fin de la séquence d'entrée (fenêtre glissante de WINDOW
trames) et propage : le temps réel, trame par trame (dimension 1)."
  (assert (= (dimension self) 1) () "~S : PUSH-INPUT ne vaut qu'en dimension 1." self)
  (setf (input self) (last (append (input self) (list (coerce frame 'list))) (window self)))
  (executer self (input self)))

(defmethod forme-sortie ((self cnn) forme)
  "La forme de la dernière carte pour une entrée de FORME ((n) ou (h w), ou
un entier en dimension 1), NIL si une couche n'en laisse rien."
  (let ((f (formes-couches (couches-effectives self) (if (listp forme) forme (list forme))
                           (in-size self) (dimension self) (remplissage-effectif self))))
    (and f (first (car (last f))))))

(defmethod clear ((self cnn))
  (setf (previous self) (net self)
        (net self) (init-cnn-net self)
        (epoch self) 0
        (last-stop self) '(0 nil)
        (current-error self) 1000
        (last-error self) 1000
        (history-error self) '()
        (history self) '()
        (cartes self) '()
        (outputs self) '()
        (creation-date self) (get-universal-time)
        (modification-date self) '())
  (format t "~%~(~A~) ~S cleared.~%" (type-of self) (name self))
  self)

;;; Outils pour la GP

(defun nombre-poids (net)
  "Le nombre de poids (de nombres) de NET, quelle que soit sa forme."
  (cond ((numberp net) 1)
        ((consp net) (loop for x in net sum (nombre-poids x)))
        (t 0)))

(defun forme-poids (x)
  "La forme de X : sa longueur pour une liste de nombres, (lignes colonnes)
pour une matrice, récursivement sinon ; NIL pour NIL."
  (cond ((null x) nil)
        ((every #'numberp x) (length x))
        ((every #'(lambda (r) (and (consp r) (every #'numberp r))) x)
         (list (length x) (length (car x))))
        (t (mapcar #'forme-poids x))))

(defmethod signature-poids ((self cnn))
  "Deux réseaux de même signature peuvent échanger leurs poids (hérédité
lamarckienne d'une GP) : la classe et la forme de chaque couche de
poids. Le remplissage, les pas et les dilatations n'y sont pas : ils ne
changent pas la forme des poids, un réseau qui en a muté reprend donc ses
poids (comme le transformer dont seule la fenêtre change)."
  (list (type-of self) (forme-poids (net self))))

(defmethod transferer-poids ((source cnn) (cible cnn))
  "Recopie dans CIBLE les poids de chaque couche de SOURCE de même rang et de
même forme. Rend CIBLE et le nombre de couches reprises."
  (let ((n 0))
    (setf (net cible)
          (loop for ws in (net source)
                for wc in (net cible)
                collect (if (and wc (equal (forme-poids ws) (forme-poids wc)))
                            (progn (incf n) (copy-tree ws))
                            wc)
                  into repris
                finally (return (append repris (nthcdr (length repris) (net cible))))))
    (values cible n)))

;;; Sauvegarde

(defun couches-lisibles (couches)
  "COUCHES, les objets fonctions remplacés par leur nom (FUNCTION-DESIGNATOR)."
  (mapcar #'(lambda (spec) (mapcar #'(lambda (x) (if (functionp x) (function-designator x) x)) spec))
          couches))

(defmethod save ((self cnn) &optional path)
  "Comme SAVE pour le transformer : un MAKE-INSTANCE rechargeable avec LOAD,
les fonctions écrites #'nom, les listes et symboles quotés. Les cartes du
dernier passage, OUTPUTS, PREVIOUS et les démons ne sont pas écrits."
  (unless path (setf path (format nil "~(~A~).lisp" (name self))))
  (with-open-file (stream path :direction :output :if-exists :supersede :if-does-not-exist :create)
    (format stream "(in-package :neuromuse)")
    (format stream "~&(make-instance '~(~S~)" (type-of self))
    (loop for s in (structure-slot-names (type-of self))
          unless (or (member s '(cartes outputs previous daemons))
                     ;; INFO n'a pas d'initarg : MAKE-INSTANCE refuserait de le relire
                     (not (slot-avec-initarg-p (list (type-of self) s))))
            do (let ((v (if (eq s 'couches) (couches-lisibles (slot-value self s)) (slot-value self s))))
                 (cond ((functionp v) (format stream " :~A #'~S~&" s (function-designator v)))
                       ((or (listp v) (symbolp v)) (format stream " :~A '~S~&" s v))
                       (t (format stream " :~A ~S~&" s v)))))
    (format stream ")~%"))
  (format t "~& ~(~A~) ~S saved to file ~S !" (type-of self) (name self) path)
  (values))

;;; Graphe

(defun edges-fenetre (matrice l canaux &key (biais t))
  "Les arcs d'une matrice appliquée aux fenêtres de la carte L : une colonne
par (décalage, canal), donc un arc de (L canal) vers (L+1 ligne) par
décalage, et la dernière colonne depuis (L :biais) si BIAIS."
  (loop for row in matrice
        for i from 0
        append (let ((n (length row)))
                 (loop for w in row
                       for j from 0
                       collect (list (if (and biais (= j (1- n))) (list l :biais) (list l (mod j canaux)))
                                     (list (1+ l) i)
                                     w)))))

;;; ------------------------------------------------------------------
;;; 4. LENET

(defclass lenet (cnn)
  ((name :initform 'lenet :initarg :name :accessor name :type symbol)
   (out-size :initform 1 :initarg :out-size :accessor out-size :type integer)
   (sortie :initform :position :initarg :sortie :accessor sortie
           :documentation ":position : une sortie par position de la dernière carte (la
prédiction de la trame suivante, en 1D causal) ; :sequence : une seule
sortie pour toute l'entrée (reconnaissance d'un geste), après une moyenne
globale ajoutée d'office si la dernière couche n'est pas :global.")
   (hidden-fun :initform #'logistic :initarg :hidden-fun :accessor hidden-fun :type function)
   (out-fun :initform #'logistic :initarg :out-fun :accessor out-fun :type function)
   (learn-fact :initform 0.05 :initarg :learn-fact :accessor learn-fact))
  (:documentation "Réseau convolutionnel appris par rétropropagation, de la
famille des LeNet de Yann LeCun :
  LeCun, Y., Boser, B., Denker, J. S., Henderson, D., Howard, R. E., Hubbard,
  W. et Jackel, L. D. (1989). Backpropagation applied to handwritten zip code
  recognition. Neural Computation, 1(4), 541-551.
  LeCun, Y., Bottou, L., Bengio, Y. et Haffner, P. (1998). Gradient-based
  learning applied to document recognition. Proceedings of the IEEE, 86(11),
  2278-2324 (LeNet-5).
LeNet-5 est ici un choix de COUCHES en 2D, ((:conv 6 5) (:pool 2 :mode
:moyenne) (:conv 16 5) (:pool 2 :mode :moyenne) ...). NET :
une matrice FILTRES x (volume du noyau x canaux d'entrée + 1, le biais) par
couche :conv, NIL par couche :pool/:global, puis la matrice de sortie
OUT-SIZE x (canaux + 1), une convolution de noyau 1 de fonction OUT-FUN,
ajoutée d'office (COUCHES-EFFECTIVES). FONCTION d'une couche :conv : son
nom (logistic, linear, relu), HIDDEN-FUN par défaut."))

(defmethod print-object ((self lenet) stream)
  (format stream "<lenet ~S: ~D ~A, ~D couche~:P, ~D sortie~:P (~(~A~)), ~DD>"
          (string (name self)) (in-size self) (canaux-mot (in-size self))
          (length (couches self)) (out-size self)
          (sortie self) (dimension self))
  (values))

(defmethod types-couches ((self lenet))
  '(:conv :pool :global))

(defmethod remplissage-effectif ((self lenet))
  (or (remplissage self) (if (= (dimension self) 1) :causal :same)))

(defun couches-effectives-lenet (couches out-size sortie out-fun)
  "COUCHES, une moyenne globale si SORTIE vaut :sequence et qu'il n'y en a pas,
puis la couche de sortie."
  (append couches
          (when (and (eq sortie :sequence) (not (eq (car (car (last couches))) :global)))
            (list (list :global)))
          (list (list :conv out-size 1 :fonction out-fun))))

(defmethod couches-effectives ((self lenet))
  (couches-effectives-lenet (couches self) (out-size self) (sortie self) (out-fun self)))

(defun init-lenet-net (in-size out-size couches &key (dimension 1) (sortie :position))
  "Poids aléatoires (RANDOM-LISTARRAY, maths.lisp, comme le transformer) d'un LENET."
  (let ((canaux in-size))
    (loop for spec in (couches-effectives-lenet couches out-size sortie nil)
          collect (ecase (car spec)
                    (:conv (destructuring-bind (n noyau &key &allow-other-keys) (cdr spec)
                             (prog1 (random-listarray n (1+ (* canaux (volume-noyau noyau dimension))))
                               (setf canaux n))))
                    ((:pool :global) nil)))))

(defmethod init-cnn-net ((self lenet))
  (init-lenet-net (in-size self) (out-size self) (couches self)
                :dimension (dimension self) :sortie (sortie self)))

(defmacro make-lenet (name in out couches &key (dimension 1) (sortie :position) remplissage
                                          (window 32) (hidden-fun '#'logistic) (out-fun '#'logistic))
  "Un LENET NAME à IN canaux d'entrée et OUT sorties ; COUCHES écrites telles
quelles ou citées :
  (make-lenet tcn 2 2 ((:conv 8 3) (:conv 8 3 :dilatation 2) (:conv 8 3 :dilatation 4)))
  (make-lenet geste 5 3 ((:conv 8 5) (:pool 2) (:conv 16 3)) :sortie :sequence)"
  ;; comme make-MLP / make-transformer : l'expansion est du CODE qui
  ;; construit l'instance au chargement, pas une instance litterale
  (let* ((c (if (and (consp couches) (not (eq (car couches) 'quote))) `',couches couches))
         (form `(make-instance 'lenet :name ',name :in-size ,in :out-size ,out :couches ,c
                                    :dimension ,dimension :sortie ,sortie :remplissage ,remplissage
                                    :window ,window :hidden-fun ,hidden-fun :out-fun ,out-fun
                                    :creation-date (get-universal-time))))
    (cond ((not (boundp name)) `(defvar ,name ,form))
          ((ann-p (symbol-value name))
           (warning-msg (format nil "~S already exists ! ~S" name (type-of (symbol-value name)))))
          (t `(setf ,name ,form)))))

;;; Propagation

(defun conv-avant (poids fonction carte forme sources)
  (let* ((zero (make-list (carte-canaux carte) :initial-element 0.0))
         (xs (mapcar #'(lambda (s) (with-bias (fenetre carte s zero))) sources))
         (ss (mapcar #'(lambda (x) (matrix-vector poids x)) xs))
         (ys (mapcar #'(lambda (s) (funcall fonction s)) ss)))
    (values (%make-carte forme (coerce ys 'vector))
            (list :x xs :s ss :y ys :sources sources :fonction fonction))))

(defun pool-avant (mode carte forme sources)
  (let ((v (carte-valeurs carte))
        (c (carte-canaux carte))
        (choix '())
        (sorties '()))
    (dolist (src sources)
      (let ((valides (remove nil src)))
        (ecase mode
          (:max (let ((ch (loop for k below c
                                collect (let ((best (first valides)))
                                          (dolist (i (rest valides) best)
                                            (when (> (nth k (aref v i)) (nth k (aref v best)))
                                              (setf best i)))))))
                  (push ch choix)
                  (push (loop for k below c for i in ch collect (nth k (aref v i))) sorties)))
          (:moyenne (push valides choix)
                    (push (multiply-vector (/ 1.0 (length valides))
                                           (reduce #'add-two-vectors (mapcar #'(lambda (i) (aref v i)) valides)))
                          sorties)))))
    (values (%make-carte forme (coerce (nreverse sorties) 'vector))
            (list :mode mode :choix (nreverse choix)))))

(defmethod propager-couche ((self lenet) spec poids carte forme sources)
  (ecase (car spec)
    (:conv (conv-avant poids (resoudre-fonction (or (getf (cdddr spec) :fonction) (hidden-fun self)))
                       carte forme sources))
    (:pool (pool-avant (getf (cddr spec) :mode :max) carte forme sources))
    (:global (pool-avant (getf (cdr spec) :mode :moyenne) carte forme sources))))

(defmethod conclure-sortie ((self lenet) carte)
  (let ((y (carte-positions carte)))
    ;; bruit de sortie, comme le transformer : chaque valeur est
    ;; remplacee par du hasard avec la probabilite NOISE
    (when (and (noise self) (plusp (noise self)))
      (setf y (mapcar #'(lambda (yt) (mapcar #'(lambda (o) (if (noise-value (noise self)) (random 1.0) o)) yt))
                      y)))
    (setf (outputs self) y
          (output self) (car (last y)))
    (output self)))

(defmethod run-lenet ((self lenet) &key in)
  "Sorties de LENET pour IN (défaut (input self)) : (outputs self) celles de
toutes les positions, (output self) la dernière, rendue."
  (executer self in))

(defmethod check-shape ((self lenet) &key input goal)
  "Le but : une trame de OUT-SIZE valeurs par position de sortie (SORTIE
:position), ou une seule trame (:sequence)."
  (declare (ignore input))
  (when goal
    (dolist (frame (if (eq (sortie self) :sequence) (list goal) goal))
      (unless (= (length frame) (out-size self))
        (error "~S attend des buts de ~D valeurs, recu ~S." self (out-size self) frame))))
  (call-next-method))

;;; Rétropropagation

(defun retropropager-conv (poids cache entree erreurs learn radius calculer-entree)
  "Rend les nouveaux poids et, si CALCULER-ENTREE, le signal d'erreur ramené
à chaque position de la carte ENTREE."
  (let* ((signaux (mapcar #'(lambda (y e s) (transfer-signal-error (getf cache :fonction) y e :sommes s))
                          (getf cache :y) erreurs (getf cache :s)))
         (nouveaux (accumulate-weights poids signaux (getf cache :x) learn :radius radius)))
    (values nouveaux
            (when calculer-entree
              (let* ((c (carte-canaux entree))
                     (d (make-array (carte-taille entree) :initial-element nil)))
                (loop for s in signaux
                      for src in (getf cache :sources)
                      do (let ((g (retropropagate-signal poids s)))
                           (dolist (i src)
                             (when i
                               (let ((morceau (subseq g 0 c)))
                                 (setf (aref d i) (if (aref d i) (add-two-vectors (aref d i) morceau) morceau))))
                             (setf g (nthcdr c g)))))
                (map 'list #'(lambda (x) (or x (make-list c :initial-element 0.0))) d))))))

(defun retropropager-pool (cache entree erreurs)
  (let* ((c (carte-canaux entree))
         (d (coerce (loop repeat (carte-taille entree) collect (make-list c :initial-element 0.0)) 'vector)))
    (loop for e in erreurs
          for ch in (getf cache :choix)
          do (ecase (getf cache :mode)
               (:max (loop for ek in e
                           for i in ch
                           for k from 0
                           do (incf (nth k (aref d i)) ek)))
               (:moyenne (let ((part (multiply-vector (/ 1.0 (length ch)) e)))
                           (dolist (i ch)
                             (setf (aref d i) (add-two-vectors (aref d i) part)))))))
    (coerce d 'list)))

(defmethod backpropagate ((self lenet) &optional in)
  "Un pas d'apprentissage sur IN (défaut (input self)) vers (goal self).
Rend l'erreur, somme des CHECK-ERROR de chaque position de sortie."
  (let* ((entree (or in (input self)))
         (learn (learn-fact self))
         (radius (radius self))
         (net (temperature self (* learn (temperature self))))
         (specs (coerce (couches-effectives self) 'vector)))
    (check-shape self :input entree :goal (goal self))
    (setf (previous self) (net self))
    (multiple-value-bind (cartes caches) (propager-couches self net (carte-depuis-entree entree (dimension self)))
      (let* ((ys (carte-positions (car (last cartes))))
             (buts (if (eq (sortie self) :sequence) (list (goal self)) (last (goal self) (length ys))))
             (cv (coerce cartes 'vector))
             (ca (coerce caches 'vector))
             (nv (coerce net 'vector))
             (nouveaux (make-list (length specs)))
             (signal (progn
                       (assert (= (length buts) (length ys)) ()
                               "~S : ~D positions de sortie mais ~D buts." self (length ys) (length buts))
                       (mapcar #'substract-2-vectors buts ys))))
        (loop for i from (1- (length specs)) downto 0
              do (if (eq (car (aref specs i)) :conv)
                     (multiple-value-bind (w d) (retropropager-conv (aref nv i) (aref ca i) (aref cv i)
                                                                    signal learn radius (plusp i))
                       (setf (nth i nouveaux) w signal d))
                     (setf signal (retropropager-pool (aref ca i) (aref cv i) signal))))
        (setf (net self) nouveaux
              (cartes self) cartes
              (outputs self) ys
              (output self) (car (last ys))
              (current-error self) (loop for y in ys for g in buts sum (check-error y g (threshold self))))
        (current-error self)))))

(defmethod learn ((self lenet))
  "Un pas d'apprentissage sur (input self) et (goal self) ; rend SELF."
  (backpropagate self)
  self)

(defmethod train-lenet ((self lenet) entrees buts &key verbose)
  "Apprentissage par époques des ENTREES (séquences ou grilles) vers les BUTS
(pour chacune, une liste de trames de but par position, ou une trame si
SORTIE vaut :sequence), comme TRAIN-TRANSFORMER : jusqu'à une erreur moyenne
d'époque <= (threshold self), ou (stop self) époques. Rend le LENET et la liste
des erreurs par époque."
  (assert (= (length entrees) (length buts)))
  (let ((erreurs '()))
    (dotimes (e (stop self))
      (let ((err (/ (loop for s in entrees
                          for g in buts
                          sum (progn (setf (goal self) g) (backpropagate self s)))
                    (length entrees))))
        (incf (epoch self))
        (push err erreurs)
        (push err (history-error self))
        (when (and verbose (zerop (mod (epoch self) verbose)))
          (format t "~&Epoch ~D : erreur ~,4F" (epoch self) err))
        (when (<= err (threshold self))
          (setf (last-stop self) (list (epoch self) 'completed))
          (return-from train-lenet (values self (nreverse erreurs))))))
    (setf (last-stop self) (list (epoch self) 'interrupted))
    (values self (nreverse erreurs))))

(defmethod edges ((self lenet))
  "Le squelette de poids : noeuds (L canal), L = 0 pour l'entrée ; un arc
par (décalage, canal) d'entrée et par filtre (poids partagés : le même arc
vaut pour toutes les positions), un arc de poids 1 par canal à travers une
couche :pool/:global."
  (let ((canaux (in-size self)))
    (loop for spec in (couches-effectives self)
          for w in (net self)
          for l from 0
          append (ecase (car spec)
                   (:conv (prog1 (edges-fenetre w l canaux) (setf canaux (second spec))))
                   ((:pool :global) (loop for c below canaux collect (list (list l c) (list (1+ l) c) 1.0)))))))

;;; ------------------------------------------------------------------
;;; 5. NEOCOGNITRON (Fukushima 1980)
;;;
;;; Alternance de couches S (extraction de traits, poids appris) et C
;;; (tolérance au décalage, poids fixes). Dans une couche S, chaque PLAN est
;;; un détecteur, le même à toutes les positions (poids partagés : c'est
;;; l'origine du CNN). Une cellule S de plan k, de fenêtre x :
;;;   u = r . phi[ (1 + a_k . x) / (1 + r/(1+r) . b_k . v) - 1 ]
;;;   v = sqrt( somme c(nu) x(nu)^2 )   (cellule V : inhibition, poids fixes c)
;;; phi = RELU. Une cellule C :  u = psi[ somme d(nu) u_S(nu) ],
;;; psi(x) = phi(x) / (alpha + phi(x)), sur la fenêtre de son seul plan.
;;; Apprentissage sans professeur, par compétition (comme un SOM) : la
;;; cellule de plus forte réponse d'un plan est son REPRÉSENTANT si elle est
;;; aussi la plus forte de son hypercolonne (tous les plans, à au plus
;;; COLONNE positions) ; seul lui renforce les poids partagés du plan :
;;;   a_k += q . c . x      b_k += q . v
;;; (Q de la couche, multiplié par LEARN-FACT, réglable en direct comme pour
;;; les autres réseaux). Un plan finit ainsi par répondre au motif qu'il a
;;; capté, où qu'il soit, et l'inhibition le rend sélectif (R grand : très
;;; sélectif). La sortie, (output self), est la réponse maximale de chaque
;;; plan de la dernière couche, sur toutes les positions : ETAT-SYMBOLIQUE
;;; (read-write.lisp) rend donc la catégorie reconnue.

(defclass neocognitron (cnn)
  ((name :initform 'neocognitron :initarg :name :accessor name :type symbol)
   (learn-fact :initform 1.0 :initarg :learn-fact :accessor learn-fact)
   (couche-apprise :initform nil :initarg :couche-apprise :accessor couche-apprise
                   :documentation "NIL : LEARN renforce toutes les couches S ; un indice
dans COUCHES : celle-là seulement (apprentissage couche par couche)."))
  (:documentation "Neocognitron de Kunihiko Fukushima, auto-organisé :
  Fukushima, K. (1980). Neocognitron: A self-organizing neural network model
  for a mechanism of pattern recognition unaffected by shift in position.
  Biological Cybernetics, 36, 193-202.
COUCHES : des modules (:s PLANS NOYAU &key R Q ...) et (:c NOYAU &key PAS
ALPHA ...), cf. l'en-tête du fichier. NET : (A B) par couche S, A une matrice PLANS x
(volume du noyau x canaux d'entrée) de poids excitateurs, B les PLANS poids
inhibiteurs ; NIL par couche C (poids fixes, POIDS-GAUSSIENS)."))

(defmethod print-object ((self neocognitron) stream)
  (format stream "<neocognitron ~S: ~D ~A, ~{~A~^-~}, ~DD>"
          (string (name self)) (in-size self) (canaux-mot (in-size self))
          (mapcar #'(lambda (s) (if (eq (car s) :s) (format nil "S~D" (second s)) "C")) (couches self))
          (dimension self))
  (values))

(defmethod types-couches ((self neocognitron))
  '(:s :c))

(defun init-neocognitron-net (in-size couches &key (dimension 1) (amplitude 0.1))
  "Poids excitateurs A petits et positifs (aléatoires dans [0, AMPLITUDE[ :
c'est ce qui différencie les plans au départ), inhibiteurs B nuls, comme
chez Fukushima."
  (let ((canaux in-size))
    (loop for spec in couches
          collect (ecase (car spec)
                    (:s (destructuring-bind (plans noyau &key &allow-other-keys) (cdr spec)
                          (prog1 (list (make-listarray plans (* canaux (volume-noyau noyau dimension))
                                                       #'(lambda () (random amplitude)))
                                       (make-list plans :initial-element 0.0))
                            (setf canaux plans))))
                    (:c nil)))))

(defmethod init-cnn-net ((self neocognitron))
  (init-neocognitron-net (in-size self) (couches self) :dimension (dimension self)))

(defmacro make-neocognitron (name in couches &key (dimension 1) remplissage)
  "Un neocognitron NAME à IN canaux d'entrée ; COUCHES écrites telles
quelles ou citées :
  (make-neocognitron neo 1 ((:s 12 3 :r 10.0 :q 5.0) (:c 5 :pas 2) (:s 8 3 :r 1.5 :q 20.0) (:c 3))
                     :dimension 2)
Ce réglage (essai du 11 déc. 2026, 4 traits de 4 cases sur une grille 9 x 9,
appris à une seule position, 20 époques) : chaque trait reconnu à 36
décalages dans 99 % des cas en moyenne sur 6 graines (96 à 100 %), les 4
catégories toujours distinctes ; avec (:c 3 :pas 2), 97 % : un flou plus
étroit que le pas laisse passer le repliement (la catégorie alterne avec la
parité du décalage). R grand dans la première couche S (traits
locaux sélectifs), petit dans la seconde (tolérance à la déformation),
comme chez Fukushima."
  (let* ((c (if (and (consp couches) (not (eq (car couches) 'quote))) `',couches couches))
         (form `(make-instance 'neocognitron :name ',name :in-size ,in :couches ,c
                                             :dimension ,dimension :remplissage ,remplissage
                                             :creation-date (get-universal-time))))
    (cond ((not (boundp name)) `(defvar ,name ,form))
          ((ann-p (symbol-value name))
           (warning-msg (format nil "~S already exists ! ~S" name (type-of (symbol-value name)))))
          (t `(setf ,name ,form)))))

;;; Propagation

(defun s-avant (poids spec carte forme sources dimension)
  "Couche S : réponses des cellules S (cf. ci-dessus)."
  (destructuring-bind (plans noyau &key (r 4.0) (dilatation 1) &allow-other-keys) (cdr spec)
    (declare (ignore plans))
    (destructuring-bind (a b) poids
      (let* ((cw (poids-gaussiens (noyau-axes noyau dimension) dilatation :canaux (carte-canaux carte)))
             (zero (make-list (carte-canaux carte) :initial-element 0.0))
             (rr (/ r (+ 1.0 r)))
             (xs '()) (vs '()) (us '()))
        (dolist (src sources)
          (let* ((x (fenetre carte src zero))
                 (v (sqrt (dot-product cw (multiply-2-vectors x x)))))
            (push x xs)
            (push v vs)
            (push (loop for ak in a
                        for bk in b
                        collect (* r (relu (- (/ (+ 1.0 (dot-product ak x)) (+ 1.0 (* rr bk v))) 1.0))))
                  us)))
        (let ((us (nreverse us)))
          (values (%make-carte forme (coerce us 'vector))
                  (list :x (coerce (nreverse xs) 'vector) :v (coerce (nreverse vs) 'vector)
                        :u us :c cw :forme forme)))))))

(defun c-avant (spec carte forme sources dimension)
  "Couche C : chaque plan flouté et saturé (psi), indépendamment des autres."
  (destructuring-bind (noyau &key (alpha 0.5) &allow-other-keys) (cdr spec)
    (let ((dw (poids-gaussiens (noyau-axes noyau dimension) 1))
          (v (carte-valeurs carte))
          (c (carte-canaux carte)))
      (values (%make-carte forme
                           (coerce (mapcar #'(lambda (src)
                                               (loop for k below c
                                                     collect (let ((p (relu (loop for i in src
                                                                                  for d in dw
                                                                                  when i sum (* d (nth k (aref v i)))))))
                                                               (/ p (+ alpha p)))))
                                           sources)
                                   'vector))
              (list :d dw)))))

(defmethod propager-couche ((self neocognitron) spec poids carte forme sources)
  (ecase (car spec)
    (:s (s-avant poids spec carte forme sources (dimension self)))
    (:c (c-avant spec carte forme sources (dimension self)))))

(defmethod conclure-sortie ((self neocognitron) carte)
  (let ((positions (carte-positions carte)))
    ;; bruit de sortie, comme le lenet : chaque reponse est remplacee par
    ;; du hasard entre 0 et 1 avec la probabilite NOISE (doc/temperature.md)
    (setf (outputs self) positions
          (output self) (remplacer-au-hasard (apply #'mapcar #'max positions) (noise self)
                                             (lambda () (random 1.0))))
    (output self)))

(defmethod run-neocognitron ((self neocognitron) &key in)
  "Réponse du neocognitron à IN (défaut (input self)) : (output self), la
réponse maximale de chaque plan de la dernière couche, rendue."
  (executer self in))

;;; Apprentissage auto-organisé

(defun representants (us plans forme colonne)
  "Pour chaque plan, (réponse . position) de son représentant, ou NIL. Comme
chez Fukushima : le représentant d'un plan est sa cellule de plus forte
réponse, retenue seulement si elle est positive et la plus forte de sa
COLONNE, toutes les cellules S de tous les plans à au plus COLONNE positions
d'elle sur chaque axe (l'hypercolonne). Un plan qui ne domine nulle part ne
renforce rien : sans cette règle, presque tous les plans se renforcent à
chaque motif, sur des réponses faibles, deviennent généralistes et leur
inhibition B finit par les éteindre."
  (let* ((u (coerce us 'vector))
         (voisins (nth-value 1 (plan-fenetres forme (make-list (length forme) :initial-element (1+ (* 2 colonne)))
                                              1 1 :same)))
         (voisins (coerce voisins 'vector))
         (rep (make-array plans :initial-element nil)))
    (dotimes (k plans rep)
      (let ((best nil) (m 0.0))
        (dotimes (p (length u))
          (when (> (nth k (aref u p)) m)
            (setf m (nth k (aref u p)) best p)))
        (when (and best
                   (every #'(lambda (q) (or (null q) (<= (reduce #'max (aref u q)) m)))
                          (aref voisins best))
                   ;; a egalite dans la colonne, le premier plan l'emporte
                   (= k (position m (aref u best))))
          (setf (aref rep k) (cons m best)))))))

(defun renforcer-plans (spec poids cache facteur)
  "Les poids (A B) d'une couche S renforcés au représentant de chaque plan ;
en seconde valeur le nombre de plans renforcés."
  (destructuring-bind (plans noyau &key (q 1.0) (colonne 1) &allow-other-keys) (cdr spec)
    (declare (ignore noyau))
    (let ((rep (representants (getf cache :u) plans (getf cache :forme) colonne))
          (xs (getf cache :x))
          (vs (getf cache :v))
          (cw (getf cache :c))
          (pas (* q facteur)))
      (destructuring-bind (a b) poids
        (values (list (loop for ak in a
                            for k from 0
                            collect (let ((r (aref rep k)))
                                      (if r
                                          (add-two-vectors ak (multiply-vector pas (multiply-2-vectors cw (aref xs (cdr r)))))
                                          ak)))
                      (loop for bk in b
                            for k from 0
                            collect (let ((r (aref rep k)))
                                      (if r (+ bk (* pas (aref vs (cdr r)))) bk))))
                (count-if #'identity rep))))))

(defmethod learn ((self neocognitron))
  "Une présentation de (input self) : propagation, puis renforcement des
représentants de chaque couche S (ou de la seule COUCHE-APPRISE).
(current-error self) : le nombre de plans renforcés. Rend SELF."
  (let ((entree (input self))
        (renforces 0))
    (check-shape self :input entree)
    (multiple-value-bind (cartes caches)
        (propager-couches self (temperature self (* (learn-fact self) (temperature self)))
                  (carte-depuis-entree entree (dimension self)))
      (setf (previous self) (net self)
            (net self) (loop for spec in (couches self)
                             for w in (net self)
                             for cache in caches
                             for l from 0
                             collect (if (and (eq (car spec) :s)
                                              (or (null (couche-apprise self)) (= l (couche-apprise self))))
                                         (multiple-value-bind (w2 n) (renforcer-plans spec w cache (learn-fact self))
                                           (incf renforces n)
                                           w2)
                                         w))
            (cartes self) cartes
            (current-error self) renforces)
      (conclure-sortie self (car (last cartes)))
      self)))

(defmethod train-neocognitron ((self neocognitron) motifs &key (epoques (stop self)) verbose)
  "Présente EPOQUES fois chacun des MOTIFS (dans l'ordre). Après chaque
époque, empile dans (history-error self) le nombre de motifs dont la
catégorie reconnue (ETAT-SYMBOLIQUE) a changé depuis l'époque précédente :
0, le classement est stable. Rend le neocognitron et les catégories des
MOTIFS à la fin."
  (let ((categories '()))
    (dotimes (e epoques)
      (dolist (m motifs)
        (setf (input self) m)
        (learn self))
      (incf (epoch self))
      (let ((nouvelles (mapcar #'(lambda (m) (run-neocognitron self :in m) (etat-symbolique self)) motifs)))
        (push (if categories (count nil (mapcar #'eql categories nouvelles)) (length motifs))
              (history-error self))
        (setf categories nouvelles))
      (when (and verbose (zerop (mod (epoch self) verbose)))
        (format t "~&Epoch ~D : ~D changement~:P, categories ~S"
                (epoch self) (car (history-error self)) categories)))
    (setf (last-stop self) (list (epoch self) 'completed))
    (values self categories)))

(defmethod edges ((self neocognitron))
  "Noeuds (L plan) ; couche S : un arc excitateur par (décalage, plan
d'entrée), et depuis (L :v), la cellule V, l'arc inhibiteur -B ; couche C :
un arc de poids fixe d(nu) par décalage, de chaque plan vers lui-même."
  (let ((canaux (in-size self)))
    (loop for spec in (couches self)
          for w in (net self)
          for l from 0
          append (ecase (car spec)
                   (:s (destructuring-bind (a b) w
                         (prog1 (append (edges-fenetre a l canaux :biais nil)
                                        (loop for bk in b
                                              for k from 0
                                              collect (list (list l :v) (list (1+ l) k) (- bk))))
                           (setf canaux (second spec)))))
                   (:c (let ((dw (poids-gaussiens (noyau-axes (second spec) (dimension self)) 1)))
                         (loop for c below canaux
                               append (loop for d in dw collect (list (list l c) (list (1+ l) c) d)))))))))

;; EOF
