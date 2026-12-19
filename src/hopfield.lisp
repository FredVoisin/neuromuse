;;;; hopfield.lisp
;;;; Reseau de Hopfield : memoire associative a seuil binaire, NET une
;;;; matrice IN-SIZE x IN-SIZE symetrique de poids (NET[i][j] = NET[j][i]),
;;;; apprise par une regle hebbienne (LEARN) et interrogee par un rappel a
;;;; seuil (RUN-HOPFIELD) -- presenter un motif partiel/bruite retrouve le
;;;; motif appris le plus proche.
;;;;
;;;; Porte dans neuromuse depuis legacy/neuromuse-2001-concert/"ANN 1.4.lisp"
;;;; (MCL, 2001, "reseau de Hopfield"). L'original est conserve tel quel sous
;;;; legacy/.
;;;;
;;;; Correspondances avec le code de 2001 :
;;;;   init-hopfield          -> init-hopfield-net / make-hopfield
;;;;   train-hopfield         -> learn (specialise sur hopfield, meme
;;;;                              convention "ne renvoie que self" que pour
;;;;                              mlp/rmlp/som/rosom/perceptron)
;;;;   run-hopfield (defun)   -> run-hopfield (methode)
;;;;   binary                 -> deja dans maths.lisp
;;;;   vector-difference, vector-addition, vector-* : definies dans le code
;;;;     de 2001 mais jamais appelees par TRAIN-HOPFIELD/RUN-HOPFIELD -- non
;;;;     reprises ici ; SUBSTRACT-2-VECTORS/ADD-TWO-VECTORS/MULTIPLY-2-VECTORS
;;;;     (maths.lisp) couvrent deja le meme role si jamais utile un jour.

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; MEMOIRE-ASSOCIATIVE : la famille des memoires auto-associatives
;;;
;;; Parent commun (dec. 2026) de AUTO-ASSOC (auto-assoc.lisp, l'associateur a
;;; une passe de 2001) et de HOPFIELD et de ses sous-classes (ce fichier) :
;;; IN-SIZE cellules, NET un tableau CL IN-SIZE x IN-SIZE de poids entre elles,
;;; pas de but separe (le motif est sa propre cible). Ce qui ne dependait pas
;;; de la classe et etait ecrit deux fois l'est ici une fois : les slots,
;;; PRINT-OBJECT, CHECK-SHAPE, EDGES (un arc par paire), LEARN-MOTIFS (repeter
;;; LEARN sur une liste de motifs), WRITE-DOT (read-write.lisp) et la fenetre
;;; de la GUI (gui.lisp, section 9), qui sert donc aussi aux Hopfield.
;;; LEARNING-RULE est la regle (w ti oi xj l) des classes a regle delta
;;; (AUTO-ASSOC, HOPFIELD-CONTINU) ; HOPFIELD (Hebb) et ses autres sous-classes
;;; ne s'en servent pas. Defini ici, dans hopfield.lisp, parce que ce fichier
;;; est charge avant auto-assoc.lisp (neuromuse.asd).
;;;
;;;   memoire-associative
;;;   |-- auto-assoc          un passage, regle delta, diagonale apprise (2001)
;;;   `-- hopfield            Hebb, rappel a seuil (2001)
;;;       |-- hopfield-creux        regle du perceptron, petit monde
;;;       |   `-- hopfield-sequence Hebb asymetrique : suites
;;;       |-- hopfield-moderne      memoire dense : rappel par attention
;;;       |-- hopfield-boltzmann    rappel stochastique (Boltzmann)
;;;       `-- hopfield-continu      sorties 0..1, points fixes par regle delta

(defclass memoire-associative (ann)
  ((name :initform 'memoire-associative :initarg :name :accessor name :type symbol)
   (in-size :initform 2 :initarg :in-size :accessor in-size :type integer)
   (net :initform nil :initarg :net :accessor net :type (or null array))
   (previous :initform '() :initarg :previous :accessor previous :type list)
   (learning-rule
    ;; Regle des classes a regle delta (AUTO-ASSOC, HOPFIELD-CONTINU) : une
    ;; fonction (W TI OI XJ L) -> nouveau poids, W le poids, TI la cible de la
    ;; cellule i (= son entree, auto-association), OI sa sortie, XJ l'entree
    ;; presynaptique, L (learn-fact self). Par defaut WIDROW-HOFF (maths.lisp) ;
    ;; une regle evoluee par programmation genetique (gp-rules) se branche ici.
    :initform 'widrow-hoff :initarg :learning-rule :accessor learning-rule))
  (:documentation
   "Memoire auto-associative : IN-SIZE cellules reliees par NET, un tableau CL
IN-SIZE x IN-SIZE (pas une liste comme pour mlp/perceptron, ni des instances
NEURON comme pour som/rosom). Parent commun d'AUTO-ASSOC et de HOPFIELD ; voir
le commentaire de section."))

(defmethod print-object ((self memoire-associative) stream)
  (format stream "<~(~A~) ~S: ~D cell~:P>"
          (type-of self) (string (name self)) (in-size self))
  (values))

(defmethod check-shape ((self memoire-associative) &key input goal)
  "Une memoire auto-associative n'a pas de but separe (le motif est sa propre
cible) : GOAL est ignore."
  (declare (ignore goal))
  (when input
    (assert (= (length input) (in-size self)) ()
            "~S attend une entree de longueur ~D, recue ~D."
            self (in-size self) (length input)))
  self)

(defmethod edges ((self memoire-associative))
  "Les arcs de SELF, un par paire (i < j), non diriges : (i j NET[i][j]).
Noeuds identifies par l'indice de cellule (un entier), pas de couche d'entree
distincte des cellules elles-memes (contrairement a mlp/som). Les sous-classes
a poids non symetriques (HOPFIELD-CREUX) donnent leurs arcs orientes."
  (let ((net (net self)) (n (in-size self)))
    (loop for i below n
          append (loop for j from (1+ i) below n
                       collect (list i j (aref net i j))))))

(defmethod learn-motifs ((self memoire-associative) motifs &key (passes 100))
  "Presente MOTIFS a tour de role par LEARN, PASSES fois, ou jusqu'a ce qu'une
passe ne change plus NET (pour HOPFIELD-CREUX : tous les champs locaux du bon
cote du seuil). Pour les classes a apprentissage iteratif (AUTO-ASSOC,
HOPFIELD-CREUX, HOPFIELD-CONTINU) ; HEBB (HOPFIELD) n'a besoin que d'une passe.
Rend SELF et le nombre de passes faites."
  (let ((net-avant nil))
    (dotimes (p passes (values self passes))
      (setf net-avant (copy-array-hopfield (net self)))
      (dolist (m motifs)
        (setf (input self) m)
        (learn self))
      (when (equalp net-avant (net self))
        (return (values self (1+ p)))))))

(defun copy-array-hopfield (a)
  (let ((b (make-array (array-dimensions a))))
    (dotimes (i (array-total-size a) b)
      (setf (row-major-aref b i) (row-major-aref a i)))))

;;; ------------------------------------------------------------------
;;; HOPFIELD

(defclass hopfield (memoire-associative)
  ((name :initform 'hopfield))
  (:documentation
   "Reseau de Hopfield. NET[i][j] est le poids entre les cellules i et j,
toujours egal a NET[j][i] -- LEARN ne touche d'ailleurs qu'a la moitie
superieure (i < j) de la matrice, recopiee dans l'autre pour garder la
symetrie. Sous-classe de MEMOIRE-ASSOCIATIVE (slots, PRINT-OBJECT,
CHECK-SHAPE, EDGES, LEARN-MOTIFS)."))

(defun init-hopfield-net (in-size)
  "Matrice IN-SIZE x IN-SIZE a zero : l'etat d'un Hopfield neuf, avant tout
apprentissage. (Le code de 2001 laissait MAKE-ARRAY sans :INITIAL-ELEMENT,
ce qui revient au meme sous SBCL -- un tableau general non initialise y est
deja a 0 -- mais ce n'est pas garanti par le standard ; explicite ici plutot
que de compter dessus.)"
  (make-array (list in-size in-size) :initial-element 0))

(defmacro make-hopfield (name in-size &rest initargs &key (class ''hopfield) &allow-other-keys)
  ;; comme make-perceptron (perceptron.lisp) : l'expansion est du CODE qui
  ;; construit l'instance au chargement, pas une instance litterale.
  ;; CLASS (HOPFIELD par defaut) et les autres INITARGS permettent de
  ;; construire une sous-classe, ex. (make-hopfield h 100 :class 'hopfield-creux
  ;; :voisinage 2 :rebranchement .4).
  (let ((form `(make-instance ,class
                 :name ',name
                 :in-size ,in-size
                 :net (init-hopfield-net ,in-size)
                 :creation-date (get-universal-time)
                 ,@(loop for (k v) on initargs by #'cddr
                         unless (eq k :class) append (list k v)))))
    (cond ((not (boundp name))
           `(defvar ,name ,form))
          ((ann-p (symbol-value name))
           (warning-msg (format nil "~S already exists ! ~S"
                                name (type-of (symbol-value name)))))
          (t `(setf ,name ,form)))))

(defmethod learn ((self hopfield))
  "Un pas d'apprentissage hebbien : presente (input self) (un vecteur/une
liste bipolaire, 0/1 par cellule) et renforce chaque synapse i<j selon la
coincidence des deux cellules (regle de Hebb, la contribution de ce pas
normalisee par IN-SIZE puis ajoutee au poids existant -- cf. le fix plus
bas pour ce qui a change par rapport a TRAIN-HOPFIELD en 2001). Renvoie
SELF, comme tout LEARN."
  (check-shape self :input (input self))
  (let ((input (input self))
        (tnet (net self)))
    (dotimes (i (length input))
      (dotimes (j (length input))
        (when (< i j)
          ;; FIX : le code de 2001 divisait (+ ancien-poids contribution) par
          ;; IN-SIZE -- donc l'ancien poids ETAIT LUI AUSSI redivise a chaque
          ;; apprentissage, pas seulement la nouvelle contribution. Avec des
          ;; appels repetes (plusieurs motifs, ou plusieurs epoques), cela
          ;; fait decroitre geometriquement les motifs appris plus tot, bien
          ;; avant la limite de capacite habituelle d'un Hopfield standard
          ;; (mesure : 1/5 motifs aleatoires rappeles exactement sur 100
          ;; cellules, la limite ~0.138*N en prevoyant ~13). La regle de Hebb
          ;; normalise la CONTRIBUTION de chaque motif par IN-SIZE, pas le
          ;; poids deja accumule par les motifs precedents -- seule la
          ;; contribution est donc divisee ci-dessous, avant d'etre ajoutee.
          (setf (aref (net self) i j)
                (float (+ (aref tnet i j)
                          (/ (* (- (* 2 (elt input i)) 1)
                                (- (* 2 (elt input j)) 1))
                             (length input))))
                (aref (net self) j i)
                (aref (net self) i j)))))
    (setf (epoch self) (1+ (epoch self)))
    (values self)))

(defun poids-rappel (self)
  "Les poids d'un rappel de SELF (memoire associative) : (NET SELF) lui-meme si
TEMPERATURE est nulle, sinon une copie dont chaque connexion existante (poids non nul)
recoit un tirage uniforme entre -TEMPERATURE et +TEMPERATURE, refait a chaque appel
(doc/temperature.md). Les poids appris ne changent pas."
  (temperature self (temperature self)))

(defun bit-au-hasard () (random 2))

(defmethod run-hopfield ((self hopfield) &key in)
  "Rappel a seuil binaire : pour chaque cellule i, (binary (sum_j NET[j][i]
* IN[j])) -- IN par defaut (input self). Ecrit et renvoie (output self),
meme convention que RUN-MLP/RUN-PERCEPTRON. Hasard (doc/temperature.md) : TEMPERATURE sur
les connexions (POIDS-RAPPEL), NOISE sur la sortie (chaque cellule tiree a pile ou
face avec la probabilite NOISE)."
  (check-shape self :input (or in (input self)))
  ;; IN en vecteur une fois pour toutes : lu par ELT dans la double boucle, une
  ;; liste (celle que BIPOLAIRE rend pour HOPFIELD-CREUX et ses sous-classes)
  ;; rendait le rappel cubique en nombre de cellules (11 min pour 1052 cellules,
  ;; 2 s ensuite). La somme se fait de j = n-1 a 0, dans l'ordre de l'ancien
  ;; (APPLY #'+ TEMP) sur la liste empilee, et sans APPLY (CALL-ARGUMENTS-LIMIT) :
  ;; memes flottants, au bit pres.
  (let* ((input (coerce (or in (input self)) 'vector))
         (n (length input))
         (tnet (poids-rappel self))
         (v (list)))
    (dotimes (i n)
      (push (binary (let ((s 0))
                      (loop for j from (1- n) downto 0
                            do (setf s (+ s (* (aref tnet j i) (aref input j)))))
                      s))
            v))
    (setf (output self) (remplacer-au-hasard (coerce (nreverse v) 'vector) (noise self) #'bit-au-hasard))))

;;; ------------------------------------------------------------------
;;; HOPFIELD-CREUX : regle du perceptron, connexions clairsemees « petit monde »
;;;
;;; D'apres L. Calcraft, R. Adams & N. Davey, « The Performance of Sparsely-
;;; Connected 2D Associative Memory Models with Non-Random Images », dans
;;; Mayor, Ruh & Plunkett (ed.), Connectionist Models of Behaviour and
;;; Cognition II, World Scientific, 2009, p. 103-114.
;;;
;;; Ce qui change par rapport a HOPFIELD :
;;; - CONNEXIONS : une matrice IN-SIZE x IN-SIZE de 0/1, CONNEXIONS[j][i] = 1
;;;   si la cellule j alimente la cellule i (NIL : toutes connectees). Les
;;;   cellules sont disposees sur une grille carree (comme les neurones d'une
;;;   SOM, positions par 2D) : chacune recoit ses voisines dans une fenetre de
;;;   rayon VOISINAGE (VOISINS, en tore : le meme nombre k de connexions pour
;;;   toutes), puis une part REBRANCHEMENT de ces connexions est redirigee
;;;   vers des cellules tirees au hasard (Watts & Strogatz) : un « petit
;;;   monde », presque aussi capable qu'un cablage aleatoire avec des fils
;;;   courts (30 a 60 % de rebranchement suffisent, d'apres les auteurs).
;;; - LEARN : la regle du perceptron au lieu de Hebb. Pour le motif (INPUT
;;;   SELF), ramene a +-1, chaque cellule i dont le champ local h_i =
;;;   somme_j NET[j][i] S_j est du mauvais cote du SEUIL (h_i xi_i < T)
;;;   corrige ses poids entrants : NET[j][i] += CONNEXIONS[j][i] xi_i xi_j / k_i.
;;;   Les poids ne sont plus symetriques. La capacite depasse de loin les
;;;   0,138 N de la regle de Hebb. LEARN-MOTIFS repete jusqu'a ce que tous les
;;;   champs soient corrects.
;;; - RUN-HOPFIELD : le meme rappel a seuil (methode heritee), mais sur
;;;   l'entree ramenee a +-1, comme pendant l'apprentissage ; RAPPELER itere
;;;   jusqu'a un point fixe.
;;; NET reste un tableau IN-SIZE x IN-SIZE initialise a zero
;;; (INIT-HOPFIELD-NET) : un poids absent n'est jamais corrige et reste nul,
;;; RUN-HOPFIELD n'a donc pas a connaitre CONNEXIONS.

(defclass hopfield-creux (hopfield)
  ((name :initform 'hopfield-creux)
   (connexions :initform nil :initarg :connexions :accessor connexions :type (or null array))
   (voisinage :initform nil :initarg :voisinage :accessor voisinage
              :documentation "Rayon de la fenetre locale sur la grille ; NIL : tout connecte.")
   (rebranchement :initform 0 :initarg :rebranchement :accessor rebranchement
                  :documentation "Part (0..1) des connexions locales redirigees au hasard.")
   (seuil :initform 10 :initarg :seuil :accessor seuil
          :documentation "T de la regle du perceptron (10 chez Calcraft et al.)."))
  (:documentation
   "Reseau de Hopfield a regle du perceptron et connexions clairsemees en
petit monde (Calcraft, Adams & Davey 2009). Voir le commentaire de section."))

(defmethod print-object ((self hopfield-creux) stream)
  (format stream "<hopfield-creux ~S: ~D cell~:P, ~:[toutes connectees~;~:*~D connexions~]>"
          (string (name self)) (in-size self)
          (and (connexions self)
               (loop for i below (array-total-size (connexions self))
                     count (= 1 (row-major-aref (connexions self) i)))))
  (values))

(defun connexions-petit-monde (n voisinage rebranchement)
  "Matrice N x N de 0/1, C[j][i] = 1 si j alimente i : les N cellules sur une
grille carree (2D), chacune alimentee par ses voisines dans la fenetre de
rayon VOISINAGE (VOISINS, en tore, sans elle-meme), puis chaque connexion
redirigee avec la probabilite REBRANCHEMENT vers une cellule tiree au
hasard (ni i, ni une source deja presente). N doit etre un carre."
  (let ((cote (round (sqrt n)))
        (c (make-array (list n n) :initial-element 0)))
    (assert (= n (* cote cote)) () "CONNEXIONS-PETIT-MONDE : ~D cellules, pas un carre." n)
    (dotimes (i n)
      (dolist (pos (voisins (2d i n) voisinage cote :boundary :torus))
        (let ((j (d2 (first pos) (second pos) n)))
          (unless (= i j) (setf (aref c j i) 1)))))
    (dotimes (i n c)
      (dotimes (j n)
        (when (and (= 1 (aref c j i)) (< (random 1.0) rebranchement))
          (let ((libres (loop for k below n
                              unless (or (= k i) (= 1 (aref c k i))) collect k)))
            (when libres
              (setf (aref c j i) 0
                    (aref c (nth (random (length libres)) libres) i) 1))))))))

(defmethod initialize-instance :after ((self hopfield-creux) &key)
  ;; le masque, construit une fois si VOISINAGE est donne et CONNEXIONS non
  (when (and (voisinage self) (null (connexions self)))
    (setf (connexions self)
          (connexions-petit-monde (in-size self) (voisinage self) (rebranchement self)))))

(defun bipolaire (motif)
  "Un motif 0/1 (liste ou vecteur) en liste de -1/+1, comme dans LEARN de HOPFIELD."
  (map 'list (lambda (x) (- (* 2 x) 1)) motif))

(defmethod learn ((self hopfield-creux))
  "Un pas de la regle du perceptron sur (INPUT SELF), un motif 0/1 : chaque
cellule dont le champ local est du mauvais cote de (SEUIL SELF) corrige ses
poids entrants (presents dans CONNEXIONS), au taux 1/k_i. Renvoie SELF."
  (check-shape self :input (input self))
  (let* ((xi (bipolaire (input self)))
         (n (in-size self))
         (net (net self))
         (c (connexions self)))
    (dotimes (i n)
      (let ((h (loop for j below n for sj in xi
                     unless (= i j) sum (* (aref net j i) sj)))
            (xii (nth i xi)))
        (when (< (* h xii) (seuil self))
          (let ((k (if c (loop for j below n count (= 1 (aref c j i))) (1- n))))
            (loop for j below n for xj in xi
                  when (and (/= i j) (or (null c) (= 1 (aref c j i))))
                    do (incf (aref net j i) (/ (* xii xj) (float k))))))))
    (setf (epoch self) (1+ (epoch self)))
    (values self)))

(defmethod run-hopfield ((self hopfield-creux) &key in)
  "Le rappel de HOPFIELD (methode heritee, seuil BINARY a 0), sur l'entree
0/1 ramenee a +-1 comme a l'apprentissage. Rend un vecteur 0/1."
  (call-next-method self :in (bipolaire (or in (input self)))))

(defmethod rappeler ((self hopfield) motif &key (pas 20))
  "Itere RUN-HOPFIELD depuis MOTIF (0/1) jusqu'a un point fixe, ou PAS
iterations : le motif complete ou corrige. Rend le vecteur 0/1 et le nombre
d'iterations. Valable pour HOPFIELD et ses sous-classes (pour
HOPFIELD-BOLTZMANN, stochastique, il n'y a en general pas de point fixe :
voir ECHANTILLONNER)."
  (let ((etat (coerce motif 'vector)))
    (dotimes (k pas (values etat pas))
      (let ((suivant (run-hopfield self :in etat)))
        (when (equalp suivant etat)
          (return (values etat (1+ k))))
        (setf etat suivant)))))

(defmethod edges ((self hopfield-creux))
  "Les arcs presents, orientes (poids non symetriques) : (j i NET[j][i]) pour
chaque connexion j -> i."
  (let ((net (net self)) (c (connexions self)) (n (in-size self)))
    (loop for j below n
          append (loop for i below n
                       when (and (/= i j) (or (null c) (= 1 (aref c j i))))
                         collect (list j i (aref net j i))))))

;;; ------------------------------------------------------------------
;;; Energie (toutes les classes)

(defmethod energie ((self hopfield) motif)
  "L'energie de Hopfield du motif 0/1 MOTIF : -1/2 somme_ij NET[j][i] S_i S_j,
S en +-1. Elle decroit (ou reste egale) a chaque mise a jour asynchrone d'un
reseau symetrique ; les motifs appris en sont des minima."
  (let ((s (bipolaire motif)) (net (net self)) (e 0))
    (loop for si in s for i from 0
          do (loop for sj in s for j from 0
                   unless (= i j) do (incf e (* (aref net j i) si sj))))
    (* -1/2 e)))

;;; ------------------------------------------------------------------
;;; HOPFIELD-MODERNE : memoire associative dense (attention)
;;;
;;; D'apres D. Krotov & J. J. Hopfield, « Dense Associative Memory for Pattern
;;; Recognition » (NeurIPS 2016) et H. Ramsauer et al., « Hopfield Networks is
;;; All You Need » (ICLR 2021). Les motifs ne sont plus melanges dans une
;;; matrice de poids : ils sont gardes tels quels (MOTIFS, en +-1), et le
;;; rappel est
;;;     xi <- signe( somme_mu softmax(BETA X xi)_mu  x_mu )
;;; c'est-a-dire une couche d'ATTENTION (cf. transformer.lisp) dont les cles et
;;; les valeurs sont les motifs appris et la requete l'etat courant. Capacite
;;; exponentielle en N (au lieu de ~0,138 N) ; BETA grand : on retrouve le
;;; motif le plus proche, BETA petit : un melange des motifs proches.
;;; NET n'est pas utilise (EDGES montre les poids de Hebb equivalents).

(defclass hopfield-moderne (hopfield)
  ((name :initform 'hopfield-moderne)
   (motifs :initform '() :initarg :motifs :accessor motifs
           :documentation "Les motifs appris, listes de +-1, dans l'ordre.")
   (beta :initform 1.0 :initarg :beta :accessor beta
         :documentation "Inverse d'une temperature : finesse du rappel."))
  (:documentation "Hopfield moderne (memoire dense, Krotov & Hopfield 2016 ;
Ramsauer et al. 2021) : le rappel est une couche d'attention sur les motifs."))

(defmethod learn ((self hopfield-moderne))
  "Ajoute (INPUT SELF), motif 0/1, aux motifs gardes. Renvoie SELF."
  (check-shape self :input (input self))
  (setf (motifs self) (append (motifs self) (list (bipolaire (input self)))))
  (setf (epoch self) (1+ (epoch self)))
  (values self))

(defmethod poids-motifs ((self hopfield-moderne) motif)
  "L'attention de MOTIF (0/1) sur chaque motif appris : softmax(BETA X xi)."
  (let ((x (bipolaire motif)))
    (softmax (mapcar (lambda (m) (* (beta self) (dot-product m x))) (motifs self)))))

(defmethod run-hopfield ((self hopfield-moderne) &key in)
  "Un pas de rappel : xi <- signe(Xt softmax(BETA X xi)). Rend un vecteur 0/1
(et le laisse dans OUTPUT)."
  (let ((in (or in (input self))))
    (check-shape self :input in)
    (setf (output self)
          (if (null (motifs self))
              (coerce in 'vector)
              ;; TEMPERATURE : les motifs gardes sont les poids de cette couche
              ;; d'attention, agites a chaque appel (doc/temperature.md)
              (let* ((motifs (temperature (motifs self) (temperature self)))
                     (x (bipolaire in))
                     (p (softmax (mapcar (lambda (m) (* (beta self) (dot-product m x))) motifs))))
                (remplacer-au-hasard
                 (coerce (apply #'mapcar
                                (lambda (&rest colonne)
                                  (binary (loop for pm in p for xi in colonne sum (* pm xi))))
                                motifs)
                         'vector)
                 (noise self) #'bit-au-hasard))))))

(defmethod edges ((self hopfield-moderne))
  "Les poids de Hebb equivalents, somme_mu x_mu,i x_mu,j / N (un arc par paire,
comme HOPFIELD) : un apercu, le rappel ne s'en sert pas."
  (let ((n (in-size self)) (ms (motifs self)))
    (loop for i below n
          append (loop for j from (1+ i) below n
                       collect (list i j (/ (loop for m in ms sum (* (nth i m) (nth j m))) (float n)))))))

;;; ------------------------------------------------------------------
;;; HOPFIELD-SEQUENCE : memoire de suites (Hebb asymetrique)
;;;
;;; D'apres H. Sompolinsky & I. Kanter, « Temporal Association in Asymmetric
;;; Neural Networks » (Phys. Rev. Lett. 57, 1986), et la version en taux de la
;;; STDP (D. Bush et al., dans Connectionist Models of Behaviour and Cognition
;;; II, 2009, p. 53) : la synapse de j vers i est renforcee quand j est actif
;;; AVANT i. Pour la suite de motifs xi(1) xi(2) ..., LEARN fait
;;;     NET[j][i] += xi_i(t) xi_j(t-1) / k_i
;;; si bien que le motif t evoque le motif t+1 : RUN-HOPFIELD (synchrone)
;;; avance d'un pas dans la suite, REJOUER la deroule. Sous-classe de
;;; HOPFIELD-CREUX : meme rappel sur +-1, memes arcs orientes, et meme masque
;;; CONNEXIONS optionnel (une memoire de suites clairsemee).

(defclass hopfield-sequence (hopfield-creux)
  ((name :initform 'hopfield-sequence)
   (motif-precedent :initform nil :accessor motif-precedent
                    :documentation "Le motif presente avant (INPUT SELF), en +-1 ; NIL en debut de suite."))
  (:documentation "Hopfield de suites (Sompolinsky & Kanter 1986) : chaque motif
appris appelle le suivant."))

(defmethod learn ((self hopfield-sequence))
  "Un pas : la transition du motif precedent vers (INPUT SELF) (motifs 0/1) est
apprise, puis (INPUT SELF) devient le precedent. Le premier motif d'une suite
n'apprend rien (cf. APPRENDRE-SUITE). Renvoie SELF."
  (check-shape self :input (input self))
  (let ((xi (bipolaire (input self)))
        (avant (motif-precedent self))
        (n (in-size self))
        (net (net self))
        (c (connexions self)))
    (when avant
      (dotimes (i n)
        (let ((k (if c (loop for j below n count (= 1 (aref c j i))) (1- n)))
              (xii (nth i xi)))
          (loop for j below n for xj in avant
                when (and (/= i j) (or (null c) (= 1 (aref c j i))))
                  do (incf (aref net j i) (/ (* xii xj) (float k)))))))
    (setf (motif-precedent self) xi
          (epoch self) (1+ (epoch self)))
    (values self)))

(defmethod apprendre-suite ((self hopfield-sequence) motifs &key boucle)
  "Apprend la suite MOTIFS (motifs 0/1) : chaque motif appellera le suivant ;
BOUCLE : le dernier appelle aussi le premier. Renvoie SELF."
  (setf (motif-precedent self) nil)
  (dolist (m (if boucle (append motifs (list (first motifs))) motifs) self)
    (setf (input self) m)
    (learn self))
  (setf (motif-precedent self) nil)
  self)

(defmethod rejouer ((self hopfield-sequence) depart n)
  "Les N etats successifs (vecteurs 0/1) a partir du motif DEPART, chaque pas
etant un RUN-HOPFIELD (synchrone) : la suite rejouee."
  (let ((etat (coerce depart 'vector)))
    (loop repeat n
          collect (setf etat (run-hopfield self :in etat)))))

;;; ------------------------------------------------------------------
;;; HOPFIELD-BOLTZMANN : Hopfield stochastique (machine de Boltzmann sans
;;; unites cachees)
;;;
;;; D'apres G. Hinton & T. Sejnowski (1985) et la dynamique de Glauber :
;;; apprentissage de Hebb (LEARN de HOPFIELD, herite), mais chaque cellule,
;;; mise a jour dans un ordre aleatoire, prend +1 avec la probabilite
;;;     p = 1 / (1 + exp(-2 h_i / T))
;;; (BOLTZMANN-DISTR de maths.lisp, via BOLTZMANN), T = (NOISE SELF), le
;;; bruit herite d'ANN, que la litterature appelle ici temperature. T = 0 : le seuil deterministe ; T faible : le
;;; motif appris le plus proche, avec quelques ecarts ; T forte : des
;;; variations de plus en plus libres. ECHANTILLONNER donne une suite d'etats,
;;; avec en option une suite de valeurs du bruit (recuit simule).

(defclass hopfield-boltzmann (hopfield)
  ((name :initform 'hopfield-boltzmann))
  (:documentation "Hopfield stochastique, de temperature de Boltzmann NOISE : un generateur de
variations autour des motifs appris."))

(defmethod run-hopfield ((self hopfield-boltzmann) &key in)
  "Un balayage asynchrone, dans un ordre aleatoire, au bruit (NOISE SELF),
la temperature de Boltzmann. Rend un vecteur 0/1."
  (let* ((in (or in (input self)))
         (s (coerce (bipolaire in) 'vector))
         (n (in-size self))
         (net (poids-rappel self))
         (bruit (or (noise self) 0)))
    (check-shape self :input in)
    (dolist (i (let ((ordre (loop for i below n collect i)))
                 (loop for k from (1- n) downto 1
                       do (rotatef (nth k ordre) (nth (random (1+ k)) ordre)))
                 ordre))
      (let ((h (loop for j below n unless (= i j) sum (* (aref net j i) (aref s j)))))
        (setf (aref s i)
              (cond ((plusp bruit) (if (= 1 (boltzmann (* 2 h) :noise bruit)) 1 -1))
                    ((plusp h) 1)
                    ((minusp h) -1)
                    (t (aref s i))))))
    (setf (output self) (map 'vector (lambda (x) (if (plusp x) 1 0)) s))))

(defmethod echantillonner ((self hopfield-boltzmann) depart n &key bruits)
  "N balayages a partir du motif DEPART (0/1) : la liste des etats (vecteurs
0/1). BRUITS, une liste : le bruit de chaque balayage (le
dernier est garde ensuite) -- un recuit si elle decroit ; (NOISE SELF) est
retabli a la fin."
  (let ((etat (coerce depart 'vector))
        (t0 (noise self)))
    (unwind-protect
         (loop for k below n
               do (when bruits
                    (setf (noise self) (nth (min k (1- (length bruits))) bruits)))
               collect (setf etat (run-hopfield self :in etat)))
      (setf (noise self) t0))))

;;; ------------------------------------------------------------------
;;; HOPFIELD-CONTINU : neurones a sortie graduee (Hopfield 1984), motifs
;;; continus appris comme points fixes par une regle delta
;;;
;;; Dynamique (Hopfield 1984), en temps discret (Euler, PAS-TEMPS = dt / tau) :
;;;     v_i <- v_i + PAS (-v_i + g(h_i)),   h_i = somme_j NET[j][i] v_j + BIAIS_i
;;; g la sigmoide LOGISTIC (maths.lisp) de pente GAIN : les sorties sont entre 0
;;; et 1, comme les trames de gestes musculaires. RUN-HOPFIELD itere jusqu'a ce
;;; que l'etat ne bouge plus (TOLERANCE) ou ITERATIONS pas : le motif complete.
;;;
;;; Apprentissage (« voie 2 ») : chaque motif xi doit etre un point fixe,
;;; xi = g(W xi + b). LEARN presente (INPUT SELF) et corrige chaque poids
;;; entrant de chaque cellule par (LEARNING-RULE SELF) -- WIDROW-HOFF par
;;; defaut, la meme regle et la meme signature (w ti oi xj l) que AUTO-ASSOC,
;;; donc aussi les regles evoluees par la GP --, avec ti = xi_i la cible, oi =
;;; g(h_i) la sortie, xj = xi_j l'entree, l = LEARN-FACT ; le biais de meme,
;;; avec xj = 1. La diagonale reste nulle (pas d'auto-connexion : sans quoi
;;; w_ii = 1 suffirait a tout reproduire, sans rien associer).
;;; SYMETRIQUE (NIL par defaut) : W symetrise apres chaque pas (moyenne de w_ij
;;; et w_ji), ce qui garantit que la dynamique converge (ENERGIE decroissante).
;;; Mesure (30 cellules, 6 motifs, 3000 passes) : symetrises, les motifs ne
;;; sont plus que des points fixes approches (ecart 0,002) et INSTABLES -- la
;;; dynamique partie du motif s'en eloigne (0,077) ; sans symetrie, ce sont des
;;; points fixes exacts et attracteurs (bruit 0,119 -> 0,073), d'ou le defaut.
;;; Sans symetrie, la convergence n'est plus garantie en theorie (ITERATIONS
;;; borne le rappel) mais elle a ete observee dans tous les essais.
;;; LEARN-MOTIFS repete les motifs, PASSES fois.

(defclass hopfield-continu (hopfield)
  ((name :initform 'hopfield-continu)
   (learn-fact :initform 0.1)
   (gain :initform 1.0 :initarg :gain :accessor gain
         :documentation "Pente de la sigmoide (1/SLOPE de LOGISTIC) : grand, presque binaire.")
   (biais :initform nil :initarg :biais :accessor biais
          :documentation "Les biais (entrees externes I_i), appris comme les poids.")
   (pas-temps :initform 0.2 :initarg :pas-temps :accessor pas-temps :documentation "dt / tau du rappel.")
   (iterations :initform 200 :initarg :iterations :accessor iterations)
   (tolerance :initform 1e-4 :initarg :tolerance :accessor tolerance)
   (symetrique :initform nil :initarg :symetrique :accessor symetrique
               :documentation "T : W symetrise apres chaque pas (garantie de convergence), voir plus haut."))
  (:documentation "Hopfield continu (Hopfield 1984) : sorties entre 0 et 1,
motifs continus appris comme points fixes par une regle delta (WIDROW-HOFF)."))

(defmethod initialize-instance :after ((self hopfield-continu) &key)
  (unless (biais self)
    (setf (biais self) (make-list (in-size self) :initial-element 0.0))))

(defun sortie-continue (self h)
  "g(h) : LOGISTIC de pente GAIN (h borne pour eviter le debordement de exp)."
  (logistic (max -50 (min 50 (* (gain self) h)))))

(defun champs-continus (self v &optional (net (net self)))
  "Les champs locaux h_i = somme_j NET[j][i] v_j + BIAIS_i, pour l'etat V (liste) ;
NET les poids (par defaut ceux de SELF, sans bruit)."
  (let ((n (in-size self)))
    (loop for i below n
          for b in (biais self)
          collect (+ b (loop for j below n for vj in v
                             unless (= i j) sum (* (aref net j i) vj))))))

(defmethod learn ((self hopfield-continu))
  "Un pas de la regle delta sur (INPUT SELF), motif de valeurs entre 0 et 1 :
le motif doit devenir un point fixe. Renvoie SELF."
  (check-shape self :input (input self))
  (let* ((xi (coerce (input self) 'list))
         (n (in-size self))
         (net (net self))
         (l (learn-fact self))
         (regle (learning-rule self))
         (sorties (mapcar (lambda (h) (sortie-continue self h)) (champs-continus self xi))))
    (loop for i below n for ti in xi for oi in sorties
          do (loop for j below n for xj in xi
                   unless (= i j)
                     do (setf (aref net j i) (funcall regle (aref net j i) ti oi xj l)))
             (setf (nth i (biais self)) (funcall regle (nth i (biais self)) ti oi 1 l)))
    (when (symetrique self)
      (dotimes (i n)
        (loop for j from (1+ i) below n
              do (let ((m (/ (+ (aref net i j) (aref net j i)) 2)))
                   (setf (aref net i j) m (aref net j i) m)))))
    (setf (epoch self) (1+ (epoch self)))
    (values self)))

(defmethod run-hopfield ((self hopfield-continu) &key in)
  "Rappel : la dynamique continue depuis IN (valeurs entre 0 et 1), jusqu'a un
point fixe (TOLERANCE) ou ITERATIONS pas. Rend l'etat final (vecteur) et le
nombre de pas. Hasard (doc/temperature.md) : TEMPERATURE sur les connexions, tire une fois
pour toute la relaxation ; NOISE sur l'etat final (chaque cellule remplacee, avec
la probabilite NOISE, par une valeur au hasard entre 0 et 1)."
  (let ((v (coerce (or in (input self)) 'list))
        (net (poids-rappel self)))
    (check-shape self :input v)
    (let ((k (dotimes (k (iterations self) (iterations self))
               (let* ((cible (mapcar (lambda (h) (sortie-continue self h)) (champs-continus self v net)))
                      (suivant (mapcar (lambda (vi gi) (+ vi (* (pas-temps self) (- gi vi)))) v cible))
                      (ecart (reduce #'max (mapcar (lambda (a b) (abs (- a b))) suivant v))))
                 (setf v suivant)
                 (when (< ecart (tolerance self)) (return (1+ k)))))))
      (values (setf (output self) (remplacer-au-hasard (coerce v 'vector) (noise self) (lambda () (random 1.0))))
              k))))

(defmethod rappeler ((self hopfield-continu) motif &key pas)
  "Pour un reseau continu, RUN-HOPFIELD va deja jusqu'au point fixe."
  (declare (ignore pas))
  (run-hopfield self :in motif))

(defmethod energie ((self hopfield-continu) motif)
  "L'energie de Hopfield (1984) de l'etat continu MOTIF :
-1/2 somme w_ji v_i v_j - somme b_i v_i + (1/GAIN) somme [v ln v + (1-v) ln(1-v)].
Fonction de Lyapunov de la dynamique seulement si W est symetrique (SYMETRIQUE)."
  (let* ((v (mapcar (lambda (x) (max 1e-6 (min (- 1 1e-6) x))) (coerce motif 'list)))
         (net (net self))
         (e 0))
    (loop for vi in v for i from 0
          do (loop for vj in v for j from 0
                   unless (= i j) do (incf e (* -1/2 (aref net j i) vi vj))))
    (+ e
       (- (loop for b in (biais self) for vi in v sum (* b vi)))
       (/ (loop for vi in v sum (+ (* vi (log vi)) (* (- 1 vi) (log (- 1 vi))))) (gain self)))))

;;; exemple (cf. le #| |# original en 2001, legacy/neuromuse-2001-concert) :
;(make-hopfield h-test 4)
;(setf (input h-test) #(1 0 1 0)) (learn h-test)
;(run-hopfield h-test :in #(1 0 1 0))
;(run-hopfield h-test :in #(0 1 0 1))
;
;(make-hopfield hc 64 :class 'hopfield-creux :voisinage 1 :rebranchement .4)
;(learn-motifs hc (list m1 m2 m3))          ; motifs 0/1 de 64 cellules
;(rappeler hc m1-bruite)                    ; -> le motif corrige
;
;(make-hopfield hm 64 :class 'hopfield-moderne :beta 1.0)   ; puis LEARN par motif
;(make-hopfield hs 64 :class 'hopfield-sequence)
;(apprendre-suite hs (list m1 m2 m3 m4) :boucle t) (rejouer hs m1 8)
;(make-hopfield hb 64 :class 'hopfield-boltzmann :noise .5)  ; puis LEARN par motif
;(echantillonner hb m1 20 :bruits '(2 1.5 1 .7 .5 .3 .1 0))
;(make-hopfield hk 50 :class 'hopfield-continu :gain 4.0)
;(learn-motifs hk motifs-continus :passes 300)   ; valeurs entre 0 et 1
;(rappeler hk motif-partiel)                     ; -> le motif complete

; eof
