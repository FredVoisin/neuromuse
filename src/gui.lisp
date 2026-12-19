;;;; gui.lisp - Visualisation Ltk (Tk) d'un MLP : les poids synaptiques,
;;;; au choix comme une heatmap (chaud/rouge = poids positif, froid/bleu =
;;;; poids negatif) ou comme un graphe de neurones (entree en haut, sortie
;;;; en bas, chaque lien colore comme dans la heatmap, et les cercles d'entree
;;;; et de sortie remplis en gris selon leur activite) -- un bouton bascule
;;;; de l'une a l'autre -- plus la courbe d'evolution de l'erreur et des
;;;; lignes d'etat (epoch, erreur courante, learn-fact, noise, temperature,
;;;; in / out / goal).
;;;;
;;;; La fenetre LIT l'instance a intervalle regulier ; elle n'ecrit jamais
;;;; dedans. Il n'y a donc rien a changer a une boucle d'apprentissage pour
;;;; la suivre a l'ecran : il suffit qu'elle empile ses erreurs dans
;;;; (history-error mlp), comme le fait examples/mlp-test.lisp.
;;;;
;;;; Dependances : Tk (Debian/Ubuntu : sudo apt install tk) et Ltk
;;;; (Quicklisp), volontairement tenus hors du systeme :neuromuse lui-meme,
;;;; qui doit rester utilisable sans interface graphique.
;;;;
;;;; Chargement :
;;;;   (ql:quickload :ltk)                ; une fois
;;;;   (asdf:load-system "neuromuse/gui")  ; cf. neuromuse.asd
;;;; ou, a la main comme perceptron.lisp : (load "src/gui.lisp")
;;;;
;;;; Usage au REPL, package :neuromuse courant :
;;;;   (make-mlp xor 2 1 2)
;;;;   (setf (learn-fact xor) .4)
;;;;   (neuromuse-gui:gui xor)            ; non bloquant : le REPL reste libre
;;;;   (load "examples/mlp-test.lisp")    ; la fenetre suit l'apprentissage
;;;;
;;;; (neuromuse-gui:demo) ouvre la meme fenetre sur des poids factices, pour
;;;; verifier l'affichage sans reseau. Le bouton "vue" bascule entre grille
;;;; (heatmap) et graphe de neurones ; (neuromuse-gui:gui xor :view :graph)
;;;; l'ouvre directement dans l'autre vue.
;;;;
;;;; THREADS : tout le dialogue avec Tk a lieu dans le thread de la fenetre,
;;;; qui se reveille lui-meme (ltk:after) pour relire le reseau. Ltk n'est pas
;;;; thread-safe : ne pas appeler refresh / draw-error-plot / ... depuis le
;;;; thread d'apprentissage.

(defpackage :neuromuse-gui
  ;; comme neuromuse-test : un package a part, qui use :neuromuse pour lire
  ;; les reseaux avec les accesseurs non qualifies (net, history-error...),
  ;; les symboles Tk restant eux prefixes ltk:.
  (:use :cl :neuromuse)
  (:export #:gui
           #:launch-gui
           #:demo
           #:gui-snapshot
           #:make-snapshot
           #:*interval*
           #:som-gui
           #:launch-som-gui
           #:demo-som
           #:make-som-snapshot
           #:auto-assoc-gui
           #:launch-auto-assoc-gui
           #:demo-auto-assoc
           #:make-auto-assoc-snapshot))

(in-package :neuromuse-gui)

;;; ------------------------------------------------------------------
;;; 1. Ce que la fenetre lit dans le reseau
;;; ------------------------------------------------------------------
;;;
;;; Le net d'un mlp EST deja la structure a dessiner : une liste de matrices,
;;; une par transition de couche, chaque matrice une liste de lignes, une
;;; ligne par neurone de la couche haute, contenant ses poids entrants
;;; (cf. init-mlp-net dans mlp.lisp). Rien a convertir donc ; un seul
;;; generique, GUI-SNAPSHOT, isole la fenetre du type de reseau : ecrire une
;;; methode de plus suffit a brancher une autre classe (som, rosom...). La
;;; heatmap (section 3) et le graphe de neurones (section 3bis) dessinent
;;; toutes deux directement cette meme structure, juste sous deux formes.

(defstruct snapshot
  "Photographie de l'etat a dessiner, prise en une passe."
  (weights '())     ; liste de matrices de poids, comme (net mlp)
  (errors '())      ; suite des erreurs, la plus ANCIENNE en tete
  (status "")       ; premiere ligne : identite, topologie, reglages
  (signals "")      ; seconde ligne : epoch, erreur, entree / sortie / but
  (inputs '())      ; valeurs presentees a la couche d'entree (gris, vue graphe)
  (outputs '())     ; valeurs de la couche de sortie (gris, vue graphe)
  (threshold nil))  ; seuil d'erreur a marquer sur la courbe, ou NIL

(defgeneric gui-snapshot (source)
  (:documentation "Retourne un SNAPSHOT de SOURCE pour la fenetre."))

(defgeneric reset-gui-errors (source)
  (:documentation "Vide l'historique d'erreur de SOURCE -- ce que le bouton
\"effacer erreur\" de la fenetre declenche. Une methode par classe de
source, comme GUI-SNAPSHOT, puisque l'erreur n'est pas rangee au meme
endroit partout (HISTORY-ERROR pour un ann, une liste maison pour DEMO)."))

(defmethod reset-gui-errors ((source ann))
  (setf (history-error source) nil))

(defun round3 (x)
  (if (realp x) (round1 x 3) x))

(defun vector-string (v &optional (limit 8))
  "Vecteur abrege : au plus LIMIT valeurs arrondies, pour que la ligne
d'etat reste lisible avec des reseaux a beaucoup d'entrees."
  (cond ((not (listp v)) (format nil "~A" v))
        ((null v) "()")
        ((> (length v) limit)
         (format nil "(~{~A ~}... ~D valeurs)"
                 (mapcar #'round3 (subseq v 0 limit)) (length v)))
        (t (format nil "(~{~A~^ ~})" (mapcar #'round3 v)))))

(defun network-inputs (source)
  "Valeurs presentees a la couche d'entree de SOURCE : (input source), suivies
pour un rmlp de l'activation recurrente que BACKPROPAGATE / RUN-MLP lui
concatenent avant la premiere matrice. Attention, pour ce contexte c'est
l'activation la plus RECENTE, celle qui alimentera le prochain pas : la passe
qui vient d'etre faite a utilise la precedente, qui n'est pas conservee."
  (let ((in (input source)))
    (if (and (typep source 'rmlp) (listp in))
        (append in (recurrent-layer-activation source))
        in)))

(defmethod gui-snapshot ((source mlp))
  (make-snapshot
   ;; copy-list : learn (ex-backpropagate) remplace les matrices une a une
   ;; dans (net mlp) ; on fige l'epine dorsale de la liste pour dessiner un
   ;; etat coherent meme si l'apprentissage tourne dans un autre thread.
   :weights (copy-list (net source))
   ;; history-error est empilee par push (la plus recente en tete) par les
   ;; boucles d'apprentissage : cf. examples/mlp-test.lisp.
   :errors (remove-if-not #'realp (reverse (history-error source)))
   ;; premiere ligne : les reglages ; seconde : l'etat courant.
   :status (format nil "~A : ~D-~{~D~^-~}-~D | learn ~,3F | noise ~,2F / temperature ~,2F | seuil ~,4F"
                   (name source)
                   (in-size source) (hidden-size source) (out-size source)
                   (learn-fact source) (noise source) (temperature source)
                   (threshold source))
   ;; current-error n'est mis a jour que par la methode learn (desactivee) :
   ;; l'erreur vivante est en tete d'historique, absente juste apres
   ;; RESET-GUI-ERRORS ou avant le tout premier BACKPROPAGATE -- ne pas
   ;; retomber alors sur current-error, qui resterait a sa valeur sentinelle
   ;; 9999 et se lirait comme une vraie erreur.
   :signals (format nil "epoch ~D | erreur ~A | in ~A -> out ~A | goal ~A"
                    (epoch source)
                    (let ((e (find-if #'realp (history-error source))))
                      (if e (format nil "~,5F" e) "n/d"))
                    (vector-string (input source))
                    (vector-string (output source))
                    (vector-string (goal source)))
   ;; (output source) est ecrit par BACKPROPAGATE comme par RUN-MLP, avec
   ;; l'entree courante : rien a recalculer ici. Mais pas exactement ce que
   ;; RUN-MLP donnerait sur les poids affiches : apres BACKPROPAGATE c'est la
   ;; prediction faite AVANT la mise a jour des poids de ce pas, avec
   ;; (threshold source) en decalage de chaque neurone (RUN-MLP le met a 0) et
   ;; sur des poids agites par temperature.
   :inputs (network-inputs source)
   :outputs (output source)
   :threshold (threshold source)))

(defun network (source)
  "SOURCE est une instance, ou le symbole auquel elle est liee : make-mlp
lie le reseau a son nom (cf. initialize-instance de ann)."
  (cond ((not (symbolp source)) source)
        ((boundp source) (symbol-value source))
        (t (error "Aucun reseau lie au symbole ~S." source))))

(defun source-title (source)
  (if (ann-p source)
      (format nil "~A" (name source))
      (string-downcase (class-name (class-of source)))))

;;; ------------------------------------------------------------------
;;; 2. Palette chaud (positif, rouge) / froid (negatif, bleu)
;;; ------------------------------------------------------------------

(defun clamp (x lo hi) (max lo (min hi x)))

(defun weight->color (w max-abs)
  "Blanc pour un poids proche de 0, rouge pour un poids fortement positif,
bleu pour un poids fortement negatif. MAX-ABS normalise l'intensite (plus
grand poids en valeur absolue du reseau courant)."
  (let* ((m (if (and (realp max-abs) (plusp max-abs)) (float max-abs 1.0) 1.0))
         (v (clamp (/ (float (if (realp w) w 0) 1.0) m) -1.0 1.0))
         (c (round (* 255 (- 1.0 (abs v))))))
    (if (minusp v)
        (format nil "#~2,'0X~2,'0Xff" c c)
        (format nil "#ff~2,'0X~2,'0X" c c))))

;;; ------------------------------------------------------------------
;;; 3. Heatmap des poids
;;; ------------------------------------------------------------------
;;;
;;; Une grille par couche, de gauche a droite ; dans une grille, une ligne
;;; par neurone et une colonne par poids entrant. Les rectangles sont crees
;;; UNE SEULE FOIS (la topologie ne change pas en cours d'apprentissage) :
;;; chaque rafraichissement ne fait que reconfigurer leur couleur, ce qui
;;; est plus sur et beaucoup plus rapide que tout detruire et recreer.

(defparameter *cell-max* 40 "Cote maximum d'une cellule de poids, en pixels.")
(defparameter *cell-min* 2 "Cote minimum d'une cellule de poids, en pixels.")
(defparameter *layer-gap* 20 "Espace horizontal entre deux couches.")
(defparameter *margin* 8)
(defparameter *label-space* 16 "Hauteur reservee aux etiquettes de couche.")
(defparameter *weights-width* 640)
(defparameter *weights-height* 250)
(defparameter *error-width* 640)
(defparameter *error-height* 170)

(defun matrix-shape (weights)
  "Empreinte de la topologie dessinee : (neurones . poids par neurone) par
couche. Sert a savoir s'il faut reconstruire les rectangles."
  (mapcar (lambda (layer) (cons (length layer) (length (car layer)))) weights))

(defun max-abs-weight (weights)
  (let ((m 0.0))
    (dolist (layer weights m)
      (dolist (neuron layer)
        (dolist (w neuron)
          (when (and (realp w) (> (abs w) m))
            (setf m (abs w))))))))

(defun cell-size (shape width height)
  "Cote d'une cellule pour que toutes les couches tiennent dans WIDTH x
HEIGHT : gros carres pour les petits reseaux, pixels pour les gros."
  (let ((cols (reduce #'+ shape :key #'cdr :initial-value 0))
        (rows (reduce #'max shape :key #'car :initial-value 1))
        (gaps (* *layer-gap* (max 0 (1- (length shape))))))
    (max *cell-min*
         (min *cell-max*
              (floor (max 1 (- width (* 2 *margin*) gaps)) (max 1 cols))
              (floor (max 1 (- height (* 2 *margin*) *label-space*)) (max 1 rows))))))

(defun heatmap-extent (shape cell)
  "Largeur et hauteur, en pixels, du dessin complet (etiquettes comprises)."
  (values (+ (* cell (reduce #'+ shape :key #'cdr :initial-value 0))
             (* *layer-gap* (max 0 (1- (length shape)))))
          (+ *label-space* (* cell (reduce #'max shape :key #'car :initial-value 0)))))

(defun build-heatmap (canvas weights cell)
  "Cree un rectangle par poids et une etiquette par couche, et retourne la
structure des rectangles, calquee sur WEIGHTS. Le dessin est centre, et le
canevas reduit a sa hauteur utile : un petit reseau ne laisse pas une grande
surface blanche vide."
  (ltk:clear canvas)
  (let* ((shape (matrix-shape weights))
         (max-rows (reduce #'max shape :key #'car :initial-value 0))
         (outline (if (>= cell 5) "#bbbbbb" ""))
         (top (+ *margin* *label-space*))
         (layers '()))
    (multiple-value-bind (total-w total-h) (heatmap-extent shape cell)
      (ltk:configure canvas :height (min *weights-height* (+ total-h (* 2 *margin*))))
      (let ((x (max *margin* (floor (- *weights-width* total-w) 2))))
        (loop for layer in weights
              for k from 1
              do (let ((y (+ top (* cell (floor (- max-rows (length layer)) 2))))
                       (rows '()))
                   ;; une ligne de rectangles par neurone, un par poids entrant
                   (dolist (neuron layer)
                     (let ((cx x)
                           (row '()))
                       (dotimes (j (length neuron))
                         (let ((r (ltk:make-rectangle canvas cx y
                                                      (+ cx cell) (+ y cell))))
                           (ltk:configure r :outline outline)
                           (push r row))
                         (incf cx cell))
                       (push (nreverse row) rows))
                     (incf y cell))
                   (ltk:configure (make-instance 'ltk:canvas-text
                                                 :canvas canvas :x x :y *margin*
                                                 :text (format nil "c~D ~Dx~D"
                                                               k (length layer)
                                                               (length (car layer))))
                                  :fill "#555555")
                   (incf x (+ (* cell (length (car layer))) *layer-gap*))
                   (push (nreverse rows) layers)))
        (nreverse layers)))))

(defun paint-heatmap (items weights max-abs)
  "Reconfigure la couleur des rectangles deja crees, sans toucher a la
geometrie."
  (mapc (lambda (layer-items layer)
          (mapc (lambda (row-items row)
                  (mapc (lambda (item w)
                          (ltk:configure item :fill (weight->color w max-abs)))
                        row-items row))
                layer-items layer))
        items weights))

;;; ------------------------------------------------------------------
;;; 3bis. Vue graphe : neurones (cercles) relies par leurs poids
;;; ------------------------------------------------------------------
;;;
;;; Meme donnees que la heatmap (WEIGHTS), presentees comme un graphe en
;;; couches : la couche d'entree en haut, la sortie en bas, une rangee par
;;; couche cachee entre les deux -- chaque poids devient le segment allant
;;; du neurone source (rangee du dessus) au neurone qu'il alimente (rangee
;;; du dessous), colore exactement comme la cellule correspondante de la
;;; heatmap (WEIGHT->COLOR, meme normalisation par MAX-ABS). Comme pour la
;;; heatmap, cercles et segments sont crees une seule fois ; rafraichir ne
;;; fait plus que reconfigurer des couleurs.
;;;
;;; En plus des poids, la vue montre l'ACTIVITE du reseau : les cercles de la
;;; couche d'entree sont remplis d'un gris proportionnel a la valeur presentee
;;; (blanc = 0, noir = 1), ceux de la couche de sortie d'un gris proportionnel
;;; a la valeur predite. Les couches cachees restent blanches : le reseau ne
;;; conserve pas leur activation (BACKPROPAGATE la garde dans une variable
;;; locale), et la recalculer ici dupliquerait la passe avant. Les valeurs
;;; sont lues telles quelles dans (input mlp) / (output mlp) -- voir
;;; GUI-SNAPSHOT pour ce que (output mlp) contient exactement.

(defparameter *neuron-radius-max* 12 "Rayon maximum d'un neurone, en pixels.")
(defparameter *neuron-radius-min* 3 "Rayon minimum d'un neurone, en pixels.")
(defparameter *row-label-width* 92
  "Largeur reservee, a gauche, a l'etiquette de chaque couche.")
(defparameter *graph-row-gap* 90
  "Ecart vertical prefere entre deux couches, en pixels : les couches restent
serrees, et la fenetre ne grandit pas inutilement pour un petit reseau.")
(defparameter *graph-height-max* 420
  "Hauteur maximum du canevas de la vue graphe ; au-dela, les couches se
resserrent encore plutot que la fenetre ne grandisse.")

(defun layer-sizes (weights)
  "Taille de chaque couche -- entree, couches cachees, sortie -- deduite de
WEIGHTS seule : la couche d'entree a autant de neurones que de colonnes
dans la premiere matrice, chaque couche suivante autant de lignes que sa
matrice de transition."
  (when weights
    (cons (length (car (first weights))) (mapcar #'length weights))))

(defun graph-geometry (sizes)
  "Pour des couches de SIZES neurones : rayon d'un neurone, ecart vertical
entre deux rangees, et hauteur du canevas qui les contient toutes, cercles
du haut et du bas compris (rien n'est rogne au bord)."
  (let* ((nrows (length sizes))
         (avail-w (max 1 (- *weights-width* *margin* *row-label-width* *margin*)))
         (max-n (reduce #'max sizes :initial-value 1))
         (r0 (min *neuron-radius-max* (floor avail-w (* 2 max-n))))
         (gap (if (> nrows 1)
                  (min *graph-row-gap*
                       (floor (- *graph-height-max* (* 2 (+ r0 *margin*)))
                              (1- nrows)))
                  0))
         (radius (max *neuron-radius-min*
                      (if (> nrows 1) (min r0 (floor gap 3)) r0))))
    (values radius gap
            (+ (* 2 (+ radius *margin*)) (* gap (max 0 (1- nrows)))))))

(defun graph-positions (sizes radius gap)
  "Position (x . y) de chaque neurone, une liste par couche du haut (entree)
vers le bas (sortie)."
  (let* ((left (+ *margin* *row-label-width*))
         (avail-w (max 1 (- *weights-width* left *margin*))))
    (loop for n in sizes
          for row from 0
          collect (let ((y (+ *margin* radius (* row gap)))
                        (spacing (/ avail-w (max 1 n))))
                    (loop for i below n
                          collect (cons (+ left (* (+ i 0.5) spacing)) y))))))

(defstruct netgraph
  "Les items Tk du graphe, calques sur WEIGHTS : NEURONS une liste de
cercles par couche, LINKS une liste de matrices de segments (meme forme que
WEIGHTS) par transition de couche."
  neurons links)

(defun layer-label (k sizes)
  (cond ((zerop k) (format nil "entree (~D)" (nth k sizes)))
        ((= k (1- (length sizes))) (format nil "sortie (~D)" (nth k sizes)))
        (t (format nil "cachee ~D (~D)" k (nth k sizes)))))

(defun build-graph (canvas weights)
  "Cree une fois les cercles et les segments du graphe, positionnes par
couche, et retourne la structure NETGRAPH correspondante. Le canevas prend
la hauteur juste necessaire a ces couches."
  (ltk:clear canvas)
  (let ((sizes (layer-sizes weights)))
    (multiple-value-bind (radius gap height) (graph-geometry sizes)
      (ltk:configure canvas :height height)
      (let ((rows (graph-positions sizes radius gap)))
        ;; les liens d'abord : les neurones se dessinent alors par-dessus
        (let ((links
                (loop for matrix in weights
                      for src-row in rows
                      for dst-row in (rest rows)
                      collect (mapcar
                               (lambda (neuron dst-pos)
                                 (mapcar (lambda (w src-pos)
                                           (declare (ignore w))
                                           (ltk:make-line
                                            canvas (list (car src-pos) (cdr src-pos)
                                                         (car dst-pos) (cdr dst-pos))))
                                         neuron src-row))
                               matrix dst-row)))
              (neurons
                (loop for positions in rows
                      collect (mapcar
                               (lambda (pos)
                                 (ltk:make-oval canvas
                                                (- (car pos) radius) (- (cdr pos) radius)
                                                (+ (car pos) radius) (+ (cdr pos) radius)))
                               positions))))
          (dolist (row neurons)
            (dolist (n row) (ltk:configure n :fill "white" :outline "#333333")))
          (loop for positions in rows
                for k from 0
                when positions
                  do (ltk:configure
                      (make-instance 'ltk:canvas-text
                                     :canvas canvas :x *margin*
                                     :y (- (cdr (first positions)) 6)
                                     :text (layer-label k sizes))
                      :fill "#555555"))
          (make-netgraph :neurons neurons :links links))))))

(defun activity->gray (v)
  "Couleur #rrggbb en gris pour une activite V : blanc pour 0, noir pour 1
(hors de [0,1], V est ramene a la borne ; blanc si ce n'est pas un nombre)."
  (if (realp v)
      (let ((c (round (* 255 (- 1.0 (clamp (float v 1.0) 0.0 1.0))))))
        (format nil "#~2,'0X~2,'0X~2,'0X" c c c))
      "white"))

(defun paint-neuron-row (items values)
  "Remplit le i-eme cercle de ITEMS selon la i-eme valeur de VALUES (blanc
s'il en manque)."
  (let ((values (if (listp values) values '())))
    (loop for item in items
          for i from 0
          do (ltk:configure item :fill (activity->gray (nth i values))))))

(defun paint-graph (g weights max-abs inputs outputs)
  "Reconfigure les couleurs des items deja crees, sans toucher a la
geometrie : segments d'apres WEIGHTS, cercles d'entree d'apres INPUTS et
cercles de sortie d'apres OUTPUTS (gris, noir = 1)."
  (mapc (lambda (layer-links matrix)
          (mapc (lambda (neuron-links neuron)
                  (mapc (lambda (link w)
                          (ltk:configure link :fill (weight->color w max-abs)))
                        neuron-links neuron))
                layer-links matrix))
        (netgraph-links g) weights)
  (let ((rows (netgraph-neurons g)))
    (when rows
      (paint-neuron-row (first rows) inputs)
      (paint-neuron-row (car (last rows)) outputs))))

;;; ------------------------------------------------------------------
;;; 4. Courbe d'evolution de l'erreur
;;; ------------------------------------------------------------------
;;;
;;; Meme principe que la heatmap : les items (axes, courbe, seuil,
;;; graduations) sont crees une fois, et chaque rafraichissement ne fait que
;;; leur donner de nouvelles coordonnees. La courbe est decimee a un point
;;; par pixel : l'historique peut faire des dizaines de milliers d'epoques
;;; sans ralentir l'affichage. L'echelle verticale est celle des erreurs
;;; reellement observees (min..max), affichee en clair pour que la pente ne
;;; soit pas trompeuse.

(defun decimate (series limit)
  "Reduit SERIES a au plus LIMIT points, pas regulier, dernier conserve."
  (let ((n (length series)))
    (if (<= n limit)
        series
        (let ((stride (ceiling n limit)))
          (loop for x in series
                for i from 0
                when (or (zerop (mod i stride)) (= i (1- n)))
                  collect x)))))

(defun plot-geometry ()
  "Coin bas-gauche du trace et taille utile, en pixels : place a gauche pour
les ordonnees, en bas pour la legende des abscisses."
  (let* ((left (+ *margin* 46))
         (bottom (- *error-height* *margin* 12)))
    (values left bottom (- *error-width* left *margin*) (- bottom *margin*))))

(defstruct plot
  "Les items Tk du graphe, crees une fois et ensuite deplaces."
  curve threshold hi-text lo-text n-text)

(defun build-error-plot (canvas)
  "Cree une fois pour toutes les items du graphe : axes, courbe, ligne de
seuil et graduations. Comme pour la heatmap, les rafraichissements suivants
ne font plus que deplacer et reconfigurer ces items : la courbe ne clignote
pas et le canal vers Tk reste court."
  (multiple-value-bind (left bottom plot-w) (plot-geometry)
    (ltk:clear canvas)
    (flet ((line (coords &rest options)
             (let ((l (ltk:make-line canvas coords)))
               (apply #'ltk:configure l options)
               l))
           (text (x y)
             (make-instance 'ltk:canvas-text :canvas canvas :x x :y y :text "")))
      (line (list left *margin* left bottom) :fill "#888888")
      (line (list left bottom (+ left plot-w) bottom) :fill "#888888")
      ;; le seuil avant la courbe : la courbe passe donc au-dessus
      (make-plot :threshold (line (list left bottom left bottom)
                                  :fill "#3399cc" :dash "." :state "hidden")
                 :curve (line (list left bottom left bottom) :fill "#dd3333")
                 :hi-text (text *margin* (- *margin* 3))
                 :lo-text (text *margin* (- bottom 11))
                 :n-text (text left (+ bottom 1))))))

(defun format-plot-value (v)
  "Comme le reste de DRAW-ERROR-PLOT (~,5F), sauf quand V est un entier --
auquel cas l'affiche tel quel, sans decimales : la trace du gagnant du som
(SOM-REFRESH) est une suite d'indices de neurone, pas d'erreurs, et 5
decimales a zero (\"35.00000\") n'y ajoutent rien."
  (if (= v (round v)) (format nil "~D" (round v)) (format nil "~,5F" v)))

(defun draw-error-plot (plot series threshold)
  "Met a jour le trace : en ordonnee les erreurs reellement observees
(min..max, affiches en clair pour que la pente ne soit pas trompeuse), en
abscisse toute l'histoire, decimee a un point par pixel."
  (multiple-value-bind (left bottom plot-w plot-h) (plot-geometry)
    (if (< (length series) 2)
        (progn
          (setf (ltk:coords (plot-curve plot)) (list left bottom left bottom))
          (ltk:configure (plot-threshold plot) :state "hidden")
          (ltk:configure (plot-hi-text plot) :text "")
          (ltk:configure (plot-lo-text plot) :text "")
          (ltk:configure (plot-n-text plot)
                         :text "pas encore d'erreur : (push e (history-error net))"))
        (let* ((points (decimate series plot-w))
               (n (length points))
               (hi (reduce #'max series))
               (lo (reduce #'min series))
               (range (max 1.0d-9 (- hi lo))))
          (flet ((px (i) (+ left (round (* i plot-w) (max 1 (1- n)))))
                 (py (e) (- bottom (round (* (- e lo) plot-h) range))))
            (let ((coords '()))
              (loop for e in points
                    for i from 0
                    do (push (px i) coords)
                       (push (py e) coords))
              (setf (ltk:coords (plot-curve plot)) (nreverse coords)))
            (ltk:configure (plot-curve plot) :width (if (> n 200) 1 2))
            (if (and (realp threshold) (<= lo threshold hi))
                (let ((y (py threshold)))
                  (setf (ltk:coords (plot-threshold plot))
                        (list left y (+ left plot-w) y))
                  (ltk:configure (plot-threshold plot) :state "normal"))
                (ltk:configure (plot-threshold plot) :state "hidden")))
          (ltk:configure (plot-hi-text plot) :text (format-plot-value hi))
          (ltk:configure (plot-lo-text plot) :text (format-plot-value lo))
          (ltk:configure (plot-n-text plot)
                         :text (format nil "~D erreurs, de la plus ancienne a la plus recente"
                                       (length series)))))))

;;; ------------------------------------------------------------------
;;; 5. La fenetre et sa boucle de rafraichissement
;;; ------------------------------------------------------------------

(defparameter *interval* 300
  "Periode du rafraichissement automatique, en millisecondes.")

(defstruct viewer
  source
  weights-canvas error-canvas plot
  status-label signals-label scale-label auto-button view-button
  (view :heatmap)                       ; :heatmap ou :graph, meme canevas
  items                                 ; items du view courant (rectangles, ou NETGRAPH)
  built                                 ; (view . topologie) deja dessine(e)
  (auto t)
  (interval *interval*)
  (running t))

(defvar *viewer* nil "Derniere fenetre ouverte, pour inspection au REPL.")

(defun refresh (v)
  "Relit le reseau et met tout a jour : poids (grille ou graphe), courbe,
lignes d'etat."
  (let* ((snap (gui-snapshot (viewer-source v)))
         (weights (snapshot-weights snap))
         (shape (matrix-shape weights))
         (max-abs (max-abs-weight weights))
         (key (cons (viewer-view v) shape)))
    ;; premier passage, changement de vue, ou (clear net) : tout reconstruire
    (unless (equal key (viewer-built v))
      (setf (viewer-items v)
            (ecase (viewer-view v)
              (:heatmap (build-heatmap (viewer-weights-canvas v) weights
                                       (cell-size shape *weights-width*
                                                  *weights-height*)))
              (:graph (build-graph (viewer-weights-canvas v) weights)))
            (viewer-built v) key))
    (ecase (viewer-view v)
      (:heatmap (paint-heatmap (viewer-items v) weights max-abs))
      (:graph (paint-graph (viewer-items v) weights max-abs
                           (snapshot-inputs snap) (snapshot-outputs snap))))
    (draw-error-plot (viewer-plot v) (snapshot-errors snap)
                     (snapshot-threshold snap))
    (setf (ltk:text (viewer-status-label v)) (snapshot-status snap)
          (ltk:text (viewer-signals-label v)) (snapshot-signals snap)
          (ltk:text (viewer-scale-label v))
          (ecase (viewer-view v)
            (:heatmap
             (format nil "rouge : w > 0 ; bleu : w < 0 ; max |w| ~,4F ; une ligne = un neurone"
                     max-abs))
            (:graph
             (format nil "rouge : w > 0 ; bleu : w < 0 ; max |w| ~,4F ; lien : du neurone du haut vers celui qu'il alimente ; cercles d'entree et de sortie : blanc = 0, noir = 1"
                     max-abs))))
    v))

(defun guarded-refresh (v)
  "REFRESH en protegeant la fenetre : un reseau lu en pleine mise a jour par
le thread d'apprentissage peut etre momentanement incoherent ; mieux vaut
sauter une image, et afficher l'erreur dans la fenetre, qu'ouvrir un
debugger invisible dans le thread graphique."
  (handler-case (refresh v)
    (error (c)
      (ignore-errors
       (setf (ltk:text (viewer-signals-label v)) (format nil "! ~A" c))))))

(defun tick (v)
  "Reveil periodique : relit le reseau puis se reprogramme lui-meme. Tourne
dans le thread de la fenetre, donc tous les appels Tk y restent."
  (when (viewer-auto v)
    (guarded-refresh v))
  (when (viewer-running v)
    (ltk:after (viewer-interval v) (lambda () (tick v)))))

(defun update-auto-button (v)
  (setf (ltk:text (viewer-auto-button v))
        (if (viewer-auto v) "auto : marche" "auto : arret")))

(defun toggle-auto (v)
  (setf (viewer-auto v) (not (viewer-auto v)))
  (update-auto-button v)
  (when (viewer-auto v) (guarded-refresh v)))

(defun update-view-button (v)
  (setf (ltk:text (viewer-view-button v))
        (ecase (viewer-view v)
          (:heatmap "vue : grille")
          (:graph "vue : graphe"))))

(defun toggle-view (v)
  (setf (viewer-view v) (if (eq (viewer-view v) :heatmap) :graph :heatmap))
  (update-view-button v)
  (guarded-refresh v))

(defun reset-errors (v)
  "Vide l'historique d'erreur de la source (RESET-GUI-ERRORS) et rafraichit :
la courbe repart a vide immediatement, sans attendre le prochain tic."
  (reset-gui-errors (viewer-source v))
  (guarded-refresh v))

(defun launch-gui (source &key (auto t) (interval *interval*) (view :heatmap))
  "Ouvre la fenetre sur SOURCE (instance mlp / rmlp, ou le symbole qui la
nomme) et entre dans la boucle d'evenements Tk : BLOQUANT, et a n'appeler
que depuis le thread ou tournera la fenetre. VIEW est :HEATMAP (par defaut)
ou :GRAPH ; un bouton dans la fenetre bascule de l'une a l'autre en cours de
route. Voir GUI pour la version non bloquante, qui est celle a utiliser au
REPL."
  (let ((source (network source))
        (v nil))
    (ltk:with-ltk ()
      (ltk:wm-title ltk:*tk* (format nil "neuromuse - ~A" (source-title source)))
      (let* ((status (make-instance 'ltk:label :master ltk:*tk* :text ""
                                    :wraplength *weights-width*))
             (signals (make-instance 'ltk:label :master ltk:*tk* :text ""
                                     :wraplength *weights-width*))
             (wcanvas (make-instance 'ltk:canvas :master ltk:*tk*
                                     :width *weights-width* :height *weights-height*
                                     :background "white"))
             (scale (make-instance 'ltk:label :master ltk:*tk* :text ""
                                   :wraplength *weights-width*))
             (ecanvas (make-instance 'ltk:canvas :master ltk:*tk*
                                     :width *error-width* :height *error-height*
                                     :background "white"))
             (controls (make-instance 'ltk:frame :master ltk:*tk*))
             (refresh-button (make-instance 'ltk:button :master controls
                                            :text "rafraichir"))
             (auto-button (make-instance 'ltk:button :master controls :text ""))
             (view-button (make-instance 'ltk:button :master controls :text ""))
             (reset-button (make-instance 'ltk:button :master controls
                                          :text "effacer erreur")))
        (setf v (make-viewer :source source
                             :weights-canvas wcanvas :error-canvas ecanvas
                             :plot (build-error-plot ecanvas)
                             :status-label status :signals-label signals
                             :scale-label scale :auto-button auto-button
                             :view-button view-button :view view
                             :auto auto :interval interval)
              *viewer* v)
        (setf (ltk:command refresh-button) (lambda () (guarded-refresh v))
              (ltk:command auto-button) (lambda () (toggle-auto v))
              (ltk:command view-button) (lambda () (toggle-view v))
              (ltk:command reset-button) (lambda () (reset-errors v)))
        (update-auto-button v)
        (update-view-button v)
        (ltk:pack status :side :top :anchor :w :padx 8 :pady 3)
        (ltk:pack signals :side :top :anchor :w :padx 8)
        (ltk:pack wcanvas :side :top :padx 8 :pady 4)
        (ltk:pack scale :side :top :anchor :w :padx 8)
        (ltk:pack ecanvas :side :top :padx 8 :pady 4)
        (ltk:pack controls :side :top :pady 4)
        (ltk:pack refresh-button :side :left :padx 4)
        (ltk:pack auto-button :side :left :padx 4)
        (ltk:pack view-button :side :left :padx 4)
        (ltk:pack reset-button :side :left :padx 4)
        ;; fermeture de la fenetre : on arrete de se reprogrammer
        (ltk:bind ltk:*tk* "<Destroy>"
                  (lambda (event) (declare (ignore event))
                    (setf (viewer-running v) nil)))
        (guarded-refresh v)
        (tick v)))
    (when v (setf (viewer-running v) nil))
    (values)))

(defun gui (source &rest args)
  "Ouvre la fenetre adaptee a SOURCE : LAUNCH-GUI (poids + erreur) pour un
mlp/rmlp, LAUNCH-SOM-GUI (carte d'activite + trace du gagnant, section 7 plus
bas) pour un som, LAUNCH-AUTO-ASSOC-GUI (carte de reconstruction + distance,
section 9 plus bas) pour un auto-assoc -- dans son propre thread
(mk-process) : le REPL reste libre pour lancer l'apprentissage et regarder
la fenetre le suivre. Retourne le thread ; (neuromuse-gui::*viewer*) /
(neuromuse-gui::*som-viewer*) / (neuromuse-gui::*auto-assoc-viewer*) donne
la derniere fenetre ouverte de chaque sorte."
  (let ((net (network source)))
    (mk-process "neuromuse-gui"
                (lambda ()
                  (apply (cond ((typep net 'som) #'launch-som-gui)
                               ((typep net 'memoire-associative) #'launch-auto-assoc-gui)
                               (t #'launch-gui))
                         source args)))))

;;; ------------------------------------------------------------------
;;; 6. Demonstration sans reseau
;;; ------------------------------------------------------------------

(defclass demo-source ()
  ((sizes :initform '(5 8 3) :initarg :sizes :accessor demo-sizes)
   (weights :initform nil :accessor demo-weights)
   (errors :initform nil :accessor demo-errors)
   (frames :initform 0 :accessor demo-frames))
  (:documentation "Source factice : ni mlp ni apprentissage, juste de quoi
verifier l'affichage seul (cf. DEMO)."))

(defmethod reset-gui-errors ((source demo-source))
  (setf (demo-errors source) nil (demo-frames source) 0))

(defmethod gui-snapshot ((source demo-source))
  (setf (demo-weights source)
        (if (demo-weights source)
            ;; derive aleatoire, pour voir bouger la heatmap
            (mapcar (lambda (layer)
                      (mapcar (lambda (neuron)
                                (mapcar (lambda (w)
                                          (clamp (+ w (- (random .2) .1)) -1.0 1.0))
                                        neuron))
                              layer))
                    (demo-weights source))
            (loop for (in out) on (demo-sizes source)
                  while out
                  collect (loop repeat out
                                collect (loop repeat in
                                              collect (- (random 2.0) 1.0))))))
  (incf (demo-frames source))
  (setf (demo-errors source)
        (nconc (demo-errors source)
               (list (max .01 (- 1.0 (* .004 (demo-frames source)) (random .05))))))
  (make-snapshot :weights (demo-weights source)
                 :errors (demo-errors source)
                 :status (format nil "demo (aucun reseau) : ~{~D~^-~}"
                                 (demo-sizes source))
                 :signals (format nil "image ~D | poids aleatoires en derive, erreur factice decroissante"
                                  (demo-frames source))
                 :inputs (loop repeat (first (demo-sizes source)) collect (random 1.0))
                 :outputs (loop repeat (car (last (demo-sizes source))) collect (random 1.0))
                 :threshold .1))

(defun demo (&key (sizes '(5 8 3)))
  "Ouvre la fenetre sur des poids factices : verifie Tk, Ltk et l'affichage
sans toucher a un reseau."
  (gui (make-instance 'demo-source :sizes sizes)))

;;; ------------------------------------------------------------------
;;; 7. SOM : carte d'activite, entree / sortie du gagnant, trace du gagnant
;;; ------------------------------------------------------------------
;;;
;;; (net som) est une liste PLATE de NEURON, une par case de la grille (cf.
;;; src/som.lisp), sans rapport avec la structure en couches d'un mlp : la
;;; heatmap et le graphe des sections 3/3bis ne s'y appliquent donc pas, et
;;; cette section leur est parallele plutot que d'en reutiliser le dessin --
;;; mais reutilise telles quelles leurs briques generiques (ACTIVITY->GRAY,
;;; PAINT-NEURON-ROW, BUILD-ERROR-PLOT, DRAW-ERROR-PLOT, CLAMP, NETWORK,
;;; SOURCE-TITLE, VECTOR-STRING).
;;;
;;; Ce que chaque case de la grille montre : PAS l'activation brute (une
;;; liste, une valeur par entree, cf. ACTIVATION dans som.lisp) mais la
;;; DISTANCE du neurone a l'entree courante, deja calculee et memorisee par
;;; FIND-WINNER dans (distance neuron) -- a chaque LEARN comme a chaque appel
;;; de PINSON-SOM-WINNER par exemple. Lire ce champ, comme GUI-SNAPSHOT lit
;;; (output mlp) pour le mlp, evite de recalculer une passe dans le thread
;;; graphique : la fenetre reste un lecteur pur, jamais concurrente du thread
;;; d'apprentissage sur les memes objets neuron. La distance minimale designe
;;; le gagnant, normalisee ici en activite 1.0 (noir) ; la plus eloignee en
;;; 0.0 (blanc) -- comme ACTIVITY->GRAY partout ailleurs dans ce fichier.
;;;
;;; La rangee d'entree (en haut) montre (input som) ; la rangee de sortie
;;; (en bas) montre (output neuron) du gagnant SEULEMENT -- meme champ
;;; ACTIVATION que ci-dessus, mis a jour par le meme FIND-WINNER, une valeur
;;; par entree. La trace du bas est l'historique de l'indice (CAR (ID
;;; winner)) du gagnant au fil des rafraichissements : rien de tel n'existe
;;; dans som.lisp (contrairement a HISTORY-ERROR pour le mlp, deja alimentee
;;; par BACKPROPAGATE), donc c'est SOM-REFRESH -- pas GUI-SNAPSHOT, qui reste
;;; une photographie instantanee sans effet de bord -- qui l'accumule dans
;;; WINNER-HISTORY, un champ du SOM-VIEWER lui-meme : jamais ecrit dans le
;;; reseau, cf. plus haut. La courbe reutilise BUILD-ERROR-PLOT /
;;; DRAW-ERROR-PLOT telles quelles (generiques sur n'importe quelle serie
;;; numerique), sans seuil (NIL).
;;;
;;; ROSOM herite de SOM mais (net rosom) est (neurones-contenu
;;; neurones-contexte), pas une liste plate : non gere ici (cf. la methode
;;; GUI-SNAPSHOT dediee plus bas, qui le signale clairement).

(defstruct som-snapshot
  "Photographie de l'etat d'un som a dessiner, prise en une passe."
  (side 0)              ; cote de la grille carree (SIDE x SIDE = (length (net som)))
  (activity '())        ; activite normalisee (0..1) de chaque neurone, indices 0..N-1
  (winner nil)           ; indice (0..N-1) du neurone gagnant courant, ou NIL si indetermine
  (inputs '())           ; (input som), en liste
  (winner-output '())    ; (output neuron-gagnant) : son activation, une valeur par entree
  (status "")
  (signals ""))

(defmethod gui-snapshot ((source som))
  (let* ((neurons (net source))
         (n (length neurons))
         (side (round (sqrt (max 1 n))))
         (distances (mapcar #'distance neurons))
         ;; PAS d'initial-value 0.0 ici : les distances sont toujours >= 0,
         ;; donc un plancher a 0.0 s'imposerait systematiquement comme le
         ;; "minimum" au lieu de la vraie distance la plus faible -- MIN-D ne
         ;; matcherait alors (quasiment) jamais une distance reelle de la
         ;; liste, et WINNER ci-dessous resterait NIL en permanence.
         (min-d (if distances (reduce #'min distances) 0.0))
         (max-d (if distances (reduce #'max distances) 0.0))
         (range (max 1.0d-9 (- max-d min-d)))
         (winner (position min-d distances :test #'=))
         (in (coerce (input source) 'list)))
    (make-som-snapshot
     :side side
     :activity (mapcar (lambda (d) (- 1.0 (/ (- d min-d) range))) distances)
     :winner winner
     :inputs in
     :winner-output (when winner (output (nth winner neurons)))
     :status (format nil "~A : ~Dx~D neurones (~D), ~D entrees | learn ~,3F | radius ~D | noise ~,2F / temperature ~,2F"
                      (name source) side side n (length in)
                      (learn-fact source) (radius source) (noise source) (temperature source))
     :signals (format nil "epoch ~D | gagnant ~@[#~D ~A~] | in ~A"
                       (epoch source) winner (when winner (2d winner n))
                       (vector-string in)))))

(defmethod gui-snapshot ((source rosom))
  (error "GUI-SNAPSHOT / SOM-GUI ne gerent pas encore ROSOM : (net rosom) est
(neurones-contenu neurones-contexte), pas une liste plate de neurones comme
pour SOM -- a ecrire si besoin (methode GUI-SNAPSHOT dediee, comme pour SOM,
plutot que d'etendre celle-ci)."))

(defparameter *som-canvas-width* 420)
(defparameter *som-canvas-height-max* 420 "Hauteur maximum du canevas de la
carte ; au-dela, les cellules se resserrent plutot que la fenetre ne
grandisse -- meme principe que *GRAPH-HEIGHT-MAX* pour la vue graphe du mlp.")
(defparameter *som-cell-max* 30 "Cote maximum d'une cellule de la carte SOM, en pixels.")
(defparameter *som-cell-min* 4 "Cote minimum d'une cellule de la carte SOM, en pixels.")

(defun som-geometry (side n-io width height-max)
  "Rayon des cercles d'entree/sortie, cote de cellule de la grille, et les 3
ordonnees Y utiles (rangee d'entree, haut de la grille, rangee de sortie),
pour que tout tienne dans WIDTH x HEIGHT-MAX. 6e valeur : hauteur totale."
  (let* ((radius (max *neuron-radius-min*
                      (min *neuron-radius-max*
                           (floor (max 1 (- width (* 2 *margin*))) (* 2 (max 1 n-io))))))
         (row-h (+ *margin* (* 2 radius) *margin*))
         (cell (max *som-cell-min*
                    (min *som-cell-max*
                         (floor (max 1 (- width (* 2 *margin*))) (max 1 side))
                         (floor (max 1 (- height-max (* 2 row-h))) (max 1 side)))))
         (input-y (+ *margin* radius))
         (grid-top (+ input-y radius *margin*))
         (grid-bottom (+ grid-top (* cell side)))
         (output-y (+ grid-bottom *margin* radius)))
    (values radius cell input-y grid-top output-y (+ output-y radius *margin*))))

(defstruct somgrid
  "Les items Tk de la vue SOM : une rangee de cercles d'entree, le vecteur
des cellules de la carte (indexable par indice de neurone 0..N-1, cf.
BUILD-SOM-VIEW), et une rangee de cercles de sortie (celle du gagnant)."
  inputs cells outputs)

(defun build-neuron-row (canvas n y radius width)
  "Une rangee de N cercles espaces sur WIDTH, centres a la hauteur Y --
comme la rangee d'entree ou de sortie de la vue graphe du mlp (BUILD-GRAPH),
mais isolee ici : la vue SOM n'a pas de couches intermediaires a relier."
  (let ((spacing (/ width (max 1 n))))
    (loop for i below n
          collect (let ((x (* (+ i 0.5) spacing)))
                    (ltk:make-oval canvas (- x radius) (- y radius)
                                   (+ x radius) (+ y radius))))))

(defun build-som-view (canvas side n-io)
  "Cree une fois les cercles d'entree/sortie et les cellules SIDE x SIDE de
la carte (une par indice de neurone, positionnee par (2D k n)), et retourne
la structure SOMGRID correspondante. Le canevas prend la hauteur juste
necessaire a ce contenu."
  (ltk:clear canvas)
  (multiple-value-bind (radius cell input-y grid-top output-y total-h)
      (som-geometry side n-io *som-canvas-width* *som-canvas-height-max*)
    (ltk:configure canvas :height (min *som-canvas-height-max* total-h))
    (let* ((n (* side side))
           (inputs (build-neuron-row canvas n-io input-y radius *som-canvas-width*))
           (cells (make-array n))
           (left (floor (- *som-canvas-width* (* cell side)) 2)))
      (dotimes (k n)
        (destructuring-bind (col row) (2d k (max 1 n))
          (let* ((x (+ left (* col cell)))
                 (y (+ grid-top (* row cell)))
                 (r (ltk:make-rectangle canvas x y (+ x cell) (+ y cell))))
            (ltk:configure r :outline "#bbbbbb")
            (setf (aref cells k) r))))
      (let ((outputs (build-neuron-row canvas n-io output-y radius *som-canvas-width*)))
        (dolist (c (append inputs outputs))
          (ltk:configure c :fill "white" :outline "#333333"))
        (make-somgrid :inputs inputs :cells cells :outputs outputs)))))

(defun paint-som-view (g activity winner inputs outputs)
  "Reconfigure les couleurs des items deja crees, sans toucher a la
geometrie : cellules de la carte d'apres ACTIVITY (une valeur 0..1 par
neurone, 1 = le plus proche de l'entree courante), avec le gagnant marque
d'un contour rouge ; cercles d'entree d'apres INPUTS et cercles de sortie
d'apres OUTPUTS (le gagnant seul), comme PAINT-GRAPH pour le mlp."
  (dotimes (k (length (somgrid-cells g)))
    (let ((cell (aref (somgrid-cells g) k)))
      (ltk:configure cell :fill (activity->gray (nth k activity)))
      (ltk:configure cell :outline (if (eql k winner) "#dd3333" "#bbbbbb"))))
  (paint-neuron-row (somgrid-inputs g) inputs)
  (paint-neuron-row (somgrid-outputs g) outputs))

(defstruct som-viewer
  source
  grid-canvas items built          ; ITEMS = SOMGRID ; BUILT = (side . n-io) deja dessine(e)
  trace-canvas trace-plot (winner-history '())  ; plus RECENT en tete, comme history-error
  status-label signals-label auto-button
  (auto t)
  (interval *interval*)
  (running t))

(defvar *som-viewer* nil "Derniere fenetre SOM ouverte, pour inspection au REPL.")

(defun som-refresh (v)
  "Relit le som et met tout a jour : carte d'activite, cercles d'entree/de
sortie du gagnant, trace de son indice, lignes d'etat. Accumule l'indice du
gagnant courant dans WINNER-HISTORY -- la seule ecriture de cette fenetre,
et elle reste entierement locale au SOM-VIEWER, jamais dans le reseau."
  (let* ((snap (gui-snapshot (som-viewer-source v)))
         (side (som-snapshot-side snap))
         (n-io (length (som-snapshot-inputs snap)))
         (key (cons side n-io)))
    (unless (equal key (som-viewer-built v))
      (setf (som-viewer-items v) (build-som-view (som-viewer-grid-canvas v) side n-io)
            (som-viewer-built v) key))
    (paint-som-view (som-viewer-items v) (som-snapshot-activity snap)
                    (som-snapshot-winner snap)
                    (som-snapshot-inputs snap) (som-snapshot-winner-output snap))
    (when (som-snapshot-winner snap)
      (push (som-snapshot-winner snap) (som-viewer-winner-history v)))
    (draw-error-plot (som-viewer-trace-plot v)
                     (reverse (som-viewer-winner-history v))
                     nil)
    (setf (ltk:text (som-viewer-status-label v)) (som-snapshot-status snap)
          (ltk:text (som-viewer-signals-label v)) (som-snapshot-signals snap))
    v))

(defun som-guarded-refresh (v)
  "SOM-REFRESH en protegeant la fenetre, comme GUARDED-REFRESH pour le mlp."
  (handler-case (som-refresh v)
    (error (c)
      (ignore-errors
       (setf (ltk:text (som-viewer-signals-label v)) (format nil "! ~A" c))))))

(defun som-tick (v)
  (when (som-viewer-auto v) (som-guarded-refresh v))
  (when (som-viewer-running v)
    (ltk:after (som-viewer-interval v) (lambda () (som-tick v)))))

(defun update-som-auto-button (v)
  (setf (ltk:text (som-viewer-auto-button v))
        (if (som-viewer-auto v) "auto : marche" "auto : arret")))

(defun toggle-som-auto (v)
  (setf (som-viewer-auto v) (not (som-viewer-auto v)))
  (update-som-auto-button v)
  (when (som-viewer-auto v) (som-guarded-refresh v)))

(defun reset-som-trace (v)
  "Vide WINNER-HISTORY et rafraichit : la trace repart a vide immediatement,
sans attendre le prochain tic -- comme RESET-ERRORS pour le mlp."
  (setf (som-viewer-winner-history v) nil)
  (som-guarded-refresh v))

(defun launch-som-gui (source &key (auto t) (interval *interval*))
  "Ouvre la fenetre sur SOURCE (instance som, ou le symbole qui la nomme) et
entre dans la boucle d'evenements Tk : BLOQUANT, a n'appeler que depuis le
thread ou tournera la fenetre. Voir SOM-GUI pour la version non bloquante,
celle a utiliser au REPL."
  (let ((source (network source))
        (v nil))
    (ltk:with-ltk ()
      (ltk:wm-title ltk:*tk* (format nil "neuromuse - ~A" (source-title source)))
      (let* ((status (make-instance 'ltk:label :master ltk:*tk* :text ""
                                    :wraplength *som-canvas-width*))
             (signals (make-instance 'ltk:label :master ltk:*tk* :text ""
                                     :wraplength *som-canvas-width*))
             (gcanvas (make-instance 'ltk:canvas :master ltk:*tk*
                                     :width *som-canvas-width*
                                     :height *som-canvas-height-max*
                                     :background "white"))
             (tcanvas (make-instance 'ltk:canvas :master ltk:*tk*
                                     :width *error-width* :height *error-height*
                                     :background "white"))
             (controls (make-instance 'ltk:frame :master ltk:*tk*))
             (refresh-button (make-instance 'ltk:button :master controls
                                            :text "rafraichir"))
             (auto-button (make-instance 'ltk:button :master controls :text ""))
             (reset-button (make-instance 'ltk:button :master controls
                                          :text "effacer trace")))
        (setf v (make-som-viewer :source source
                                 :grid-canvas gcanvas
                                 :trace-canvas tcanvas :trace-plot (build-error-plot tcanvas)
                                 :status-label status :signals-label signals
                                 :auto-button auto-button
                                 :auto auto :interval interval)
              *som-viewer* v)
        (setf (ltk:command refresh-button) (lambda () (som-guarded-refresh v))
              (ltk:command auto-button) (lambda () (toggle-som-auto v))
              (ltk:command reset-button) (lambda () (reset-som-trace v)))
        (update-som-auto-button v)
        (ltk:pack status :side :top :anchor :w :padx 8 :pady 3)
        (ltk:pack signals :side :top :anchor :w :padx 8)
        (ltk:pack gcanvas :side :top :padx 8 :pady 4)
        (ltk:pack tcanvas :side :top :padx 8 :pady 4)
        (ltk:pack controls :side :top :pady 4)
        (ltk:pack refresh-button :side :left :padx 4)
        (ltk:pack auto-button :side :left :padx 4)
        (ltk:pack reset-button :side :left :padx 4)
        (ltk:bind ltk:*tk* "<Destroy>"
                  (lambda (event) (declare (ignore event))
                    (setf (som-viewer-running v) nil)))
        (som-guarded-refresh v)
        (som-tick v)))
    (when v (setf (som-viewer-running v) nil))
    (values)))

(defun som-gui (source &rest args)
  "Comme LAUNCH-SOM-GUI, mais dans son propre thread (mk-process) : le REPL
reste libre pour lancer l'apprentissage et regarder la fenetre le suivre.
Retourne le thread ; (neuromuse-gui::*som-viewer*) donne la fenetre ouverte."
  (mk-process "neuromuse-gui-som" (lambda () (apply #'launch-som-gui source args))))

;;; ------------------------------------------------------------------
;;; 8. Demonstration SOM sans reseau
;;; ------------------------------------------------------------------

(defclass demo-som-source ()
  ((side :initform 8 :initarg :side :accessor demo-som-side)
   (n-inputs :initform 5 :initarg :n-inputs :accessor demo-som-n-inputs)
   (frames :initform 0 :accessor demo-som-frames))
  (:documentation "Source factice pour SOM-GUI : ni som ni apprentissage,
juste de quoi verifier l'affichage seul, comme DEMO-SOURCE pour le mlp."))

(defmethod gui-snapshot ((source demo-som-source))
  (let* ((side (demo-som-side source))
         (n (* side side))
         (n-io (demo-som-n-inputs source))
         (winner (random (max 1 n))))
    (incf (demo-som-frames source))
    (make-som-snapshot
     :side side
     :activity (loop for k below n collect (if (= k winner) 1.0 (random 0.6)))
     :winner winner
     :inputs (loop repeat n-io collect (random 1.0))
     :winner-output (loop repeat n-io collect (random 1.0))
     :status (format nil "demo-som (aucun reseau) : grille ~Dx~D, ~D entrees" side side n-io)
     :signals (format nil "image ~D | gagnant aleatoire #~D"
                       (demo-som-frames source) winner))))

(defun demo-som (&key (side 8) (n-inputs 5))
  "Ouvre la fenetre SOM sur une activite et un gagnant aleatoires : verifie
Tk, Ltk et l'affichage sans toucher a un reseau."
  (som-gui (make-instance 'demo-som-source :side side :n-inputs n-inputs)))

;;; ------------------------------------------------------------------
;;; 9. AUTO-ASSOC : carte de reconstruction, distance de reconstruction
;;; ------------------------------------------------------------------
;;;
;;; (net auto-assoc) est un tableau CL IN-SIZE x IN-SIZE (cf. src/auto-
;;; assoc.lisp), sans rapport avec les structures des sections precedentes :
;;; cette section leur est donc parallele, pas une extension, mais reutilise
;;; telles quelles leurs briques generiques (ACTIVITY->GRAY, BUILD-ERROR-PLOT,
;;; DRAW-ERROR-PLOT, CLAMP, NETWORK, SOURCE-TITLE, VECTOR-STRING).
;;;
;;; Contrairement au SOM (ou LEARN calcule et memorise l'activite de chaque
;;; case comme effet de bord de FIND-WINNER), LEARN pour un auto-assoc ne
;;; touche pas (output self) : seul RUN-AUTO-ASSOC l'ecrit. La fenetre reste
;;; un lecteur pur (meme principe que partout ailleurs dans ce fichier) : il
;;; faut donc que la boucle qui entraine/utilise le reseau appelle aussi
;;; RUN-AUTO-ASSOC de temps en temps pour que (output self) -- ce que montre
;;; la carte -- et la distance de reconstruction ci-dessous restent a jour.
;;; C'est exactement l'usage de 2001 (GET-MOMENT dans
;;; legacy/neuromuse-2001-concert/getmidi.lisp, cf. doc/auto-assoc-exemples.md)
;;; : apres apprentissage hors-ligne, chaque "moment" de danse captee par
;;; MIDI depuis LabanOnLisp etait passe une fois dans RUN-AA (aujourd'hui
;;; RUN-AUTO-ASSOC), et c'est cette distance -- pas un gagnant, l'auto-assoc
;;; n'en a pas -- qui etait le signal regarde en continu.
;;;
;;; Pas de rangee d'entree ni de rangee de sortie separee ici (a la
;;; difference du SOM) : la grille entiere EST (output self), la
;;; reconstruction complete, case par case -- une rangee de sortie a cote
;;; serait redondante avec elle. La courbe du bas trace la distance de
;;; reconstruction (EUCLIDIAN entre (input self) et (output self)) au fil
;;; des rafraichissements, accumulee par AUTO-ASSOC-REFRESH (pas
;;; GUI-SNAPSHOT, qui reste une photographie instantanee sans effet de
;;; bord) dans un champ du AUTO-ASSOC-VIEWER lui-meme -- jamais ecrit dans
;;; le reseau, meme principe que WINNER-HISTORY pour le SOM.

(defstruct auto-assoc-snapshot
  "Photographie de l'etat d'un auto-assoc a dessiner, prise en une passe."
  (rows 0) (cols 0)      ; forme de la grille (ROWS x COLS >= IN-SIZE)
  (activity '())         ; activite normalisee (0..1) de chaque cellule, indices 0..N-1
  (distance nil)         ; distance de reconstruction courante, ou NIL si (output self) vide
  (status "")
  (signals ""))

;; GRID-SHAPE a demenage dans src/maths.lisp (pure, generique, aucune
;; dependance a Ltk -- reprise ici telle quelle, cf. WRITE-DOT sur
;; hopfield/auto-assoc dans read-write.lisp pour l'autre usage).

(defgeneric activite-cellule (source v)
  (:documentation "La valeur V d'une cellule de SOURCE ramenee a 0..1 pour la grille."))

(defmethod activite-cellule ((source memoire-associative) v)
  ;; HOPFIELD et ses sous-classes : sorties 0/1, ou 0..1 (HOPFIELD-CONTINU)
  (max 0.0 (min 1.0 (float v))))

(defmethod activite-cellule ((source auto-assoc) v)
  ;; (output self) est bipolaire (RUN-AUTO-ASSOC, TANH) : -1..1 ramene a 0..1
  (/ (1+ v) 2.0))

(defmethod gui-snapshot ((source memoire-associative))
  ;; AUTO-ASSOC et tous les HOPFIELD (MEMOIRE-ASSOCIATIVE, hopfield.lisp) : la
  ;; grille montre (output source), la courbe la distance entre l'entree et le
  ;; rappel (reconstruction d'AUTO-ASSOC, ou motif rappele d'un HOPFIELD).
  (let* ((n (in-size source))
         (output (and (output source) (coerce (output source) 'list)))
         (input (coerce (input source) 'list)))
    (multiple-value-bind (cols rows) (grid-shape n)
      (make-auto-assoc-snapshot
       :rows rows :cols cols
       ;; ramene a 0..1 pour ACTIVITY->GRAY (ACTIVITE-CELLULE, selon la classe)
       :activity (mapcar (lambda (v) (activite-cellule source v)) output)
       :distance (when output (euclidian input output))
       :status (format nil "~A : ~D cellule~:P (grille ~Dx~D) | learn ~,3F"
                        (name source) n rows cols (learn-fact source))
       :signals (format nil "epoch ~D | distance ~A | in ~A"
                         (epoch source)
                         (if output (format nil "~,4F" (euclidian input output)) "n/d")
                         (vector-string input))))))

(defparameter *auto-assoc-canvas-width* 420)
(defparameter *auto-assoc-canvas-height-max* 420 "Hauteur maximum du canevas
de la carte ; au-dela, les cellules se resserrent plutot que la fenetre ne
grandisse -- meme principe que *SOM-CANVAS-HEIGHT-MAX*.")
(defparameter *auto-assoc-cell-max* 30 "Cote maximum d'une cellule, en pixels.")
(defparameter *auto-assoc-cell-min* 4 "Cote minimum d'une cellule, en pixels.")

(defun auto-assoc-cell-size (rows cols width height-max)
  "Cote d'une cellule pour que la grille ROWS x COLS tienne dans
WIDTH x HEIGHT-MAX."
  (max *auto-assoc-cell-min*
       (min *auto-assoc-cell-max*
            (floor (max 1 (- width (* 2 *margin*))) (max 1 cols))
            (floor (max 1 (- height-max (* 2 *margin*))) (max 1 rows)))))

(defun build-auto-assoc-view (canvas rows cols)
  "Cree une fois les ROWS x COLS cellules de la carte (une par cellule
d'auto-assoc, en ordre ligne par ligne), et retourne le vecteur des
rectangles, indexable par indice de cellule. Le canevas prend la hauteur
juste necessaire a ce contenu."
  (ltk:clear canvas)
  (let* ((cell (auto-assoc-cell-size rows cols *auto-assoc-canvas-width*
                                     *auto-assoc-canvas-height-max*))
         (n (* rows cols))
         (cells (make-array n))
         (left (floor (- *auto-assoc-canvas-width* (* cell cols)) 2)))
    (ltk:configure canvas :height (min *auto-assoc-canvas-height-max*
                                       (+ (* 2 *margin*) (* cell rows))))
    (dotimes (k n)
      (let* ((col (mod k cols))
             (row (floor k cols))
             (x (+ left (* col cell)))
             (y (+ *margin* (* row cell)))
             (r (ltk:make-rectangle canvas x y (+ x cell) (+ y cell))))
        (ltk:configure r :outline "#bbbbbb")
        (setf (aref cells k) r)))
    cells))

(defun paint-auto-assoc-view (cells activity)
  "Reconfigure la couleur des cellules deja creees d'apres ACTIVITY (une
valeur 0..1 par cellule), sans toucher a la geometrie. Les cellules au-dela
de (length ACTIVITY) (grille non carree, derniere ligne incomplete)
restent blanches."
  (dotimes (k (length cells))
    (ltk:configure (aref cells k) :fill (activity->gray (nth k activity)))))

(defstruct auto-assoc-viewer
  source
  grid-canvas items built       ; ITEMS = vecteur de cellules ; BUILT = (rows . cols) deja dessine(e)
  trace-canvas trace-plot (distance-history '())  ; plus RECENT en tete, comme history-error
  status-label signals-label auto-button
  (auto t)
  (interval *interval*)
  (running t))

(defvar *auto-assoc-viewer* nil "Derniere fenetre AUTO-ASSOC ouverte, pour inspection au REPL.")

(defun auto-assoc-refresh (v)
  "Relit l'auto-assoc et met tout a jour : carte de reconstruction, trace de
la distance. Accumule la distance courante dans DISTANCE-HISTORY -- la
seule ecriture de cette fenetre, et elle reste entierement locale au
AUTO-ASSOC-VIEWER, jamais dans le reseau."
  (let* ((snap (gui-snapshot (auto-assoc-viewer-source v)))
         (rows (auto-assoc-snapshot-rows snap))
         (cols (auto-assoc-snapshot-cols snap))
         (key (cons rows cols)))
    (unless (equal key (auto-assoc-viewer-built v))
      (setf (auto-assoc-viewer-items v) (build-auto-assoc-view (auto-assoc-viewer-grid-canvas v) rows cols)
            (auto-assoc-viewer-built v) key))
    (paint-auto-assoc-view (auto-assoc-viewer-items v) (auto-assoc-snapshot-activity snap))
    (when (auto-assoc-snapshot-distance snap)
      (push (auto-assoc-snapshot-distance snap) (auto-assoc-viewer-distance-history v)))
    (draw-error-plot (auto-assoc-viewer-trace-plot v)
                      (reverse (auto-assoc-viewer-distance-history v))
                      nil)
    (setf (ltk:text (auto-assoc-viewer-status-label v)) (auto-assoc-snapshot-status snap)
          (ltk:text (auto-assoc-viewer-signals-label v)) (auto-assoc-snapshot-signals snap))
    v))

(defun auto-assoc-guarded-refresh (v)
  "AUTO-ASSOC-REFRESH en protegeant la fenetre, comme GUARDED-REFRESH pour le mlp."
  (handler-case (auto-assoc-refresh v)
    (error (c)
      (ignore-errors
       (setf (ltk:text (auto-assoc-viewer-signals-label v)) (format nil "! ~A" c))))))

(defun auto-assoc-tick (v)
  (when (auto-assoc-viewer-auto v) (auto-assoc-guarded-refresh v))
  (when (auto-assoc-viewer-running v)
    (ltk:after (auto-assoc-viewer-interval v) (lambda () (auto-assoc-tick v)))))

(defun update-auto-assoc-auto-button (v)
  (setf (ltk:text (auto-assoc-viewer-auto-button v))
        (if (auto-assoc-viewer-auto v) "auto : marche" "auto : arret")))

(defun toggle-auto-assoc-auto (v)
  (setf (auto-assoc-viewer-auto v) (not (auto-assoc-viewer-auto v)))
  (update-auto-assoc-auto-button v)
  (when (auto-assoc-viewer-auto v) (auto-assoc-guarded-refresh v)))

(defun reset-auto-assoc-trace (v)
  "Vide DISTANCE-HISTORY et rafraichit : la trace repart a vide
immediatement, sans attendre le prochain tic -- comme RESET-ERRORS pour le mlp."
  (setf (auto-assoc-viewer-distance-history v) nil)
  (auto-assoc-guarded-refresh v))

(defun launch-auto-assoc-gui (source &key (auto t) (interval *interval*))
  "Ouvre la fenetre sur SOURCE (instance auto-assoc, ou le symbole qui la
nomme) et entre dans la boucle d'evenements Tk : BLOQUANT, a n'appeler que
depuis le thread ou tournera la fenetre. Voir AUTO-ASSOC-GUI pour la
version non bloquante, celle a utiliser au REPL."
  (let ((source (network source))
        (v nil))
    (ltk:with-ltk ()
      (ltk:wm-title ltk:*tk* (format nil "neuromuse - ~A" (source-title source)))
      (let* ((status (make-instance 'ltk:label :master ltk:*tk* :text ""
                                    :wraplength *auto-assoc-canvas-width*))
             (signals (make-instance 'ltk:label :master ltk:*tk* :text ""
                                     :wraplength *auto-assoc-canvas-width*))
             (gcanvas (make-instance 'ltk:canvas :master ltk:*tk*
                                     :width *auto-assoc-canvas-width*
                                     :height *auto-assoc-canvas-height-max*
                                     :background "white"))
             (tcanvas (make-instance 'ltk:canvas :master ltk:*tk*
                                     :width *error-width* :height *error-height*
                                     :background "white"))
             (controls (make-instance 'ltk:frame :master ltk:*tk*))
             (refresh-button (make-instance 'ltk:button :master controls
                                            :text "rafraichir"))
             (auto-button (make-instance 'ltk:button :master controls :text ""))
             (reset-button (make-instance 'ltk:button :master controls
                                          :text "effacer trace")))
        (setf v (make-auto-assoc-viewer :source source
                                        :grid-canvas gcanvas
                                        :trace-canvas tcanvas :trace-plot (build-error-plot tcanvas)
                                        :status-label status :signals-label signals
                                        :auto-button auto-button
                                        :auto auto :interval interval)
              *auto-assoc-viewer* v)
        (setf (ltk:command refresh-button) (lambda () (auto-assoc-guarded-refresh v))
              (ltk:command auto-button) (lambda () (toggle-auto-assoc-auto v))
              (ltk:command reset-button) (lambda () (reset-auto-assoc-trace v)))
        (update-auto-assoc-auto-button v)
        (ltk:pack status :side :top :anchor :w :padx 8 :pady 3)
        (ltk:pack signals :side :top :anchor :w :padx 8)
        (ltk:pack gcanvas :side :top :padx 8 :pady 4)
        (ltk:pack tcanvas :side :top :padx 8 :pady 4)
        (ltk:pack controls :side :top :pady 4)
        (ltk:pack refresh-button :side :left :padx 4)
        (ltk:pack auto-button :side :left :padx 4)
        (ltk:pack reset-button :side :left :padx 4)
        (ltk:bind ltk:*tk* "<Destroy>"
                  (lambda (event) (declare (ignore event))
                    (setf (auto-assoc-viewer-running v) nil)))
        (auto-assoc-guarded-refresh v)
        (auto-assoc-tick v)))
    (when v (setf (auto-assoc-viewer-running v) nil))
    (values)))

(defun auto-assoc-gui (source &rest args)
  "Comme LAUNCH-AUTO-ASSOC-GUI, mais dans son propre thread (mk-process) :
le REPL reste libre pour lancer l'apprentissage et regarder la fenetre le
suivre. Retourne le thread ; (neuromuse-gui::*auto-assoc-viewer*) donne la
fenetre ouverte."
  (mk-process "neuromuse-gui-auto-assoc" (lambda () (apply #'launch-auto-assoc-gui source args))))

;;; ------------------------------------------------------------------
;;; 10. Demonstration AUTO-ASSOC sans reseau
;;; ------------------------------------------------------------------

(defclass demo-auto-assoc-source ()
  ((in-size :initform 36 :initarg :in-size :accessor demo-auto-assoc-in-size)
   (frames :initform 0 :accessor demo-auto-assoc-frames))
  (:documentation "Source factice pour AUTO-ASSOC-GUI : ni auto-assoc ni
apprentissage, juste de quoi verifier l'affichage seul, comme DEMO-SOURCE
pour le mlp."))

(defmethod gui-snapshot ((source demo-auto-assoc-source))
  (let* ((n (demo-auto-assoc-in-size source)))
    (incf (demo-auto-assoc-frames source))
    (multiple-value-bind (cols rows) (grid-shape n)
      (make-auto-assoc-snapshot
       :rows rows :cols cols
       :activity (loop repeat n collect (random 1.0))
       :distance (+ 0.2 (random 1.5))
       :status (format nil "demo-auto-assoc (aucun reseau) : ~D cellule~:P (grille ~Dx~D)" n rows cols)
       :signals (format nil "image ~D | distance aleatoire" (demo-auto-assoc-frames source))))))

(defun demo-auto-assoc (&key (in-size 36))
  "Ouvre la fenetre AUTO-ASSOC sur une reconstruction et une distance
aleatoires : verifie Tk, Ltk et l'affichage sans toucher a un reseau."
  (auto-assoc-gui (make-instance 'demo-auto-assoc-source :in-size in-size)))

;; EOF
