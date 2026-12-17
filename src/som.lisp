;;; code for Self-Organizing maps

(in-package :neuromuse)

;(format t "som.lisp ...~%")

(defclass som (ANN)
  ((radius
    ;; Redefinit le defaut herite d'ANN (0) : 3, la valeur effectivement
    ;; utilisee en pratique (examples/pinson_som.lisp, examples/labouche_som.lisp)
    ;; plutot que l'ancien defaut de classe, 1, jamais vraiment utilise tel
    ;; quel. LEARN-SCHEDULE (ANN) couvre aussi bien RADIUS que LEARN-FACT,
    ;; pour l'ajustement automatique plutot que manuel.
    :initform 3 :initarg :radius :accessor radius :type number)
   (neighbourhood
    :initform #'voisins :initarg :neighbourhood :accessor neighbourhood)
   (winner
    :initform 0 :initarg :winner :accessor winner :type integer)
   (distance
    ;; Fonction (son symbole) qui mesure l'ecart entre l'entree X et les
    ;; poids W d'un neurone, dans FIND-WINNER comme dans LEARN (cf.
    ;; NEURON-DISTANCE) :
    ;;   'EUCLIDIAN          -- d(x, w), par defaut : le SOM de Kohonen
    ;;                          habituel, ou le poids est un prototype dans
    ;;                          l'espace des entrees, et ou l'apprentissage (w
    ;;                          vers x) fait baisser la quantite meme qui a
    ;;                          designe le gagnant.
    ;;   'NEUROMUSE-DISTANCE -- d(x, x*w), la distance historique des versions
    ;;                          1999-2001 (cf. maths.lisp) : l'entree y est
    ;;                          comparee a l'activation du neurone, le poids y
    ;;                          est un gain plutot qu'un prototype. A combiner
    ;;                          avec ERROR-SCALING a :RAW pour rejouer les
    ;;                          anciennes versions.
    ;;   'COSINE             -- 1 - cos(x, w) : ne depend que de la direction,
    ;;                          code la forme de l'entree plutot que son
    ;;                          intensite (cf. maths.lisp).
    ;; Toute fonction (x w) -> nombre convient. (Le DISTANCE de chaque NEURON
    ;; est un autre slot, du meme nom : la derniere distance calculee.)
    :initform 'euclidian :initarg :distance :accessor distance :type symbol)
   (grid-distance
    ;; Metrique (son symbole) qui mesure, dans LEARN, l'ecart SUR LA GRILLE
    ;; entre un voisin et le gagnant, a partir de leurs coordonnees (cf. 2D) :
    ;; elle fixe la forme du voisinage, la ou DISTANCE mesure la ressemblance
    ;; dans l'espace des entrees -- deux geometries differentes, a ne pas
    ;; confondre (NEUROMUSE-DISTANCE appliquee a des coordonnees de grille
    ;; dependrait de la position absolue du gagnant sur la carte).
    ;;   'EUCLIDIAN -- par defaut, comme toujours jusqu'ici : voisinage rond.
    ;;   'CHEBYSHEV -- max des ecarts par axe : voisinage carre, exactement la
    ;;                 fenetre de VOISINS (coins et bords a egalite).
    ;;   'MANHATTAN -- somme des ecarts par axe : voisinage en losange.
    ;; La topologie de la grille (carree ou hexagonale, bornee ou torique) se
    ;; decrit dans TOPOLOGY, pas ici : LEARN la passe a la metrique par les
    ;; mots-cles :SIDE, :LATTICE et :BOUNDARY (cf. GRID-METRIC, maths.lisp).
    ;; Toute fonction (a b &key side lattice boundary) convient.
    :initform 'euclidian :initarg :grid-distance :accessor grid-distance :type symbol)
   (topology ;; '(taille-du-net nombredimension autresdescripteurs) une fois
    ;; INIT passe (toujours le cas : INITIALIZE-INSTANCE :AFTER l'appelle) --
    ;; le premier element devient le nombre total de neurones, le second la
    ;; dimension de la grille pour 2D/D2 (VOISINS, LEARN). L'initform
    ;; ci-dessous ('euclidian 2) ne survit donc jamais telle quelle : seul son
    ;; second element (la dimension) est repris par INIT. Ensuite, en
    ;; proprietes facultatives, conservees par INIT et SAVE, la topologie de
    ;; la grille que LEARN passe a GRID-DISTANCE et a NEIGHBOURHOOD :
    ;;   :lattice  :square (defaut) ou :hex (lignes impaires decalees d'une
    ;;             demi-case, six voisins directs) ;
    ;;   :boundary :bounded (defaut) ou :torus (bords opposes recolles ; cote
    ;;             pair exige pour une grille hexagonale).
    ;; Exemple : '(144 2 :lattice :hex :boundary :torus).
    ;; (LIST ...) et non '(EUCLIDIAN 2) : une liste neuve par instance. La
    ;; litterale etait partagee par toutes les SOM, et INIT de ROSOM la
    ;; modifiait en place : apres un ROSOM de 9 cellules, toute nouvelle SOM
    ;; avait une grille de dimension 9 (corrige en Dec. 2026).
    :initform (list 'euclidian 2) :initarg :topology :accessor topology :type list)
   (temp
    :initform 0.0 :initarg :temp :accessor temp :type number)
   (error-scaling
    ;; Largeur de la gaussienne de voisinage dans LEARN (cf.
    ;; NEIGHBOURHOOD-WIDTH) :
    ;;   :normalized -- RADIUS * min(1, erreur / MAX-ERROR) : l'erreur pilote
    ;;                  toujours la largeur, mais ramenee entre 0 et 1 par la
    ;;                  plus grande erreur de gagnant deja vue (a la maniere du
    ;;                  PLSOM de Berglund et Sitte, 2006), donc en cases de la
    ;;                  grille et independante de l'echelle des donnees. A
    ;;                  erreur maximale, on retrouve exactement la formule
    ;;                  classique mise en commentaire au-dessus de GAUSSIAN-HAT
    ;;                  (maths.lisp) ; quand la carte s'ajuste, le voisinage
    ;;                  se resserre de lui-meme.
    ;;   :raw        -- l'erreur brute du neurone, comme avant : la largeur
    ;;                  est alors en unites de l'entree, pas en cases.
    :initform :normalized :initarg :error-scaling :accessor error-scaling :type keyword)
   (max-error
    ;; Plus grande erreur de gagnant vue depuis INIT (cf. ERROR-SCALING
    ;; :NORMALIZED). Ne fait que croitre : une valeur aberrante la fige haut et
    ;; resserre ensuite tout le voisinage -- la remettre a 0.0 a la main au
    ;; besoin (INIT le fait).
    :initform 0.0 :initarg :max-error :accessor max-error :type number)
   (stdp
    ;; Plasticite dependant du temps des impulsions (STDP) sur les synapses
    ;; d'entree, en plus (ou a la place) de la regle de Kohonen ; cf. la
    ;; section STDP plus bas. NIL (defaut) : pas de STDP, LEARN inchange.
    ;; T : les reglages de *STDP-DEFAUT*. Une liste de proprietes : ces
    ;; reglages-la, les autres par defaut, p. ex.
    ;;   (make-instance 'som :size 16 :input 4 :stdp '(:comparer :trace :tau+ 0.05))
    :initform nil :initarg :stdp :accessor stdp :type list)
   (trace-pre
    ;; STDP : une trace par canal d'entree (0..1), memoire temporaire.
    :initform nil :accessor trace-pre)
   (trace-post
    ;; STDP : une trace par neurone (0..1), memoire temporaire.
    :initform nil :accessor trace-post)
   (entree-precedente
    ;; STDP, detection :MONTEE : l'entree de la trame precedente.
    :initform nil :accessor entree-precedente)
   (potentiels
    ;; STDP :REPONSE :POTENTIEL : le potentiel de membrane de chaque neurone,
    ;; memoire temporaire.
    :initform nil :accessor potentiels)
   (seuils-adaptes
    ;; STDP :REPONSE :POTENTIEL : l'adaptation du seuil de chaque neurone
    ;; (homeostasie), appris : SAVE l'ecrit.
    :initform nil :accessor seuils-adaptes))
  (:documentation "som"))

;; Naming an explicitly-named instance (binding SELF to NAME itself, cf.
;; MAKE-NEW-SYMBOL) is ANN's own INITIALIZE-INSTANCE :AFTER's job
;; (neuromuse-main.lisp) -- :AFTER methods for every applicable class all
;; run (least-specific first, so ANN's runs before this one), not just the
;; most specific, and redoing the SAME thing here unconditionally used to
;; make it run TWICE when NAME was given : ANN's call succeeds and binds
;; e.g. PINSON-SOM, then this one ran again, saw that name now already
;; bound, and gensymed PINSON-SOM-129 instead -- silently leaving (NAME
;; self) wrong (though the original global, still correctly bound by ANN's
;; call, kept working) for every SOM ever given an explicit :NAME. Only the
;; anonymous case still needs this method's own naming : left to ANN alone,
;; an anonymous SOM would end up called ANN-n rather than SOM-n.
(defmethod initialize-instance :after ((self som) &key name (size 16) (input 8))
  (unless name
    (let ((n (make-new-symbol 'som)))
      (setf (slot-value self 'name) n
	    (symbol-value n) self)))
  (init self :size size :input input))

(defmethod print-object ((self som) stream)
  (format stream "<SOM ~S>" (name self) ))

(defmethod init ((self som) &key (size 16) (input 8))
   ;; NB : garder (cdr (topology self)) -- la dimension de grille (2 par
   ;; defaut) et tout descripteur ulterieur -- au lieu d'ecraser toute la
   ;; liste : LEARN lit (cadr (topology self)) pour construire le
   ;; voisinage (voir plus bas), et le perdre ici le faisait echouer des
   ;; qu'on rappelait INIT avec une taille explicite (ce que fait
   ;; systematiquement tout code appelant, cf. les exemples et les tests).
   (if size
      (setf (topology self) (list* size (cdr (topology self))))
     (setf size (car (topology self))))
  (setf (net self) (list))
  (dotimes (k size (setf (net self) (nreverse (net self))))
    (push (make-instance 'neuron
			 :id (list k 0)
			 :age 0
			 :nn (name self))
	  (net self)))
  (setf (epoch self) 0)
  (dotimes (i size)
    (let ((nr (eval (nth i (net self)))))
      (dotimes (j input (setf (net nr) (nreverse (net nr))))
	(push (list (list j i)
		    (- .25 (random .5)) 0) (net nr)))))
  (setf (winner self) (random size)
	(max-error self) 0.0     ; nouveaux poids : l'echelle des erreurs repart de zero
	(trace-pre self) nil (trace-post self) nil (entree-precedente self) nil
	(potentiels self) nil (seuils-adaptes self) nil
	(input self) (coerce (make-list input :initial-element 0) 'vector)
	(output self) (make-list input :initial-element 0))
  (values self))

(defgeneric activation (self &key n)
  (:documentation "Calcul l'activation de 'self'."))

(defmethod check-shape ((self som) &key input goal)
  "SOM n'a pas de slot IN-SIZE explicite (contrairement a mlp/perceptron/
transformer) : la dimension attendue est celle des synapses du premier
neurone. GOAL est ignore (apprentissage non supervise). Sans ce controle,
une entree de la mauvaise longueur n'est pas une erreur : NEURON-DISTANCE
boucle en parallele sur l'entree et les synapses (LOOP ... IN ... FOR k
BELOW (LENGTH INPUT)), donc s'arrete silencieusement a la plus courte des
deux -- le neurone gagnant est alors faux sans qu'aucune erreur ne soit
levee."
  (declare (ignore goal))
  (when (and input (net self))
    (let ((expected (length (net (first (net self))))))
      (assert (= (length input) expected) ()
              "~S attend une entree de longueur ~D (synapses du premier
neurone), recue ~D." self expected (length input))))
  self)

(defun bruit-synapse-som (ann)
  "Un tirage du bruit d'une synapse de la som ANN (doc/bruit.md) : uniforme entre
-NET-TEMP et +NET-TEMP si NET-TEMP n'est pas nul ; sinon, pour les pieces
anciennes, le bruit historique de TEMP, uniforme entre -TEMP/2 et +TEMP/2 (memes
tirages qu'avant) ; 0 sans tirage si les deux sont nuls."
  (let ((nt (net-temp ann)) (temp (or (temp ann) 0.0)))
    (if (and nt (plusp nt))
        (* nt (- (random 2.0) 1))
        (- (/ temp 2) (if (zerop temp) 0 (random temp))))))

(defmethod activation ((ann som) &key (n nil))
  (let ((input (input ann))  ;; descendre la variable au niveau neuron
	(net (net ann)))
    (check-shape ann :input input)
    (if n
        (setf (output (nth n net))
              (let ((nnt (nth n net)))
                (loop for k from 0 to (1- (length input))
                      collect
                      (+ (* (elt input k) (cadr (nth k (net nnt))))
                         (bruit-synapse-som ann)))))
	(loop for n from 0 to (1- (length net))
	      collect
	      (activation ann :n n)))))

(defgeneric update-activation (self)
  (:documentation "Met a jour l'activation de 'self', sans retourner les valeurs."))

(defmethod update-activation ((self neuron))
  (let ((nn (eval (nn self))) input temp net)
    (setf input (input nn)
	  temp (if (temp self) (temp self) (temp nn))
	  net (net self))
    (dotimes (k (length input))
      (setf (caddr (nth k net))
	    (+ (* (elt input k) (cadr (nth k net)))
	       (- (/ temp 2)
		  (if (zerop temp) 0 (random temp))))))
    (values)))

(defmethod update-activation ((self som))
  (dolist (n (net self))
    (update-activation n))
  (values))

;;*******************************************
;;********* distance entree / neurone *******
;;*******************************************

(defun neuron-distance (ann n)
  "Distance, au sens de (DISTANCE ANN), entre (INPUT ANN) et les poids du
neurone N -- seul endroit ou FIND-WINNER et LEARN mesurent l'ecart entre
l'entree et un neurone. En un seul passage sur les synapses, range aussi dans
(OUTPUT neurone) son activation entree*poids, exactement comme ACTIVATION :
c'est ce que lit le visualiseur (gui.lisp) et TRACE-ACTIVATION
(read-write.lisp), quelle que soit la distance choisie. Le bruit des synapses
(BRUIT-SYNAPSE-SOM : NET-TEMP, ou TEMP pour les pieces anciennes) est tire une
fois par composante, comme avant, et ajoute a la fois a l'activation et aux
poids compares a l'entree. Les poids eux-memes, sans
bruit, se lisent avec WEIGHTS."
  (let* ((input (entree-comparee ann))   ; (INPUT ANN), ou sa trace (STDP :COMPARER :TRACE)
	 (nnt (nth n (net ann)))
	 (compared '())
	 (activ '()))
    (loop for synapse in (net nnt)
	  for k from 0 below (length input)
	  do (let ((w (cadr synapse))
		   (noise (bruit-synapse-som ann)))
	       (push (+ (* (elt input k) w) noise) activ)
	       (push (+ w noise) compared)))
    (setf (output nnt) (nreverse activ))
    (funcall (distance ann) input (nreverse compared))))

(defmethod find-winner ((ann som) &key (inf #'< ) (equality #'= ))
  (check-shape ann :input (input ann))
  (let ((win '((nil 696969)) ))
    (loop for k from 0 to (1- (length (net ann)))
          do
          (let ((dist (neuron-distance ann k)))
	    (setf (distance (nth k (net ann))) dist)
            (if (not (funcall inf dist (cadar win)))
            	(when (funcall equality dist (cadar win))
		  (setf win (append win (list (list k dist)) )) )
		(setf win (list (list k dist))))))
    ;; En cas d'egalite exacte entre plusieurs neurones (WIN a plus d'un
    ;; element), tire le gagnant au hasard parmi eux plutot que de toujours
    ;; prendre le premier trouve -- c'etait deja l'intention (l'appel a
    ;; RANDOM ci-dessous), mais son resultat n'etait jamais reinjecte dans
    ;; la valeur de retour, et en prime (CADAR (NTH W WIN)) faisait un CAR
    ;; de trop : (NTH W WIN) est deja une paire (indice distance), pas une
    ;; liste de paires, donc (CADAR ...) appliquait CAR a un entier (l'indice
    ;; du neurone) -- exactement le "N is not of type LIST" que ce genre
    ;; d'egalite provoquait, rarissime donc invisible avant des dizaines de
    ;; milliers d'appels (cf. train-pinson-som).
    (let ((chosen (if (> (length win) 1)
                       (nth (random (length win)) win)
                       (car win))))
      (list (nth (car chosen) (net ann)) (cadr chosen)))))

(defun rang-gagnant (gagnant)
  "Rang (0..N-1) de la cellule que designe GAGNANT, tel que FIND-WINNER le rend :
(neurone distance) pour une SOM, (k reponse) pour un ROSOM ; un rang est rendu tel
quel. C'est ce que range le slot WINNER (un entier, comme le met INIT) : les
serveurs UDP/OSC y rangeaient la paire de FIND-WINNER, puis en relisaient le rang
par (CAR (ID ...)), ce qui echouait sur un ROSOM (ID n'a pas de methode sur un
entier)."
  (let ((g (if (consp gagnant) (first gagnant) gagnant)))
    (if (typep g 'neuron) (car (id g)) g)))

;;*******************************************
;;********* apprentissage *******************
;;*******************************************

(defun neighbourhood-width (ann error)
  "Largeur de la gaussienne de voisinage pour un neurone d'erreur ERROR, selon
(ERROR-SCALING ANN) -- cf. la documentation de ce slot. En :NORMALIZED, tant
que MAX-ERROR vaut 0 (rien encore d'appris), la largeur est RADIUS entier."
  (ecase (error-scaling ann)
    (:raw error)
    (:normalized
     (let ((rho (max-error ann)))
       (* (radius ann)
	  (if (plusp rho) (min 1 (/ error rho)) 1))))))

(defun neighbourhood-correction (learn width grid-distance)
  "Taux de correction (GAUSSIAN-HAT) d'un neurone a GRID-DISTANCE cases du
gagnant, pour une gaussienne de largeur WIDTH. Une largeur nulle (ou
negligeable) ne corrige que le gagnant lui-meme, au taux LEARN : avant, une
erreur nulle laissait la correction a NIL (ou divisait 0 par 0 pour le
gagnant) et faisait echouer LEARN."
  (if (< width 1e-6)
      (if (zerop grid-distance) learn 0)
      (gaussian-hat learn width grid-distance)))

(defmethod learn ((ann som))
  (let* ((impulsions (when (stdp ann) (stdp-avancer ann)))   ; STDP : traces avancees d'une trame
	(input (entree-comparee ann))
	(n (length (net ann)))
	(proche (find-winner ann))	; le gagnant au sens de la distance
	(reglages (stdp-reglages ann))
	(potentiel (and impulsions (eq (getf reglages :reponse) :potentiel)))
	;; STDP :REPONSE :POTENTIEL : le gagnant est le neurone qui tire, s'il
	;; y en a un ; sinon la carte ne repond pas et rien n'est corrige
	(tir (when potentiel (stdp-integrer ann impulsions)))
	(winner (if potentiel
		    (when tir (let ((vn (nth (car tir) (net ann)))) (list vn (distance vn))))
		    proche))
	(remplace (and impulsions (eq (getf reglages :mode) :remplace)))
	;; STDP : la carte ne repond qu'aux trames qui portent un evenement
	(repond (and impulsions winner
		     (or potentiel
			 (eq (getf reglages :reponse) :toujours)
			 (some #'plusp impulsions))))
	(profils '())
	(radius (radius ann))
	(learn (learn-fact ann))
	(topos (topology ann))
	(side (floor (expt n (/ 1 (cadr topos)))))   ; cote de la grille
	;; topologie de la grille, decrite apres taille et dimension dans
	;; TOPOLOGY : '(144 2 :lattice :hex :boundary :torus)
	(lattice (getf (cddr topos) :lattice :square))
	(boundary (getf (cddr topos) :boundary :bounded))
	coord-w
	voisins
	f h)
		;correction du gagnant
    (when winner
    (setf f #'2d ;(read-from-string (format nil "~Sd" (cadr topos)))
	  h #'d2 ;(read-from-string (format nil "d~S" (cadr topos)))
	  coord-w (funcall f (car (id winner)) n)
	  voisins (funcall (neighbourhood ann) coord-w radius side :boundary boundary))
    (when (verbose ann)
      (format t "~%win : ~S ~S" winner coord-w))
    ;; l'erreur du gagnant fixe l'echelle de NEIGHBOURHOOD-WIDTH (:NORMALIZED)
    (setf (max-error ann) (max (max-error ann) (cadr winner)))
    (loop for voisin in voisins ;; winner inclu
	  do
	  (let* ((k (funcall h (car voisin) (cadr voisin) n))
		 (vn (nth k (net ann)))
		 (error (neuron-distance ann k))
		 (correction (neighbourhood-correction ;chapeau mexicain
			      learn
			      (neighbourhood-width ann error)
			      ;; distance SUR LA GRILLE (slot GRID-DISTANCE), pas
			      ;; dans l'espace des entrees (slot DISTANCE)
			      (funcall (grid-distance ann) voisin coord-w
				       :side side :lattice lattice :boundary boundary))))
            (setf (distance vn) error)
	    ;; STDP : le neurone repond avec l'intensite du voisinage (1 pour
	    ;; le gagnant), la meme gaussienne a un taux 1
	    (when repond
	      (let ((h (neighbourhood-correction
			1.0 (neighbourhood-width ann error)
			(funcall (grid-distance ann) voisin coord-w
				 :side side :lattice lattice :boundary boundary))))
		(when (> h 1e-3) (push (cons k h) profils))))
	    (unless remplace
	      (dotimes (i (length input))
		(let ((synapse (nth i (net vn))))
		  (setf (cadr synapse)
			(+ (cadr synapse) (* correction (- (elt input i) (cadr synapse)))))))))))
    (when impulsions (stdp-appliquer ann impulsions profils))
    (setf (current-error ann) (cadr (or winner proche)))  ;; distance du gagnant, homogeneite avec mlp/perceptron
    (setf (epoch ann) (1+ (epoch ann)))
    (values ann)))  ;; le som appris, pour pouvoir le reinjecter dans une fonction

;;*******************************************
;;********* STDP ****************************
;;*******************************************
;;
;; Plasticite dependant du temps des impulsions (Markram et al. 1997 ; Bi et
;; Poo 1998) sur les synapses d'entree de la carte. Une synapse est renforcee
;; quand son entree precede la reponse du neurone (elle a pu y contribuer),
;; affaiblie quand elle la suit, d'autant moins que l'ecart est grand.
;; Calculee en ligne avec deux traces (Song, Miller et Abbott 2000), une trame
;; = un appel de LEARN, de duree :PAS-TEMPS :
;;   - trace presynaptique x_i, une par canal : multipliee par
;;     exp(-dt/tau+) a chaque trame, portee vers 1 par une impulsion
;;     d'entree s_i (x <- x + s (1 - x)) ;
;;   - trace postsynaptique y_k, une par neurone : multipliee par
;;     exp(-dt/tau-), portee a h_k quand le neurone repond ;
;;   - une impulsion d'entree s_i affaiblit w_ki de chaque neurone selon sa
;;     trace : dw = - lf a- y_k s_i (w - wmin) (l'entree suit la reponse) ;
;;   - un neurone qui repond renforce w_ki selon la trace de l'entree :
;;     dw = + lf a+ h_k x_i (wmax - w) (l'entree precede la reponse, ou
;;     arrive dans la meme trame : elle a pu la causer).
;; lf = LEARN-FACT (donc LEARN-SCHEDULE s'applique aussi). Bornes douces
;; (wmax - w, w - wmin) : les poids restent dans :BORNES ; avec :REGLE
;; :ADDITIVE, sans ces facteurs, les poids ecretes aux bornes. La reponse h_k est
;; celle du voisinage de LEARN : 1 pour le gagnant, la gaussienne de RADIUS
;; pour ses voisins (le "gagnant prend tout" de Masquelier et Thorpe 2007,
;; avec la topologie de la carte en plus).
;;
;; Les entrees de neuromuse sont des trames de valeurs, pas des impulsions :
;; :DETECTION dit ce qui fait impulsion. Un neurone de la carte n'integre
;; rien dans le temps, sauf avec :REPONSE :POTENTIEL (plus bas) : avec
;; :COMPARER :TRACE, il compare ses poids a la trace presynaptique plutot qu'a
;; l'entree de la trame, et voit donc l'ordre des evenements recents
;; (FIND-WINNER et LEARN, via ENTREE-COMPAREE). Pour reconnaitre sans
;; apprendre en suivant les traces : STDP-ECOUTER.
;;
;; :REPONSE :POTENTIEL : chaque neurone devient integre-et-tire, comme chez
;; Masquelier et Thorpe (2007) et Diehl et Cook (2015). Son potentiel u_k
;; decroit de exp(-dt/:TAU-M) a chaque trame et recoit le courant des
;; impulsions d'entree, sum_i w_ki s_i ; le neurone dont le potentiel depasse
;; le plus son seuil :SEUIL-TIR (1 + a_k) tire, et lui seul (inhibition
;; laterale : le gagnant prend tout) ; tous les potentiels retombent alors a
;; 0. Le gagnant de LEARN est ce neurone (avec son voisinage), et la trame ou
;; aucun neurone ne tire ne corrige rien (ni Kohonen, ni renforcement STDP).
;; Homeostasie : a_k augmente de :ADAPTATION a chaque tir et decroit de
;; exp(-dt/:TAU-SEUIL), pour qu'un neurone ne prenne pas tout. :SOMME-POIDS
;; (un nombre) ramene apres chaque trame la somme des poids de chaque neurone
;; a cette valeur (Diehl et Cook 2015). Les poids de depart de INIT sont
;; dans +-0,25 : pour un courant positif, les mettre d'abord dans les :BORNES.

(defparameter *stdp-defaut*
  '(:a+ 1.0 :a- 1.05 :tau+ 0.02 :tau- 0.02 :pas-temps 0.01
    :seuil 0.5 :detection :niveau :mode :ajoute :comparer :entree :reponse :evenement :bornes (0.0 1.0)
    :tau-m 0.02 :seuil-tir 1.0 :adaptation 0.1 :tau-seuil 1.0 :somme-poids nil :regle :multiplicative)
  "Reglages de la STDP d'une SOM (slot STDP) :
  :A+ :A-      amplitudes relatives du renforcement et de l'affaiblissement,
               multipliees par LEARN-FACT ; a- un peu plus grand que a+, comme
               chez Song et al. (2000), pour que des entrees sans rapport
               avec la reponse s'affaiblissent en moyenne ;
  :TAU+ :TAU-  constantes de temps des traces pre et post, en secondes ;
  :PAS-TEMPS   duree d'une trame (un appel de LEARN), en secondes ;
  :DETECTION   ce qui fait impulsion sur un canal d'entree :
               :NIVEAU     valeur >= :SEUIL (des evenements 0/1 : notes,
                           attaques, contacts) ;
               :MONTEE     franchissement de :SEUIL vers le haut (un
                           signal continu : une impulsion a chaque attaque) ;
               :ANALOGIQUE la valeur elle-meme, ramenee a 0..1 (impulsion
                           graduee, pour des bandes ou des intensites) ;
  :MODE        :AJOUTE (la regle de Kohonen, puis la STDP) ou :REMPLACE
               (la STDP seule) ;
  :COMPARER    :ENTREE (l'entree de la trame, comme sans STDP) ou :TRACE (la
               trace presynaptique : la carte voit l'ordre recent) ;
  :REPONSE     :EVENEMENT (le gagnant et ses voisins ne repondent, pour la
               STDP, que dans une trame qui porte une impulsion d'entree : une
               carte designe un gagnant a chaque trame, meme en silence) ou
               :TOUJOURS, ou :POTENTIEL (integre-et-tire : seul le neurone
               dont le potentiel franchit son seuil repond, cf. plus haut) ;
  :BORNES      (wmin wmax) des poids ;
  :REGLE       :MULTIPLICATIVE (bornes douces : dw proportionnel a wmax - w ou
               w - wmin, poids unimodaux, sans competition entre synapses ;
               van Rossum et al. 2000) ou :ADDITIVE (dw = lf a+- trace, poids
               ecretes aux bornes : competition, poids bimodaux ; Song et al.
               2000, Masquelier et Thorpe 2007) ;
  et pour :REPONSE :POTENTIEL :
  :TAU-M       constante de temps du potentiel de membrane, en secondes ;
  :SEUIL-TIR   seuil de tir, dans les unites de sum_i w_ki s_i ;
  :ADAPTATION  hausse relative du seuil d'un neurone a chaque tir ;
  :TAU-SEUIL   constante de temps de retour du seuil, en secondes ;
  :SOMME-POIDS NIL, ou la somme des poids de chaque neurone, retablie a
               chaque trame.")

(defun stdp-reglages (ann)
  "Les reglages STDP de ANN, complets (*STDP-DEFAUT* pour ceux qui manquent),
NIL sans STDP. Un reglage inconnu est une erreur."
  (let ((s (stdp ann)))
    (when s
      (when (consp s)
        (loop for k in s by #'cddr
              unless (member k *stdp-defaut*)
                do (error "~S : reglage STDP inconnu ~S (connus : ~{~S~^ ~})." ann k
                          (loop for d in *stdp-defaut* by #'cddr collect d))))
      (append (when (consp s) s) *stdp-defaut*))))

(defun oublier-stdp (ann)
  "Remet a zero les traces STDP de ANN (entre deux sequences, comme CLEAR
pour un mlp ; les poids restent). Rend ANN."
  (setf (trace-pre ann) nil (trace-post ann) nil (entree-precedente ann) nil
	(potentiels ann) nil)
  ann)

(defun impulsions-pre (x precedente seuil detection)
  "L'impulsion (0..1) de chaque canal de l'entree X, selon DETECTION (cf.
*STDP-DEFAUT*) ; PRECEDENTE : l'entree de la trame d'avant."
  (ecase detection
    (:niveau (map 'list (lambda (xi) (if (>= xi seuil) 1.0 0.0)) x))
    (:montee (map 'list (lambda (xi xp) (if (and (>= xi seuil) (< xp seuil)) 1.0 0.0)) x precedente))
    (:analogique (map 'list (lambda (xi) (max 0.0 (min 1.0 (float xi)))) x))))

(defun stdp-avancer (ann)
  "Avance les traces STDP de ANN d'une trame : les deux decroissent, puis
les impulsions de (INPUT ANN) portent les traces presynaptiques. Rend ces
impulsions (une liste, 0..1 par canal). Appelee par LEARN et STDP-ECOUTER."
  (let* ((r (stdp-reglages ann))
	 (x (input ann))
	 (n (length x))
	 (dt (getf r :pas-temps))
	 (dpre (exp (- (/ dt (getf r :tau+)))))
	 (dpost (exp (- (/ dt (getf r :tau-))))))
    (check-shape ann :input x)
    (unless (= (length (trace-pre ann)) n)
      (setf (trace-pre ann) (make-list n :initial-element 0.0)
	    (entree-precedente ann) (make-list n :initial-element 0.0)))
    (unless (= (length (trace-post ann)) (length (net ann)))
      (setf (trace-post ann) (make-list (length (net ann)) :initial-element 0.0)))
    (let ((s (impulsions-pre x (entree-precedente ann) (getf r :seuil) (getf r :detection))))
      (setf (trace-post ann) (mapcar (lambda (y) (* y dpost)) (trace-post ann))
	    (trace-pre ann) (mapcar (lambda (tr si) (let ((tr (* tr dpre))) (+ tr (* si (- 1 tr)))))
				    (trace-pre ann) s)
	    (entree-precedente ann) (coerce x 'list))
      s)))

(defun entree-comparee (ann)
  "Ce que les neurones de ANN comparent a leurs poids : (INPUT ANN), ou la
trace presynaptique avec la STDP :COMPARER :TRACE (une fois les traces
avancees)."
  (let ((s (stdp ann)))
    (if (and (consp s) (eq (getf s :comparer) :trace) (trace-pre ann))
	(trace-pre ann)
	(input ann))))

(defun stdp-appliquer (ann impulsions profils)
  "Les changements STDP des poids d'entree de ANN pour une trame :
IMPULSIONS, celles de l'entree (STDP-AVANCER) ; PROFILS, les neurones qui
repondent, (indice . intensite). Puis la trace postsynaptique de ces
neurones."
  (let* ((r (stdp-reglages ann))
	 (lf (learn-fact ann))
	 (a+ (* lf (getf r :a+)))
	 (a- (* lf (getf r :a-)))
	 (wmin (first (getf r :bornes)))
	 (wmax (second (getf r :bornes)))
	 (additive (eq (getf r :regle) :additive)))
    ;; affaiblissement : l'entree arrive apres la reponse (trace post d'avant
    ;; cette trame)
    (when (some #'plusp impulsions)
      (loop for neurone in (net ann)
	    for y in (trace-post ann)
	    when (plusp y)
	      do (loop for synapse in (net neurone)
		       for si in impulsions
		       when (plusp si)
			 do (setf (cadr synapse)
				  (if additive
				      (max wmin (- (cadr synapse) (* a- y si)))
				      (- (cadr synapse) (* a- y si (- (cadr synapse) wmin))))))))
    ;; renforcement : l'entree precede la reponse, ou l'accompagne
    (loop for (k . h) in profils
	  do (loop for synapse in (net (nth k (net ann)))
		   for xi in (trace-pre ann)
		   when (plusp xi)
		     do (setf (cadr synapse)
			      (if additive
				  (min wmax (+ (cadr synapse) (* a+ h xi)))
				  (+ (cadr synapse) (* a+ h xi (- wmax (cadr synapse))))))))
    (loop for (k . h) in profils
	  do (setf (nth k (trace-post ann)) (max h (nth k (trace-post ann)))))
    (let ((somme (getf r :somme-poids)))
      (when somme
	(dolist (neurone (net ann))
	  (let ((total (loop for synapse in (net neurone) sum (cadr synapse))))
	    (when (plusp total)
	      (dolist (synapse (net neurone))
		(setf (cadr synapse) (* (cadr synapse) (/ somme total)))))))))
    ann))

(defun stdp-integrer (ann impulsions &key (adapter t))
  "STDP :REPONSE :POTENTIEL, une trame : les potentiels de ANN decroissent et
recoivent le courant des IMPULSIONS ; le neurone qui depasse le plus son seuil
tire, tous les potentiels retombent a 0 et, si ADAPTER, son seuil monte.
Rend (indice . potentiel) du neurone qui tire, ou NIL."
  (let* ((r (stdp-reglages ann))
	 (n (length (net ann)))
	 (dt (getf r :pas-temps))
	 (dm (exp (- (/ dt (getf r :tau-m)))))
	 (ds (exp (- (/ dt (getf r :tau-seuil)))))
	 (theta (getf r :seuil-tir))
	 (meilleur nil) (marge 0.0))
    (unless (= (length (potentiels ann)) n)
      (setf (potentiels ann) (make-list n :initial-element 0.0)))
    (unless (= (length (seuils-adaptes ann)) n)
      (setf (seuils-adaptes ann) (make-list n :initial-element 0.0)))
    (when adapter
      (setf (seuils-adaptes ann) (mapcar (lambda (a) (* a ds)) (seuils-adaptes ann))))
    (setf (potentiels ann)
	  (loop for neurone in (net ann)
		for u in (potentiels ann)
		collect (+ (* u dm)
			   (loop for synapse in (net neurone)
				 for si in impulsions
				 sum (* si (cadr synapse))))))
    (loop for u in (potentiels ann)
	  for a in (seuils-adaptes ann)
	  for k from 0
	  do (let ((m (- u (* theta (+ 1 a)))))
	       (when (and (>= m 0) (or (null meilleur) (> m marge)))
		 (setf meilleur k marge m))))
    (when meilleur
      (let ((u (nth meilleur (potentiels ann))))
	(when adapter
	  (incf (nth meilleur (seuils-adaptes ann)) (getf r :adaptation)))
	(setf (potentiels ann) (make-list n :initial-element 0.0))
	(cons meilleur u)))))

(defun stdp-ecouter (ann)
  "Une trame sans apprendre : avance les traces STDP de ANN (s'il en a) et
rend son gagnant (FIND-WINNER), compare a la trace avec :COMPARER :TRACE.
Avec :REPONSE :POTENTIEL, le neurone qui tire, (neurone potentiel), ou NIL
si aucun ne tire (seuils figes). A utiliser a la place de FIND-WINNER pour
reconnaitre un flux avec une carte apprise ainsi."
  (let ((impulsions (when (stdp ann) (stdp-avancer ann))))
    (if (and impulsions (eq (getf (stdp-reglages ann) :reponse) :potentiel))
	(let ((tir (stdp-integrer ann impulsions :adapter nil)))
	  (when tir (list (nth (car tir) (net ann)) (cdr tir))))
	(find-winner ann))))

(defmethod edges ((self som))
  "Les arcs de SELF : ceux de chaque neurone de (net self), cf. EDGES sur
NEURON."
  (mapcan #'edges (net self)))

(defun grid-neighbour-pairs (ann)
  "Paires uniques (I J), I < J, des neurones directement voisins sur la
grille de ANN -- 4-connexe pour un lattice :square (haut/bas/gauche/droite),
6-connexe pour :hex (meme topologie que celle que LEARN utilise pour
l'apprentissage, cf. MANHATTAN avec :lattice, maths.lisp, qui compte les pas
hexagonaux sur une grille :hex et gere deja :boundary :torus). Pas la
fenetre gaussienne de LEARN : juste la topologie, pour WRITE-DOT
(read-write.lisp) -- un SOM se definit par ce voisinage de grille, pas par
ses connexions a l'entree (EDGES, ci-dessus)."
  (let* ((n (length (net ann)))
         (topos (topology ann))
         (side (floor (expt n (/ 1 (cadr topos)))))
         (lattice (getf (cddr topos) :lattice :square))
         (boundary (getf (cddr topos) :boundary :bounded))
         (pairs '()))
    (dotimes (i n (nreverse pairs))
      (let ((ci (2d i n)))
        (dolist (v (voisins ci 1 side :boundary boundary))
          (let ((j (d2 (first v) (second v) n)))
            (when (and (< i j)
                       (= 1 (manhattan ci v :side side :lattice lattice :boundary boundary)))
              (push (list i j) pairs))))))))

#|
(defmethod nnsave ((self som) &optional (path "saved-som.lisp"))
  (let ((slots (structure-slot-names (type-of self))))
    (with-open-file (stream path
			    :direction :output
			    :if-exists :append
			    :if-does-not-exist :create)
      (format t "~&(make-instance 'som")
      (loop for s in slots
	    do
	    (let ((val (funcall s self)))
	    (case val
	      (functionp
	    (format t "~%:~S '~S"
		    s
		    (funcall s self)
		    ))
      (format t ")~%")
      t))))))
|#

;;; exemple
;(defvar SOM)
;(setf SOM (make-instance 'som :name 'tata :input 45 :topology (list 100 2)))
;(init SOM :size 100 :input 45)
;(setf (topology SOM) (list 100 2))
; (inspect SOM)
; (setf (input SOM) (coerce (loop for i from 0 to 44 collect (random 1.0)) 'simple-vector))
; (activation SOM :n (car (id (car (find-winner SOM)))))
; (2d (car (id (car (find-winner SOM)))) (length (net SOM)))
;
;(setf (learn-fact SOM) .6)
;(setf (temp SOM) .0)
;(learn SOM)
