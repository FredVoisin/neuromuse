;; Recurrent Oscillatory Self-Organizing Map in lisp
;; after: Mauri Kaipainen, Tommi Ilmonen, 2003: Period detection and representation
;; by recurrent oscillatory self-organizing map, Neurocomputing, Volume 55, Issues 3–4.
;; Fred Voisin, in coll. with Robin Meier - CIRM, Nice 2004 
;; Updated in 2026 with minor bug fixes, as documented hereby with the help of claude.ia (anthropic.com)

(in-package :neuromuse)

;; portage de MCL a opemMCL (SBCL a suivre)

(defclass rosom (SOM)
  ((input-context :initform nil :initarg :input-context :accessor input-context :type list)
   (content :initform nil :initarg :content :accessor content :type list)
   (context :initform nil :initarg :context :accessor context :type list)
   ;; LEARN's own parameters, same role as SOM's inherited RADIUS/LEARN-FACT
   ;; (read off the instance, set once with SETF rather than passed at every
   ;; call) but with no equivalent slot anywhere above ROSOM -- added when
   ;; ROSOM-LEARN (an ordinary function taking all of these as explicit
   ;; arguments) was folded into LEARN as a proper method, so it could read
   ;; them the same way SOM's LEARN does.
   (entrainement-rate :initform 0.0 :initarg :entrainement-rate :accessor entrainement-rate :type number)
   (temp-som :initform 0.0 :initarg :temp-som :accessor temp-som :type number)
   (temp-rosom :initform 0.0 :initarg :temp-rosom :accessor temp-rosom :type number)
   (content-on :initform 1 :initarg :content-on :accessor content-on :type number)
   (context-on :initform 1 :initarg :context-on :accessor context-on :type number))
   (:documentation "rosom: recurrent oscillatory self-organising map")
   )

;; Naming an explicitly-named instance is ANN's job (neuromuse-main.lisp);
;; INIT is triggered by SOM's INITIALIZE-INSTANCE :AFTER (som.lisp, since
;; ROSOM is a SOM), which dispatches to ROSOM's own INIT method just below
;; via ordinary polymorphism, SELF being a ROSOM. This method used to redo
;; the naming unconditionally, a second time -- see the comment on SOM's
;; INITIALIZE-INSTANCE :AFTER for why that's actively harmful when NAME is
;; given, not just wasted work. Only the anonymous case still needs a method
;; here : left to ANN and SOM alone, an anonymous ROSOM would end up called
;; SOM-n rather than ROSOM-n.
(defmethod initialize-instance :after ((self rosom) &key name)
  (unless name
    (let ((n (make-new-symbol 'rosom)))
      (setf (slot-value self 'name) n
	    (symbol-value n) self))))

(defmethod print-object ((self rosom) stream)
  (format stream "<ROSOM ~S>" (name self) ))

(defmethod init ((self rosom) &key (input 8) (size 16))
   (if input (setf (car (topology self)) input)
     (setf input (car (topology self))))
   (if size (setf (cadr (topology self)) size)
     (setf size (cadr (topology self))))
   (setf (net self) (list 'nil 'nil))
   (dotimes (k size (setf (car (net self)) (nreverse (car (net self))))) ;; neurones som
     (push (make-instance 'neuron
			  :id (list k 0)
			  :age 0
			  :nn (name self))
	   (car (net self))))
   (dotimes (i size)
     (let ((nr (eval (nth i (car (net self))))))
       (dotimes (j input (setf (net nr) (nreverse (net nr)))) 
	 (push (list (list j i) (- .1 (random .2)) 0)
	       (net nr)))))
   (dotimes (k size (setf (cadr (net self)) (nreverse (cadr (net self))))) ;; neurones contexte
     (push (make-instance 'neuron
			  :id (list k 0)
			  :age 0
			  :nn (name self))
	   (cadr (net self))))
   (dotimes (i size)
     (let ((nr (eval (nth i (cadr (net self))))))
       (dotimes (j size (setf (net nr) (nreverse (net nr))))
	 (push (list (list j i) (- .1 (random .2)) 0)
	       (net nr)))))
   (setf (winner self) (random size)
	 (input self) (coerce (make-list input :initial-element 0) 'vector)
	 (output self) (make-list input :initial-element 0)
	 (input-context self) (loop for i from 0 to (1- size) collect (list 1 1 1))
	 (epoch self) 0)
  (values self))

(defun conteur (winner rosom)
  (let ((size (length (car (net rosom)))))
    (setf (input-context rosom)
	  (loop for i from 0 to (1- size)
		collect
		(let ((n (nth i (input-context rosom))))
		  (if (= winner i)
		      (list 1 (cadr n) (/ 1 (car n)))
		    (list (1+ (car n)) (cadr n)
			  (funcall #'min 1 (/ (1+ (car n)) (cadr n))))))))) )  ;;; A, Z, A / Z

; (setq titi (make-instance 'rosom :name 'titi :topology (list 5 36)))
; (init titi)
; (net titi)
; (mapcar #'length (net titi))
; (input-context titi)
; (conteur 13 titi)

(defmethod check-shape ((self rosom) &key input goal)
  "ROSOM garde la dimension d'entree dans (CAR (TOPOLOGY self)) (le CADR est
le nombre de neurones, cf. le fix de FIND-WINNER plus bas) -- pas dans la
longueur des synapses comme SOM, puisque (net self) est
(contenu contexte), pas une liste plate. GOAL est ignore (non supervise)."
  (declare (ignore goal))
  (when input
    (assert (= (length input) (car (topology self))) ()
            "~S attend une entree de longueur ~D, recue ~D."
            self (car (topology self)) (length input)))
  self)

(defmethod activation ((self rosom) &key (n nil))
  (let ((input (input self))  ;; descendre la variable au niveau neuron
	(temp (temp self))
	(net (car (net self))))  ;; attention on prend seulement som du rosom
    (check-shape self :input input)
    (if n
	(let ((neuron (nth n net)))
	  (loop for k from 0 to (1- (car (topology self)))
		collect
		(+ (* (elt input k) (cadr (nth k (net neuron))))
		   (- (/ temp 2)
		      (if (zerop temp) 0 (random temp))))))
	(loop for o from 0 to (1- (length net))
	      collect
	      (activation self :n o)))))

;(cadr (nth 0 (net (nth 0 (car (net titi))))))
;(elt (input titi) 0)
;(temp titi)
; (setf (input titi) #(.1 .7 .2 .6 .5))
; (activation titi :n 8)
; (activation titi)


;; Le gagnant du ROSOM, le meme pour LEARN et FIND-WINNER (Dec. 2026). Avant,
;; FIND-WINNER comparait l'entree a l'activation x*w (la distance historique de
;; la SOM, cf. NEUROMUSE-DISTANCE) sans le contexte, quand LEARN prenait la
;; reponse ci-dessous : les deux pouvaient designer deux cellules differentes
;; pour la meme entree.
(defun rosom-gagnant (rosom)
  "Cellule gagnante du ROSOM pour (INPUT ROSOM) et son contexte courant, sans
rien modifier. Reponse de la cellule k :
  max(0, 1 - d_contenu)^CONTENT-ON * max(0, 1 - d_contexte)^CONTEXT-ON * (1 - 1/A_k),
d = distance euclidienne poids-entree plus le bruit de TEMP-SOM / TEMP-ROSOM, A_k
le temps ecoule depuis la derniere victoire de k (INPUT-CONTEXT). Les deux
premiers facteurs sont bornes a 0 : sans cette borne, deux distances
superieures a 1 donnaient un produit positif, et une cellule loin de l'entree
sur les deux cartes pouvait gagner. Quand aucune reponse n'est positive (au
premier pas, ou des distances toutes superieures a 1), la cellule la plus proche
de l'entree, tiree au hasard seulement entre ex aequo exacts -- au lieu d'une
cellule tiree au hasard parmi toutes. Rend (values k reponse)."
  (let* ((input (input rosom))
         (n (cadr (topology rosom)))
         (w-som (car (net rosom)))
         (w-rosom (cadr (net rosom)))
         (context (coerce (loop for c in (input-context rosom) collect (third c)) 'vector))
         (temp-som (temp-som rosom))
         (temp-rosom (temp-rosom rosom))
         (content-on (content-on rosom))
         (context-on (context-on rosom))
         (winner '(-1 0))
         (dmin nil)
         (proches '()))
    (loop for k from 0 to (1- n)
          do (let* ((d (+ (euclidian (contentn w-som k) input)
                          (- (/ temp-som 2) (rand temp-som))))
                    (content-response (max 0 (- 1 d)))
                    (context-response (max 0 (- 1 (+ (euclidian (contentn w-rosom k) context)
                                                     (- (/ temp-rosom 2) (rand temp-rosom))))))
                    (response (* (expt content-response content-on)
                                 (expt context-response context-on)
                                 (- 1 (/ 1 (car (elt (input-context rosom) k)))))))
               (when (> response (cadr winner))
                 (setf winner (list k response)))
               (cond ((or (null dmin) (< d dmin)) (setf dmin d proches (list k)))
                     ((= d dmin) (push k proches)))))
    (if (minusp (car winner))
        (values (if (rest proches)
                    (nth (random (length proches)) (reverse proches))
                    (first proches))
                0)
        (values (first winner) (second winner)))))

(defmethod find-winner ((self rosom) &key equality inf)
  "(k reponse) : la cellule que LEARN choisirait maintenant (ROSOM-GAGNANT), sans
rien apprendre ni avancer le contexte ; k est aussi range dans (WINNER SELF),
comme le fait LEARN : lire WINNER plutot que rappeler FIND-WINNER, qui refait
toutes les distances (et retire le bruit de TEMP-SOM / TEMP-ROSOM). Apres un
LEARN, le contexte a avance : le gagnant de ce pas est dans (WINNER SELF), et
FIND-WINNER repondrait pour le pas suivant. EQUALITY et INF, gardes pour la
signature de SOM, sont ignores."
  (declare (ignore equality inf))
  (check-shape self :input (input self))
  (let ((gagnant (multiple-value-list (rosom-gagnant self))))
    (setf (winner self) (first gagnant))
    gagnant))

; (find-winner titi)

(defun contentn (net n)
  ;; on peut mettre une temperature la...
  (coerce (mapcar #'cadr (net (nth n net)))
	  'vector))

; (mapcar #'cadr (net (nth 0 (car (net titi)))))

;; Renamed from ROSOM-LEARN, an ordinary function taking RADIUS, the
;; learning rate, ENTRAINEMENT-RATE, TEMP-SOM and TEMP-ROSOM as explicit
;; arguments on every call (plus INPUT itself, never read from (input
;; rosom)) -- unlike SOM's LEARN, which reads all of its own equivalents
;; (RADIUS, LEARN-FACT) off the instance. Now a proper LEARN method: the
;; outer LET below just renames SELF's slots (including the three new ones
;; above, added for exactly this) back to the names the unchanged body
;; already uses, so the actual algorithm is untouched by the rename.
(defmethod learn ((self rosom))
  (let ((input (input self))
        (rosom self)
        (radius (radius self))
        (learn (learn-fact self))
        (entrainement-rate (entrainement-rate self))
        ;; TEMP-SOM, TEMP-ROSOM, CONTENT-ON, CONTEXT-ON : lus par ROSOM-GAGNANT
        (verbose (verbose self)))
  (let ((netrosom (net rosom))
	(n (cadr (topology rosom))) ;(n (array-dimension (car netrosom) 0))
	distances
	w-som  ;; W
	context  ;; S
	w-rosom ;; V
	winner
					;(winner ;(winner input netrosom))
					;(coord-w (2d (car winner) n))
	voisins
	flat-voisins ;; VOISINS's 2D coordinate pairs, converted to flat neuron indices via D2
	)
    (setf w-som (car netrosom)
	  w-rosom (cadr netrosom)
	  context (coerce
		   (loop for c in (input-context rosom) collect (third c))
		   'vector))
    (setf winner (multiple-value-list (rosom-gagnant rosom)))
       (conteur (car winner) rosom)  ;;<---
       (setf (winner rosom) (car winner))
       ;;; voila, on a fixe ici les frequences et phases du rosom
       ;; VOISINS wants the grid width (not the neuron count N) as its third
       ;; argument -- matching how SOM's own LEARN method (src/som.lisp)
       ;; calls it -- and returns 2D coordinate pairs, which must be
       ;; converted back to flat neuron indices via D2 before use (again,
       ;; matching SOM's LEARN). W-SOM/W-ROSOM are lists of NEURON instances
       ;; (per INIT/CONTENTN), not arrays, so weight updates walk each
       ;; neuron's own synapse list instead of using AREF.
       (setf voisins (voisins (2d (car winner) n) radius (floor (sqrt n)))
             flat-voisins (mapcar #'(lambda (v) (d2 (car v) (cadr v) n)) voisins))
       (when verbose (format t "~%win : ~S voisins : ~S" winner voisins))
       ;;correction du gagnant du SOM
       (when (not (zerop learn))
	 (let ((wn (nth (car winner) w-som)))
	   (loop for i from 0 to (1- (length input))
		 do
		 (let ((synapse (nth i (net wn))))
		   (setf (cadr synapse)
			 (+ (cadr synapse) (* learn (- (elt input i) (cadr synapse)))))))
	   ;;correction des neurones voisins du SOM
	   (loop for flat in flat-voisins for p from 0 to (1- (length flat-voisins))
		 do
		 (setf distances (append distances
					 (list (euclidian (2d (car winner) n)
							   (2d flat n)))))
		 (let* ((correction
			 (* learn
			    (exp (/ (- (expt (nth p distances) 2))
				    (expt (* 2 radius) 2)))))  ;;;  changer ici eventuellement dynamiquement en fonction de l erreur
			(nn (nth flat w-som)))
		   (loop for i from 0 to (1- (length input))
			 do
			 (let ((synapse (nth i (net nn))))
			   (setf (cadr synapse)
				 (+ (cadr synapse) (* correction (- (elt input i) (cadr synapse)))))))))
	   ;;correction du gagnant du ROSOM
	   (let ((rn (nth (car winner) w-rosom)))
	     (loop for i from 0 to (1- n)
		   do
		   (let ((synapse (nth i (net rn))))
		     (setf (cadr synapse)
			   (+ (cadr synapse) (* learn (- (elt context i) (cadr synapse))))))))
	   ;;correction des neurones voisins du ROSOM
	   (loop for flat in flat-voisins for p from 0 to (1- (length flat-voisins))
		 do
		 (let* ((correction
			 (* learn
			    (exp (/ (- (expt (nth p distances) 2))
				    (expt (* 2 radius) 2)))))  ;;;  changer ici eventuellement dynamiquement en fonction de l erreur
			(nn (nth flat w-rosom)))
		   (loop for i from 0 to (1- n)
			 do
			 (let ((synapse (nth i (net nn))))
			   (setf (cadr synapse)
				 (+ (cadr synapse) (* correction (- (elt context i) (cadr synapse)))))))))))
         ;; jamais deux sans trois : maintenant, on tend a synchroniser les gagnants...
         ;;SYNCHRO du ROSOM
       (when (not (zerop entrainement-rate))
	 (loop for i from 0 to (1- n)
	       do
	       (setf (cadr (nth i (input-context rosom)))
		     (+ (cadr (nth i (input-context rosom)))
			entrainement-rate)))
	 ;;SYNCHRO des neurones voisins du ROSOM
	 (loop for flat in flat-voisins for p from 0 to (1- (length flat-voisins))
	       do
	       (let ((correction
		      (* entrainement-rate
			 (exp (/ (- (expt (nth p distances) 2))
				 (expt (* 2 radius) 2))))))  ;;;  changer ici eventuellement dynamiquement en fonction de l erreur
		 (setf (cadr (nth flat (input-context rosom)))
		       (+ (cadr (nth flat (input-context rosom)))
			  (* correction (- (cadr (nth (car winner) (input-context rosom))) (cadr (nth flat (input-context rosom))))))))))
       ;; voila
       (setf (epoch rosom) (1+ (epoch rosom)))
       (when verbose (format t "~%epoch : ~S~%"  (epoch rosom)))
       ;; ligne de resume : seulement si VERBOSE (elle s'imprimait a chaque appel)
       (when verbose
       (let* ((wn (nth (car winner) w-som))
	      (winner-rep  (loop for i from 0 to (1- (length input))
				 collect
				 (cadr (nth i (net wn)))))
	      (max (apply #'max winner-rep)))
	 (format t "~2D : ~S~%"
		 (car winner)
		 (mapcar #'(lambda (x) (if (< x max) 0 1)) winner-rep))))
       (values rosom))))  ;; le rosom appris (= self), pour pouvoir le reinjecter dans une fonction

(defmethod edges ((self rosom))
  "Les arcs de SELF : ceux du SOM de contenu (source (:input j)) et ceux du
SOM de contexte, retagues (:context j) -- (net self) est
(content-neurones context-neurones), deux espaces de dimensions distincts
(l'entree d'un cote, l'etat de phase/frequence INPUT-CONTEXT de l'autre),
donc pas la meme source malgre le meme j."
  (destructuring-bind (content-neurons context-neurons) (net self)
    (nconc (mapcan #'edges content-neurons)
           (mapcan (lambda (n)
                     (mapcar (lambda (e) (cons (list :context (second (first e))) (rest e)))
                             (edges n)))
                   context-neurons))))
