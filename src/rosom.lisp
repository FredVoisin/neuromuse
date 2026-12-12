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
   (context-on :initform 1 :initarg :context-on :accessor context-on :type number)
   ;; Le modele (Dec. 2026) :
   ;;  :CIRM-2004 (defaut, inchange) -- le ROSOM ecrit au CIRM en 2004 ;
   ;;  :KAIPAINEN-2003 -- celui de Kaipainen & Ilmonen, "Period detection and
   ;;    representation by recurrent oscillatory self-organizing map",
   ;;    Neurocomputing 55 (3-4), 2003, p. 699-710, dont le code de 2004 est une
   ;;    transcription : meme code, avec la detection de periode (eq. 6), le
   ;;    contexte qui expire, l'entrainement de l'eq. 8 seul, et des distances
   ;;    bornees (slot TRANSFERT) (section "Le ROSOM de 2003" plus bas) ;
   ;;  :KAIPAINEN-1997 -- celui de Kaipainen, Papadopoulos & Karhu, MAICS-97,
   ;;    p. 35-40 (section "Le ROSOM de 1997" plus bas). Les slots qui suivent ne
   ;;    servent qu'a :KAIPAINEN-1997 ; les parametres entre parentheses sont ceux
   ;;    de l'article.
   (model :initform :cirm-2004 :initarg :model :accessor model)
   (transfert :initform :rms :initarg :transfert :accessor transfert
              :documentation "Pour :KAIPAINEN-2003, la distance de 1 - d : :RMS (defaut),
|v - w| / sqrt(dimension), dans [0, 1] puisque l'article borne P, V et S a ]0, 1[ ;
ou :HYNNA, TF1 de Hynna & Kaipainen, |v' - w'| / 2 sur des vecteurs ramenes a une
longueur de 1 (inutilisable sur une entree d'un seul canal : elle vaut toujours 1).")
   (poids-contexte :initform 0.5 :initarg :poids-contexte :accessor poids-contexte
                   :documentation "gamma : poids des etats reinjectes face a l'entree (50 %).")
   (drive :initform 1.0 :initarg :drive :accessor drive
          :documentation "epsilon : exposant de l'etat S dans le choix du gagnant, R S^epsilon.")
   (amplitude-etat :initform 2.0 :initarg :amplitude-etat :accessor amplitude-etat
                   :documentation "a : amplitude de l'oscillation de S (2).")
   (decroissance-etat :initform 4 :initarg :decroissance-etat :accessor decroissance-etat
                      :documentation "Q : profil de la remontee de S apres une victoire (4).")
   (tau-age :initform 0.0 :initarg :tau-age :accessor tau-age
            :documentation "tau : l'age du gagnant redescend a tau x AGE-OPTIMAL (0).")
   (age-optimal :initform 1.0 :initarg :age-optimal :accessor age-optimal
                :documentation "A_K : age de disponibilite optimale, en cycles (1).")
   (vitesse-cadence :initform 0.1 :initarg :vitesse-cadence :accessor vitesse-cadence
                    :documentation "eta : vitesse d'adaptation de la cadence (non donnee).")
   (inertie-erreur :initform 0.99 :initarg :inertie-erreur :accessor inertie-erreur
                   :documentation "Theta : lissage de l'erreur des gagnants (.99).")
   (normalisation :initform :somme :initarg :normalisation :accessor normalisation
                  :documentation "Normalisation de l'entree x et des etats S avant concatenation (l'article
dit seulement \"normalized\") : :SOMME (chaque partie divisee par sa somme : les deux
pesent autant dans la distance, a gamma pres), :MAX (divisee par son maximum),
NIL (x telle quelle, S divise par son maximum).")
   (bruit-poids :initform 0.0 :initarg :bruit-poids :accessor bruit-poids
                :documentation "v : bruit blanc dans [-v, v] ajoute aux poids a chaque pas.")
   (duree-cycle :initform 20 :initarg :duree-cycle :accessor duree-cycle
                :documentation "Duree initiale d'un cycle, en pas : INIT met la cadence a 1/DUREE-CYCLE.")
   ;; etat du modele de 1997, remis a zero par INIT
   (cadence :initform 0.05 :accessor cadence
            :documentation "T : vieillissement d'un pas, en cycles ; 1/T = duree du cycle en pas.")
   (ages :initform nil :accessor ages :documentation "A_j, en cycles.")
   (etats :initform nil :accessor etats :documentation "S_j au pas precedent (1 au depart).")
   (erreur-lissee :initform 1.0 :accessor erreur-lissee :documentation "e : erreur lissee des gagnants."))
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
   ;; copie avant les SETF en place ci-dessous : la topologie peut etre une
   ;; liste partagee (l'initform de SOM, ou une litterale passee par :TOPOLOGY)
   (setf (topology self) (copy-list (topology self)))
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
  (reinitialiser-rosom-1997 self)
  (values self))

(defun reinitialiser-rosom-1997 (self)
  "Etat initial du modele de 1997 : S_j = 1 partout (aucune cellule avantagee),
ages a AGE-OPTIMAL, cadence 1/DUREE-CYCLE, erreur lissee 1. Sans effet sur
:CIRM-2004, qui ne lit pas ces slots."
  (let ((k (cadr (topology self))))
    (setf (etats self) (make-list k :initial-element 1.0)
          (ages self) (make-list k :initial-element (float (age-optimal self)))
          (cadence self) (/ 1.0 (duree-cycle self))
          (erreur-lissee self) 1.0))
  self)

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

(defun conteur-2003 (winner rosom)
  "Compteurs et contexte du ROSOM de Kaipainen & Ilmonen 2003 (MODEL
:KAIPAINEN-2003). Meme representation que CONTEUR : (A Z S) par cellule, A
etant le nombre de pas depuis la derniere victoire tel que le verra le pas
suivant (1 pour le gagnant, A + 1 pour les autres). Le contexte est la phase
S = A(t)/Z, A(t) = A - 1 les pas ecoules a l'instant t (0 pour le gagnant, eq.
7), remise a 0 quand elle depasse 1 (\"expired anticipation\") -- et non bornee
a 1 comme dans CONTEUR."
  (setf (input-context rosom)
        (loop for n in (input-context rosom) for i from 0
              collect (let* ((a (if (= winner i) 1 (1+ (car n))))
                             (z (cadr n))
                             (s (/ (- a 1) z)))
                        (list a z (if (> s 1) 0 s))))))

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
;;;; Le ROSOM de 2003 (MODEL :KAIPAINEN-2003). Kaipainen & Ilmonen 2003, numeros
;;;; d'equations de l'article :
;;;;  (1) g_i = a_i^kappa b_i^lambda (1 - 1/A_i), a = 1 - |W - P|, b = 1 - |V - S(t-1)|
;;;;      kappa = CONTENT-ON, lambda = CONTEXT-ON
;;;;  (2) gagnant = max g_i
;;;;  (3-5) W et V tires vers P et S, taux alpha = LEARN-FACT, voisinage gaussien
;;;;  (6) Z_gagnant = A_gagnant : chaque victoire referme une periode
;;;;  (7) A_gagnant = 0
;;;;  (8) Z_i += beta q(i, gagnant) (Z_gagnant - Z_i), beta = ENTRAINEMENT-RATE
;;;;  contexte S_i = A_i/Z_i, remis a 0 quand il depasse 1 (CONTEUR-2003)
;;;; Le code de 2004 en est une transcription, a trois ecarts pres : pas d'eq. 6
;;;; (les periodes ne detectaient rien), S borne a 1 au lieu d'expirer (et 1/A
;;;; pour le gagnant), et toutes les periodes augmentees d'ENTRAINEMENT-RATE a
;;;; chaque pas, en plus de l'eq. 8. Choisi ici, l'article ne le disant pas : la
;;;; norme |.|. Prise telle quelle (comme en 2004), elle depasse 1 des que la
;;;; dimension grandit (le contexte a une composante par cellule) et la reponse
;;;; s'annule ; d'ou TRANSFERT : :RMS (defaut) |v - w|/sqrt(dim), dans [0, 1]
;;;; puisque l'article borne P, V, S a ]0, 1[ ; :HYNNA, TF1 de Hynna & Kaipainen
;;;; ("Activation-Based Recursive Self-Organizing Maps" : "essentially the same as
;;;; that used in the ROSOM model of [11], minus the oscillatory component"),
;;;; (1 - |v' - w'|/2) sur des vecteurs de longueur 1, poids appris vers l'entree
;;;; et le contexte normalises -- inutilisable sur un seul canal (toujours 1).
;;;; V est appris vers S(t-1), le contexte qui a servi a choisir le gagnant
;;;; (l'eq. 4 ecrit S(t)). Le voisinage est celui du code de 2004,
;;;; exp(-r^2/(2 RADIUS)^2), soit sigma = 2 RADIUS dans l'eq. 5.

(defun vecteur-unite (v)
  "V divise par sa norme euclidienne, en vecteur ; V nul reste nul."
  (let ((n (sqrt (reduce #'+ (map 'list (lambda (x) (* x x)) v)))))
    (map 'vector (lambda (x) (if (plusp n) (/ x n) x)) v)))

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
cellule tiree au hasard parmi toutes. Rend (values k reponse).
Pour :KAIPAINEN-2003, d = |v - w|/2 sur des vecteurs de longueur 1 (voir plus
haut) ; pour :KAIPAINEN-1997, voir ROSOM-1997-GAGNANT."
  (when (eq (model rosom) :kaipainen-1997)
    (multiple-value-bind (k score) (rosom-1997-gagnant rosom)
      (return-from rosom-gagnant (values k score))))
  (let* ((k2003 (eq (model rosom) :kaipainen-2003))
         (hynna (and k2003 (eq (transfert rosom) :hynna)))
         (input (if hynna (vecteur-unite (input rosom)) (input rosom)))
         (n (cadr (topology rosom)))
         (w-som (car (net rosom)))
         (w-rosom (cadr (net rosom)))
         (context (let ((c (coerce (loop for c in (input-context rosom) collect (third c)) 'vector)))
                    (if hynna (vecteur-unite c) c)))
         ;; :KAIPAINEN-2003 : |v - w| / sqrt(dim) (:RMS), ou |v' - w'|/2 sur des
         ;; vecteurs de longueur 1 (:HYNNA) ; :CIRM-2004 : |v - w|
         (dist (cond (hynna (lambda (w v) (/ (euclidian (vecteur-unite w) v) 2)))
                     (k2003 (lambda (w v) (/ (euclidian w v) (sqrt (max 1 (length v))))))
                     (t #'euclidian)))
         (temp-som (temp-som rosom))
         (temp-rosom (temp-rosom rosom))
         (content-on (content-on rosom))
         (context-on (context-on rosom))
         (winner '(-1 0))
         (dmin nil)
         (proches '()))
    (loop for k from 0 to (1- n)
          do (let* ((d (+ (funcall dist (contentn w-som k) input)
                          (- (/ temp-som 2) (rand temp-som))))
                    (content-response (max 0 (- 1 d)))
                    (context-response (max 0 (- 1 (+ (funcall dist (contentn w-rosom k) context)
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
  (when (eq (model self) :kaipainen-1997)
    (return-from learn (rosom-1997-learn self)))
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
    ;; :KAIPAINEN-2003 :HYNNA : les poids apprennent vers l'entree et le contexte normalises
    (when (and (eq (model rosom) :kaipainen-2003) (eq (transfert rosom) :hynna))
      (setf input (vecteur-unite input)
            context (vecteur-unite context)))
    (setf winner (multiple-value-list (rosom-gagnant rosom)))
       (if (eq (model rosom) :kaipainen-2003)
           ;; 2003, eq. 6 : la victoire referme une periode, Z_gagnant = A_gagnant ;
           ;; puis eq. 7 et le contexte qui expire (CONTEUR-2003)
           (let ((cw (nth (car winner) (input-context rosom))))
             (setf (cadr cw) (car cw))
             (conteur-2003 (car winner) rosom))
           (conteur (car winner) rosom))  ;;<---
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
	 ;; 2004 : toutes les periodes augmentent du taux a chaque pas -- absent de
	 ;; l'article de 2003 (eq. 8 : seulement les voisins, vers Z du gagnant)
	 (unless (eq (model rosom) :kaipainen-2003)
	 (loop for i from 0 to (1- n)
	       do
	       (setf (cadr (nth i (input-context rosom)))
		     (+ (cadr (nth i (input-context rosom)))
			entrainement-rate))))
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

;;;; ------------------------------------------------------------------
;;;; Le ROSOM de 1997 (MODEL :KAIPAINEN-1997)
;;;;
;;;; M. Kaipainen, P. Papadopoulos, P. Karhu, "Recurrent Oscillatory
;;;; Self-organizing Map: Learning and Entrainment to Multiple Periodicities",
;;;; MAICS-97 (AAAI), p. 35-40. Numeros d'equations de l'article.
;;;;
;;;; Une seule carte : son entree est U = (x, gamma S'), l'entree externe suivie
;;;; des etats S de toutes les cellules au pas precedent, normalises (divises par
;;;; leur maximum). Les poids de la cellule j sur x sont ceux du neurone j de la
;;;; carte de contenu, ses poids sur le contexte ceux du neurone j de la carte de
;;;; contexte : (net self) garde sa forme (contenu contexte).
;;;;  (2) d_j = (1/(I+k)) sum_i |W_ij - U_i|   (R = Q = 1 : Manhattan normalisee)
;;;;  (1) R_j = 1 - d_j                         (>= 0 si les entrees sont dans [0, 1])
;;;;  (3) gagnant : max_j R_j S_j^epsilon       (S du pas precedent)
;;;;  (4) S(A) = (1 + a (1/(1+|sin pi A|) - .75)/(1+A)) (1 - 1/(1+A)^Q) : maxima a
;;;;      chaque cycle (A entier), le premier plus marque, amortis ; S(0) = 0.
;;;;  (5-6) le gagnant reprend l'age tau A_K, les autres vieillissent de T
;;;;  (7-8) T <- T - eta (1 - e) dT, dT = T (A_gagnant(n-1) - A_K) R_gagnant : une
;;;;      seule cadence pour toute la carte ; un gagnant trop vieux la ralentit
;;;;      (cycle plus long), trop jeune l'accelere
;;;;      e <- Theta e + (1 - Theta) d_gagnant
;;;;  (9-10) W += beta Q(j) (U - W) + N, Q = exp(-(D/sigma)^2), D distance sur la
;;;;      grille, N uniforme dans [-v, v]. L'article imprime (W - U) : coquille,
;;;;      les poids s'eloigneraient de l'entree. beta et sigma suivent l'erreur
;;;;      (beta "a 5 % de l'erreur") : ici beta = LEARN-FACT x e, sigma = RADIUS x e.
;;;; Ce que l'article ne donne pas, choisi ici : la normalisation de x et de S
;;;; (slot NORMALISATION, :SOMME par defaut : gamma est alors un vrai equilibre ;
;;;; divisees par leur maximum, les k etats pesaient k/I fois plus que l'entree),
;;;; la borne de la cadence (]0, 1]), eta (VITESSE-CADENCE, 0.1), l'age initial (A_K : la premiere
;;;; victoire ne change pas la cadence), e initial (1), sigma(e) et beta(e)
;;;; lineaires. Sans reponse positive, la cellule la plus proche (R maximal),
;;;; comme pour :CIRM-2004. Reconnaissance sans apprentissage : LEARN-FACT et
;;;; VITESSE-CADENCE a 0 (ages et etats avancent toujours).
;;;; Entrainement (doc/rosom-et-rsom.md, section 5) : sans bruit, la cadence se
;;;; fige des que le cycle est un nombre entier de pas (chaque gagnant a alors
;;;; exactement l'age A_K, et dT = 0) ; avec BRUIT-POIDS 0.01, l'experience de la
;;;; figure 4 (36 cellules, 23 points) finit a des cycles de 22 a 29. La suite
;;;; des gagnants a une periode de 1/T + 1 pas (eq. 3, 5, 6).

(defun etat-rosom-1997 (age a q)
  "S(A), equation (4) de Kaipainen et al. 1997."
  (max 0.0 (* (+ 1 (* a (/ (- (/ 1 (+ 1 (abs (sin (* (coerce pi 'single-float) age))))) 0.75)
                           (+ 1 age))))
              (- 1 (/ 1 (expt (+ 1 age) q))))))

(defun normaliser-rosom-1997 (v mode)
  "V (une sequence de nombres >= 0) normalisee selon MODE (:SOMME, :MAX, NIL)."
  (let ((m (case mode
             (:somme (reduce #'+ v))
             ((:max nil) (reduce #'max v)))))
    (map 'list (lambda (x) (if (plusp m) (/ x m) x)) v)))

(defun rosom-1997-entree (self)
  "U = (x', gamma S'), en vecteur (normalisation : slot NORMALISATION)."
  (let ((mode (normalisation self))
        (g (poids-contexte self)))
    (concatenate 'vector
                 (if mode (normaliser-rosom-1997 (input self) mode) (input self))
                 (mapcar (lambda (s) (* g s)) (normaliser-rosom-1997 (etats self) mode)))))

(defun rosom-1997-distances (self u)
  "d_j, equation (2) (Manhattan divisee par la dimension), pour chaque cellule."
  (let ((dim (length u)) (i (length (input self))))
    (loop for c in (car (net self)) for x in (cadr (net self))
          collect (/ (+ (loop for syn in (net c) for k from 0
                              sum (abs (- (cadr syn) (aref u k))))
                        (loop for syn in (net x) for k from i
                              sum (abs (- (cadr syn) (aref u k)))))
                     dim))))

(defun rosom-1997-gagnant (self &optional (u (rosom-1997-entree self)))
  "Gagnant de l'equation (3) : (values k R_k S_k^epsilon d), sans rien modifier.
Sans score positif, la cellule de R maximal (au hasard entre ex aequo exacts)."
  (let* ((ds (rosom-1997-distances self u))
         (eps (drive self))
         (best -1) (score 0) (proches '()) (dmin nil))
    (loop for d in ds for s in (etats self) for k from 0
          do (let ((sc (* (max 0 (- 1 d)) (expt s eps))))
               (when (> sc score) (setf best k score sc))
               (cond ((or (null dmin) (< d dmin)) (setf dmin d proches (list k)))
                     ((= d dmin) (push k proches)))))
    (when (minusp best)
      (setf best (if (rest proches)
                     (nth (random (length proches)) (reverse proches))
                     (first proches))
            score 0))
    (values best score (nth best ds))))

(defun rosom-1997-learn (self)
  "Un pas du ROSOM de 1997 : reconnaissance, entrainement de la cadence, ages et
etats, poids. Range le gagnant dans WINNER ; rend SELF."
  (check-shape self :input (input self))
  (let* ((u (rosom-1997-entree self))
         (n (cadr (topology self))))
    (multiple-value-bind (g score d) (rosom-1997-gagnant self u)
      (declare (ignore score))
      (let* ((r (- 1 d))
             (theta (inertie-erreur self))
             (e (setf (erreur-lissee self) (+ (* theta (erreur-lissee self)) (* (- 1 theta) d))))
             (t-avant (cadence self))
             (a-k (age-optimal self))
             (dt (* t-avant (- (nth g (ages self)) a-k) r)))
        ;; (7-8) cadence, bornee a ]0, 1] : un cycle d'au moins un pas (un ETA trop
        ;; grand la faisait changer de signe)
        (setf (cadence self) (min 1.0 (max 1e-4 (- t-avant (* (vitesse-cadence self) (- 1 e) dt)))))
        ;; (5-6) ages, puis etats
        (setf (ages self) (loop for a in (ages self) for k from 0
                                collect (if (= k g) (* (tau-age self) a-k) (+ a (cadence self))))
              (etats self) (mapcar (lambda (a) (etat-rosom-1997 a (amplitude-etat self)
                                                                (decroissance-etat self)))
                                   (ages self)))
        ;; (9-10) poids
        (let ((beta (* (learn-fact self) e))
              (sigma (* (radius self) e))
              (v (bruit-poids self))
              (pos-g (2d g n)))
          (when (or (plusp beta) (plusp v))
            (loop for c in (car (net self)) for x in (cadr (net self)) for k from 0
                  do (let ((q (if (plusp sigma)
                                  (exp (- (expt (/ (euclidian (2d k n) pos-g) sigma) 2)))
                                  (if (= k g) 1.0 0.0))))
                       (loop for syn in (append (net c) (net x)) for i from 0
                             do (incf (cadr syn) (+ (* beta q (- (aref u i) (cadr syn)))
                                                    (if (plusp v) (- (random (* 2 v)) v) 0))))))))
        (setf (winner self) g)
        (incf (epoch self))
        (when (verbose self)
          (format t "~&gagnant ~D  d ~,3F  e ~,3F  cycle ~,2F pas~%" g d e (/ 1 (cadence self))))
        self))))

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
