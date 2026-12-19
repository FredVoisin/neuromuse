;; MLP et recurrent MLP

(in-package :neuromuse)

;(format t "mlp.Lisp ...~%")

;; Multi Layered Perceptron

(defclass MLP (ann)
  ((name :initform 'mlp
	 :initarg :name
	 :reader name
	 :accessor name
	 :type symbol)
   (couches-cachees :initform nil :accessor couches-cachees :type list
                    :documentation "Les activations des couches cachees au dernier pas (RUN-MLP ou
LEARN), la premiere couche en tete ; lues par COUCHES-INFO (info.lisp). Sans
initarg : SAVE ne l'ecrit pas.")
   (in-size :initform 2
	    :initarg :in-size
	    :reader in-size
	    :accessor in-size
	    :type integer)
   (out-size :initform 1
	     :initarg :out-size
	     :reader out-size
	     :accessor out-size
	     :type integer)
   (hidden-size :initform '(2)
		:initarg :hidden-size
		:reader hidden-size
		:accessor hidden-size
		:type list)
   (previous :initform '()
	     :initarg :previous
	     :reader previous
	     :accessor previous
	     :type list)
   (goal :initform '()
	     :initarg :goal
	     :reader goal
	     :accessor goal
	     :type list)
   (slope :initform 1.0
	  :initarg :slope
	  :reader slope
	  :accessor slope
	  :type float
	  :documentation "Pente des couches cachees (HIDDEN-FUN), et de la sortie si OUT-SLOPE est NIL.
Elle divise dans LOGISTIC (sigma((x - thresh)/slope)) mais multiplie dans RELU,
SOFTPLUS et LINEAR.")
   (out-slope :initform nil
	  :initarg :out-slope
	  :accessor out-slope
	  :documentation "Pente de la sortie (OUT-FUN) ; NIL : celle des couches cachees, SLOPE,
comme avant dec. 2026. A donner des que l'on regle SLOPE (main, OSC, GP) sur un
reseau dont les couches cachees et la sortie n'ont pas la meme fonction : avec
des couches cachees RELU et une sortie LOGISTIC, une seule pente multiplie les
unes et divise l'autre (leurs effets s'annulent pour une couche cachee).")
   (biais :initform nil
	  :initarg :biais
	  :accessor biais
	  :documentation "Biais des cellules cachees : NIL (defaut), pas de biais, comme depuis 1999 ;
T, un biais par cellule cachee, nul au depart (cree au premier LEARN ou RUN-MLP) ;
ou une liste par couche cachee, un nombre par cellule. Ajoute a la somme ponderee
avant HIDDEN-FUN, appris comme un poids d'entree constante 1. Range a part, pas
dans une colonne des matrices de NET : la forme de NET ne change pas.")
   (hidden-fun :initform #'logistic
	  :initarg :hidden-fun
	  :reader hidden-fun
	  :accessor hidden-fun
	  :type function)
   (out-fun :initform #'logistic
	  :initarg :out-fun
	  :reader out-fun
	  :accessor out-fun
	  :type function)
   (threshold :initform .001
	  :initarg :threshold
	  :reader threshold
	  :accessor threshold
	  :type float)
   (stop :initform 1000
	  :initarg :stop
	  :reader stop
	  :accessor stop
	  :type integer))
  (:documentation "MLP"))

(defmethod print-object ((object MLP) stream)
  (format stream
          "<mlp ~S: ~D input~:P, ~D hidden layer~:P, ~D output~:P>"
          (string (name object))
	  (in-size object)
          (length (hidden-size object))
          (out-size object) )
  (values))

;; defini la structure du net = hierarchie ascendante:
; (liste Hidden-j -> Input-i), ..., (list Out-k -> Hidden-j)
(defun init-mlp-net (in-size out-size &rest hidden-sizes)
  "initialisation random du reseau d'un MLP."
  (let ((hidden (list)))
    (dotimes (h (1+ (length hidden-sizes)))
      (setf hidden
	    (append hidden
		    (list (cond ((zerop h)
				 (make-listarray (car hidden-sizes) in-size))
				((= h (length hidden-sizes))
				 (make-listarray out-size (car (last hidden-sizes))))
				(t
				 (make-listarray (nth h hidden-sizes) (nth (1- h)  hidden-sizes)))))) ))
    (dolist (h hidden)
      (dotimes (i (length h))
	(dotimes (j (length (car h)))
	  (setf (nth j (nth i h)) (- (random 1.0) .5)))))
    (values hidden)))

(defun pente-sortie (mlp)
  "La pente de la sortie de MLP : OUT-SLOPE, ou SLOPE si elle est NIL."
  (or (out-slope mlp) (slope mlp)))

(defun biais-mlp (mlp)
  "Les biais des couches cachees de MLP (une liste par couche), ou NIL ; si
le slot BIAIS vaut T, les cree nuls."
  (when (eq (biais mlp) t)
    (setf (biais mlp) (mapcar #'(lambda (n) (make-list n :initial-element 0.0)) (hidden-size mlp))))
  (biais mlp))

(defun ajouter-biais (sommes biais)
  "SOMMES plus BIAIS, composante par composante ; SOMMES si BIAIS est NIL."
  (if biais (mapcar #'+ sommes biais) sommes))

(defun corriger-biais (biais signal n radius)
  "BIAIS corriges par le signal d'erreur SIGNAL, au taux N : le poids d'une
entree constante 1, par ACCUMULATE-WEIGHTS (donc RADIUS aussi)."
  (mapcar #'car (accumulate-weights (mapcar #'list biais) (list signal) (list (list 1.0)) n :radius radius)))

(eval-when (:compile-toplevel :load-toplevel :execute)
  (defun separer-tailles-options (hid)
    "Les tailles des couches cachees de HID (ce qui precede le premier
mot-cle), puis les options (le reste), pour MAKE-MLP et MAKE-RMLP."
    (let ((k (position-if #'keywordp hid)))
      (values (subseq hid 0 k) (when k (subseq hid k)))))

  (defun forme-fonction (f)
    "La forme qui designe la fonction F, ecrite RELU, 'RELU ou #'RELU."
    (cond ((symbolp f) `(function ,f))
          ((and (consp f) (eq (car f) 'quote)) `(function ,(second f)))
          (t f)))

  (defun initargs-fonctions (options)
    "Les initargs tires des OPTIONS de MAKE-MLP / MAKE-RMLP : :HIDDEN-FUN et
:OUT-FUN (une fonction, ecrite RELU, 'RELU ou #'RELU), :SLOPE et :BIAIS (des
valeurs, evaluees)."
    (loop for (cle valeur) on options by #'cddr
          unless (member cle '(:hidden-fun :out-fun :slope :biais))
            do (error "make-mlp : option inconnue ~S (attendues : :hidden-fun, :out-fun, :slope, :biais)." cle)
          append (list cle (if (member cle '(:hidden-fun :out-fun)) (forme-fonction valeur) valeur)))))

(defmacro make-MLP (name in out &rest hid-et-options)
  "Un mlp NAME a IN entrees, OUT sorties et des couches cachees de tailles
donnees, puis, en option :
  :HIDDEN-FUN, :OUT-FUN  les fonctions de transfert des couches cachees et de la
                         sortie (LOGISTIC par defaut), ecrites RELU, 'RELU ou #'RELU ;
  :SLOPE                 la pente (1.0 par defaut, quelle que soit la fonction) ;
  :BIAIS                 T pour un biais par cellule cachee (nul au depart), ou
                         une liste par couche cachee ; NIL par defaut.
  (make-MLP xor 2 1 3)
  (make-MLP net 3 1 8 8 :hidden-fun relu :out-fun logistic :slope 0.5 :biais t)
OUT-SLOPE vaut NIL, la sortie suit alors SLOPE ; elle se regle par SETF."
  ;; expands to CODE that builds the instance at load/run time (not a
  ;; literal instance spliced into the expansion) so this works both
  ;; interpreted at the REPL and under compile-file/ASDF.
  (multiple-value-bind (hid options) (separer-tailles-options hid-et-options)
  (cond ((not (boundp name))
         `(defvar ,name
            (make-instance 'mlp
              :name ',name
              :in-size ,in
              :hidden-size ',hid
              :out-size ,out
              :last-error 1000
              :net (apply #'init-mlp-net (append (list ,in ,out) ',hid))
              ,@(initargs-fonctions options)
              :creation-date (get-universal-time))))
        ((ann-p (symbol-value name))
         (warning-msg (format nil "~S already exists ! ~S"
                          name
                          (type-of (symbol-value name))
                          )))
        (t
         `(setf ,name
            (make-instance 'mlp
              :name ',name
              :in-size ,in
              :hidden-size ',hid
              :out-size ,out
              :last-error 1000
              :net (apply #'init-mlp-net (append (list ,in ,out) ',hid))
              ,@(initargs-fonctions options)
              :creation-date (get-universal-time)))))))


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; backpropagation

(defun output-signal-error (theorical-output actual-output)
  (assert (= (length theorical-output) (length actual-output)))
  (multiply-2-vectors
   (substract-2-vectors
    (make-list (length actual-output) :initial-element 1.0)
    actual-output)
   (multiply-2-vectors
    (substract-2-vectors theorical-output actual-output)
    actual-output)))

;; HIDDEN-SIGNAL-ERROR a demenage dans maths.lisp (pure, generique, aucune
;; dependance au reste de mlp.lisp -- cf. la note au-dessus de sa nouvelle
;; definition) ; LEARN de mlp/rmlp continue de l'appeler sous le meme nom.

(defun hidden-error-estimation (error-retropopagation)
  (let ((f '()))
    (dotimes (i (length (car error-retropopagation)) (reverse f))
      (let ((temp 0))
        (dotimes (j (length error-retropopagation) (push temp f))
          (setf temp (+ temp (nth i (nth j error-retropopagation)))))))))

(defun update-hidden-weights (hidden-layer input hidden-signal-error n &key (radius 0))
  "Correction du pas de retropropagation pour HIDDEN-LAYER, pour UN stimulus --
enveloppe fine autour d'ACCUMULATE-WEIGHTS (maths.lisp), sa generalisation a
une sequence de stimuli (cf. fred/transformer.lisp) ; (list x) ramene une
sequence a un seul element. RADIUS > 0 (defaut 0, sans effet) repartit en
plus la correction sur les neurones voisins d'indice dans la couche
(DIFFUSE-ROWS, meme falloff gaussien que le voisinage d'un SOM) --
experimental, cf. fred/lambda-calcul-neuromuse.md."
  (accumulate-weights hidden-layer (list hidden-signal-error) (list input) n :radius radius))

(defun update-output-weights (output-layer hidden-answer output-signal-error n &key (radius 0))
  "Comme UPDATE-HIDDEN-WEIGHTS, pour OUTPUT-LAYER."
  (accumulate-weights output-layer (list output-signal-error) (list hidden-answer) n :radius radius))

(defun error-retropropagation (output-layer output-signal-error)
  (let ((dd (make-listarray (length output-layer) (length (car output-layer)))))
    (dotimes (i (length output-layer))
      (dotimes (j (length (car output-layer)))
        (setf (nth j (nth i dd)) (elt output-signal-error i))))
    (hadamar-product output-layer dd)))

(defmethod check-shape ((self mlp) &key input goal)
  "Vaut aussi pour RMLP (herite sans methode propre) : (input self)/(goal
self) restent de taille IN-SIZE/OUT-SIZE pour les deux (le contexte
recurrent de RMLP est concatene a part, dans LEARN/RUN-MLP, jamais par
l'appelant)."
  (when input
    (assert (= (length input) (in-size self)) ()
            "~S attend une entree de longueur ~D, recue ~D."
            self (in-size self) (length input)))
  (when goal
    (assert (= (length goal) (out-size self)) ()
            "~S attend un but de longueur ~D, recu ~D."
            self (out-size self) (length goal)))
  self)

(defmethod learn ((mlp mlp))
  (let ((goal (goal mlp))
	(net (temperature mlp (* (learn-fact mlp) (temperature mlp))))
	(input (input mlp))
	(learn (learn-fact mlp))
	(radius (radius mlp))
	(hidden-func (hidden-fun mlp))
	(out-func (out-fun mlp))
	(thresh (threshold mlp))
	(hidden-answer-cell (list))
	(slope (slope mlp))
	(biais (biais-mlp mlp))
	output-answer-cell
	out-signal-error
	(hidden-signal-error (list))
	(hidden-sums (list))   ; sommes ponderees, pour la derivee exacte
	output-sums
	(e 10000))
    (check-shape mlp :input input :goal goal)
    (dotimes (down (- (length (net mlp)) 1))  ;; 1- activation = top->down
      ;; chaque couche lit la precedente, (car hidden-answer-cell) : l'ancien
      ;; (nth (1- down) ...) lisait, des la 3e couche cachee, une couche plus haute
      (let ((s (ajouter-biais (matrix-vector (nth down net) (if (zerop down) input (car hidden-answer-cell)))
                              (nth down biais))))
	(push s hidden-sums)
	(push (funcall hidden-func s :thresh thresh :slope slope) hidden-answer-cell)))
    (setf output-sums (matrix-vector (car (last net)) (car hidden-answer-cell))
	  output-answer-cell (funcall out-func output-sums :slope (pente-sortie mlp) :thresh thresh)
	  ;; signal d'erreur de sortie, selon OUT-FUN (TRANSFER-SIGNAL-ERROR,
	  ;; maths.lisp) -- OUTPUT-SIGNAL-ERROR (plus bas, inchangee) supposait
	  ;; toujours une derivee logistique, quel que soit OUT-FUN
	  out-signal-error (transfer-signal-error out-func output-answer-cell
						  (substract-2-vectors goal output-answer-cell)
						  :sommes output-sums :thresh thresh :slope (pente-sortie mlp)))
    (setf (output mlp) output-answer-cell)
    (dotimes (up (length hidden-answer-cell))  ;; 2- signal error = bottom->up
      (if (zerop up)
	  (push (transfer-signal-error hidden-func (car hidden-answer-cell)
				       (retropropagate-signal (car (last net)) out-signal-error)
				       :sommes (car hidden-sums) :thresh thresh :slope slope)
		hidden-signal-error)
	  (push (transfer-signal-error hidden-func (nth up hidden-answer-cell)
				       (retropropagate-signal (nth (- (length net) up 1) net)
							      (car hidden-signal-error))
				       :sommes (nth up hidden-sums) :thresh thresh :slope slope)
		hidden-signal-error)))
    (setf hidden-answer-cell (reverse hidden-answer-cell)
          (couches-cachees mlp) hidden-answer-cell)
    (dotimes (down (length hidden-signal-error))  ;;3- update = top->down
      (if (zerop down)
	  (setf (car (net mlp)) (update-hidden-weights (car net) input
						       (car hidden-signal-error)
						       learn :radius radius))
	  (setf (nth down (net mlp)) (update-hidden-weights (nth down net)
							    (nth (- down 1) hidden-answer-cell)
							    (nth down hidden-signal-error)
							    learn :radius radius))))
    (when biais
      (setf (biais mlp) (loop for b in biais
                              for d in hidden-signal-error
                              collect (corriger-biais b d learn radius))))
    (setf (car (last (net mlp))) (update-output-weights (car (last net))
							(car (last hidden-answer-cell))
							out-signal-error
							learn :radius radius)
	  e (check-error output-answer-cell goal thresh))
    (setf (current-error mlp) e)  ;; l'erreur du pas, homogeneite : learn ne renvoie que mlp
    (values mlp)))

(defmethod run-mlp ((mlp mlp) &key in)  ;in pour method rmlp...
    (let ((hidden-answer-cell (list))
	  (biais (biais-mlp mlp))
	  (net (temperature mlp (temperature mlp))))
     (check-shape mlp :input (or in (input mlp)))
     (dotimes (w (- (length net) 1))
       (if (zerop w)
         ;; meme pente que la sortie et que LEARN (les couches cachees
         ;; l'ignoraient : SLOPE ne changeait que la couche de sortie)
         (push (funcall (hidden-fun mlp) (ajouter-biais (matrix-vector (car net) (if in in (input mlp)))
                                                        (first biais))
                        :slope (slope mlp))
	       hidden-answer-cell)
         (push (funcall (hidden-fun mlp) (ajouter-biais (matrix-vector (nth w net) (car hidden-answer-cell))
                                                        (nth w biais))
                        :slope (slope mlp))
               hidden-answer-cell)))
     (setf (output mlp)
	   (funcall (out-fun mlp)
		    (matrix-vector (car (last net)) (car hidden-answer-cell))
		    :slope (pente-sortie mlp)
		    :noise (noise mlp)
		    :thresh 0))
     (setf (couches-cachees mlp) (reverse hidden-answer-cell))
     (values (output mlp))))

(defmethod activation ((ann mlp) &key (neuron nil))
  (declare (ignore neuron))
  (run-mlp ann :in (input ann)))

(defmethod clear ((self mlp) )
   (setf (previous self) (net self)
         (net self) (apply #'init-mlp-net (append (list (in-size self)
							(out-size self))
						  (hidden-size self)))
         (epoch self) 0
         (last-stop self) '(0 nil)
         (current-error self) 1000
         (last-error self) 1000
         (history self) '()
         (creation-date self) (GET-UNIVERSAL-TIME)
         (modification-date self) '())
   (when (biais self) (setf (biais self) t))   ; biais remis a zero
   (format t "~%MLP ~S cleared.~%" (name self))
   self)

;; SAVE for mlp moved to src/read-write.lisp, alongside its NEURON/LIST/T
;; counterparts and STRUCTURE-SLOT-NAMES (its one helper).

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Recurrent MLP : Elman, Jordan, ou les deux (doc/mlp-recurrents.md)

(defclass rMLP (mlp)
  ((recurrent-layer
    :initform 0
    :initarg :recurrent-layer
    :reader recurrent-layer
    :accessor recurrent-layer
    :type (or integer symbol list)
    :documentation "Ce qui est recopie dans le contexte, ajoute a l'entree du pas
suivant : l'indice d'une couche cachee (0 = la premiere ; Elman 1990), :SORTIE
(la sortie du reseau ; Jordan 1986), ou une liste des deux, p. ex. (0 :SORTIE)
(Elman + Jordan). Contexte = les couches cachees designees dans l'ordre des
couches, puis la sortie, mises bout a bout.")
   (recurrent-layer-activation
    :initform nil
    :initarg :recurrent-layer-activation
    :reader recurrent-layer-activation
    :accessor recurrent-layer-activation
    :type list
    :documentation "Le contexte qui entrera au pas suivant.")
   (amortissement
    :initform 0
    :initarg :amortissement
    :accessor amortissement
    :documentation "mu : contexte <- mu . contexte + (1 - mu) . activation recopiee.
0 (defaut) : simple copie, comme toujours ; vaut pour Elman et pour Jordan.")
   (forcage
    :initform nil
    :initarg :forcage
    :accessor forcage
    :documentation "Vrai : a l'apprentissage (LEARN), la part :SORTIE du contexte
recoit la cible GOAL plutot que la sortie calculee (teacher forcing, Williams et
Zipser 1989) ; au jeu (RUN-MLP), toujours la sortie. Sans effet sur Elman.")
   (bruit-forcage
    :initform 0
    :initarg :bruit-forcage
    :accessor bruit-forcage
    :documentation "Ecart-type d'un bruit gaussien ajoute a la cible forcee, pour
que le reseau ne se contente pas de recopier son contexte.")
   (contexte-utilise
    :initform nil
    :accessor contexte-utilise
    :documentation "Le contexte qu'a utilise le dernier LEARN (pour RUN-MLP sur le meme pas).")
   (meme-pas
    :initform nil
    :accessor meme-pas
    :documentation "Vrai apres LEARN, jusqu'a une nouvelle entree (SETF INPUT) ou un
RUN-MLP : ce RUN-MLP recalcule alors le pas de LEARN, avec son contexte, sans
avancer la memoire."))
  (:documentation "Recurrent Multi-Layer Perceptron : Elman (une ou plusieurs
couches cachees reinjectees), Jordan (la sortie reinjectee, :SORTIE), ou les
deux ; contexte amorti en option (AMORTISSEMENT), forcage par la cible a
l'apprentissage en option (FORCAGE). Retropropagation sur un pas (pas de BPTT).
Cf. doc/mlp-recurrents.md."))

(defun rmlp-taille-memoire (recurrent-layer hidden &optional (out 0))
  "Taille du contexte d'un rmlp : la somme des tailles de ce que designe
RECURRENT-LAYER (un indice de couche cachee de HIDDEN, :SORTIE pour les OUT
sorties, ou une liste des deux)."
  (reduce #'+ (mapcar (lambda (r) (if (eq r :sortie) out (nth r hidden)))
                      (if (listp recurrent-layer) recurrent-layer (list recurrent-layer)))))

(defun sortie-recurrente-p (mlp)
  "Vrai si la sortie de MLP est reinjectee (Jordan)."
  (let ((r (recurrent-layer mlp)))
    (if (listp r) (member :sortie r) (eq r :sortie))))

(defun tirage-normal ()
  "Un tirage de N(0, 1) (Box-Muller)."
  (* (sqrt (* -2 (log (- 1.0 (random 1.0))))) (cos (* 2 pi (random 1.0)))))

(defun rmlp-nouveau-contexte (mlp caches sortie &optional cible)
  "Le contexte du pas suivant de MLP : CACHES (les activations des couches
cachees reinjectees, bout a bout) puis, si la sortie est reinjectee, SORTIE --
ou CIBLE, si elle est donnee et FORCAGE vrai (bruitee de BRUIT-FORCAGE) --,
amorti par AMORTISSEMENT. NIL si rien n'est reinjecte."
  (let* ((jordan (when (sortie-recurrente-p mlp)
                   (if (and cible (forcage mlp))
                       (let ((b (bruit-forcage mlp)))
                         (if (plusp b)
                             (mapcar (lambda (g) (+ g (* b (tirage-normal)))) (coerce cible 'list))
                             (coerce cible 'list)))
                       sortie)))
         (a (append caches jordan))
         (mu (amortissement mlp))
         (c (recurrent-layer-activation mlp)))
    (cond ((null a) nil)
          ((or (zerop mu) (/= (length c) (length a))) a)
          (t (mapcar (lambda (ci ai) (+ (* mu ci) (* (- 1 mu) ai))) c a)))))

(defmethod (setf input) :after (valeur (self rmlp))
  "Une nouvelle entree commence un nouveau pas (cf. MEME-PAS)."
  (declare (ignore valeur))
  (setf (meme-pas self) nil))

(defmacro make-rMLP (name in out recurrent-layer &rest hid-et-options) ;; h0 =0
  "Un rmlp NAME a IN entrees, OUT sorties et des couches cachees de tailles
HID. RECURRENT-LAYER : l'indice de la couche cachee reinjectee (0 = la
premiere ; Elman), :SORTIE (Jordan), ou une liste, ecrite telle quelle ou
citee :
  (make-rMLP r 4 2 0 12)            ; Elman : une couche de 12, reinjectee
  (make-rMLP r 4 2 (0 1) 12 12)     ; deux couches, toutes deux reinjectees
  (make-rMLP r 4 2 :sortie 12)      ; Jordan : la sortie reinjectee
  (make-rMLP r 4 2 (0 :sortie) 12)  ; Elman + Jordan
Apres les tailles, les memes options que MAKE-MLP (:HIDDEN-FUN, :OUT-FUN,
:SLOPE, :BIAIS) :
  (make-rMLP r 4 2 0 12 :hidden-fun relu :out-fun logistic :biais t)
AMORTISSEMENT, FORCAGE et BRUIT-FORCAGE se reglent ensuite par SETF."
  ;; see make-MLP: expands to CODE that builds the instance at load/run
  ;; time, rather than splicing a literal instance into the expansion.
  (multiple-value-bind (hid options) (separer-tailles-options hid-et-options)
  (let ((r (if (and (consp recurrent-layer) (not (eq (car recurrent-layer) 'quote)))
               `',recurrent-layer
               recurrent-layer)))
    (flet ((construire ()
             `(make-instance 'rmlp
                :name ',name
                :in-size ,in
                :hidden-size ',hid
                :out-size ,out
                :recurrent-layer ,r
                :recurrent-layer-activation (make-list (rmlp-taille-memoire ,r ',hid ,out) :initial-element 0)
                :net (apply #'init-mlp-net (append (list (+ ,in (rmlp-taille-memoire ,r ',hid ,out)) ,out) ',hid))
                ,@(initargs-fonctions options)
                :creation-date (get-universal-time))))
      (cond ((not (boundp name))
             `(defvar ,name ,(construire)))
            ((ann-p (symbol-value name))
             (warning-msg (format nil "~S already exists! ~S"
                                  name
                                  (type-of (symbol-value name))
                                  name)))
            (t
             `(setf ,name ,(construire))))))))

(defun couche-recurrente-p (mlp couche)
  "Vrai si l'activation de la couche cachee COUCHE de MLP est reinjectee
(RECURRENT-LAYER entier ou liste)."
  (let ((r (recurrent-layer mlp)))
    (if (listp r) (member couche r) (eql couche r))))

(defmethod learn ((mlp rmlp))
  (let* ((goal (goal mlp))
	(contexte (recurrent-layer-activation mlp))
	(input (append (input mlp) contexte))
	(net (temperature mlp (* (learn-fact mlp) (temperature mlp))))
	(learn (learn-fact mlp))
	(radius (radius mlp))
	(hidden-func (hidden-fun mlp))
	(out-func (out-fun mlp))
	(thresh (threshold mlp))
	(hidden-answer-cell (list))
	(slope (slope mlp))
	(biais (biais-mlp mlp))
	output-answer-cell
	out-signal-error
	(hidden-signal-error (list))
	(memoire '())
	(hidden-sums (list))   ; sommes ponderees, pour la derivee exacte
	output-sums
	(e 10000))
    (declare (ignorable contexte))
    (check-shape mlp :input (input mlp) :goal goal)
    (dotimes (down (- (length net) 1))  ;; 1- activation = top->down
      (let ((s (ajouter-biais (matrix-vector (nth down net) (if (zerop down) input (car hidden-answer-cell)))
                              (nth down biais))))
	(push s hidden-sums)
	(push (funcall hidden-func s :thresh thresh :slope slope) hidden-answer-cell))
      (when (couche-recurrente-p mlp down)
	(push (car hidden-answer-cell) memoire)))
    (setf output-sums (matrix-vector (car (last net)) (car hidden-answer-cell))
	  output-answer-cell (funcall out-func output-sums :slope (pente-sortie mlp) :thresh thresh)
	  out-signal-error (transfer-signal-error out-func output-answer-cell
						  (substract-2-vectors goal output-answer-cell)
						  :sommes output-sums :thresh thresh :slope (pente-sortie mlp)))
    (setf (output mlp) output-answer-cell)
    ;; le contexte du pas suivant (couches cachees, puis sortie ou cible) ; celui
    ;; de ce pas est garde pour un RUN-MLP sur le meme pas
    (let ((nouveau (rmlp-nouveau-contexte mlp (apply #'append (reverse memoire)) output-answer-cell goal)))
      (when nouveau
        (setf (contexte-utilise mlp) contexte
              (recurrent-layer-activation mlp) nouveau
              (meme-pas mlp) t)))
    (dotimes (up (length hidden-answer-cell))  ;; 2- signal error = bottom->up
      (if (zerop up)
	  (push (transfer-signal-error hidden-func (car hidden-answer-cell)
				       (retropropagate-signal (car (last net)) out-signal-error)
				       :sommes (car hidden-sums) :thresh thresh :slope slope)
		hidden-signal-error)
	  (push (transfer-signal-error hidden-func (nth up hidden-answer-cell)
				       (retropropagate-signal (nth (- (length net) up 1) net)
							      (car hidden-signal-error))
				       :sommes (nth up hidden-sums) :thresh thresh :slope slope)
		hidden-signal-error)))
    (setf hidden-answer-cell (reverse hidden-answer-cell)
          (couches-cachees mlp) hidden-answer-cell)
    (dotimes (down (length hidden-signal-error))  ;;3- update = top->down
      (if (zerop down)
	  (setf (car (net mlp)) (update-hidden-weights (car net) input
						       (car hidden-signal-error)
						       learn :radius radius))
	  (setf (nth down (net mlp)) (update-hidden-weights (nth down net)
							    (nth (- down 1) hidden-answer-cell)
							    (nth down hidden-signal-error)
							    learn :radius radius))))
    (when biais
      (setf (biais mlp) (loop for b in biais
                              for d in hidden-signal-error
                              collect (corriger-biais b d learn radius))))
    (setf (car (last (net mlp))) (update-output-weights (car (last net))
							(car (last hidden-answer-cell))
							out-signal-error
							learn :radius radius)
	  e (check-error output-answer-cell goal thresh))
    (setf (current-error mlp) e)  ;; l'erreur du pas, homogeneite : learn ne renvoie que mlp
    (values mlp)))

(defmethod edges ((self mlp))
  "Les arcs de SELF : (net self) est une liste de matrices, une par
transition de couche ; dans chacune, (nth j (nth i matrice)) est le poids
de la source j (couche precedente) vers la cible i (couche suivante), meme
convention que MULTIPLY-MATRIX-AND-VECTOR. Noeuds identifies par
(COUCHE INDICE), couche 0 = entree. Vaut aussi pour RMLP, meme forme de
NET (herite sans methode propre)."
  (loop for matrix in (net self)
        for layer from 0
        append (loop for row in matrix
                     for i from 0
                     append (loop for w in row
                                  for j from 0
                                  collect (list (list layer j) (list (1+ layer) i) w)))))

(defmethod run-mlp ((mlp rmlp) &key in)
  "Un pas de MLP sur IN (defaut (input mlp)), suivi de son contexte : rend la
sortie, et avance la memoire. Juste apres LEARN, sans nouvelle entree
(MEME-PAS), recalcule le pas de LEARN avec son contexte -- avec les poids
corriges -- sans avancer la memoire une seconde fois. IN est l'entree seule,
IN-SIZE valeurs, le contexte lui est toujours ajoute (avant dec. 2026, IN
remplacait entree et contexte)."
    (let* ((hidden-answer-cell (list))
	   (memoire '())
	   (rejouer (and (meme-pas mlp) (null in)))
	   (contexte (if rejouer (contexte-utilise mlp) (recurrent-layer-activation mlp)))
	   (biais (biais-mlp mlp))
	   (net (temperature mlp (temperature mlp))))
     (check-shape mlp :input (or in (input mlp)))
     (dotimes (w (1- (length net)))
       (if (zerop w)
         (push (funcall (hidden-fun mlp) (ajouter-biais (matrix-vector (car net) (append (or in (input mlp)) contexte))
                                                        (first biais))
                        :slope (slope mlp))
	       hidden-answer-cell)
         (push (funcall (hidden-fun mlp) (ajouter-biais (matrix-vector (nth w net) (car hidden-answer-cell))
                                                        (nth w biais))
                        :slope (slope mlp))
		      hidden-answer-cell))
       (when (couche-recurrente-p mlp w)
	 (push (car hidden-answer-cell) memoire)))
     (setf (output mlp)
	   (funcall (out-fun mlp)
		    (matrix-vector (car (last net)) (car hidden-answer-cell))
		    :slope (pente-sortie mlp)
		    :noise (noise mlp)
		    :thresh 0))
     (setf (couches-cachees mlp) (reverse hidden-answer-cell))
     (if rejouer
         (setf (meme-pas mlp) nil)
         (let ((nouveau (rmlp-nouveau-contexte mlp (apply #'append (reverse memoire)) (output mlp))))
           (when nouveau
             (setf (contexte-utilise mlp) contexte
                   (recurrent-layer-activation mlp) nouveau)))))
    (values (output mlp)))

(defmethod activation ((ann rmlp) &key (neuron nil))
  (declare (ignore neuron))
  (run-mlp ann :in (input ann)))

(defmethod clear ((self rmlp) )
   (setf (previous self) (net self)
         (net self) (apply #'init-mlp-net (append (list (+ (in-size self)
                                                           (rmlp-taille-memoire (recurrent-layer self) (hidden-size self)
                                                                                (out-size self)))
							(out-size self))
                                              (hidden-size self)))
         (recurrent-layer-activation self) (make-list (rmlp-taille-memoire (recurrent-layer self) (hidden-size self)
                                                                           (out-size self))
                                                      :initial-element 0)
         (meme-pas self) nil
         (epoch self) 0
         (last-stop self) '(0 nil)
         (current-error self) 1000
         (last-error self) 1000
         (history self) '()
         (creation-date self) (GET-UNIVERSAL-TIME)
         (modification-date self) '())
   (when (biais self) (setf (biais self) t))   ; biais remis a zero
   (format t "~%MLP ~S cleared.~%" (name self))
   (values self))

(defmacro create-name (symbol)
   `(defvar ,symbol nil))

;; copy-MLP / duplicate : not yet implemented. Both call an undefined
;; copy-net, and construct an mlp with a :parent initarg the mlp class
;; doesn't have. Shelved until net-copying is actually designed.
#|
(defmacro copy-MLP (old new)
   (setf old (symbol-value old))
   (cond ((not (boundp new))
          (let ((net
                 (make-instance 'mlp
                   :name new
                   :parent (name old)
                   :in-size (in-size old)
                   :hidden-size (hidden-size old)
                   :out-size (out-size old)
                   :net (make-instance (type-of (net old)) :net (copy-net (net old)))
                   :creation-date (get-universal-time))))
            `(defvar ,new ,net)
            ))
         ((ann-p (symbol-value new))
          (warning (format nil "~S already exists, is a ~S.~%Can't create MLP with name ~S."
                           new
                           (type-of (symbol-value new))
                           new)))
         (t
          (let ((net
                 (make-instance 'mlp
                   :name new
                   :parent (name old)
                   :in-size (in-size old)
                   :hidden-size (hidden-size old)
                   :out-size (out-size old)
                   :net (make-instance (type-of (net old)) :net (copy-net (net old)))
                   :creation-date (get-universal-time))))
            `(setf ,new ,net)
            ))))

(defmethod duplicate ((old mlp) &optional new)
   (cond ((not new)
          (setf new (read-from-string (symbol-name (gensym (format nil "~S-" (name old))))))
          (eval `(copy-mlp ,old ,new)))
         (t `(copy-mlp ,old ,new))))
|#


;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; oldies.... all still inert (commented out below) -- note that LEARN is
;; now a real, active method above (renamed from BACKPROPAGATE), separate
;; from the shelved one further down with the same name.

#|
;; run variante with inhibition
(defmethod run-mlp ((mlp mlp) (input vector)
                        &key (hidden-func #'logistic) (out-func #'logistic) (temp 0) (thresh 0) (slope 1.0))
   (if (inhibit-run mlp)
     (let* ((hidden-answer-cell (list))
            (mlp-net (net (net mlp)))
            (inhib-out (match-i (1- (length mlp-net)) (inhibit mlp))))
       (dotimes (w (- (length mlp-net) 1))
         (let ((inhibited (match-i w (inhibit mlp))))
           (if (zerop w)
             (push (funcall hidden-func (multiply-matrix-and-vector
                                         (inhibit-synaps (car mlp-net)
                                                         (car inhibited)
                                                         (cadr inhibited) :factor 1)
                                         input)) hidden-answer-cell)
             (push (funcall hidden-func (multiply-matrix-and-vector (inhibit-synaps (nth w mlp-net)
                                                                                    (car inhibited)
                                                                                    (cadr inhibited) :factor 1)
                                                                    (car hidden-answer-cell)))
                   hidden-answer-cell))))
       (funcall out-func (multiply-matrix-and-vector (inhibit-synaps (car (last mlp-net))
                                                                     (car inhib-out)
                                                                     (cadr inhib-out) :factor 1)
                                                     (car hidden-answer-cell))
                :slope slope
                :thresh thresh
                :temp temp))
     (run-mlp (net mlp) input :hidden-func hidden-func :out-func out-func :temp temp :thresh thresh)))


;; learn method have been deaxctivated since it exists numerous methods to train mlp, not only algorithms
;; ways to interact with, for instance it can be usefull to train while running (when agent archtecture).
(defmethod learn ((self mlp))
  (let ((input (input self))
	(goal (goal self))
	(temp (temp self))
	(learn (learn-fact self))
	(slope (slope self))
	(hidden-func (hidden-fun self))
	(out-func (hidden-fun self))
	(thresh (threshold self))
	(error (last-error self))
	(stop (stop self))
	(verbose (verbose self)))
   (setf (previous self) (copy-tree (net self))) ;-> backup of previous state
   (let ((e (backpropagate self input goal
			   :learn learn
			   :error error
			   :temp temp
			   :slope slope
			   :hidden-func hidden-func
			   :out-func out-func :thresh 0)))
     (push e (history-error self))
     (setf (current-error self) (car (history-error self))
	   (epoch self) (incf (epoch self)))
     (cond ((<= (current-error self) thresh)
            (format t "~%> Learning COMPLETED at epoch ~D with error = ~D."
		    (epoch self) (current-error self))
            (setf (last-stop self) (append (list (list (epoch self) 'completed)) (last-stop self)))
            (setf (last-error self) (current-error self)) )
           ((>= (epoch self) (+ (caar (last-stop self)) stop))
            (format t "~%> Learning INTERRUPTED at epoch ~D with error = ~D "
		    (epoch self) (current-error self))
	    (setf (last-stop self) (append (list (list (epoch self) 'interrupted)) (last-stop self)))
	    (setf (last-error self) (current-error self)))
	   (t
            (when verbose (format t "~%> Learning at epoch ~D with error = ~D"
				  (epoch self) (car (history-error self))) )
            (learn self))))))
|#

;; EOF
