;;;; observateur.lisp
;;;; OBSERVATEUR : un agent qui ecoute une suite d'evenements et mesure, a
;;;; chaque evenement, sa dynamique de l'information (Abdallah & Plumbley
;;;; 2009) : surprise, incertitude, information predictive.
;;;;
;;;; Un mode d'AGENT (agent.lisp), :OBSERVATEUR : (make-agent :mode
;;;; :observateur ...) ou (make-instance 'observateur ...). Ce n'est pas un
;;;; reseau (ni poids ni couches : il compte des transitions), mais il a les
;;;; accesseurs d'un ANN dont il a besoin, par AGENT -- un nom, INPUT/OUTPUT,
;;;; HISTORY, VERBOSE, SUPERDAEMON, LATENCE --, plus EPOCH et LEARN (ecouter un
;;;; evenement) ; ses serveurs UDP et OSC sont dans udp.lisp et osc.lisp (un
;;;; evenement par message, les mesures renvoyees), son controle par
;;;; OSC-CONTROL-SERVER (/neuromuse/control/oubli 0.95, /neuromuse/control/clear).
;;;;
;;;; Il enveloppe un OBSERVER (information.lisp), le modele de Markov appris en
;;;; ecoutant, sans le dupliquer. Ce qu'il ecoute : SOURCE, si elle n'est pas
;;;; NIL (un reseau, qu'il suit alors pendant qu'il joue), sinon (INPUT SELF)
;;;; (un nombre, une liste ou un vecteur de nombres, une trame...). L'evenement
;;;; est ramene a un symbole par FONCTION-SYMBOLE, ou, si elle vaut NIL (par
;;;; defaut), par le generique SYMBOLISER (information.lisp) : le nombre
;;;; arrondi, l'indice du plus grand pour une trame, l'ETAT-SYMBOLIQUE d'un
;;;; reseau. P. ex., pour quantifier des trames par une SOM :
;;;;   :fonction-symbole (lambda (trame) (etat-symbolique (progn (setf (input som) trame)
;;;;                                                         (find-winner som) som)))
;;;; ou pour ecouter la couche cachee d'un mlp, son code binaire :
;;;;   :fonction-symbole (lambda (r) (mapcar #'round (first (couches-cachees r))))
;;;; Les symboles, quelconques (comparables par EQUAL), sont numerotes dans
;;;; l'ordre d'apparition ; au-dela de TAILLE, ils sont confondus avec le
;;;; dernier.
;;;;
;;;; Seul, il ecoute ce qu'on lui donne (LEARN a chaque evenement). Porte par un
;;;; reseau (son slot OBSERVATEURS, AJOUTER-OBSERVATEUR), il ecoute ce reseau a
;;;; chacun de ses pas (info.lisp), et ses mesures s'ajoutent a (INFO reseau) :
;;;; un reseau qui s'observe lui-meme. SOURCE n'est qu'une reference : un
;;;; observateur n'embarque pas le reseau qu'il ecoute (RESEAUX reste vide, il ne
;;;; lui propage rien).

(in-package :neuromuse)

(defclass observateur (agent)
  ((epoch :initform 0 :initarg :epoch :accessor epoch
          :documentation "Le nombre d'evenements ecoutes.")
   (taille :initform 64 :initarg :taille :accessor taille
           :documentation "Nombre maximal de symboles distincts.")
   (alpha :initform 1 :initarg :alpha :accessor alpha
          :documentation "Lissage des probabilites (Dirichlet) : ALPHA est ajoute a chacune des
TAILLE cases d'une ligne, soit une masse ALPHA x TAILLE reservee a l'imprevu ; avec une
grande TAILLE, prendre un ALPHA petit, ou la suite la plus reguliere restera un peu surprenante.")
   (oubli :initform 1.0 :initarg :oubli :accessor oubli
          :documentation "Facteur d'oubli des comptes a chaque evenement (<= 1).")
   (source :initform nil :initarg :source :accessor source
           :documentation "Ce qu'il ecoute (un reseau, le plus souvent), ou NIL : INPUT.")
   (fonction-symbole :initform nil :initarg :fonction-symbole :accessor fonction-symbole
                     :documentation "Fonction evenement -> symbole ; NIL : SYMBOLISER.")
   (moments :initform t :initarg :moments :accessor moments
            :documentation "Porte par un reseau : les pas ou il ecoute, T (tous) ou une liste
parmi :RUN et :LEARN (voir info.lisp).")
   (erreur :initform nil :accessor erreur
           :documentation "Porte par un reseau : le message de la derniere erreur survenue en
l'ecoutant, NIL si le dernier pas s'est bien passe.")
   (modele :initform nil :accessor modele :documentation "L'OBSERVER (information.lisp).")
   (codes :initform (make-hash-table :test #'equal) :accessor codes)
   (symbole :initform nil :accessor symbole :documentation "Le dernier symbole ecoute."))
  (:documentation
   "Un agent qui ecoute une suite d'evenements (ou un reseau, SOURCE) et
mesure a chaque evenement sa surprise, son incertitude et son information
predictive (Abdallah & Plumbley 2009). OUTPUT : la liste (surprise
incertitude info-predictive) du dernier evenement, NIL au premier. Mode
:OBSERVATEUR d'AGENT. Voir le commentaire en tete de observateur.lisp."))

(definir-mode-agent :observateur 'observateur)

(defmethod nom-par-defaut ((agent observateur)) 'observateur)

(defmethod initialize-instance :after ((self observateur) &key)
  (unless (modele self)
    (setf (modele self) (make-observer (taille self) :alpha (alpha self) :oubli (oubli self)))))

(defmethod print-object ((self observateur) stream)
  (format stream "<observateur ~S: ~D symbole~:P sur ~D~@[, suit ~A~]>"
          (string (name self)) (hash-table-count (codes self)) (taille self)
          (let ((s (source self))) (and s (ignore-errors (name s)))))
  (values))

;; ALPHA et OUBLI reglables en cours de route (OSC) : ils s'appliquent aussi
;; au modele.
(defmethod (setf alpha) :after (valeur (self observateur))
  (when (modele self) (setf (observer-alpha (modele self)) valeur)))

(defmethod (setf oubli) :after (valeur (self observateur))
  (when (modele self) (setf (observer-oubli (modele self)) valeur)))

;; observer un observateur : le symbole qu'il vient d'ecouter
(defmethod symboliser ((evenement observateur))
  (etat-symbolique evenement))

(defmethod check-shape ((self observateur) &key input goal)
  "Un observateur n'a ni taille d'entree fixe ni but : rien a verifier."
  (declare (ignore input goal))
  self)

(defmethod learn ((self observateur))
  "Ecoute un evenement -- SOURCE, ou (INPUT SELF) si SOURCE est NIL, ramene a
un symbole par FONCTION-SYMBOLE ou SYMBOLISER -- et met dans OUTPUT ses
mesures (surprise incertitude info-predictive), NIL au premier evenement ;
les ajoute a HISTORY (le plus recent en tete). Renvoie SELF."
  (let* ((s (funcall (or (fonction-symbole self) #'symboliser)
                     (or (source self) (input self))))
         (codes (codes self))
         (code (or (gethash s codes)
                   (setf (gethash s codes)
                         (min (hash-table-count codes) (1- (taille self)))))))
    (setf (symbole self) s
          (output self) (let ((m (multiple-value-list (ecouter (modele self) code))))
                          (and (first m) m)))
    (when (output self) (push (output self) (history self)))
    (when (verbose self)
      (format t "~&~S : ~S -> ~{~,3F~^ ~}~%" (name self) s (output self)))
    (setf (epoch self) (1+ (epoch self)))
    (values self)))

(defmethod activation ((self observateur) &key neuron n)
  (declare (ignore neuron n))
  (output self))

(defmethod clear ((self observateur))
  "Oublie tout : modele, symboles, historique."
  (setf (modele self) (make-observer (taille self) :alpha (alpha self) :oubli (oubli self))
        (codes self) (make-hash-table :test #'equal)
        (symbole self) nil
        (output self) nil
        (erreur self) nil
        (history self) '()
        (epoch self) 0)
  self)

(defmethod etat-symbolique ((self observateur))
  ;; un observateur observe : le symbole qu'il vient d'ecouter
  (symbole self))

(defmacro make-observateur (name &rest initargs)
  ;; comme make-MLP : l'expansion est du CODE qui construit l'instance
  `(make-instance 'observateur :name ',name ,@initargs))

;;; Un reseau qui s'observe : ses observateurs ecoutent chacun de ses pas
;;; (info.lisp), leurs mesures vont dans (INFO reseau).

(defun ajouter-observateur (ann &rest initargs)
  "Cree un OBSERVATEUR de ANN (SOURCE ANN, sauf :SOURCE dans INITARGS), nomme
ANN/OBS, et l'ajoute aux OBSERVATEURS de ANN : il ecoutera ANN a chacun de ses
pas (ou seulement :MOMENTS '(:run), '(:learn)). INITARGS : ceux d'OBSERVATEUR
(:taille :alpha :oubli :fonction-symbole :moments...). Rend l'observateur."
  (let ((o (apply #'make-instance 'observateur
                  :name (format nil "~A/OBS" (name ann))
                  (append initargs (list :source ann)))))
    (setf (observateurs ann) (append (observateurs ann) (list o)))
    o))

(defun retirer-observateur (ann &optional observateur)
  "Retire OBSERVATEUR (tous si NIL) des OBSERVATEURS de ANN. Rend ANN."
  (setf (observateurs ann) (and observateur (remove observateur (observateurs ann))))
  ann)

;;; exemple :
;(make-observateur obs :alpha .1 :oubli .98)
;(dolist (note '(60 62 64 60 62 64 60 62 64 67)) (setf (input obs) note) (learn obs) (print (output obs)))
;(make-observateur obs-som :source pinson-som)   ; puis (find-winner pinson-som) (learn obs-som) a chaque trame
;(ajouter-observateur mon-rmlp :alpha .1)         ; mon-rmlp s'observe : (derniere-info mon-rmlp :surprise)
