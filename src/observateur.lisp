;;;; observateur.lisp
;;;; OBSERVATEUR : un agent qui ecoute une suite d'evenements et mesure, a
;;;; chaque evenement, sa dynamique de l'information (Abdallah & Plumbley
;;;; 2009) : surprise, incertitude, information predictive.
;;;;
;;;; Sous-classe d'ANN : il a donc un nom, INPUT/OUTPUT, LEARN (ecouter un
;;;; evenement), EPOCH, VERBOSE, TRACE-ACTIVATION, et les threads de
;;;; SUPERDAEMON/LATENCE/ATTENTION ; ses serveurs UDP et OSC sont dans udp.lisp
;;;; et osc.lisp (un evenement par message, les mesures renvoyees), son
;;;; controle par OSC-CONTROL-SERVER, generique sur ANN
;;;; (/neuromuse/control/oubli 0.95, /neuromuse/control/clear).
;;;;
;;;; Il enveloppe un OBSERVER (information.lisp), le modele de Markov appris en
;;;; ecoutant, sans le dupliquer. Ce qu'il ecoute vient :
;;;;   - de SOURCE, si c'est un reseau : son ETAT-SYMBOLIQUE (read-write.lisp),
;;;;     lu a chaque LEARN -- l'observateur suit alors ce reseau qui joue ;
;;;;   - sinon de (INPUT SELF), un evenement (un nombre, une liste ou un
;;;;     vecteur de nombres, une trame...), ramene a un symbole par SYMBOLISER :
;;;;     une fonction de l'evenement ; par defaut SYMBOLE-PAR-DEFAUT (le nombre
;;;;     arrondi, ou l'indice du plus grand pour une trame), ou par exemple
;;;;     (lambda (trame) (etat-symbolique (progn (setf (input som) trame)
;;;;     (find-winner som) som))) pour quantifier des trames par une SOM.
;;;; Les symboles, quelconques (comparables par EQUAL), sont numerotes dans
;;;; l'ordre d'apparition ; au-dela de TAILLE, ils sont confondus avec le
;;;; dernier.

(in-package :neuromuse)

(defclass observateur (ann)
  ((name :initform 'observateur)
   (taille :initform 64 :initarg :taille :accessor taille
           :documentation "Nombre maximal de symboles distincts.")
   (alpha :initform 1 :initarg :alpha :accessor alpha
          :documentation "Lissage des probabilites (Dirichlet) : ALPHA est ajoute a chacune des
TAILLE cases d'une ligne, soit une masse ALPHA x TAILLE reservee a l'imprevu ; avec une
grande TAILLE, prendre un ALPHA petit, ou la suite la plus reguliere restera un peu surprenante.")
   (oubli :initform 1.0 :initarg :oubli :accessor oubli
          :documentation "Facteur d'oubli des comptes a chaque evenement (<= 1).")
   (source :initform nil :initarg :source :accessor source
           :documentation "Un reseau a suivre (son ETAT-SYMBOLIQUE), ou NIL : INPUT.")
   (symboliser :initform 'symbole-par-defaut :initarg :symboliser :accessor symboliser
               :documentation "Fonction evenement -> symbole, quand SOURCE est NIL.")
   (modele :initform nil :accessor modele :documentation "L'OBSERVER (information.lisp).")
   (codes :initform (make-hash-table :test #'equal) :accessor codes)
   (symbole :initform nil :accessor symbole :documentation "Le dernier symbole ecoute."))
  (:documentation
   "Un agent qui ecoute une suite d'evenements (ou un reseau, SOURCE) et
mesure a chaque evenement sa surprise, son incertitude et son information
predictive (Abdallah & Plumbley 2009). OUTPUT : la liste (surprise
incertitude info-predictive) du dernier evenement, NIL au premier. Voir le
commentaire en tete de observateur.lisp."))

(defmethod initialize-instance :after ((self observateur) &key)
  (unless (modele self)
    (setf (modele self) (make-observer (taille self) :alpha (alpha self) :oubli (oubli self)))))

(defmethod print-object ((self observateur) stream)
  (format stream "<observateur ~S: ~D symbole~:P sur ~D~@[, suit ~A~]>"
          (string (name self)) (hash-table-count (codes self)) (taille self)
          (and (source self) (name (source self))))
  (values))

;; ALPHA et OUBLI reglables en cours de route (OSC) : ils s'appliquent aussi
;; au modele.
(defmethod (setf alpha) :after (valeur (self observateur))
  (when (modele self) (setf (observer-alpha (modele self)) valeur)))

(defmethod (setf oubli) :after (valeur (self observateur))
  (when (modele self) (setf (observer-oubli (modele self)) valeur)))

(defun symbole-par-defaut (evenement)
  "Un evenement ramene a un symbole : un nombre, arrondi ; une liste ou un
vecteur d'un seul nombre, ce nombre arrondi ; d'une trame plus longue,
l'indice de sa plus grande valeur ; tout autre objet, lui-meme."
  (cond ((numberp evenement) (round evenement))
        ((and (typep evenement 'sequence) (= 1 (length evenement)))
         (symbole-par-defaut (elt evenement 0)))
        ((and (typep evenement 'sequence) (plusp (length evenement))
              (every #'numberp evenement))
         (indice-max evenement))
        (t evenement)))

(defmethod check-shape ((self observateur) &key input goal)
  "Un observateur n'a ni taille d'entree fixe ni but : rien a verifier."
  (declare (ignore input goal))
  self)

(defmethod learn ((self observateur))
  "Ecoute un evenement -- l'ETAT-SYMBOLIQUE de SOURCE, ou (INPUT SELF) ramene
a un symbole par SYMBOLISER -- et met dans OUTPUT ses mesures (surprise
incertitude info-predictive), NIL au premier evenement ; les ajoute a
HISTORY (le plus recent en tete). Renvoie SELF."
  (let* ((s (if (source self)
                (etat-symbolique (source self))
                (funcall (symboliser self) (input self))))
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
        (history self) '()
        (epoch self) 0)
  self)

(defmethod etat-symbolique ((self observateur))
  ;; un observateur observe : le symbole qu'il vient d'ecouter
  (symbole self))

(defmacro make-observateur (name &rest initargs)
  ;; comme make-MLP : l'expansion est du CODE qui construit l'instance
  `(make-instance 'observateur :name ',name :creation-date (get-universal-time) ,@initargs))

;;; exemple :
;(make-observateur obs :alpha .1 :oubli .98)
;(dolist (note '(60 62 64 60 62 64 60 62 64 67)) (setf (input obs) note) (learn obs) (print (output obs)))
;(make-observateur obs-som :source pinson-som)   ; puis (find-winner pinson-som) (learn obs-som) a chaque trame
