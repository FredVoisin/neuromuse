;;;; neuromuse version 202610
;;;; LISP code to simulate artificial neural networks
;;;; Frederic Voisin 2000-2026
;;;; <fred@fredvoisin.com>, <www.neuromuse.net>
;;;;
;;;; neuromuse.lisp
;;;; main

(in-package :neuromuse)

(defvar *lisp-version* (lisp-implementation-type))

(format t "Neuromuse v. 2026 for ~S on ~S with cpu ~S !~%"
	(if *lisp-version* *lisp-version* 'unknown)
	(machine-instance) (machine-version))

;(format t "Loading:~%")
;(format t "neuromuse-main.lisp...~%")

(format t "Auteur :  Frederic Voisin, 2000-2026~&")

;; #+sbcl (require 'sb-thread)

(defun package-internal-symbols (package)
  (let ((rslt nil))
    (do-symbols (s package)
      (when (eq (second
		 (multiple-value-list
		  (find-symbol (symbol-name s) package)))
		:internal)
	(push s rslt)))
    rslt))

(defun make-new-symbol (name &optional content)
  (let ((sym (intern (string (if (boundp (read-from-string (string name)))
                               (gensym (format nil "~S-" name))
                               name)))))
    (setf (symbol-value sym) content)
    sym))

;;; Deux reglages de hasard (doc/temperature.md) : TEMPERATURE agite les connexions,
;;; NOISE la sortie des cellules. L'argument P etant optionnel, les lecteurs sont
;;; des methodes ecrites plus bas, et non des :ACCESSOR.

(defgeneric temperature (self &optional p)
  (:documentation "(TEMPERATURE r) : la temperature d'un reseau, d'un neurone ou
d'un agent, l'agitation de ses connexions, reglable par SETF. (TEMPERATURE r p) :
une copie des connexions de r (ou de la liste, du tableau de poids donne), agitees
entre -P et +P ; celles de r ne changent pas."))

(defgeneric noise (x &optional p)
  (:documentation "(NOISE r) : le bruit d'un reseau, d'un neurone ou d'un agent, le
hasard de ses sorties, reglable par SETF. (NOISE x p) : la valeur X (nombre, liste,
tableau), chaque nombre deplace au hasard entre -P et +P."))

;; work in progress : to apply separately control values of a neural net to neuron instances
;; when the net of a ann will be a list of neurons in place of a list of list of synaptic values
;; (since a list of synaptic values is a neuron !) - future project, for instance to play with
;; inhibited neurons after learn.
(defclass neuron ()
  ((name
    :initform nil :initarg :name :accessor name)
   (id
    :initform (list 0 0) :initarg :id :accessor id)
   (nn
    :initform nil :initarg :nn :accessor nn)
   (age
    :initform 0 :initarg :age :accessor age)
   (net
    :initform '() :initarg :net :accessor net) ;;((neuron weigth lastactiv)...)
   (fun
    :initform '() :initarg :fun :accessor fun) ;;(function &rest args)
   (slope
     :initform 1.0 :initarg :slope :accessor slope)  ;; = premier arg de fun si nec
   (noise
    :initform 0.0 :initarg :noise :writer (setf noise))
   (temperature
    :initform 0.0 :initarg :temperature :writer (setf temperature))
   (bias
    :initform 0.0 :initarg :bias :accessor bias)
   (fact
     :initform 1.0 :initarg :fact :accessor fact)
   (learn-fact
     :initform nil :initarg :learn-fact :accessor learn-fact)
   (output
     :initform nil :initarg :output :accessor output)
   (distance
     :initform 1 :initarg :distance :accessor distance)))

(defgeneric weights (self)
  (:documentation "Poids synaptiques de SELF, sans bruit, dans l'ordre des entrees."))

(defmethod weights ((self neuron))
  ;; (net neurone) = ((source poids derniere-activation) ...)
  (mapcar #'cadr (net self)))

(defgeneric edges (net)
  (:documentation "NET vu comme un graphe pondere : liste de (SOURCE CIBLE POIDS).
Une methode par representation concrete de (net ANN) -- liste de neurones
(som/rosom), liste de matrices (mlp/rmlp/perceptron), tableau 2D
(hopfield/auto-assoc) -- puisque c'est la seule chose qui varie reellement ;
NODES s'en deduit mecaniquement (cf. plus bas), pas de methode a ecrire
classe par classe pour NODES."))

(defgeneric nodes (net)
  (:documentation "Noeuds de NET vu comme un graphe : par defaut, les
sources et cibles distinctes de (EDGES NET). Pas de methode a specialiser
par classe -- NODES se deduit toujours de EDGES, qui lui porte la
connaissance specifique a chaque representation de net."))

(defmethod nodes (net)
  (remove-duplicates
   (loop for (source target) in (edges net) append (list source target))
   :test #'equal))

(defmethod edges ((self neuron))
  "Les arcs entrants de SELF, un par synapse de (net self) : (SOURCE SELF
POIDS). SOURCE est (:input j), j l'indice de la dimension d'entree portee
par cette synapse -- le second element du marqueur stocke dans la synapse,
(j i), n'est que l'indice de SELF lui-meme (cf. INIT dans som.lisp), pas un
identifiant partage entre neurones ; on ne garde donc que j. (Un ROSOM
retague les synapses de ses neurones de contexte en (:context j) -- cf.
EDGES sur ROSOM dans rosom.lisp -- puisque ce sont deux espaces de
dimensions distincts.)"
  (mapcar (lambda (synapse) (list (list :input (first (first synapse))) self (second synapse)))
          (net self)))

(defmethod initialize-instance :after ((self neuron) &key name)
  (let ((neuron (if name
		    (make-new-symbol name)
		    (make-new-symbol 'n))))
    (setf (slot-value self 'name) neuron
          (symbol-value neuron) self)
    neuron))

(defmethod print-object ((self neuron) stream)
  (format stream "neuron <~S>" (name self) )
  (values))

(defclass ANN ()
  ((name
    :initform 'ann :initarg :name :accessor name :type symbol)
   (id
    :initform 'nil :initarg :id :accessor id :type list)
   (superdaemon
   :initform '() :initarg :superdaemon :accessor superdaemon)
   (daemons
    :initform '() :initarg :daemons :accessor daemons :type list)
   (udplist
    :initform '() :initarg :udplist :accessor udplist :type list) ;; ((port (slot host-list))...)
   (iplist
    :initform '() :initarg :iplist :accessor iplist :type list)
   (net
    :initform '() :initarg :net :accessor net :type list)
   (creation-date
    :initform nil :initarg :creation-date :accessor creation-date)
   (modification-date
    :initform '() :initarg :modification-date :accessor modification-date :type list)
   (epoch
    :initform 0 :initarg :epoch :accessor epoch)
   (input
    :initform nil :initarg :input :accessor input)
   (output
    :initform nil :initarg :output :accessor output)
   (topology
    :initform nil :initarg :topology :accessor topology :type list)
   (latence
    :initform nil :initarg :latence :accessor latence)
   (history-error
    :initform  '() :initarg :history-error :accessor history-error :type list)
   (current-error
    :initform 9999 :initarg :current-error :accessor current-error :type number)
   (last-error
    :initform 9999 :initarg :last-error :accessor last-error :type number)
   (last-stop
    :initform '(0 nil) :initarg :last-stop :accessor last-stop :type list)
   (history
    :initform '() :initarg :history :accessor history)
   (noise          ; le bruit des sorties
    :initform 0.0 :initarg :noise :writer (setf noise) :type number)
   (temperature    ; l'agitation des connexions
    :initform 0.0 :initarg :temperature :writer (setf temperature) :type number)
   (learn-fact
    :initform 0.0 :initarg :learn-fact :accessor learn-fact :type float)
   (radius
    ;; Generalise depuis SOM (qui le redefinit a 1, son defaut historique --
    ;; cf. som.lisp) a tout ANN. 0 par defaut : aucune portee spatiale, sans
    ;; effet pour les classes qui ne le consultent pas (perceptron, hopfield,
    ;; auto-assoc) et sans effet non plus pour mlp/rmlp tant qu'il reste a 0
    ;; (cf. DIFFUSE-ROWS, maths.lisp, et LEARN sur MLP/RMLP).
    :initform 0 :initarg :radius :accessor radius :type number)
   (learn-schedule
    ;; NIL (defaut) : pas de politique, LEARN-FACT et RADIUS restent des
    ;; valeurs statiques, modifiees a la main comme aujourd'hui. Sinon, une
    ;; fonction d'un argument (self) : appelee pour EFFET -- elle fait
    ;; elle-meme (setf (learn-fact self) ...) et/ou (setf (radius self) ...),
    ;; l'une et/ou l'autre selon ce qu'elle juge pertinent -- jamais appelee
    ;; par LEARN lui-meme, seulement par qui decide du rythme (boucle
    ;; TRAIN-*, demon UDP, cron, REPL). Remplacable a tout instant par
    ;; (setf (learn-schedule self) ...), y compris en situ.
    :initform nil :initarg :learn-schedule :accessor learn-schedule)
   (attention
    :initform '() :initarg :attention :accessor attention)
   (properties
    :initform 'nil :initarg :properties :accessor properties :type list)
   ;; Mesures de l'etat du reseau a chaque pas (info.lisp, doc/info-etat.md).
   ;; INFO-MESURES : NIL (defaut), rien n'est calcule et INFO reste NIL ; T,
   ;; toutes les mesures de *MESURES-INFO* ; ou une liste de leurs noms. INFO :
   ;; les enregistrements, le plus recent en tete, au plus INFO-MAX (NIL = sans
   ;; limite). INFO n'a pas d'initarg : SAVE ne l'ecrit pas.
   (info
    :initform nil :accessor info :type list)
   (info-mesures
    :initform nil :initarg :info-mesures :accessor info-mesures)
   (info-max
    :initform 1 :initarg :info-max :accessor info-max)
   ;; les observateurs (observateur.lisp) qui ecoutent ce reseau a chaque pas
   ;; (info.lisp) : pas d'initarg, SAVE ne les ecrit pas ; voir AJOUTER-OBSERVATEUR
   (observateurs
    :initform '() :accessor observateurs :type list)
   ;; le programme de hasard (bruit.lisp) : (cle fonction ...), chaque reglage
   ;; (TEMPERATURE, NOISE...) recalcule par sa fonction du reseau au debut de chaque pas (info.lisp).
   ;; Pas d'initarg : SAVE ne l'ecrit pas.
   (noiser-fct
    :initform '() :accessor noiser-fct :type list)
   (verbose
    :initform '() :initarg :verbose :accessor verbose)))

;; topology = (size &rest space-args)

(defmethod initialize-instance :after ((self ann) &key name)
  (let ((ann (if name
		 (make-new-symbol name)
		 (make-new-symbol 'ann))))
    (setf (slot-value self 'name) ann
          (symbol-value ann) self)
    ann))

(defmethod print-object ((self ann) stream)
  (format stream
          "<~S>" (name self) )
  (values))

(defun reglage-noise (self p-donne)
  "Le slot NOISE de SELF ; erreur si une amplitude a ete donnee : agiter les
connexions est le role de TEMPERATURE."
  (when p-donne
    (error "(NOISE ~S p) : le bruit s'applique aux sorties. Pour agiter les connexions, (TEMPERATURE ~:*~S p)." self))
  (slot-value self 'noise))

(defmethod noise ((self neuron) &optional (p nil p-donne))
  (declare (ignore p))
  (reglage-noise self p-donne))

(defmethod noise ((self ann) &optional (p nil p-donne))
  (declare (ignore p))
  (reglage-noise self p-donne))

(defmethod temperature ((self neuron) &optional (p nil p-donne))
  (if p-donne
      (temperature (weights self) p)
      (slot-value self 'temperature)))

(defmethod temperature ((self ann) &optional (p nil p-donne))
  (if p-donne
      (temperature (net self) p)
      (slot-value self 'temperature)))

(defgeneric ann-p (self)
  (:documentation "Tests if <self> is a neural net."))

(defmethod ann-p ((self t))
  nil)

(defmethod ann-p ((self ann))
  t)

(defmethod net ((self symbol))
  (net (eval self)))

(defmethod net ((self list))
  self)

(defmethod id ((self list))
	(id (car self)))

(defmethod id ((self null))
  0)

(defgeneric check-shape (self &key input goal)
  (:documentation
   "Verifie que INPUT (defaut (input self)) et GOAL (defaut (goal self), si
la classe en a un) ont bien la taille/forme attendue par SELF, avant tout
calcul -- signale une erreur claire (taille attendue vs. recue) plutot que
de laisser planter une multiplication matricielle, un NTH/SUBSEQ ou un AREF
hors bornes loin de la vraie cause, ou -- pire, pour som/rosom -- de
tronquer silencieusement l'entree sans rien dire. Renvoie SELF, comme LEARN
et les autres methodes de ce nom dans la bibliotheque, pour s'enchainer
pareil. Methode par defaut : ne verifie rien (classes sans protocole de
taille connu ; PERCEPTRON a deja ses propres ASSERT, inchanges)."))

(defmethod check-shape ((self ann) &key input goal)
  (declare (ignore input goal))
  self)

(defgeneric activation (self &key neuron)
  (:documentation "To compute activation of 'self'."))

(defun warning-msg (string &optional (port t))
  (format port (concatenate 'string "~% WARNING : " string)))

(defgeneric init (self &key size input)
  (:documentation "To initialize some object - ann, som, etc.- work in progress"))

;; STRUCTURE-SLOT-NAMES and SAVE (generic + its NEURON/LIST/T/MLP methods)
;; moved to src/read-write.lisp, with TRACE-ACTIVATION and the other
;; read/write-to-file utilities -- structure-slot-names had no other caller,
;; and SAVE's methods (bar this file's own NEURON one) already lived
;; elsewhere (src/mlp.lisp), so nothing but this comment stays here.

;**************** Threading ****************

#+mcl (defun mk-process (name process &key)
	(when (not (stringp name)) (string name))
	(let ((proc (make-process name  :priority -7)))
	  (process-preset proc process)
	  (process-enable proc)))

#+mcl (defun suspend-process (process)
	(process-suspend process))

#+mcl (defun resume-process (process)
	(process-resume process))

#+mcl (defun kill-process (process)
	(process-kill process))

#+mcl (defun list-processes ()
	(all-processes))

#+mcl (format t "Warning ! Processes *ticks-per-second* = ~S"  *TICKS-PER-SECOND*)

#+sbcl (defun mk-process (name process &key)
	 (sb-thread:make-thread process :name name) )

;; #-(or sbcl mcl) (format t "Are threads implemented in this Lisp environnement !~%")

#+sbcl (defun start-daemon (ann name process)
  "Comme MK-PROCESS, mais enregistre en plus le thread cree dans (DAEMONS
ANN) -- convention habituelle : tout thread associe a un reseau y est
embarque, pour pouvoir le retrouver et l'arreter depuis l'instance
elle-meme (KILL-DAEMONS) plutot que de le pister a part (une variable
perdue a la fin de la session, ou SB-THREAD:LIST-ALL-THREADS a fouiller par
nom). Renvoie le thread cree, meme valeur que MK-PROCESS :
  (start-daemon acdll-transformer \"acdll-transformer-osc-control\"
                (lambda () (osc-control-server acdll-transformer 9002 1024)))"
  (let ((thread (mk-process name process)))
    (push thread (daemons ann))
    thread))

#+sbcl (defun kill-daemons (ann)
  "Termine tous les threads encore vivants de (DAEMONS ANN)
(SB-THREAD:TERMINATE-THREAD -- marche meme bloque sur SOCKET-RECEIVE, cf.
les serveurs OSC/UDP), puis vide la liste. Renvoie ANN."
  (dolist (thread (daemons ann))
    (when (sb-thread:thread-alive-p thread)
      (sb-thread:terminate-thread thread)))
  (setf (daemons ann) nil)
  ann)

#|
;;;; neuromuse suite...
; ai cas ou
; (load "perceptron.lisp")
(load "maths&misc.lisp")
(load "mlp.lisp")
(load "som.lisp")
(load "rosom.lisp")
(load "udp.lisp")
(format t "Ready !~&")
|#

;EOF
