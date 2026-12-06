;;;; agent.lisp
;;;;
;;;; La classe AGENT : un ANN qui en embarque d'autres et leur propage ses
;;;; reglages (temp, net-temp, verbose, superdaemon...). Chaque reseau
;;;; embarque porte un CHEMIN, une liste qui dit d'ou il vient dans l'agent,
;;;; p. ex. (CHAINE 0 MELANGE 1 RMLP) : on peut ainsi viser une partie de
;;;; l'agent (le chef, les rmlp, ce qui est sous une horloge).
;;;;
;;;;   (defparameter *a* (make-instance 'agent :reseaux (list (cons '(voix 0 mlp) m1)
;;;;                                                          (cons '(voix 1 rmlp) m2))))
;;;;   (setf (net-temp *a*) .05)               ; -> net-temp de m1 et m2
;;;;   (setf (regle-propagation *a* 'temp) '(:cible rmlp :facteur .5))
;;;;   (setf (temp *a*) .2)                    ; -> temp .1 sur m2 seulement
;;;;   (regler-reseaux *a* '(voix 0) 'temp 0)  ; un reglage direct, sans regle
;;;;   ;; en OSC (osc-control-server, osc.lisp) : /neuromuse/control net-temp 0.05
;;;;   ;;   /neuromuse/control regler-reseaux "rmlp" "temp" 0.1
;;;;
;;;; Rien ici ne depend de la facon dont les reseaux ont ete construits : les
;;;; chemins sont donnes par le constructeur de l'agent (p. ex. tires de
;;;; l'arbre de combinaisons qui a servi a le construire).

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; 1. La classe

(defparameter *propagation-defaut*
  '((temp . t) (net-temp . t) (verbose . t) (superdaemon . :arret) (learn-fact . nil))
  "Regles de propagation d'un AGENT neuf, une par reglage (SLOT . REGLE). REGLE :
 NIL         le reglage reste sur l'agent ;
 T           la meme valeur va a tous les reseaux ;
 :ARRET      seule la valeur NIL descend (arreter les reseaux, jamais les lancer) ;
 (:CIBLE motif :FACTEUR x :VALEUR f)
             seulement les reseaux qui correspondent a MOTIF (voir
             CHEMIN-CORRESPOND-P ; T par defaut), la valeur multipliee par X,
             ou transformee par (F valeur chemin reseau) ;
 une fonction (F valeur chemin reseau agent) -> la valeur a donner, ou :SAUTER.
LEARN-FACT ne descend pas par defaut : un agent joue avec des poids figes.")

(defclass agent (ann)
  ((reseaux :initarg :reseaux :initform '() :accessor reseaux
            :documentation "Les reseaux embarques : une liste de (CHEMIN . ANN).")
   (propagation :initarg :propagation :initform (copy-alist *propagation-defaut*) :accessor propagation
                :documentation "Les regles de propagation, (SLOT . REGLE) : voir *PROPAGATION-DEFAUT*."))
  (:documentation "Un ANN qui embarque d'autres ANN et leur propage ses reglages."))

(defun normaliser-reseaux (reseaux)
  "RESEAUX en liste de (CHEMIN . ANN) : un ANN seul recoit le chemin (I), I
son rang."
  (loop for r in reseaux for i from 0
        collect (if (consp r) r (cons (list i) r))))

;;; Noms. Comme tout ANN, un agent est la valeur globale de son nom (NAME) ;
;;; mais le nom d'un agent et ceux de ses reseaux sont toujours des symboles de
;;; :NEUROMUSE, quel que soit le paquetage courant, et chaque reseau embarque
;;; porte le nom de l'agent et son chemin : AGENT=CHAINE-0-MLP.

(defun symbole-neuromuse (nom &optional instance)
  "Un symbole de :NEUROMUSE pour NOM (symbole ou chaine) qui ne soit lie a rien
d'autre qu'INSTANCE : NOM lui-meme s'il est libre, sinon NOM-2, NOM-3..."
  (let ((base (string-upcase (string nom))))
    (loop for k from 1
          for sym = (intern (if (= k 1) base (format nil "~A-~D" base k)) :neuromuse)
          when (or (not (boundp sym)) (eq (symbol-value sym) instance))
            return sym)))

(defun renommer (ann nom)
  "Donne a ANN le nom NOM, symbole de :NEUROMUSE (NOM-2... s'il est pris), lie
a ANN ; l'ancien nom est delie s'il designait ANN. Si ANN est un AGENT, ses
reseaux sont renommes d'apres ce nouveau nom (NOMMER-RESEAUX). Rend le nouveau
nom."
  (let ((ancien (name ann)))
    (when (and ancien (symbolp ancien) (boundp ancien) (eq (symbol-value ancien) ann))
      (makunbound ancien))
    (let ((sym (symbole-neuromuse nom ann)))
      (setf (slot-value ann 'name) sym
            (symbol-value sym) ann)
      (when (typep ann 'agent) (nommer-reseaux ann))
      sym)))

(defun nom-chemin (chemin)
  "Le chemin en une chaine : (CHAINE 0 MLP) -> \"CHAINE-0-MLP\"."
  (format nil "~{~A~^-~}" chemin))

(defun nommer-reseaux (agent)
  "Chaque reseau d'AGENT recoit le nom AGENT=CHEMIN (dans :NEUROMUSE) ; un agent
embarque renomme a son tour les siens (par RENOMMER). Rend AGENT."
  (loop for (chemin . reseau) in (reseaux agent)
        do (renommer reseau (format nil "~A=~A" (name agent) (nom-chemin chemin))))
  agent)

(defmethod initialize-instance :after ((self agent) &key name)
  (setf (slot-value self 'reseaux) (normaliser-reseaux (slot-value self 'reseaux)))
  (renommer self (or name 'agent)))

(defmethod (setf reseaux) :around (valeur (self agent))
  (prog1 (call-next-method (normaliser-reseaux valeur) self)
    (nommer-reseaux self)))

(defmethod print-object ((self agent) stream)
  (let ((n (length (reseaux self))))
    (format stream "<~S, ~D reseau~A>" (name self) n (if (= n 1) "" "x")))
  (values))

;;; ------------------------------------------------------------------
;;; 2. Chemins et motifs

(defun motif-osc (motif)
  "Un motif recu en OSC (chaine) : un entier s'il en a l'air, sinon la chaine
elle-meme, comparee au nom des symboles du chemin (\"chef\" ~ CHEF, quel que
soit son paquetage)."
  (if (stringp motif)
      (or (ignore-errors (parse-integer motif)) motif)
      motif))

(defun chemin-correspond-p (motif chemin reseau index)
  "Le reseau RESEAU, de chemin CHEMIN, au rang INDEX dans l'agent, correspond-il
a MOTIF ?
 T                    tous ;
 un entier            le reseau de ce rang ;
 un symbole           les chemins qui le contiennent (CHEF, RMLP, HORLOGE...) ;
 une chaine           un entier s'il en a l'air, sinon les chemins qui contiennent
                      un symbole de ce nom (OSC) ;
 une liste            les chemins qui commencent par elle : (CHAINE 0) ;
 (:ET m...) (:OU m...) (:NON m)  combinaisons ;
 une fonction         (F chemin reseau) vrai."
  (let ((motif (motif-osc motif)))
    (cond ((eq motif t) t)
          ((null motif) nil)
          ((integerp motif) (= motif index))
          ((functionp motif) (funcall motif chemin reseau))
          ((symbolp motif) (and (member motif chemin) t))
          ((stringp motif) (and (member motif chemin
                                        :test (lambda (m e) (and (symbolp e) (string-equal m (symbol-name e)))))
                                t))
          ((and (consp motif) (member (car motif) '(:et :ou :non)))
           (flet ((c (m) (chemin-correspond-p m chemin reseau index)))
             (ecase (car motif)
               (:et (every #'c (cdr motif)))
               (:ou (and (some #'c (cdr motif)) t))
               (:non (not (c (second motif)))))))
          ((consp motif)
           (and (<= (length motif) (length chemin))
                (every #'equal motif chemin)))
          (t (error "Motif de reseau inconnu : ~S" motif)))))

(defun reseaux-de (agent &optional (motif t))
  "Les ANN d'AGENT qui correspondent a MOTIF (CHEMIN-CORRESPOND-P)."
  (loop for (chemin . reseau) in (reseaux agent) for i from 0
        when (chemin-correspond-p motif chemin reseau i) collect reseau))

(defun chemins (agent)
  "Les chemins des reseaux d'AGENT, dans l'ordre."
  (mapcar #'car (reseaux agent)))

;;; ------------------------------------------------------------------
;;; 3. Propager

(defun regle-propagation (agent slot)
  "La regle de propagation de SLOT dans AGENT (NIL : pas de propagation)."
  (cdr (assoc slot (propagation agent))))

(defun (setf regle-propagation) (r agent slot)
  (let ((e (assoc slot (propagation agent))))
    (if e
        (setf (cdr e) r)
        (push (cons slot r) (propagation agent))))
  r)

(defun valeur-propagee (regle valeur chemin reseau agent index)
  "La valeur que REGLE donne a RESEAU quand l'agent recoit VALEUR, ou :SAUTER."
  (cond ((null regle) :sauter)
        ((eq regle t) valeur)
        ((eq regle :arret) (if valeur :sauter valeur))
        ((functionp regle) (funcall regle valeur chemin reseau agent))
        ((consp regle)
         (destructuring-bind (&key (cible t) facteur ((:valeur f) nil)) regle
           (cond ((not (chemin-correspond-p cible chemin reseau index)) :sauter)
                 (f (funcall f valeur chemin reseau))
                 ((and facteur (numberp valeur)) (* facteur valeur))
                 (t valeur))))
        (t (error "Regle de propagation inconnue : ~S" regle))))

(defun propager (agent slot valeur &optional (regle (regle-propagation agent slot)))
  "Donne aux reseaux d'AGENT la valeur que REGLE tire de VALEUR pour SLOT.
Un reseau embarque qui est lui-meme un AGENT propage a son tour. Rend VALEUR."
  (loop for (chemin . reseau) in (reseaux agent) for i from 0
        for v = (valeur-propagee regle valeur chemin reseau agent i)
        unless (eq v :sauter)
          do (funcall (fdefinition (list 'setf slot)) v reseau))
  valeur)

(defun propager-tout (agent)
  "Repropage les valeurs actuelles d'AGENT pour tous les reglages qui ont une
regle (apres avoir change RESEAUX ou PROPAGATION)."
  (loop for (slot . regle) in (propagation agent)
        when regle do (propager agent slot (funcall slot agent) regle))
  agent)

(defmacro propager-reglage (slot)
  "Fait propager SLOT par tout AGENT : (SETF SLOT) sur l'agent descend vers ses
reseaux selon (REGLE-PROPAGATION agent 'SLOT), que le SETF vienne du REPL ou de l'OSC
(osc-control passe par la meme fonction generique)."
  `(defmethod (setf ,slot) :after (valeur (self agent))
     (propager self ',slot valeur)))

(propager-reglage temp)
(propager-reglage net-temp)
(propager-reglage learn-fact)
(propager-reglage verbose)
(propager-reglage superdaemon)
(propager-reglage latence)

(defun regler-reseaux (agent motif slot valeur)
  "SLOT := VALEUR sur les reseaux d'AGENT qui correspondent a MOTIF, sans passer
par les regles. En OSC : /neuromuse/control regler-reseaux \"chef\" \"temp\" 0.1
(MOTIF et SLOT en chaines). Rend AGENT."
  (let ((slot (if (stringp slot) (find-symbol (string-upcase slot) :neuromuse) slot)))
    (unless (and slot (fboundp (list 'setf slot)))
      (error "Pas d'accesseur SETF ~S." slot))
    (dolist (r (reseaux-de agent motif))
      (funcall (fdefinition (list 'setf slot)) valeur r)))
  agent)
