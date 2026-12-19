;; UDP in lisp

(in-package :neuromuse)

;(format t "Loading UDP...~%")

#+sbcl (require :sb-bsd-sockets)

;; au cas ou, peut permettre dans certains cas de ne pas quiter lisp
;; quand surcharge cause par udp
(defvar *udp* t)

(defun udp () (if *udp* (setf *udp* nil) (setf *udp* t) ))

#+sbcl (defun send-udp (string host port)
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket
				 :type :datagram :protocol :udp)))
	   (sb-bsd-sockets:socket-connect s (sb-bsd-sockets:make-inet-address host) port)
	   (sb-bsd-sockets:socket-send s (format nil "~a~c~c" string #\return #\linefeed) nil)
	   (sb-bsd-sockets:socket-close s)))

#+sbcl (defun receive-udp (port &optional (lenght 256))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
	   (loop while *udp* do
		 (multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
		   (print buf)))
	   (sb-bsd-sockets:socket-close s)))

#+mcl (defun send-udp (string host port &key verbose)
	(let ((sock (make-socket :format :text :type :datagram)))
	  (send-to sock
		   (format nil "~a~c~c" string #\return #\linefeed)
		   (+ (length string) 2)
		   :remote-host host
		   :remote-port port)
	  (close sock))
	(when verbose (format t "~S ~S closed~%" host port)))

;(send-udp "test" "127.0.0.1" 8888)  ;)

#+mcl (defun listenudp (port size)
	#+mcl
	(let ((sock  (make-socket :format :text
				  :type :datagram
				  :local-port port))
	      (data nil))
	  (setf data (receive-from sock size :extract t))
	  (close sock)
	  (print data)
	  (values (subseq data 0 (- (length data) 2)))))

#+sbcl (defgeneric input-server (ann port lenght)
	 (:documentation "input server for neural nets"))

#+sbcl (defmethod input-server ((ann som) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
	   (loop while (superdaemon ann) do
		 (multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
		   (when (verbose ann)
		     (format t "Received ~A bytes from ~A:~A - ~A ~%"
			     len address port (subseq buf 0 (min 10 len))))
		   (setf (input ann) (st2v buf)
			 (winner ann) (rang-gagnant (find-winner ann))
			 (output ann) (activation ann :n (winner ann)))
		   (sleep (attention ann))))
	   (sb-bsd-sockets:socket-close s)))

#+sbcl (defmethod input-server ((ann mlp) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
	   (loop while (superdaemon ann) do
		 (multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
		   (when (verbose ann)
		     (format t "Received ~A bytes from ~A:~A - ~A ~%"
			     len address port (subseq buf 0 (min 10 len))))
		   (setf (input ann) (st2list buf))
		   (run-mlp ann)
		   (sleep (latence ann))))
	   (sb-bsd-sockets:socket-close s)))

;; TRANSFORMER (transformer.lisp) : chaque paquet recu est UNE trame (IN-SIZE
;; nombres en texte, comme pour MLP) ; PUSH-INPUT l'ajoute a la fenetre
;; glissante des WINDOW dernieres trames et propage -- (output ann) est alors
;; la prediction pour la trame suivante.
#+sbcl (defmethod input-server ((ann transformer) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (unwind-protect
		(progn
		  (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
		  (loop while (superdaemon ann) do
			(multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
			  (when (verbose ann)
			    (format t "Received ~A bytes from ~A:~A - ~A ~%"
				    len address port (subseq buf 0 (min 10 len))))
			  (push-input ann (st2list buf))
			  (sleep (latence ann)))))
	     (sb-bsd-sockets:socket-close s))))

#+mcl (defun som-input-server (som port length)
	(let ((s (make-socket :format :text
			      :type :datagram
			      :local-port port)))
	  (loop while (superdaemon som) do
		(when (verbose som) (format t "Input server received data on port ~S~%" port))
		(setf (input som) (listenudp s length)
		      (winner som) (rang-gagnant (find-winner som))
		      (output som) (activation som :n (winner som)))
		(sleep (attention som)))
	  (close s)))

#+sbcl (defgeneric control-server (ann port lenght)
	 (:documentation "control server for neural nets"))

#+sbcl (defmethod control-server ((ann som) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
	   (loop while (superdaemon ann) do
		 (multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
		   (when (verbose ann)
		     (format t "Received ~A bytes from ~A:~A - ~A ~%"
			     len address port (subseq buf 0 (min 10 len))))
		   (let* ((cmd-val (st2list buf))
			  (cmd (car cmd-val))
			  (val (cadr cmd-val)))
		     (eval `(setf (,cmd ann) ,val)))))
	   (sb-bsd-sockets:socket-close s)))

#+sbcl (defmethod control-server ((ann mlp) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
	   (loop while (superdaemon ann) do
		 (multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
		   (when (verbose ann)
		     (format t "Received ~A bytes from ~A:~A - ~A ~%"
			     len address port (subseq buf 0 (min 10 len))))
		   (let* ((cmd-val (st2list buf))
			  (cmd (car cmd-val))
			  (val (cadr cmd-val)))
		     (eval `(setf (,cmd ann) ,val)))))
	   (sb-bsd-sockets:socket-close s)))

;; OBSERVATEUR (observateur.lisp) : chaque paquet est UN evenement (ses
;; nombres, en texte), ecoute par LEARN ; ses mesures vont dans (output ann).
#+sbcl (defmethod input-server ((ann observateur) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (unwind-protect
		(progn
		  (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
		  (loop while (superdaemon ann) do
			(multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
			  (when (verbose ann)
			    (format t "Received ~A bytes from ~A:~A - ~A ~%"
				    len address port (subseq buf 0 (min 10 len))))
			  (setf (input ann) (st2list buf))
			  (learn ann))))
	     (sb-bsd-sockets:socket-close s))))

;; TRANSFORMER : paquet (slot valeur), p. ex. "learn-fact 0.01" ou "noise 0.2".
;; Le SETF passe par FDEFINITION, sur l'argument ANN lui-meme : pas d'EVAL d'un
;; (setf (slot ann) val), qui viserait une variable globale ANN (le defaut des
;; methodes SOM et MLP ci-dessus, garde tel quel pour elles).
#+sbcl (defmethod control-server ((ann transformer) (port number) (lenght number))
	 (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
	   (unwind-protect
		(progn
		  (sb-bsd-sockets:socket-bind s #(0 0 0 0) port)
		  (loop while (superdaemon ann) do
			(multiple-value-bind (buf len address port) (sb-bsd-sockets:socket-receive s nil lenght)
			  (when (verbose ann)
			    (format t "Received ~A bytes from ~A:~A - ~A ~%"
				    len address port (subseq buf 0 (min 10 len))))
			  (destructuring-bind (&optional cmd val &rest rien) (st2list buf)
			    (declare (ignore rien))
			    ;; le nom relu dans :NEUROMUSE, quel que soit *PACKAGE* dans ce thread
			    (let ((sym (and cmd (symbolp cmd) (find-symbol (symbol-name cmd) :neuromuse))))
			      (if (and sym (fboundp (list 'setf sym)))
				  (funcall (fdefinition (list 'setf sym)) val ann)
				  (warn "control-server ~S : pas d'accesseur ~S" ann cmd)))))))
	     (sb-bsd-sockets:socket-close s))))

#+mcl (defun som-control-server (som port length)
	(let ((s (make-socket :format :text
			      :type :datagram
			      :local-port port)))
	  (loop while (superdaemon som) do
		(when (verbose som) (format t "Input server received data on port ~S~%" port))
		(let* ((cmd-val (receive-from s length))
		       (cmd (car cmd-val))
		       (val (cadr cmd-val)))
		  (eval `(setf (,cmd som) ,val))))
	  (close s)))

#+sbcl (defgeneric output-server (ann ip port)
	 (:documentation "output server for neural nets : send activation to ip port"))

#+sbcl (defmethod output-server ((ann som) (ip string) (port number))
	 (loop while (superdaemon ann) do
	      (let ((out (list2string (output ann))))
		(send-udp out ip port)
		(sleep (latence ann)))))

#+sbcl (defmethod output-server ((ann mlp) (ip string) (port number))
  (loop while (superdaemon ann) do
	(let ((out (list2string (output ann))))
	  (send-udp out ip port)
	  (sleep (latence ann)))))

;; OBSERVATEUR : (surprise incertitude info-predictive) du dernier evenement.
#+sbcl (defmethod output-server ((ann observateur) (ip string) (port number))
  (loop while (superdaemon ann) do
	(when (output ann)
	  (send-udp (list2string (output ann)) ip port))
	(sleep (latence ann))))

;; TRANSFORMER : (output ann), la sortie de la derniere position de la fenetre
;; (la prediction de la trame suivante), rien tant qu'aucune trame n'est arrivee.
#+sbcl (defmethod output-server ((ann transformer) (ip string) (port number))
  (loop while (superdaemon ann) do
	(when (output ann)
	  (send-udp (list2string (coerce (output ann) 'list)) ip port))
	(sleep (latence ann))))

;; udp.lisp is the last file loaded by the neuromuse.asd system: export every
;; symbol interned in :neuromuse so far, so the library keeps the same
;; unqualified, load-and-use-everything-at-the-REPL visibility it had back
;; when everything lived in :cl-user, before the package split.
(do-symbols (sym (find-package :neuromuse))
  (when (eq (symbol-package sym) (find-package :neuromuse))
    (export sym :neuromuse)))

;eof
