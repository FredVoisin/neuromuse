;;;; labouche_som.lisp - Carte auto-organisatrice (SOM) 12x12 pour apprentissage
;;;; de labouche (fft): 127 entrees, une par bande de 125 a 8000 Hz.
;;;;
;;;; examples/labouche_vecteurs.lisp n'est pas dans le depot (27 Mo) : le refaire
;;;; avec examples/labouche_spectrogramme.py a partir de labouche16k.wav (voir
;;;; examples/labouche.md).
;;;;
;;;; labouche est un enregistrement de voix, continu (302,77 s, 30277 trames de
;;;; 10 ms), traite comme une seule suite, sans decoupage : *LABOUCHE-FFT*.
;;;;
;;;;   (load "examples/labouche_vecteurs.lisp")   ; *labouche-fft*, *labouche-freqs*, *labouche-dt*
;;;;   (load "examples/labouche_som.lisp")        ; construit labouche-som
;;;;   (train-labouche-som)                       ; quelques epoques d'apprentissage
;;;;   (labouche-som-winner (first *labouche-fft*))  ; teste un vecteur
;;;;   (trace-labouche-activations)               ; trajectoire sur toute la suite
;;;;   (play-labouche-som)                        ; jouer dans Pd : examples/pd/som2osc.pd
;;;;
;;;; Une carte deja entrainee et sauvegardee avec SAVE se charge AVANT ce
;;;; fichier, qui ne reconstruit alors pas labouche-som :
;;;;   (load "examples/labouche_vecteurs.lisp")
;;;;   (load "labouche_som_entraine.lisp")         ; (save labouche-som "labouche_som_entraine.lisp")
;;;;   (load "examples/labouche_som.lisp")
;;;;
(in-package :neuromuse)

(unless (boundp '*labouche-fft*)
  (load (merge-pathnames "labouche_vecteurs.lisp"
                         (or *load-pathname* #P"examples/"))))

(defparameter *labouche-som-side* 12 "cote de la grille carree.")
(defparameter *labouche-som-size* (* *labouche-som-side* *labouche-som-side*) "144 neurones.")
(defparameter *labouche-som-input* (length *labouche-freqs*) "127 bandes de 125 a 8000 Hz : une par valeur d'une trame.")

(unless (and (boundp 'labouche-som) (ann-p labouche-som))
  (make-instance 'som :name 'labouche-som
                       :size *labouche-som-size* :input *labouche-som-input*)
  (setf (learn-fact labouche-som) .4
        (radius labouche-som) 3
        (temp labouche-som) 0.0
	(net-temp labouche-som) 0.05))

(defun all-labouche-vectors ()
  "Les trames FFT de *LABOUCHE-FFT*."
  *labouche-fft*)

(defun shuffled-indices (n)
  (let ((v (make-array n)))
    (dotimes (i n) (setf (aref v i) i))
    (loop for i from (1- n) downto 1
          do (rotatef (aref v i) (aref v (random (1+ i)))))
    (coerce v 'list)))

(defun train-labouche-som (&key (epochs 20) (net 'labouche-som)
                               (vectors (all-labouche-vectors)) (verbose nil))
  "Presente chaque vecteur de VECTORS, EPOCHS fois, dans un ordre tire au
hasard a chaque epoque (un ordre fixe repete a l'identique favorise des
solutions degenerees -- meme constat que pour le XOR, voir EXAMPLES.md)."
  (let* ((som (if (symbolp net) (symbol-value net) net))
         ;; un vecteur Lisp : acces direct a la trame i (NTH sur 30277 trames
         ;; coutait des centaines de millions de pas par epoque)
         (vectors (coerce vectors 'simple-vector))
         (n (length vectors)))
    (dotimes (e epochs (values som))
      (dolist (i (shuffled-indices n))
        (setf (input som) (coerce (svref vectors i) 'vector))
        (learn som))
      (when verbose (format t "~&epoch ~D/~D~%" (1+ e) epochs)))))

(defun labouche-som-winner (vector &optional (net 'labouche-som))
  "Coordonnees (colonne ligne) sur la grille du neurone gagnant de NET pour
VECTOR (un vecteur d'intensite a *LABOUCHE-SOM-INPUT* bandes)."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (setf (input som) (coerce vector 'vector))
    (2d (car (id (car (find-winner som)))) (length (net som)))))


(defun winner-sequence (chant &optional (net 'labouche-som))
  "Indice (0..N-1, PAS les coordonnees (colonne ligne) de LABOUCHE-SOM-WINNER)
du neurone gagnant de NET pour chaque frame de CHANT, dans l'ordre -- la
trajectoire brute avant toute conversion en coordonnees de grille."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (mapcar (lambda (frame)
              (setf (input som) (coerce frame 'vector))
              (car (id (car (find-winner som)))))
            chant)))

;; petit test de sanite : le premier vecteur, avant et apres apprentissage --
;; pas cense converger vers une carte topologiquement fine en si peu
;; d'epoques, juste montrer que la boucle tourne et que LABOUCHE-SOM-WINNER
;; repond une case de la grille 12x12.
;;
;;   (format t "~&gagnant (avant) : ~S~%" (labouche-som-winner (first *labouche-fft*)))
;;   (train-labouche-som :epochs 20)
;;   (format t "~&gagnant (apres) : ~S~%" (labouche-som-winner (first *labouche-fft*)))

#|
;; (defvar *stop* NIL)
;; GUI SOM
(neuromuse-gui:gui 'labouche-som)
;;

;; Notes d'essais anterieurs, obtenus avec une version precedente des donnees,
;; decoupee en 3 *LABOUCHE-CHANTS* (variable et COMPARE-LABOUCHE-CHANTS-TRANSITIONS
;; n'existent plus : labouche n'est plus decoupe) :

;; APPRENTISSAGE 1
(print (time 
(train-labouche-som :epochs 100)
;; 146 seconds i7-6700HQ CPU @ 2.60GHz
))				
;; transitions des chants
(compare-labouche-chants-transitions)
: => (((0 1) 0.9159275) ((0 2) 0.9052235) ((1 2) 0.9684066))

;; APPRENTISSAGE 2
(setf (learn-fact labouche-som) .3)
(train-labouche-som :epochs 300)
(dolist (frame (car *labouche-chants*))
	     (setf (input labouche-som) (coerce frame 'vector))
	     (trace-output labouche-som "output-labouche-som-chant1@500.lisp"))

;; transitions
(compare-labouche-chants-transitions)
=> (((0 1) 0.92456686) ((0 2) 0.92515785) ((1 2) 0.96650606))

;;APPRENTISSAGE 3
(setf (learn-fact labouche-som) .2)
(setf (net-temp labouche-som) .0)
(train-labouche-som :epochs 300)
(dolist (frame (car *labouche-chants*))
	     (setf (input labouche-som) (coerce frame 'vector))
	     (trace-output labouche-som "output-labouche-som-chant1@800.lisp"))

;;transitions
(compare-labouche-chants-transitions)
; => (((0 1) 0.9091702) ((0 2) 0.91568685) ((1 2) 0.9615911))


|#

;;; Trace des output gagnants, SANS apprentissage
(defun trace-labouche-chants (&key (net 'labouche-som) (path "labouche-out.lisp")
                                   (vectors *labouche-fft*))
  "Parcourt VECTORS (toute la suite *LABOUCHE-FFT* par defaut), SANS
apprentissage, et journalise dans PATH l'activation du neurone gagnant a chaque
trame via TRACE-OUTPUT (src/read-write.lisp). PATH est ecrase au debut de
l'appel, puis rempli trame par trame. Relire avec READ-ACTIVATION-TRACE."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (ignore-errors (delete-file path))
    (dolist (frame vectors)
      (setf (input som) (coerce frame 'vector))
      (trace-output som path))
    (values som)))

;;; Trace des activations SOM, SANS apprentissage
(defun trace-labouche-activations (&key (net 'labouche-som) (path "labouche-trace.lisp")
                                        (vectors *labouche-fft*))
  "Parcourt VECTORS (toute la suite *LABOUCHE-FFT* par defaut), SANS
apprentissage (FIND-WINNER seulement, pas LEARN -- NET reste tel quel), et
journalise dans PATH l'activation de NET a chaque trame via TRACE-ACTIVATION
(src/read-write.lisp). PATH est ecrase au debut de l'appel, puis rempli trame
par trame. Relire avec READ-ACTIVATION-TRACE."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (ignore-errors (delete-file path))
    (dolist (frame vectors)
      (setf (input som) (coerce frame 'vector))
      (find-winner som)
      (trace-activation som path))
    (values som)))

;; trace activation SOM
; (trace-labouche-activations)

;;; Jouer la carte dans Pd, en OSC : examples/pd/som2osc.pd
(defun play-labouche-som (&key (net 'labouche-som) (vectors *labouche-fft*)
                               (host "127.0.0.1") (port 9001) (period *labouche-dt*)
                               (address "/neuromuse/frame") (thread t))
  "Rejoue VECTORS (toute la suite *LABOUCHE-FFT* par defaut) a travers NET,
SANS apprentissage : toutes les PERIOD secondes (une trame de 10 ms par
defaut, le tempo de l'enregistrement), FIND-WINNER sur la trame suivante, et
envoi en OSC a HOST:PORT des poids du neurone gagnant, ramenes a 0..1 --
(ADDRESS v1 ... v127), ce que examples/pd/som2osc.pd resynthetise. On entend
labouche telle que la carte la represente : chaque trame remplacee par le
spectre prototype de sa case. Echeances absolues, comme PLAY-EVENTS-OSC
(src/osc.lisp). THREAD (vrai par defaut) : lecture dans son propre thread ;
(stop-osc) l'arrete. A la fin ou a l'arret, une trame de zeros fait taire Pd."
  (let* ((som (if (symbolp net) (symbol-value net) net))
         (vectors (coerce vectors 'simple-vector))
         (step (round (* internal-time-units-per-second period)))
         (job (lambda ()
                (setf *osc-stop* nil)
                (let ((start (+ (get-internal-real-time) step)))
                  (unwind-protect
                       (dotimes (k (length vectors))
                         (when *osc-stop* (return))
                         (setf (input som) (coerce (svref vectors k) 'vector))
                         (let ((w (weights (car (find-winner som)))))
                           (wait-until (+ start (* k step)))
                           (send-osc (cons address (mapcar (lambda (x) (float (max 0 (min 1 x)) 1.0)) w))
                                     host port)))
                    (send-osc (cons address (make-list (length (input som)) :initial-element 0.0))
                              host port))))))
    (stop-osc)
    (if thread
        (setf *osc-player* (mk-process "osc-player-labouche-som" job))
        (funcall job))))

; (play-labouche-som)   ; puis (stop-osc)


;; EOF
