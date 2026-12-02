;;;; labouche_som.lisp - Carte auto-organisatrice (SOM) 12x12 pour apprentissage
;;;; de labouche (fft): 127 entrees, une par bande de 125 a 8000 Hz.
;;;;
;;;; examples/labouche_vecteurs.lisp n'est pas dans le depot (27 Mo) : le refaire
;;;; avec examples/labouche_spectrogramme.py a partir de labouche16k.wav (voir
;;;; examples/labouche.md).
;;;;
;;;;   (load "examples/labouche_vecteurs.lisp")   ; *labouche-freqs*, *labouche-chants*
;;;;   (load "examples/labouche_som.lisp")        ; construit labouche-som
;;;;   (train-labouche-som)                       ; quelques epoques d'apprentissage
;;;;   (labouche-som-winner (first (first *labouche-chants*)))  ; teste un vecteur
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
  ;(apply #'append *labouche-chants*))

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
         (n (length vectors)))
    (dotimes (e epochs (values som))
      (dolist (i (shuffled-indices n))
        (setf (input som) (coerce (nth i vectors) 'vector))
        (learn som))
      (when verbose (format t "~&epoch ~D/~D~%" (1+ e) epochs)))))

(defun labouche-som-winner (vector &optional (net 'labouche-som))
  "Coordonnees (colonne ligne) sur la grille du neurone gagnant de NET pour
VECTOR (un vecteur d'intensite a *LABOUCHE-SOM-INPUT* bandes)."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (setf (input som) (coerce vector 'vector))
    (2d (car (id (car (find-winner som)))) (length (net som)))))


(defun winner-sequence (chant &optional (net 'labouche-som))
  "Indice (0..N-1, PAS les coordonnees (colonne ligne) de PINSON-SOM-WINNER)
du neurone gagnant de NET pour chaque frame de CHANT, dans l'ordre -- la
trajectoire brute avant toute conversion en coordonnees de grille."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (mapcar (lambda (frame)
              (setf (input som) (coerce frame 'vector))
              (car (id (car (find-winner som)))))
            chant)))

;; petit test de sanite : le premier vecteur de chaque chant, avant et apres
;; apprentissage -- pas cense converger vers une carte topologiquement fine
;; en si peu d'epoques, juste montrer que la boucle tourne et que
;; PINSON-SOM-WINNER repond une case de la grille 12x12 a chaque fois.
;;
;;   (dolist (chant *labouche-fft*)
;;     (format t "~&gagnant (avant) : ~S~%" (labouche-som-winner (first chant))))
;;   (train-labouche-som :epochs 20)
;;   (dolist (chant *labouche-fft*)
;;     (format t "~&gagnant (apres) : ~S~%" (labouche-som-winner (first chant))))

#|
;; (defvar *stop* NIL)
;; GUI SOM
(neuromuse-gui:gui 'labouche-som)
;;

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

;;; Trace des output gagnants
(defun trace-labouche-chants (&key (net 'labouche-som) (prefix "labouche-out"))
  "Parcourt chacun des 3 chants de *PINSON-CHANTS*, SANS apprentissage et journalise
l'activation de neurone gagnant a chaque frame via TRACE-ACTIVATION (src/read-write.lisp) : un fichier par chant, PREFIX1.lisp, PREFIX2.lisp, PREFIX3.lisp -- chacun
ecrase au debut de l'appel (pas de :append d'un appel sur l'autre), puis
rempli frame par frame. Relire un fichier avec READ-ACTIVATION-TRACE."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (loop for chant in *labouche-chants*
          for i from 1
          do (let ((path (format nil "~A~D.lisp" prefix i)))
               (ignore-errors (delete-file path))
               (dolist (frame chant)
                 (setf (input som) (coerce frame 'vector))
                 (find-winner som)
		 (trace-output (neuromuse:path path)))))
    (values som)))

;;; Trace des activations SOM, SANS apprentissage : un fichier par chant
(defun trace-labouche-activations (&key (net 'labouche-som) (prefix "labouche-trace-chant"))
  "Parcourt chacun des 3 chants de *PINSON-CHANTS*, SANS apprentissage
(FIND-WINNER seulement, pas LEARN -- NET reste tel quel), et journalise
l'activation de NET a chaque frame via TRACE-ACTIVATION (src/read-write.lisp) :
un fichier par chant, PREFIX1.lisp, PREFIX2.lisp, PREFIX3.lisp -- chacun
ecrase au debut de l'appel (pas de :append d'un appel sur l'autre), puis
rempli frame par frame. Relire un fichier avec READ-ACTIVATION-TRACE."
  (let ((som (if (symbolp net) (symbol-value net) net)))
    (loop for chant in *labouche-chants*
          for i from 1
          do (let ((path (format nil "~A~D.lisp" prefix i)))
               (ignore-errors (delete-file path))
               (dolist (frame chant)
                 (setf (input som) (coerce frame 'vector))
                 (find-winner som)
                 (trace-activation som path))))
    (values som)))

;; trace activation SOM
; (trace-labouche-activations)


;; EOF
