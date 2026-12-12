;;; rmlp-elman-jordan.lisp -- Elman, Jordan et Elman + Jordan sur deux taches de memoire
;;; (doc/mlp-recurrents.md, section 4 ; doc/rmlp-elman-vs-jordan.md).
;;;
;;; Apres (asdf:load-system :neuromuse) et (in-package :neuromuse) :
;;;   (load "examples/rmlp-elman-jordan.lisp")
;;; Quelques secondes. Imprime, pour chaque sorte de reseau et 5 graines :
;;; - la copie retardee : cible(t) = entree(t - 1), bits independants ; le hasard donne 50 % ;
;;; - le cycle : entree constante, cibles (1 0 0) (0 1 0) (0 0 1) en boucle ; apres apprentissage,
;;;   le reseau joue seul 12 pas depuis un contexte nul : part des pas dans la bonne phase
;;;   (un reseau sans memoire rend toujours la meme sortie : 1/3).

(in-package :neuromuse)

(defparameter *sortes-rmlp*
  '(:mlp :elman :jordan :jordan-force :elman-jordan :elman-jordan-force))

(defun reseau-tache (sorte in out h)
  "Un reseau de SORTE, IN entrees, OUT sorties, une couche cachee de H."
  (let ((r (if (eq sorte :mlp)
               (make-instance 'mlp :in-size in :out-size out :hidden-size (list h)
                                   :net (init-mlp-net in out h))
               (let* ((rl (ecase sorte
                            (:elman 0)
                            ((:jordan :jordan-force) :sortie)
                            ((:elman-jordan :elman-jordan-force) '(0 :sortie))))
                      (k (rmlp-taille-memoire rl (list h) out)))
                 (make-instance 'rmlp :in-size in :out-size out :hidden-size (list h)
                                      :recurrent-layer rl
                                      :recurrent-layer-activation (make-list k :initial-element 0)
                                      :net (init-mlp-net (+ in k) out h))))))
    (when (member sorte '(:jordan-force :elman-jordan-force))
      (setf (forcage r) t))
    (setf (learn-fact r) .3)
    r))

(defun remettre-contexte (r)
  (when (typep r 'rmlp)
    (setf (recurrent-layer-activation r)
          (make-list (length (recurrent-layer-activation r)) :initial-element 0))))

(defun tache-copie-retardee (sorte graine)
  "Taux de bonnes reponses sur 400 bits de test, apres 40 passes sur 400 bits."
  (setf *random-state* (sb-ext:seed-random-state graine))
  (let ((r (reseau-tache sorte 1 1 4))
        (train (loop repeat 400 collect (random 2)))
        (test (loop repeat 400 collect (random 2)))
        (ok 0) (n 0))
    (dotimes (e 40)
      (remettre-contexte r)
      (loop for (a b) on train while b
            do (setf (input r) (list b) (goal r) (list a))
               (learn r)))
    (remettre-contexte r)
    (loop for (a b) on test while b
          do (setf (input r) (list b))
             (incf n)
             (when (= a (if (> (car (run-mlp r)) .5) 1 0)) (incf ok)))
    (/ ok (float n))))

(defun tache-cycle (sorte graine)
  "Part des 12 pas joues seuls qui sont dans la bonne phase du cycle de 3."
  (setf *random-state* (sb-ext:seed-random-state graine))
  (let ((r (reseau-tache sorte 1 3 6))
        (cycle '((1 0 0) (0 1 0) (0 0 1))))
    (dotimes (e 300)
      (remettre-contexte r)
      (dotimes (k 6)
        (setf (input r) (list 1) (goal r) (nth (mod k 3) cycle))
        (learn r)))
    (remettre-contexte r)
    (/ (loop for k below 12
             count (let ((y (progn (setf (input r) (list 1)) (run-mlp r))))
                     (= (mod k 3) (position (reduce #'max y) y))))
       12.0)))

(dolist (sorte *sortes-rmlp*)
  (let ((copie (loop for g from 1 to 5 collect (tache-copie-retardee sorte g)))
        (cycle (loop for g from 1 to 5 collect (tache-cycle sorte g))))
    (format t "~&~20A copie retardee ~{~,3F ~} moyenne ~,3F | cycle ~{~,2F ~} moyenne ~,2F~%"
            sorte copie (/ (reduce #'+ copie) 5) cycle (/ (reduce #'+ cycle) 5))))
