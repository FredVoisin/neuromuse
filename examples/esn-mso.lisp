;;; Echo state network (src/esn.lisp) : prediction d'une somme de deux sinusoides
;;; incommensurables (le « multiple superimposed oscillators » des demos de Jaeger).
;;; (asdf:load-system :neuromuse) puis (load "examples/esn-mso.lisp")

(in-package :neuromuse)

(defun mso (n) (+ (sin (* 0.2d0 n)) (sin (* 0.311d0 n))))

(defun esn-mso-demo (&key (taille 200) (rayon .95) (pas 2000) (essai 500) (graine 1) (regularisation 1d-6))
  (setf *random-state* (sb-ext:seed-random-state graine))
  (let* ((net (make-instance 'esn :name 'esn-mso :in-size 1 :out-size 1 :taille taille
                             :rayon-spectral rayon :lavage 100 :regularisation regularisation))
         (entrees (list (loop for n below pas collect (list (mso n)))))
         (buts    (list (loop for n below pas collect (list (mso (1+ n)))))))
    (train-esn net entrees buts :verbose t)
    ;; un pas en avant, sur la suite qui suit l'apprentissage
    (vider-etat net)
    (loop for n from (- pas 200) below pas do (run-esn net :in (list (mso n))))   ; echauffement
    (let* ((reel (loop for n from pas below (+ pas essai) collect (mso (1+ n))))
           (predit (loop for n from pas below (+ pas essai)
                         collect (progn (run-esn net :in (list (mso n))) (first (output net)))))
           (ecart (sqrt (/ (loop for r in reel for p in predit sum (expt (- r p) 2)) essai)))
           (ecart-type (sqrt (/ (loop for r in reel sum (expt r 2)) essai)))
           ;; naif : y(n+1) = y(n)
           (naif (sqrt (/ (loop for n from pas below (+ pas essai)
                                sum (expt (- (mso (1+ n)) (mso n)) 2)) essai))))
      (format t "~&un pas : RMSE ~,5F (NRMSE ~,4F) ; naif y(n+1)=y(n) : NRMSE ~,4F~%"
              ecart (/ ecart ecart-type) (/ naif ecart-type))
      ;; boucle fermee : amorce de 200 pas reels, puis 100 pas libres
      (vider-etat net)
      (let* ((a0 (- pas 200))
             (libre (generer net 100 :amorce (loop for n from a0 below pas collect (list (mso n)))))
             (vrai (loop for n from pas below (+ pas 100) collect (mso n)))
             (e (loop for l in libre for v in vrai collect (abs (- (first l) v)))))
        (format t "~&boucle fermee : erreur absolue au pas 1 ~,4F, 10 ~,4F, 30 ~,4F, 100 ~,4F~%"
                (nth 0 e) (nth 9 e) (nth 29 e) (nth 99 e))))
    ;; propriete d'echo : deux etats initiaux differents, meme entree
    (let ((x1 (make-array taille :element-type 'double-float :initial-element 1d0))
          (x2 (make-array taille :element-type 'double-float :initial-element -1d0)))
      (vider-etat net x1)
      (loop for n below 200 do (run-esn net :in (list (mso n))))
      (let ((a (copy-seq (etat-reservoir net))))
        (vider-etat net x2)
        (loop for n below 200 do (run-esn net :in (list (mso n))))
        (format t "~&echo : ecart des etats apres 200 pas ~,2E~%"
                (sqrt (loop for u across a for v across (etat-reservoir net) sum (expt (- u v) 2))))))
    net))
