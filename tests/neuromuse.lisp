(defpackage neuromuse-test
  (:use :cl
        :neuromuse
        :prove))
(in-package :neuromuse-test)

;; NOTE: To run this test file, execute `(asdf:test-system :neuromuse)' in your Lisp.

(plan nil)

(subtest "maths: transfer functions"
  (is (logistic 0) 0.5)
  (is (binary 1 :thresh 0) 1)
  (is (binary -1 :thresh 0) 0)
  (is (sign 1 :thresh 0) 1)
  (is (sign -1 :thresh 0) -1)
  (is (linear 2 :slope 3 :thresh 1) 5)
  (let ((anciennes (loop for x from -80 to 80 by 0.5
                         always (= (logistic x) (/ 1 (+ 1 (exp (- x))))))))
    (ok anciennes "logistique : memes valeurs qu'avant, bit pour bit, sur [-80, 80]"))
  (ok (and (< 0 (logistic -100) 1e-38) (= (logistic -1000) 0.0) (= (logistic 1000) 1.0))
      "logistique : plus de debordement de exp en simple precision (x = -100, -1000)")
  (ok (and (= (sigmoide 100) 1.0) (< (sigmoide -100) 1e-38) (= (sigmoide 1 :slope 1) (/ (exp 1) (+ (exp 1) (exp -1)))))
      "sigmoide : plus de debordement, valeurs d'avant pour |x| <= 80")
  (ok (and (= (boltzmann-distr -1 0) 0.0) (= (boltzmann-distr 1 0) 1.0) (= (boltzmann-distr 0 0) 0.5)
           (< (boltzmann-distr -5 0.01) 1e-38))
      "boltzmann : marche a temperature nulle, plus de debordement a basse temperature"))

(subtest "maths: distance & error"
  (is (euclidian (list 0 0) (list 3 4)) 5.0)
  (is (euclidian-fast (list 0 0) (list 3 4)) 25)
  (is (neuromuse-distance (list 3 4) (list 0 0)) 5.0 :test #'=
      "poids nuls : activation nulle, distance = norme de l'entree")
  (is (neuromuse-distance (list 3 4) (list 1 1)) 0.0 :test #'=
      "poids a 1 : distance nulle quelle que soit l'entree")
  (is (chebyshev (list 0 0) (list 3 4)) 4 "Tchebychev : plus grand ecart par axe")
  (is (manhattan (list 0 0) (list 3 4)) 7 "Manhattan : somme des ecarts par axe")
  (is (chebyshev (vector 0 0) (list 3 4)) 4 "Tchebychev : vecteurs et listes melanges")
  (is (cosine (list 1 0) (list 0 1)) 1 :test #'=
      "cosinus : vecteurs orthogonaux a distance 1")
  (ok (< (abs (cosine (vector 1.0 2.0) (list 2.0 4.0))) 1e-6)
      "cosinus : meme direction, distance nulle quelle que soit la norme")
  (is (cosine (list 1 0) (list -1 0)) 2 :test #'= "cosinus : vecteurs opposes a 2")
  (is (cosine (list 0 0) (list 1 2)) 1 "cosinus : vecteur nul, distance 1")
  (let ((vraie (- 1 (/ 1 (sqrt (+ 1 1d-8))))))  ; angle 1e-4 : 1 - cos = 5e-9
    (ok (< (abs (- (cosine (list 1.0 1e-4) (list 1.0 0.0)) vraie)) (* 1e-3 vraie))
        "cosinus : vecteurs presque alignes, pas de cancellation (la forme 1 - cos donnait 0)"))
  (is (euclidian (list 0 0) (list 11 0)) 11.0 :test #'=
      "sans mot-cle : distance ordinaire")
  (is (euclidian (list 0 0) (list 11 0) :side 12 :boundary :torus) 1.0 :test #'=
      "tore : (0 0) et (11 0) voisins par le bord sur une grille de 12")
  (is (euclidian (list 0 5) (list 0 2) :side 12 :boundary :torus) 3.0 :test #'=
      "tore : chemin direct quand il est le plus court")
  (is (chebyshev (list 0 0) (list 11 11) :side 12 :boundary :torus) 1
      "tore : Tchebychev, le coin oppose est un voisin direct")
  (is (manhattan (list 0 0) (list 11 11) :side 12 :boundary :torus) 2
      "tore : Manhattan, le coin oppose est a deux pas")
  (ok (< (abs (- (euclidian (list 1 1) (list 0 2) :lattice :hex) (sqrt 3))) 1e-6)
      "hexagonal : deuxieme couronne a sqrt(3) en distance euclidienne")
  (is (chebyshev (list 1 1) (list 0 2) :lattice :hex) 2
      "hexagonal : deuxieme couronne a deux pas")
  (flet ((ring (fn)
           (count-if (lambda (p) (< (abs (- (funcall fn (list 1 1) p :lattice :hex) 1)) 1e-6))
                     (loop for c from 0 to 2 append (loop for l from 0 to 2 collect (list c l))))))
    (is (ring 'euclidian) 6 "hexagonal : six voisins directs a distance euclidienne 1")
    (is (ring 'chebyshev) 6 "hexagonal : six voisins directs a un pas")
    (is (ring 'manhattan) 6 "hexagonal : Manhattan compte aussi les pas"))
  (ok (< (abs (- (euclidian (list 0 0) (list 3 0) :side 4 :lattice :hex :boundary :torus) 1)) 1e-6)
      "tore hexagonal de cote pair : voisins par le bord")
  (is-error (euclidian (list 0 0) (list 2 0) :side 3 :lattice :hex :boundary :torus) 'error
            "tore hexagonal de cote impair refuse")
  (is-error (euclidian (list 0 0) (list 2 0) :boundary :torus) 'error
            "tore sans :side refuse")
  (is (check-error (vector 1.0 2.0) (vector 1.0 2.0) 0.01) 0
      "identical vectors have zero error")
  (is (check-error (vector 0.0 0.0) (vector 1.0 1.0) 0.01) 2.0
      "error sums per-element absolute differences above tolerance")
  (is (compare-vectors (list 1 2 3) (list 1 2 3)) (list 0 0 0))
  (is (compare-vectors (list 1 2 3) (list 1 9 3)) (list 0 1 0)))

(subtest "maths: clip, scale, normalize, noise"
  (is (clip 5) 1)
  (is (clip -1) 0)
  (is (clip 0.5) 0.5)
  (is (scale 5 0 10 0 1) 0.5)
  (is (normalize (list 0 5 10)) (list 0.0 0.5 1.0) :test #'equal)
  (is (noise 5.0 0.0) 5.0 "zero noise leaves a number unchanged")
  (is (noise 5 nil) 5 "nil p is a no-op"))

(subtest "maths: SOM topology helpers"
  (let ((coords (2d 4 25)))
    (is (d2 (first coords) (second coords) 25) 4
        "2d/d2 round-trip on a perfect-square grid"))
  (is (find (list 2) (voisins (list 2) 1 5) :test #'equal) (list 2)
      "voisins includes the origin position itself" :test #'equal)
  (is (length (voisins (list 2) 1 5)) 3
      "voisins with radius 1 covers position, -1 and +1"))

(subtest "maths: matrix/vector algebra"
  (is (multiply-2-vectors (list 1 2 3) (list 4 5 6)) (list 4 10 18) :test #'equal)
  (is (substract-2-vectors (list 5 5 5) (list 1 2 3)) (list 4 3 2) :test #'equal)
  (is (hadamar-product (list (list 1 2) (list 3 4)) (list (list 1 1) (list 1 1)))
      (list (list 1 2) (list 3 4)) :test #'equal))

(subtest "misc: string/wire formatting"
  (is (split "a b  c") (list "a" "b" "c") :test #'equal)
  (is (st2list "1 2 3") (list 1 2 3) :test #'equal))

;;; à ajouter dans tests/neuromuse.lisp (après les subtests existants, avant (finalize))

(subtest "perceptron"
  (let ((p (make-instance 'perceptron :in-size 3 :out-size 2
                          :net (list (list 1 -1) (list 1 -1) (list -3 1)))))
    (is (perceptron-activity p :in '(1 1 0)) '(2 -2)
        "activité = somme pondérée des entrées, par cellule de sortie")
    (is (run-perceptron p :in '(1 1 0)) '(1 0)
        "sortie binaire : 1 si activité > 0")
    (is (run-perceptron p :in #(1 0 1)) '(0 0)
        "les stimuli peuvent être des vecteurs (comme en 1999)"))
  ;; exemple de perceptron.lisp (IRCAM, mars 1999) : 4 rétines de 30 cellules,
  ;; linéairement séparables -> convergence garantie (théorème du perceptron)
  (let* ((retines (list (loop for i below 30 collect (if (zerop (mod i 5)) 1 0))
                        (loop for i below 30 collect (if (= 2 (mod i 5)) 1 0))
                        (make-list 30 :initial-element 0)
                        (make-list 30 :initial-element 1)))
         (buts '((1 0 0) (0 1 0) (0 0 0) (0 0 1)))
         (p (make-instance 'perceptron :in-size 30 :out-size 3
                           :net (init-perceptron-net 30 3))))
    (train-perceptron p retines buts)
    (is (second (last-stop p)) 'completed "l'apprentissage converge")
    (is (mapcar #'(lambda (r) (run-perceptron p :in r)) retines) buts
        "chaque rétine donne sa sortie apprise"))
  ;; regle :calcraft (perceptron a marge, Calcraft et al. 2009) : memes retines
  (let* ((retines (list (loop for i below 30 collect (if (zerop (mod i 5)) 1 0))
                        (loop for i below 30 collect (if (= 2 (mod i 5)) 1 0))
                        (make-list 30 :initial-element 1)))
         (buts '((1 0 0) (0 1 0) (0 0 1)))
         (p (make-instance 'perceptron :in-size 30 :out-size 3 :bias t :regle :calcraft
                           :net (init-perceptron-net 30 3 :bias t))))
    (train-perceptron p retines buts)
    (is (second (last-stop p)) 'completed "calcraft : l'apprentissage converge (toutes les marges atteintes)")
    (is (mapcar #'(lambda (r) (run-perceptron p :in r)) retines) buts
        "calcraft : chaque rétine donne sa sortie apprise")
    (ok (every (lambda (r b) (every (lambda (h tj) (>= (* h (- (* 2 tj) 1)) 10))
                                    (perceptron-activity p :in r) b))
               retines buts)
        "calcraft : chaque champ est du bon côté avec une marge >= 10"))
  ;; la marge rend le perceptron plus robuste au bruit que Rosenblatt
  (flet ((robustesse (regle)
           (let ((*random-state* (sb-ext:seed-random-state 5)))
             (let* ((motifs (loop repeat 10 collect (loop repeat 40 collect (random 2))))
                    (buts (loop repeat 10 collect (loop repeat 4 collect (random 2))))
                    (p (make-instance 'perceptron :in-size 40 :out-size 4 :bias t :regle regle
                                      :net (init-perceptron-net 40 4 :bias t))))
               (train-perceptron p motifs buts)
               (/ (loop repeat 20
                        sum (loop for m in motifs for b in buts
                                  count (equal b (run-perceptron
                                                  p :in (mapcar (lambda (x) (if (< (random 1.0) .1) (- 1 x) x)) m)))))
                  200.0)))))
    (ok (> (robustesse :calcraft) (+ (robustesse :rosenblatt) .2))
        "10 % de bruit : calcraft classe nettement mieux que rosenblatt"))
  ;; biais : le ET logique n'est apprenable qu'avec un biais ; le OU EXCLUSIF
  ;; ne l'est jamais (non linéairement séparable, Minsky & Papert 1969)
  (let ((entrees '((0 0) (0 1) (1 0) (1 1)))
        (p (make-instance 'perceptron :in-size 2 :out-size 1 :bias t
                          :net (list (list 1) (list 1) (list -1.5)))))
    (is (length (net p)) 3 "le biais ajoute une ligne au réseau")
    (is (mapcar #'(lambda (e) (run-perceptron p :in e)) entrees)
        '((0) (0) (0) (1))
        "le biais est une entrée à 1 ajoutée au stimulus")
    (flet ((apprend (buts bias)
             (let ((q (make-instance 'perceptron :in-size 2 :out-size 1 :bias bias
                                     :net (init-perceptron-net 2 1 :bias bias))))
               (train-perceptron q entrees buts)
               (second (last-stop q)))))
      (is (apprend '((0) (0) (0) (1)) t) 'completed "ET appris avec biais")
      (is (apprend '((0) (0) (0) (1)) nil) 'interrupted "ET inapprenable sans biais")
      (is (apprend '((0) (1) (1) (0)) t) 'interrupted "OU exclusif inapprenable"))))

(subtest "mlp: construction and shape"
  (make-mlp mlp-shape-test 3 2 4)
  (is (in-size mlp-shape-test) 3)
  (is (out-size mlp-shape-test) 2)
  (is (hidden-size mlp-shape-test) (list 4) :test #'equal)
  (is (length (net mlp-shape-test)) 2
      "one weight matrix input->hidden, one hidden->output")
  (setf (input mlp-shape-test) (list 0.1 0.2 0.3))
  (let ((out (run-mlp mlp-shape-test)))
    (is (length out) 2 "run-mlp produces one output per out-size")))

(subtest "mlp: backpropagation reduces XOR error"
  ;; deterministic weight init and pattern order so this is not flaky
  (setf *random-state* (sb-ext:seed-random-state 42))
  (make-mlp mlp-xor-test 2 1 2)
  (setf (learn-fact mlp-xor-test) 0.4
        (threshold mlp-xor-test) 0.01)
  (setf (input mlp-xor-test) (list 0 0) (goal mlp-xor-test) (list 0))
  (learn mlp-xor-test)  ;; renvoie mlp-xor-test ; l'erreur du pas est dans current-error
  (let ((e0 (current-error mlp-xor-test)))
    (dotimes (i 2000)
      (dolist (pattern (list (list (list 0 0) (list 0))
                              (list (list 1 0) (list 1))
                              (list (list 0 1) (list 1))
                              (list (list 1 1) (list 0))))
        (setf (input mlp-xor-test) (first pattern)
              (goal mlp-xor-test) (second pattern))
        (learn mlp-xor-test)))
    (setf (input mlp-xor-test) (list 0 0) (goal mlp-xor-test) (list 0))
    (learn mlp-xor-test)
    (let ((e1 (current-error mlp-xor-test)))
      (ok (< e1 e0) "error on (0 0) after training is lower than before training"))))

(subtest "mlp: gradient exact (derivee depuis les sommes ponderees, pente)"
  ;; la correction de LEARN, divisee par LEARN-FACT, contre -dE/dw en
  ;; differences finies, poids en double ; trois couches cachees de tailles
  ;; differentes (la 3e lisait la mauvaise couche avant dec. 2026) et des pentes
  ;; differentes de 1 (la derivee l'ignorait)
  (labels ((en-double (x) (if (listp x) (mapcar #'en-double x) (float x 1d0)))
           (ecart (slope hid out tailles &optional out-slope)
             (let* ((*random-state* (sb-ext:seed-random-state 1))
                    (m (make-instance 'mlp :in-size 3 :out-size 2 :hidden-size tailles
                                           :net (apply #'init-mlp-net 3 2 tailles)))
                    (x (list 0.3d0 -0.7d0 0.9d0)) (g (list 0.2d0 0.8d0)) (lf 1d-3) (pire 0d0) (gmax 0d0))
               (setf (net m) (en-double (net m)) (slope m) slope (out-slope m) out-slope (hidden-fun m) hid (out-fun m) out
                     (threshold m) 0 (learn-fact m) lf (input m) x (goal m) g)
               (flet ((e () (* 0.5 (loop for a in (run-mlp m :in x) for b in g sum (expt (- b a) 2)))))
                 (let ((w0 (copy-tree (net m))))
                   (learn m)
                   (let ((w1 (net m)))
                     (setf (net m) (copy-tree w0))
                     (loop for c below (length w0)
                           do (loop for i below (length (nth c w0))
                                    do (loop for j below (length (nth i (nth c w0)))
                                             do (let ((w (nth j (nth i (nth c (net m))))) (h 1d-6))
                                                  (setf (nth j (nth i (nth c (net m)))) (+ w h))
                                                  (let ((ep (e)))
                                                    (setf (nth j (nth i (nth c (net m)))) (- w h))
                                                    (let ((num (- (/ (- ep (e)) (* 2 h))))
                                                          (ana (/ (- (nth j (nth i (nth c w1))) w) lf)))
                                                      (setf (nth j (nth i (nth c (net m)))) w
                                                            pire (max pire (abs (- num ana)))
                                                            gmax (max gmax (abs num)))))))))
                     (/ pire gmax)))))))
    (ok (< (ecart 2.5 #'logistic #'logistic '(4 5 3)) 1e-6)
        "logistique, pente 2.5, trois couches cachees : gradient exact")
    (ok (< (ecart 0.5 #'logistic #'logistic '(4 5 3)) 1e-6) "logistique, pente 0.5")
    (ok (< (ecart 2.5 #'logistic #'linear '(6)) 1e-6) "sortie lineaire, pente 2.5")
    (ok (< (ecart 0.5 #'relu #'linear '(6)) 1e-6) "couche cachee relu, pente 0.5")
    (ok (< (ecart 2.5 #'softplus #'logistic '(4 5 3)) 1e-6) "couches cachees softplus, pente 2.5")
    (ok (< (ecart 0.5 #'softplus #'softplus '(6)) 1e-6) "sortie softplus, pente 0.5")
    (ok (< (ecart 3.0 #'relu #'logistic '(4 5) 0.4) 1e-6) "pentes separees : cachees relu 3, sortie logistique 0.4")
    (ok (< (ecart 0.25 #'logistic #'logistic '(5) 2.0) 1e-6) "pentes separees : cachees 0.25, sortie 2"))
  ;; une seule pente : avec cachees relu et sortie logistique, elle s'annule (une couche cachee) ;
  ;; avec OUT-SLOPE, la pente des cachees agit
  (flet ((sortie (slope out-slope)
           (let* ((*random-state* (sb-ext:seed-random-state 3))
                  (m (make-instance 'mlp :in-size 2 :out-size 1 :hidden-size '(6) :net (init-mlp-net 2 1 6))))
             (setf (hidden-fun m) #'relu (slope m) slope (out-slope m) out-slope)
             (car (run-mlp m :in (list .4 -.3))))))
    (is (sortie 4 nil) (sortie 1 nil) "une seule pente : relu x4 et sortie /4 s'annulent")
    (ok (> (abs (- (sortie 4 1) (sortie 1 1))) 1e-3) "out-slope fixee : la pente des couches cachees agit"))
  (ok (and (< (abs (- (softplus 30.0) 30.0)) 1e-5) (< (softplus -30.0) 1e-12) (plusp (softplus -30.0))
           (< (abs (- (softplus 0.0) (log 2.0))) 1e-7) (< (abs (- (softplus 200.0) 200.0)) 1e-4)
           (< (abs (- (softplus 1.0 :slope 2 :thresh 1) (log (+ 1 (exp 1.0))))) 1e-6))
      "softplus : relu loin du seuil, log 2 en 0, pas de debordement, memes slope/thresh que relu")
  (ok (< (abs (- (derivee-logistique 20) (let ((s (/ 1 (+ 1 (exp -20d0))))) (* s (- 1 s))))) 1e-15)
      "derivee de la logistique en saturation : exacte (o (1 - o) donnait 0 en simple)"))

(subtest "mlp: radius generalise depuis ANN (diffusion gaussienne de la correction)"
  (is (radius mlp-xor-test) 0 "mlp herite le defaut neutre d'ANN, radius n'affecte rien par defaut")
  (setf *random-state* (sb-ext:seed-random-state 7))
  (make-mlp mlp-radius-off 2 1 3)
  (setf (learn-fact mlp-radius-off) 0.5 (radius mlp-radius-off) 0
        (input mlp-radius-off) (list 1 0) (goal mlp-radius-off) (list 1))
  (learn mlp-radius-off)
  (setf *random-state* (sb-ext:seed-random-state 7))
  (make-mlp mlp-radius-on 2 1 3)
  (setf (learn-fact mlp-radius-on) 0.5 (radius mlp-radius-on) 2
        (input mlp-radius-on) (list 1 0) (goal mlp-radius-on) (list 1))
  (learn mlp-radius-on)
  (ok (not (equal (net mlp-radius-off) (net mlp-radius-on)))
      "a graine et entree identiques, RADIUS > 0 change les poids appris (correction diffusee)")
  (is (current-error mlp-radius-off) (current-error mlp-radius-on) :test #'=
      "l'erreur du pas (calculee avant la mise a jour) ne depend pas de RADIUS"))

(subtest "mlp: biais des cellules cachees"
  ;; la correction de LEARN (poids et biais), divisee par LEARN-FACT, contre -dE/dp en
  ;; differences finies ; contexte fixe pour le rmlp
  (labels ((en-double (x) (if (listp x) (mapcar #'en-double x) (float x 1d0)))
           (ecart (m x g)
             (let ((lf 1d-3) (pire 0d0) (gmax 0d0)
                   (ctx (when (typep m 'rmlp) (copy-list (recurrent-layer-activation m)))))
               (setf (net m) (en-double (net m)) (biais m) (en-double (biais m))
                     (threshold m) 0 (learn-fact m) lf (input m) x (goal m) g)
               (labels ((e () (when ctx (setf (recurrent-layer-activation m) (copy-list ctx)))
                          (* 0.5 (loop for a in (run-mlp m :in x) for b in g sum (expt (- b a) 2))))
                        (places () ; (lecteur . ecrivain) de chaque parametre
                          (append
                           (loop for c below (length (net m))
                                 append (loop for i below (length (nth c (net m)))
                                              append (loop for j below (length (nth i (nth c (net m))))
                                                           collect (let ((c c) (i i) (j j))
                                                                     (cons (lambda () (nth j (nth i (nth c (net m)))))
                                                                           (lambda (v) (setf (nth j (nth i (nth c (net m)))) v)))))))
                           (loop for c below (length (biais m))
                                 append (loop for i below (length (nth c (biais m)))
                                              collect (let ((c c) (i i))
                                                        (cons (lambda () (nth i (nth c (biais m))))
                                                              (lambda (v) (setf (nth i (nth c (biais m))) v)))))))))
                 (let ((w0 (copy-tree (net m))) (b0 (copy-tree (biais m))) avant apres)
                   (setf avant (mapcar (lambda (p) (funcall (car p))) (places)))
                   (when ctx (setf (recurrent-layer-activation m) (copy-list ctx)))
                   (learn m)
                   (setf apres (mapcar (lambda (p) (funcall (car p))) (places))
                         (net m) (copy-tree w0) (biais m) (copy-tree b0))
                   (loop for p in (places) for v0 in avant for v1 in apres
                         do (let ((h 1d-6))
                              (funcall (cdr p) (+ v0 h))
                              (let ((ep (e)))
                                (funcall (cdr p) (- v0 h))
                                (let ((num (- (/ (- ep (e)) (* 2 h)))) (ana (/ (- v1 v0) lf)))
                                  (funcall (cdr p) v0)
                                  (setf pire (max pire (abs (- num ana))) gmax (max gmax (abs num)))))))
                   (/ pire gmax))))))
    (let* ((*random-state* (sb-ext:seed-random-state 5))
           (m (make-instance 'mlp :in-size 3 :out-size 2 :hidden-size '(4 5) :net (init-mlp-net 3 2 4 5)
                                  :biais (list (list .3 -.2 .1 .4) (list -.1 .2 .5 -.3 .05)))))
      (setf (hidden-fun m) #'relu (slope m) 1.5 (out-slope m) .7)
      (ok (< (ecart m (list .3d0 -.7d0 .9d0) (list .2d0 .8d0)) 1e-6) "mlp, deux couches relu : gradient des poids et des biais exact"))
    (let* ((*random-state* (sb-ext:seed-random-state 6)))
      (make-rmlp rmlp-biais-test 3 2 (0 :sortie) 4)
      (setf (biais rmlp-biais-test) (list (list .2 -.4 .1 .3)) (slope rmlp-biais-test) 2.0
            (recurrent-layer-activation rmlp-biais-test) (list .1d0 .4d0 .2d0 .6d0 .3d0 .7d0))
      (ok (< (ecart rmlp-biais-test (list .5d0 .1d0 -.4d0) (list .9d0 .1d0)) 1e-6)
          "rmlp Elman + Jordan : gradient des poids et des biais exact")))
  ;; BIAIS T : nuls au depart, meme premier pas que sans biais ; puis appris ; clear les remet a zero
  (flet ((reseau (b)
           (let ((*random-state* (sb-ext:seed-random-state 7)))
             (make-instance 'mlp :in-size 2 :out-size 1 :hidden-size '(3 2) :net (init-mlp-net 2 1 3 2) :biais b))))
    (let ((a (reseau nil)) (b (reseau t)))
      (is (run-mlp b :in (list .2 .9)) (run-mlp a :in (list .2 .9)) "biais t : nuls au depart, meme sortie" :test #'equal)
      (is (mapcar #'length (biais b)) '(3 2) "biais t : un par cellule cachee")
      (setf (learn-fact b) .5 (input b) (list .2 .9) (goal b) (list .9))
      (learn b)
      (ok (some (lambda (v) (/= v 0)) (apply #'append (biais b))) "learn corrige les biais")
      (let ((*standard-output* (make-broadcast-stream))) (clear b))
      (is (biais-mlp b) '((0.0 0.0 0.0) (0.0 0.0)) "clear remet les biais a zero" :test #'equal))))

(subtest "make-mlp, make-rmlp : fonctions de transfert en options"
  (make-mlp mlp-fun-test 3 1 8 8 :hidden-fun relu :out-fun #'linear)
  (is (list (hidden-fun mlp-fun-test) (out-fun mlp-fun-test) (hidden-size mlp-fun-test))
      (list #'relu #'linear '(8 8)) "make-mlp : :hidden-fun relu, :out-fun #'linear, tailles (8 8)" :test #'equal)
  (make-mlp mlp-fun-defaut-test 2 1 3)
  (is (list (hidden-fun mlp-fun-defaut-test) (out-fun mlp-fun-defaut-test))
      (list #'logistic #'logistic) "make-mlp sans option : logistic" :test #'equal)
  (make-rmlp rmlp-fun-test 3 2 (0 :sortie) 4 :hidden-fun 'softplus)
  (is (list (hidden-fun rmlp-fun-test) (out-fun rmlp-fun-test) (hidden-size rmlp-fun-test))
      (list #'softplus #'logistic '(4)) "make-rmlp : :hidden-fun 'softplus" :test #'equal)
  (make-mlp mlp-pente-test 2 1 4 3 :slope 0.25 :biais t)
  (is (list (slope mlp-pente-test) (biais-mlp mlp-pente-test) (hidden-size mlp-pente-test))
      (list 0.25 '((0.0 0.0 0.0 0.0) (0.0 0.0 0.0)) '(4 3)) "make-mlp : :slope 0.25, :biais t" :test #'equal)
  (make-rmlp rmlp-pente-test 2 1 0 3 :biais '((.1 .2 .3)) :slope 2)
  (is (list (slope rmlp-pente-test) (biais rmlp-pente-test))
      (list 2 '((.1 .2 .3))) "make-rmlp : :slope 2, :biais en liste" :test #'equal)
  (make-mlp mlp-sans-biais-test 2 1 3)
  (is (list (slope mlp-sans-biais-test) (biais mlp-sans-biais-test)) (list 1.0 nil)
      "make-mlp sans option : pente 1.0, pas de biais" :test #'equal)
  (is-error (macroexpand-1 '(make-mlp mlp-fun-erreur-test 2 1 3 :fonction relu)) 'error "option inconnue : erreur"))

(subtest "rmlp: construction and run"
  (make-rmlp rmlp-test 2 1 0 3)
  (is (recurrent-layer rmlp-test) 0)
  (setf (input rmlp-test) (list 0.1 0.2))
  (let ((out (run-mlp rmlp-test)))
    (is (length out) 1)))

(subtest "rmlp: Jordan, Elman + Jordan, amortissement, forcage, meme pas"
  (setf *random-state* (sb-ext:seed-random-state 21))
  (make-rmlp rmlp-jordan-test 3 2 :sortie 4)
  (make-rmlp rmlp-ej-test 3 2 (0 :sortie) 4)
  (is (length (recurrent-layer-activation rmlp-jordan-test)) 2 "Jordan : contexte de la taille de la sortie")
  (is (length (first (first (net rmlp-jordan-test)))) 5 "Jordan : 3 entrees + 2 de contexte")
  (is (length (recurrent-layer-activation rmlp-ej-test)) 6 "Elman + Jordan : 4 caches + 2 sorties")
  ;; Jordan sans amortissement : le contexte est la sortie
  (setf (input rmlp-jordan-test) (list .1 .5 .9))
  (let ((y (run-mlp rmlp-jordan-test)))
    (is (recurrent-layer-activation rmlp-jordan-test) y "Jordan : contexte = sortie du pas" :test #'equal))
  ;; Elman + Jordan : couches cachees puis sortie
  (setf (input rmlp-ej-test) (list .1 .5 .9))
  (let ((y (run-mlp rmlp-ej-test)))
    (is (last (recurrent-layer-activation rmlp-ej-test) 2) y "Elman + Jordan : la sortie en fin de contexte"
        :test #'equal))
  ;; amortissement : c <- mu c + (1 - mu) y
  (setf (amortissement rmlp-jordan-test) .5
        (recurrent-layer-activation rmlp-jordan-test) (list 0 0))
  (let* ((y1 (progn (setf (input rmlp-jordan-test) (list .2 .2 .2)) (copy-list (run-mlp rmlp-jordan-test))))
         (c1 (copy-list (recurrent-layer-activation rmlp-jordan-test)))
         (y2 (progn (setf (input rmlp-jordan-test) (list .7 .1 .4)) (copy-list (run-mlp rmlp-jordan-test)))))
    (ok (and (every (lambda (c y) (< (abs (- c (* .5 y))) 1e-6)) c1 y1)
             (every (lambda (c c0 y) (< (abs (- c (+ (* .5 c0) (* .5 y)))) 1e-6))
                    (recurrent-layer-activation rmlp-jordan-test) c1 y2))
        "amortissement : contexte = mu . contexte + (1 - mu) . sortie"))
  ;; forcage : apres LEARN, le contexte est la cible
  (setf (amortissement rmlp-jordan-test) 0 (forcage rmlp-jordan-test) t (learn-fact rmlp-jordan-test) .5
        (input rmlp-jordan-test) (list .3 .3 .3) (goal rmlp-jordan-test) (list .9 .1))
  (learn rmlp-jordan-test)
  (is (recurrent-layer-activation rmlp-jordan-test) (list .9 .1) "forcage : la cible entre dans le contexte"
      :test #'equal)
  ;; LEARN puis RUN-MLP sans nouvelle entree : le meme pas, la memoire n'avance qu'une fois
  (let ((avant (copy-list (contexte-utilise rmlp-jordan-test))))
    (run-mlp rmlp-jordan-test)
    (is (recurrent-layer-activation rmlp-jordan-test) (list .9 .1)
        "learn puis run-mlp : la memoire n'avance qu'une fois" :test #'equal)
    (is (contexte-utilise rmlp-jordan-test) avant "run-mlp sur le meme pas : le contexte de learn" :test #'equal)
    (setf (input rmlp-jordan-test) (list .3 .3 .3))
    (let ((y (run-mlp rmlp-jordan-test)))
      (is (recurrent-layer-activation rmlp-jordan-test) y "nouvelle entree : la memoire avance" :test #'equal)))
  ;; gradient : la correction de LEARN contre -dE/dw, contexte fixe (Elman + Jordan, pente 2)
  (labels ((en-double (x) (if (listp x) (mapcar #'en-double x) (float x 1d0))))
    (let* ((r (progn (make-rmlp rmlp-grad-test 3 2 (0 :sortie) 4 3) rmlp-grad-test))
           (x (list .3d0 -.7d0 .9d0)) (g (list .2d0 .8d0)) (lf 1d-3) (pire 0d0) (gmax 0d0))
      (setf (net r) (en-double (net r)) (slope r) 2.5 (threshold r) 0 (learn-fact r) lf
            (recurrent-layer-activation r) (list .1d0 .4d0 .2d0 .6d0 .3d0 .7d0 .5d0)
            (input r) x (goal r) g)
      (let ((c (copy-list (recurrent-layer-activation r))))
        (flet ((e () (setf (recurrent-layer-activation r) (copy-list c))
                 (* 0.5 (loop for a in (run-mlp r :in x) for b in g sum (expt (- b a) 2)))))
          (let ((w0 (copy-tree (net r))))
            (learn r)
            (let ((w1 (net r)))
              (setf (net r) (copy-tree w0))
              (loop for k below (length w0)
                    do (loop for i below (length (nth k w0))
                             do (loop for j below (length (nth i (nth k w0)))
                                      do (let ((w (nth j (nth i (nth k (net r))))) (h 1d-6))
                                           (setf (nth j (nth i (nth k (net r)))) (+ w h))
                                           (let ((ep (e)))
                                             (setf (nth j (nth i (nth k (net r)))) (- w h))
                                             (let ((num (- (/ (- ep (e)) (* 2 h))))
                                                   (ana (/ (- (nth j (nth i (nth k w1))) w) lf)))
                                               (setf (nth j (nth i (nth k (net r)))) w
                                                     pire (max pire (abs (- num ana)))
                                                     gmax (max gmax (abs num)))))))))
              (ok (< (/ pire gmax) 1e-6) "rmlp Elman + Jordan, deux couches cachees : gradient exact sur un pas")))))))
  ;; Jordan force apprend un cycle a entree constante, puis le rejoue seul
  (setf *random-state* (sb-ext:seed-random-state 4))
  (make-rmlp rmlp-cycle-test 1 3 :sortie 6)
  (let ((r rmlp-cycle-test)
        (cycle '((1 0 0) (0 1 0) (0 0 1))))
    (setf (forcage r) t (learn-fact r) .5)
    (dotimes (e 300)
      (setf (recurrent-layer-activation r) (list 0 0 0))
      (dotimes (k 6)
        (setf (input r) (list 1) (goal r) (nth (mod k 3) cycle))
        (learn r)))
    (setf (recurrent-layer-activation r) (list 0 0 0))
    (let ((joue (loop repeat 6
                      collect (let ((y (progn (setf (input r) (list 1)) (run-mlp r))))
                                (position (reduce #'max y) y)))))
      (is joue '(0 1 2 0 1 2) "Jordan force : rejoue seul le cycle appris (entree constante)" :test #'equal)))
  ;; save d'un rmlp Elman + Jordan : relu comme rmlp, memes reglages, meme sortie
  (make-rmlp rmlp-save-test 3 2 (0 :sortie) 4)
  (setf (amortissement rmlp-save-test) .3 (forcage rmlp-save-test) t (bruit-forcage rmlp-save-test) .05
        (out-slope rmlp-save-test) .5
        (input rmlp-save-test) (list .2 .4 .6))
  (run-mlp rmlp-save-test)
  (let ((chemin (format nil "/tmp/neuromuse-rmlp-save-~D.lisp" (random 1000000))))
    (save rmlp-save-test chemin)
    (let ((relu (with-open-file (f chemin) (read f) (eval (read f)))))
      (delete-file chemin)
      (is (type-of relu) 'rmlp "save : relu comme rmlp")
      (is (list (recurrent-layer relu) (amortissement relu) (forcage relu) (bruit-forcage relu)
                (recurrent-layer-activation relu) (net relu) (out-slope relu))
          (list (recurrent-layer rmlp-save-test) (amortissement rmlp-save-test) (forcage rmlp-save-test)
                (bruit-forcage rmlp-save-test) (recurrent-layer-activation rmlp-save-test) (net rmlp-save-test)
                (out-slope rmlp-save-test))
          "save : memes reglages, meme contexte, memes poids" :test #'equal)
      (setf (input relu) (list .1 .1 .1) (input rmlp-save-test) (list .1 .1 .1))
      (is (run-mlp relu) (run-mlp rmlp-save-test) "save : meme pas suivant" :test #'equal))))

(subtest "som: construction, activation, winner"
  (let ((s (make-instance 'som :name 'som-shape-test)))
    (init s :size 4 :input 3)
    (is (length (net s)) 4 "net has one neuron per grid cell")
    (setf (input s) (coerce (list 0.1 0.5 0.9) 'vector))
    (let ((a (activation s)))
      (is (length a) 4 "one activation vector per neuron")
      (is (length (first a)) 3 "each activation vector has one value per input"))
    (let ((winner (find-winner s)))
      (is (length winner) 2 "find-winner returns (neuron distance)")
      (is (type-of (first winner)) 'neuron :test #'eq))))

(subtest "som: distance euclidienne par defaut, distance neuromuse en option"
  (let ((s (make-instance 'som :name 'som-metric-test :size 4 :input 3)))
    (is (distance s) 'euclidian "distance euclidienne d(x, w) par defaut")
    (is (error-scaling s) :normalized "pilotage par l'erreur normalise par defaut")
    ;; le neurone 2 recoit exactement l'entree comme poids
    (loop for synapse in (net (nth 2 (net s)))
          for v in '(0.1 0.5 0.9)
          do (setf (cadr synapse) v))
    (setf (input s) (coerce (list 0.1 0.5 0.9) 'vector))
    (let ((w (find-winner s)))
      (is (car (id (first w))) 2 "le neurone dont les poids valent l'entree gagne")
      (is (second w) 0.0 "a distance nulle"))
    (is (output (nth 2 (net s))) (activation s :n 2)
        "(output neurone) = l'activation entree*poids, comme avant")
    (is (weights (nth 2 (net s))) (list 0.1 0.5 0.9)
        "WEIGHTS lit les poids du neurone")
    ;; reglage historique : distance a l'activation x*w
    (setf (distance s) 'neuromuse-distance)
    (let* ((w (find-winner s))
           (k (car (id (first w)))))
      (is (second w) (euclidian (input s) (activation s :n k)) :test #'=
          "NEUROMUSE-DISTANCE mesure d(x, x*w), comme avant"))))

(subtest "som: learn, voisinage normalise, erreur nulle"
  (let ((s (make-instance 'som :name 'som-learn-test :size 9 :input 3)))
    (setf (learn-fact s) 0.5
          (radius s) 1
          (input s) (coerce (list 0.2 0.4 0.6) 'vector))
    (let ((before (second (find-winner s))))
      (learn s)
      (ok (< (second (find-winner s)) before) "le gagnant se rapproche de l'entree")
      (is (max-error s) before "MAX-ERROR retient l'erreur du gagnant"))
    (is (neighbourhood-width s (max-error s)) 1 :test #'=
        "a erreur maximale, la largeur vaut RADIUS")
    (is (neighbourhood-width s (/ (max-error s) 2)) 0.5 :test #'=
        "a mi-erreur, la moitie de RADIUS")
    ;; entree egale aux poids d'un neurone : erreur nulle, LEARN ne doit pas echouer
    (setf (input s) (coerce (mapcar #'cadr (net (nth 4 (net s)))) 'vector))
    (ok (learn s) "LEARN passe avec une erreur nulle")
    (setf (distance s) 'neuromuse-distance
          (error-scaling s) :raw)
    (ok (learn s) "le reglage historique (NEUROMUSE-DISTANCE, :RAW) tourne toujours")))

(subtest "som: distance sur la grille"
  (let ((s (make-instance 'som :name 'som-grid-test :size 9 :input 3)))
    (is (grid-distance s) 'euclidian "grille euclidienne par defaut")
    ;; carte 3x3, gagnant au centre (1 1), rayon 1, largeur pleine : avec
    ;; Tchebychev, coin (0 0) et bord (1 0) sont a la meme distance, donc
    ;; recoivent la meme correction ; en euclidien, le coin en recoit moins
    (flet ((correction (fn voisin)
             (neighbourhood-correction 1.0 1 (funcall fn voisin (list 1 1)))))
      (is (correction 'chebyshev (list 0 0)) (correction 'chebyshev (list 1 0))
          "Tchebychev : coin et bord a egalite" :test #'=)
      (ok (< (correction 'euclidian (list 0 0)) (correction 'euclidian (list 1 0)))
          "euclidien : le coin est moins corrige que le bord"))
    (setf (grid-distance s) 'chebyshev
          (learn-fact s) 0.5
          (radius s) 1
          (input s) (coerce (list 0.2 0.4 0.6) 'vector))
    (ok (learn s) "LEARN tourne avec une grille de Tchebychev")))

(subtest "som: topologie de la grille dans LEARN"
  (is (length (voisins (list 0 0) 1 4)) 4
      "grille bornee : fenetre coupee au coin, sans doublon")
  (is (length (voisins (list 0 5) 2 12)) 15
      "grille bornee : fenetre coupee au bord, sans doublon")
  (is (length (voisins (list 0 0) 1 4 :boundary :torus)) 9 "tore : fenetre 3x3 complete au coin")
  (ok (member (list 3 3) (voisins (list 0 0) 1 4 :boundary :torus) :test #'equal)
      "tore : le coin oppose est dans la fenetre")
  (is (length (voisins (list 0 0) 1 2 :boundary :torus)) 4 "tore : sans doublon quand la fenetre deborde")
  (let ((s (make-instance 'som :name 'som-torus-test :size 16 :input 3)))
    (setf (learn-fact s) 0.5
          (radius s) 1
          (input s) (coerce (list 0.2 0.4 0.6) 'vector))
    (setf (topology s) '(16 2 :boundary :torus))
    (ok (learn s) "LEARN tourne sur un tore")
    (init s :size 16 :input 3)
    (is (topology s) '(16 2 :boundary :torus) "INIT conserve la topologie de la grille")
    (setf (input s) (coerce (list 0.2 0.4 0.6) 'vector)
          (topology s) '(16 2 :lattice :hex :boundary :torus)
          (grid-distance s) 'chebyshev)
    (ok (learn s) "LEARN tourne sur un tore hexagonal, en pas hexagonaux")
    (setf (topology s) '(16 2 :lattice :triangle))
    (is-error (learn s) 'error "pavage inconnu refuse")
    (setf (topology s) '(16 2)
          (grid-distance s) 'euclidian
          (distance s) 'cosine)
    (ok (learn s) "LEARN tourne avec la distance cosinus")))

(subtest "som: STDP sur les synapses d'entree"
  (flet ((carte-un-neurone ()
           (let ((m (make-instance 'som :size 1 :input 2 :stdp '(:mode :remplace))))
             (setf (learn-fact m) 1.0)
             (dolist (syn (net (first (net m)))) (setf (cadr syn) 0.5))
             m))
         (trame (m x) (setf (input m) x) (stdp-avancer m)))
    ;; l'entree (canal 0) precede la reponse de 2 trames : renforcement
    (let ((m (carte-un-neurone)))
      (trame m #(1 0)) (trame m #(0 0)) (trame m #(0 0))
      (stdp-appliquer m '(0.0 0.0) '((0 . 1.0)))
      (is (first (weights (first (net m)))) (+ 0.5 (* 0.5 (exp -1.0))) "pre puis post : w + a+ exp(-dt/tau+) (wmax - w)"
          :test (lambda (a b) (< (abs (- a b)) 1e-5))))
    ;; la reponse precede l'entree de 2 trames : affaiblissement
    (let ((m (carte-un-neurone)))
      (trame m #(0 0)) (stdp-appliquer m '(0.0 0.0) '((0 . 1.0)))
      (trame m #(0 0))
      (stdp-appliquer m (trame m #(1 0)) '())
      (is (first (weights (first (net m)))) (- 0.5 (* 1.05 0.5 (exp -1.0))) "post puis pre : w - a- exp(-dt/tau-) (w - wmin)"
          :test (lambda (a b) (< (abs (- a b)) 1e-5))))
    ;; regle additive : sans les facteurs (wmax - w), (w - wmin)
    (let ((m (carte-un-neurone)))
      (setf (stdp m) '(:mode :remplace :regle :additive))
      (trame m #(1 0)) (trame m #(0 0)) (trame m #(0 0))
      (stdp-appliquer m '(0.0 0.0) '((0 . 1.0)))
      (is (first (weights (first (net m)))) (+ 0.5 (exp -1.0)) "additive, pre puis post : w + a+ exp(-dt/tau+)"
          :test (lambda (a b) (< (abs (- a b)) 1e-5)))
      (trame m #(0 0)) (stdp-appliquer m '(0.0 0.0) '((0 . 1.0)))
      (dotimes (i 3) (stdp-appliquer m (trame m #(1 0)) '()))
      (is (first (weights (first (net m)))) 0.0 "additive : le poids est ecrete a wmin" :test #'=)))
  (is-error (stdp-reglages (make-instance 'som :size 4 :input 2 :stdp '(:tau 0.02))) 'error "reglage STDP inconnu refuse")
  ;; deux sequences des memes evenements dans deux ordres : la carte qui
  ;; compare a la trace les distingue, pas celle qui compare a l'entree
  (labels ((seq (ordre) (append (loop for c in ordre collect (let ((v (make-array 4 :initial-element 0))) (setf (aref v c) 1) v))
                              (loop repeat 6 collect (vector 0 0 0 0))))
         (memes-gagnants (stdp)
           (let* ((*random-state* (sb-ext:seed-random-state 2))
                  (m (make-instance 'som :size 16 :input 4 :stdp stdp))
                  (p1 '(0 1 2 3)) (p2 '(3 2 1 0)))
             (setf (radius m) 1)
             (dotimes (e 300)
               (setf (learn-fact m) (* .3 (- 1 (/ e 300))))
               (dolist (o (if (evenp e) (list p1 p2) (list p2 p1)))
                 (dolist (x (seq o)) (setf (input m) x) (learn m))))
             (flet ((gagnants (o) (oublier-stdp m)
                      (loop for x in (seq o) repeat 4 do (setf (input m) x) collect (car (id (first (stdp-ecouter m)))))))
               (let ((g1 (gagnants p1)) (g2 (gagnants p2)))
                 (values (loop for k below 4 count (= (nth k g1) (nth (- 3 k) g2)))
                         (weights (nth (nth 1 g1) (net m)))))))))
    (is (memes-gagnants nil) 4 "sans STDP : un canal, un gagnant, quel que soit l'ordre")
    (multiple-value-bind (memes w) (memes-gagnants '(:comparer :trace))
      (is memes 0 "STDP sur la trace : les deux ordres ont des gagnants distincts")
      (ok (> (first w) (third w)) "gagnant de l'evenement 1 dans 0 1 2 3 : le canal d'avant (0) pese plus que celui d'apres (2)")))
  (let* ((m (make-instance 'som :name 'som-stdp-test :size 4 :input 2 :stdp '(:comparer :trace)))
         (f (merge-pathnames "som-stdp-test.lisp" (uiop:temporary-directory))))
    (unwind-protect
         (progn (save m (namestring f))
                (is (stdp (with-open-file (i f) (read i) (eval (read i)))) '(:comparer :trace) "save : le reglage STDP est relu" :test #'equal))
      (when (probe-file f) (delete-file f)))))

(subtest "som: STDP, reponse :potentiel (integre-et-tire)"
  (let ((m (make-instance 'som :size 4 :input 2
                               :stdp '(:reponse :potentiel :mode :remplace :seuil-tir 1.5 :adaptation 0.2))))
    (setf (learn-fact m) 0.0)
    (loop for neurone in (net m) for k from 0
          do (loop for synapse in (net neurone) for w in (if (zerop k) '(1.0 0.0) '(0.0 0.0))
                   do (setf (cadr synapse) w)))
    (setf (input m) #(1 0)) (learn m)
    (is (potentiels m) '(1.0 0.0 0.0 0.0) "une impulsion : le courant w.s s'ajoute au potentiel, sous le seuil"
        :test (lambda (a b) (every (lambda (x y) (< (abs (- x y)) 1e-6)) a b)))
    (is (first (trace-post m)) 0.0 "sous le seuil : pas de reponse")
    (learn m)
    (is (potentiels m) '(0.0 0.0 0.0 0.0) "1 + exp(-0,5) > 1,5 : le neurone 0 tire, tous les potentiels retombent" :test #'equal)
    (is (first (trace-post m)) 1.0 "le neurone qui tire repond" :test #'=)
    (is (first (seuils-adaptes m)) 0.2 "son seuil monte de :adaptation" :test (lambda (a b) (< (abs (- a b)) 1e-6)))
    (oublier-stdp m)
    (setf (input m) #(0 1))
    (is (loop repeat 5 collect (stdp-ecouter m)) '(nil nil nil nil nil) "aucun courant : aucun tir, STDP-ECOUTER rend NIL")))

(subtest "rosom: construction and activation"
  (let ((r (make-instance 'rosom :name 'rosom-shape-test)))
    (init r :size 4 :input 3)
    (is (length (first (net r))) 4 "content net has one neuron per cell")
    (is (length (second (net r))) 4 "context net has one neuron per cell")
    (setf (input r) (coerce (list 0.1 0.5 0.9) 'vector))
    (is (length (activation r)) 4 "one activation value per content neuron")))

(subtest "rosom: gagnant borne, sans tirage au hasard, silencieux"
  (let ((*random-state* (sb-ext:seed-random-state 5))
        (r (make-instance 'rosom :name 'rosom-gagnant-test)))
    (init r :size 4 :input 3)
    ;; poids de contenu : cellule 2 tout pres de l'entree, les autres loin
    (loop for nr in (first (net r)) for k from 0
          do (dolist (syn (net nr))
               (setf (cadr syn) (if (= k 2) 0.0 (* 3.0 (1+ k))))))
    (setf (input r) (vector 0.1 0.1 0.1)
          ;; contexte loin de tous les poids de contexte (distances > 1)
          (input-context r) (loop repeat 4 collect (list 3 1 1)))
    (dolist (nr (second (net r)))
      (dolist (syn (net nr)) (setf (cadr syn) 5.0)))
    (let ((gagnant (find-winner r)))
      (is (first gagnant) 2
          "toutes les reponses nulles : la cellule la plus proche de l'entree, pas une cellule au hasard ni une cellule loin sur les deux cartes")
      (is (second gagnant) 0 "sa reponse est 0")
      (is (winner r) 2 "FIND-WINNER range le gagnant dans WINNER"))
    (let ((avant (winner r))
          (sortie (with-output-to-string (*standard-output*) (learn r))))
      (is (winner r) avant "LEARN choisit le meme gagnant que FIND-WINNER et le range dans WINNER")
      (is sortie "" "LEARN n'imprime rien sans VERBOSE"))
    (is (rang-gagnant (find-winner r)) (winner r) "RANG-GAGNANT sur un ROSOM : (k reponse) -> k"))
  (let ((s (make-instance 'som :name 'rang-gagnant-som-test :size 9 :input 3)))
    (setf (input s) (vector 0.2 0.9 0.4))
    (let ((g (find-winner s)))
      (is (rang-gagnant g) (position (first g) (net s)) "RANG-GAGNANT sur une SOM : (neurone distance) -> son rang")
      (is (rang-gagnant 5) 5 "un rang est rendu tel quel"))))

(subtest "rosom :kaipainen-1997 : equations de l'article"
  (is (etat-rosom-1997 0.0 2.0 4) 0.0 :test #'= "S(0) = 0 : le gagnant ne peut pas regagner tout de suite")
  (ok (< (abs (- (etat-rosom-1997 1.0 2.0 4) (* 1.25 (- 1 (/ 1 16.0))))) 1e-5)
      "S(1) = (1 + 2 x .25/2)(1 - 1/16), premier maximum")
  (ok (< (etat-rosom-1997 1.5 2.0 4) (etat-rosom-1997 1.0 2.0 4)) "S oscille : creux entre deux cycles")
  (let ((*random-state* (sb-ext:seed-random-state 4))
        (r (make-instance 'rosom :name 'rosom-1997-test :size 9 :input 3
                                 :model :kaipainen-1997 :duree-cycle 10)))
    (is (cadence r) 0.1 :test #'= "INIT : cadence 1/DUREE-CYCLE")
    (is (etats r) (make-list 9 :initial-element 1.0) :test #'equal "INIT : S = 1 partout")
    (setf (input r) (vector 1.0 0.0 0.0) (learn-fact r) 0.0)
    (let ((ages (copy-list (ages r)))
          (g (first (find-winner r))))
      (learn r)
      (is (winner r) g "LEARN choisit le gagnant de FIND-WINNER")
      (is (nth g (ages r)) 0.0 :test #'= "l'age du gagnant redescend a tau A_K = 0")
      (ok (every (lambda (a0 a k) (or (= k g) (= a (+ a0 (cadence r)))))
                 ages (ages r) (loop for k below 9 collect k))
          "les autres vieillissent de T")
      (is (cadence r) 0.1 :test #'= "premier pas : age du gagnant = A_K, cadence inchangee"))
    ;; un gagnant trop vieux (age > A_K) ralentit la cadence : cycle plus long
    (setf (ages r) (make-list 9 :initial-element 3.0)
          (etats r) (make-list 9 :initial-element 1.0))
    (let ((avant (cadence r)))
      (learn r)
      (ok (< (cadence r) avant) "gagnant trop vieux : T diminue, le cycle s'allonge"))
    (setf (ages r) (make-list 9 :initial-element 0.5)
          (etats r) (make-list 9 :initial-element 1.0))
    (let ((avant (cadence r)))
      (learn r)
      (ok (> (cadence r) avant) "gagnant trop jeune : T augmente, le cycle raccourcit"))))

(subtest "rosom :kaipainen-2003 : reponses toujours dans [0, 1]"
  ;; 64 entrees de 64 dimensions : sans normalisation (:cirm-2004) les distances
  ;; depassent 1 et aucune reponse n'est positive ; vecteurs unite et d/2 (2003) : si
  (flet ((pas-sans-reponse (modele)
           (let* ((*random-state* (sb-ext:seed-random-state 3))
                  (r (make-instance 'rosom :size 64 :input 64 :model modele))
                  (nuls 0) (hors 0))
             (setf (learn-fact r) 0.1 (radius r) 1.0)
             (dotimes (p 30 (list nuls hors))
               (setf (input r) (coerce (loop repeat 64 collect (random 1.0)) 'vector))
               (let ((sc (nth-value 1 (rosom-gagnant r))))
                 (when (zerop sc) (incf nuls))
                 (unless (<= 0 sc 1) (incf hors)))
               (learn r)))))
    (is (first (pas-sans-reponse :cirm-2004)) 30 "2004 : aucune reponse positive en 64 dimensions")
    (destructuring-bind (nuls hors) (pas-sans-reponse :kaipainen-2003)
      (is nuls 1 "2003 : seul le premier pas (A = 1 partout) est sans reponse")
      (is hors 0 "2003 : reponse dans [0, 1]"))))

(subtest "rosom :kaipainen-2003 : detection de periode (Kaipainen & Ilmonen 2003, 3.2)"
  ;; sinusoide de 30 pas, 49 cellules : chaque victoire referme une periode (Z = A, eq. 6),
  ;; les voisins s'y accordent (eq. 8) ; le code de 2004 augmente toutes les periodes
  (flet ((periodes (modele)
           (let* ((*random-state* (sb-ext:seed-random-state 1))
                  (r (make-instance 'rosom :size 49 :input 1 :model modele)))
             (setf (learn-fact r) 0.1 (entrainement-rate r) 0.1)
             (dotimes (i 1200 (mapcar #'second (input-context r)))
               (setf (radius r) (* 2.0 (expt 0.25 (/ i 1200.0)))
                     (input r) (vector (+ 0.5 (* 0.45 (sin (/ (* 2 pi i) 30))))))
               (learn r)))))
    (let ((zs (periodes :kaipainen-2003)))
      (is (nth 24 (sort (copy-list zs) #'<)) 30 :test #'= "2003 : periode mediane = celle des donnees")
      (ok (>= (count-if (lambda (z) (<= (abs (- z 30)) 3)) zs) 25)
          "2003 : la plupart des cellules a +-10 % de la periode"))
    (let ((zs (periodes :cirm-2004)))
      (ok (every (lambda (z) (= z (first zs))) zs)
          "2004 : toutes les periodes egales (augmentees du meme taux a chaque pas)"))))

(subtest "rsom : recurrent SOM (Koskela et al.)"
  (flet ((poids (m) (mapcar (lambda (nr) (mapcar #'cadr (net nr))) (net m)))
         (entrainer (m pas &optional (tirage (lambda () (vector (random 1.0) (random 1.0) (random 1.0)))))
           (dotimes (p pas m)
             (setf (input m) (funcall tirage))
             (learn m))))
    ;; fuite 1 : y = x - w, la SOM de Kohonen, au bit pres
    (let ((s (let ((*random-state* (sb-ext:seed-random-state 9)))
               (let ((m (make-instance 'som :size 16 :input 3)))
                 (setf (learn-fact m) 0.3 (radius m) 2)
                 (entrainer m 300))))
          (r (let ((*random-state* (sb-ext:seed-random-state 9)))
               (let ((m (make-instance 'rsom :size 16 :input 3 :fuite 1.0)))
                 (setf (learn-fact m) 0.3 (radius m) 2)
                 (entrainer m 300)))))
      (is (poids r) (poids s) :test #'equal "fuite 1 : memes poids que la SOM"))
    ;; meme entree, appels repetes : la memoire n'avance qu'une fois
    (let ((r (make-instance 'rsom :name 'rsom-pas-test :size 4 :input 2 :fuite 0.5)))
      (setf (input r) (vector 1.0 0.0))
      (find-winner r)
      (let ((y (copy-tree (ecarts-integres r))))
        (find-winner r)
        (is (ecarts-integres r) y :test #'equal "deux FIND-WINNER sur la meme entree : un seul pas"))
      (setf (input r) (vector 1.0 0.0))
      (find-winner r)
      (ok (not (equal (ecarts-integres r) (copy-tree (ecarts-avant r))))
          "un nouveau (SETF INPUT) avance d'un pas")
      (oublier-ecarts r)
      (is (ecarts-integres r) nil "OUBLIER-ECARTS remet la memoire a zero"))
    ;; Koskela et al. 3.1 : 5 symboles bruites, 25 cellules ; distinguer les 25 paires ordonnees
    (flet ((paires (fuite)
             (let* ((*random-state* (sb-ext:seed-random-state 1))
                    (r (make-instance 'rsom :size 25 :input 1 :fuite fuite))
                    (sym '(1 6 11 16 21)))
               (dotimes (p 4000)
                 (setf (learn-fact r) (* 0.2 (expt 0.05 (/ p 4000.0)))
                       (radius r) (* 2.0 (expt 0.15 (/ p 4000.0)))
                       (input r) (vector (+ (nth (random 5) sym) (* 0.5 (- (random 1.0) 0.5)))))
                 (learn r))
               (setf (learn-fact r) 0.0)
               (length (remove-duplicates
                        (loop for a in sym append
                              (loop for b in sym
                                    collect (progn (oublier-ecarts r)
                                                   (setf (input r) (vector a)) (find-winner r)
                                                   (setf (input r) (vector b)) (find-winner r)
                                                   (winner r)))))))))
      (is (paires 1.0) 5 "fuite 1 : la SOM ne voit que le dernier symbole")
      (let ((n (paires 0.8)))
        (ok (>= n 18) (format nil "fuite 0.8 : la plupart des 25 paires ordonnees ont leur cellule (~D)" n))))
    ;; SAVE : la classe et la fuite reviennent
    (let ((r (make-instance 'rsom :name 'rsom-save-test :size 4 :input 2 :fuite 0.6))
          (f (format nil "/tmp/rsom-save-test-~D.lisp" (random 1000000))))
      (save r f)
      (makunbound 'rsom-save-test)
      (load f)
      (delete-file f)
      ;; le fichier est relu dans :NEUROMUSE : le nom y est un symbole de ce paquet
      (let ((relu (symbol-value (intern "RSOM-SAVE-TEST" :neuromuse))))
        (is (type-of relu) 'rsom "SAVE recharge une RSOM")
        (is (fuite relu) 0.6 "SAVE garde la fuite")))))

(subtest "nodes/edges: vue graphe generique sur (net ANN)"
  (make-mlp graph-mlp-test 2 1 2)
  (is (length (nodes graph-mlp-test)) 5 "2 entrees + 2 cachees + 1 sortie")
  (is (length (edges graph-mlp-test)) 6 "2*2 entree->cachee + 2*1 cachee->sortie")
  (is (third (first (edges graph-mlp-test))) (caar (first (net graph-mlp-test))) :test #'=
      "le poids de l'arc est bien celui de la matrice")

  (let ((p (make-instance 'perceptron :in-size 2 :out-size 1 :bias t
                          :net (init-perceptron-net 2 1 :bias t))))
    (is (length (nodes p)) 4 "2 entrees + 1 biais + 1 sortie")
    (is (length (edges p)) 3 "une synapse par ligne de net, biais compris"))

  (let ((s (make-instance 'som :name 'graph-som-test :size 4 :input 3)))
    (is (length (nodes s)) 7 "4 neurones + 3 noeuds d'entree")
    (is (length (edges s)) 12 "4 neurones * 3 synapses")
    (ok (every (lambda (e) (eq (first (first e)) :input)) (edges s))
        "toutes les sources d'un SOM sont taguees :input"))

  (let ((h (make-instance 'hopfield :in-size 4 :net (init-hopfield-net 4))))
    (is (length (nodes h)) 4)
    (is (length (edges h)) 6 "C(4,2) : un seul arc par paire, non dirige"))

  (let ((a (make-instance 'auto-assoc :in-size 4 :net (init-auto-assoc-net 4))))
    (is (length (nodes a)) 4)
    (is (length (edges a)) 6))

  ;; hopfield-creux (Calcraft, Adams & Davey 2009) : regle du perceptron,
  ;; connexions en petit monde
  (let ((*random-state* (sb-ext:seed-random-state 7)))
    (let ((c (connexions-petit-monde 64 1 0)))
      (ok (loop for i below 64 always (= 8 (loop for j below 64 count (= 1 (aref c j i)))))
          "voisinage 1 en tore : 8 connexions entrantes par cellule")
      (ok (loop for i below 64 always (= 0 (aref c i i))) "pas d'auto-connexion"))
    (let ((c (connexions-petit-monde 64 1 .4)))
      (ok (loop for i below 64 always (= 8 (loop for j below 64 count (= 1 (aref c j i)))))
          "le rebranchement garde k connexions par cellule"))
    (let* ((motifs (loop repeat 20 collect (loop repeat 100 collect (random 2))))
           (h (make-instance 'hopfield-creux :in-size 100 :net (init-hopfield-net 100))))
      (learn-motifs h motifs)
      (ok (every (lambda (m) (equalp (coerce m 'vector) (run-hopfield h :in m))) motifs)
          "20 motifs aleatoires sur 100 cellules : tous stables (Hebb en perd des 0,138 N)")
      (ok (equalp (coerce (first motifs) 'vector)
                  (rappeler h (loop for x in (first motifs) for i from 0
                                    collect (if (< i 10) (- 1 x) x))))
          "10 cellules fausses sur 100 : le motif est retrouve"))
    (let ((h (make-instance 'hopfield-creux :in-size 16 :net (init-hopfield-net 16) :voisinage 1)))
      (is (length (edges h)) (* 16 8) "arcs orientes : un par connexion presente")))

  ;; hopfield-moderne, hopfield-sequence, hopfield-boltzmann
  (let ((*random-state* (sb-ext:seed-random-state 11)))
    (flet ((motif () (loop repeat 100 collect (random 2)))
           (bruite (m part) (mapcar (lambda (x) (if (< (random 1.0) part) (- 1 x) x)) m)))
      (let ((h (make-instance 'hopfield-moderne :in-size 100 :net (init-hopfield-net 100)))
            (ms (loop repeat 100 collect (motif))))
        (dolist (m ms) (setf (input h) m) (learn h))
        (ok (every (lambda (m) (equalp (coerce m 'vector) (rappeler h (bruite m .2)))) ms)
            "moderne : 100 motifs sur 100 cellules retrouves depuis 20 % de bruit"))
      (let* ((h (make-instance 'hopfield-sequence :in-size 100 :net (init-hopfield-net 100)))
             (suite (loop repeat 6 collect (motif))))
        (apprendre-suite h suite :boucle t)
        (ok (equalp (mapcar (lambda (m) (coerce m 'vector)) (append (rest suite) (list (first suite))))
                    (rejouer h (first suite) 6))
            "sequence : la suite de 6 motifs est rejouee, en boucle"))
      (let ((h (make-instance 'hopfield-boltzmann :in-size 100 :net (init-hopfield-net 100)))
            (ms (loop repeat 5 collect (motif))))
        (dolist (m ms) (setf (input h) m) (learn h))
        (ok (equalp (coerce (first ms) 'vector) (rappeler h (first ms)))
            "boltzmann a T = 0 : un motif appris est stable")
        (setf (temp h) 2.0)
        (ok (> (count nil (map 'list #'= (car (last (echantillonner h (first ms) 10))) (first ms))) 20)
            "boltzmann a T = 2 : l'etat s'eloigne du motif")
        (ok (< (energie h (first ms)) (energie h (motif)))
            "l'energie d'un motif appris est plus basse que celle d'un motif aleatoire"))))

  ;; hopfield-continu : motifs continus (0..1) appris comme points fixes
  (let ((*random-state* (sb-ext:seed-random-state 3)))
    (flet ((motif () (loop repeat 30 collect (+ .1 (random .8))))
           (ecart (a b) (/ (loop for x across (coerce a 'vector) for y in b sum (abs (- x y))) (length b))))
      (let ((h (make-instance 'hopfield-continu :in-size 30 :net (init-hopfield-net 30) :gain 4.0))
            (ms (loop repeat 3 collect (motif))))
        (learn-motifs h ms :passes 500)
        (ok (every (lambda (m) (< (ecart (rappeler h m) m) .01)) ms)
            "continu : chaque motif appris est un point fixe")
        (let ((m (first ms)))
          (ok (< (ecart (rappeler h (loop for x in m for i from 0 collect (if (< i 10) .5 x))) m) .02)
              "continu : un tiers des cellules masquees, le motif est complete")))))

  (let ((r (make-instance 'rosom :name 'graph-rosom-test)))
    (init r :size 4 :input 3)
    (is (length (nodes r)) 15
        "4 neurones contenu + 3 entrees + 4 neurones contexte + 4 dims contexte")
    (ok (find :input (edges r) :key #'caar) "le SOM de contenu tague ses sources :input")
    (ok (find :context (edges r) :key #'caar)
        "le SOM de contexte tague ses sources :context, distinctes de l'entree")))

(subtest "dynamique de l'information (Abdallah & Plumbley 2009)"
  (let ((*random-state* (sb-ext:seed-random-state 2)))
    (flet ((cycle-bruite (p)
             (let ((x 0)) (loop repeat 5000 collect (setf x (if (< (random 1.0) p) (mod (1+ x) 4) (random 4)))))))
      (multiple-value-bind (h pir) (information-sequence (loop repeat 300 for k from 0 collect (mod k 4)))
        (ok (and (< h 1e-6) (< pir 1e-6)) "un cycle : entropie et PIR nuls (tout est previsible)"))
      (multiple-value-bind (h pir) (information-sequence (loop repeat 3000 collect (random 4)))
        (ok (and (> h 1.35) (< pir .02)) "un bruit blanc : entropie maximale, PIR presque nul"))
      (let ((pirs (mapcar (lambda (p) (nth-value 1 (information-sequence (cycle-bruite p)))) '(.5 .8 .95))))
        (ok (and (> (second pirs) (first pirs)) (> (second pirs) (third pirs)))
            "cycle plus ou moins bruite : le PIR est maximal entre l'ordre et le hasard"))))
  (let ((*random-state* (sb-ext:seed-random-state 3)))
    (ok (loop for n in '(4 12 24)
              for ligne = (normaliser-comptes (loop repeat n collect (random 1.0)))
              for p = (let ((m (make-array (list n n))))
                        (dotimes (a n m) (loop for x in ligne for b from 0 do (setf (aref m a b) x))))
              always (<= 0 (taux-information-predictive p) 1e-12))
        "PIR d'une chaine sans memoire : nul (< 1e-12) et jamais negatif"))
  (let ((d (dynamique-information (append (loop repeat 40 append '(a b c d)) (loop repeat 10 append '(a c b d)))
                                  :alpha .1 :oubli .97)))
    (ok (< (first (nth 155 d)) .1) "observateur : un motif repete ne surprend plus")
    ;; le nouveau motif commence par A, attendu apres D : la surprise vient a l'evenement suivant
    (ok (> (reduce #'max (mapcar #'first (subseq d 159 163))) 1) "observateur : un changement de motif surprend"))
  (is (surprise-prediction '(.5 .5) 0) (log 2) :test (lambda (a b) (< (abs (- a b)) 1e-6))
      "surprise d'une prediction : -log p")
  ;; la classe OBSERVATEUR (observateur.lisp) : un agent qui ecoute
  (let ((o (make-instance 'observateur :taille 8 :alpha .1 :oubli .97)))
    (dolist (note (append (loop repeat 30 append '(60 62 64)) '(67 65)))
      (setf (input o) note)
      (learn o))
    (is (hash-table-count (codes o)) 5 "observateur : cinq notes distinctes, cinq symboles")
    (ok (< (first (nth 2 (history o))) .2) "observateur : la ritournelle repetee ne surprend plus")
    (ok (> (first (output o)) 1) "observateur : une note hors de la ritournelle surprend")
    (setf (oubli o) .5)
    (is (observer-oubli (modele o)) .5 "observateur : OUBLI regle aussi le modele (controle OSC)")
    (clear o)
    (ok (and (null (output o)) (zerop (hash-table-count (codes o)))) "observateur : CLEAR oublie tout"))
  (let* ((*random-state* (sb-ext:seed-random-state 1))
         (s (make-instance 'som :size 16 :input 2))
         (o (make-instance 'observateur :source s :alpha .1)))
    (setf (learn-fact s) .3 (radius s) 1)
    (dotimes (e 300) (setf (input s) (vector (random 1.0) (random 1.0))) (learn s))
    (dotimes (k 200)
      (setf (input s) (if (evenp k) (vector .1 .1) (vector .9 .9))) (find-winner s) (learn o))
    (is (hash-table-count (codes o)) 2 "observateur d'une som : deux stimuli alternes, deux gagnants")
    (ok (< (first (output o)) .2) "observateur d'une som : l'alternance apprise ne surprend plus")))

(subtest "agent : reseaux embarques, chemins, propagation des reglages"
  (let* ((m1 (make-instance 'mlp :in-size 2 :out-size 1 :hidden-size '(3) :net (init-mlp-net 2 1 3)))
         (m2 (make-instance 'rmlp :in-size 2 :out-size 1 :hidden-size '(3) :recurrent-layer 0
                                  :recurrent-layer-activation (make-list 3 :initial-element 0)
                                  :net (init-mlp-net 5 1 3)))
         (m3 (make-instance 'mlp :in-size 2 :out-size 1 :hidden-size '(2) :net (init-mlp-net 2 1 2)))
         (a (make-instance 'agent :reseaux (list (cons '(chef chaine 0 mlp) m1)
                                                 (cons '(chef chaine 1 rmlp) m2)
                                                 (cons '(groupe 0 mlp) m3)))))
    (is (chemins a) '((chef chaine 0 mlp) (chef chaine 1 rmlp) (groupe 0 mlp)) "agent : les chemins, dans l'ordre")
    (is (reseaux-de a 'chef) (list m1 m2) "agent : motif symbole")
    (is (reseaux-de a '(chef chaine 1)) (list m2) "agent : motif prefixe")
    (is (reseaux-de a 2) (list m3) "agent : motif rang")
    (is (reseaux-de a "rmlp") (list m2) "agent : motif chaine (OSC)")
    (is (reseaux-de a '(:et mlp (:non chef))) (list m3) "agent : motifs combines")
    (setf (net-temp a) .05)
    (ok (every (lambda (r) (= (net-temp r) .05)) (list m1 m2 m3)) "agent : NET-TEMP descend vers tous")
    (setf (learn-fact a) .3)
    (ok (notany (lambda (r) (eql (learn-fact r) .3)) (list m1 m2 m3)) "agent : LEARN-FACT ne descend pas par defaut")
    (setf (regle-propagation a 'temp) '(:cible rmlp :facteur .5))
    (setf (temp a) .2)
    (ok (and (= (temp m2) .1) (/= (temp m1) .1) (/= (temp m3) .1)) "agent : regle ciblee avec facteur")
    (setf (superdaemon m1) t (superdaemon a) t)
    (ok (and (superdaemon m1) (null (superdaemon m2))) "agent : SUPERDAEMON T ne lance pas les reseaux")
    (setf (superdaemon a) nil)
    (ok (null (superdaemon m1)) "agent : SUPERDAEMON NIL les arrete")
    (regler-reseaux a "groupe" "temp" .7)
    (is (temp m3) .7 "agent : REGLER-RESEAUX, motif et accesseur en chaines")
    (osc-control a (list "/neuromuse/control" "net-temp" 0.0))
    (ok (every (lambda (r) (= (net-temp r) 0)) (list m1 m2 m3)) "agent : propagation depuis un message OSC")
    (is (name a) 'neuromuse::agent "agent : sans :name, il s'appelle AGENT, dans :neuromuse")
    (is (mapcar #'name (list m1 m2 m3))
        (list (intern "AGENT=CHEF-CHAINE-0-MLP" :neuromuse) (intern "AGENT=CHEF-CHAINE-1-RMLP" :neuromuse)
              (intern "AGENT=GROUPE-0-MLP" :neuromuse))
        "agent : chaque reseau porte le nom de l'agent et son chemin")
    (is (symbol-value (intern "AGENT=CHEF-CHAINE-1-RMLP" :neuromuse)) m2 "agent : le nom d'un reseau le designe")
    (let ((c (make-instance 'agent :name 'mon-agent :reseaux (list (make-instance 'mlp :in-size 1 :out-size 1
                                                                                        :hidden-size '(1)
                                                                                        :net (init-mlp-net 1 1 1)))))
          (d (make-instance 'agent :name "mon-agent")))
      (ok (and (eq (name c) (intern "MON-AGENT" :neuromuse)) (eq (symbol-package (name c)) (find-package :neuromuse)))
          "agent : :name force dans :neuromuse, meme depuis un autre paquetage")
      (is (name d) (intern "MON-AGENT-2" :neuromuse) "agent : un nom deja pris devient NOM-2")
      (is (name (first (reseaux-de c))) (intern "MON-AGENT=0" :neuromuse) "agent : reseau sans chemin, nomme par son rang")
      (renommer c 'autre)
      (ok (and (not (boundp (intern "MON-AGENT" :neuromuse))) (eq (symbol-value (intern "AUTRE" :neuromuse)) c))
          "agent : RENOMMER delie l'ancien nom")
      (is (name (first (reseaux-de c))) (intern "AUTRE=0" :neuromuse) "agent : RENOMMER renomme aussi ses reseaux")
      (ok (not (boundp (intern "MON-AGENT=0" :neuromuse))) "agent : l'ancien nom du reseau est delie"))
    (let ((b (make-instance 'agent :reseaux (list (cons '(sous-agent) a) m3))))
      (is (chemins b) '((sous-agent) (1)) "agent : un ANN sans chemin recoit son rang")
      (setf (verbose b) t)
      (ok (and (verbose a) (verbose m1) (verbose m2)) "agent : propagation a travers un agent embarque")
      (is (name m1) (intern "AGENT-2=SOUS-AGENT=CHEF-CHAINE-0-MLP" :neuromuse)
          "agent : les reseaux d'un agent embarque sont renommes a travers lui"))))

(defun recevoir-osc-test (s)
  "Les messages OSC deja arrives sur la socket S (non bloquante)."
  (loop for (buf len) = (multiple-value-list
                         (ignore-errors (sb-bsd-sockets:socket-receive s nil 65536 :element-type '(unsigned-byte 8))))
        while (and buf len (plusp len))
        collect (osc-decode buf len)))

(subtest "agent : classe independante de ANN, modes, etat en OSC"
  (let* ((m (make-instance 'mlp :in-size 2 :out-size 1 :hidden-size '(3) :net (init-mlp-net 2 1 3)))
         (a (make-agent :name 'interroge :reseaux (list (cons '(chef rmlp) m)))))
    (ok (and (typep a 'agent) (not (typep a 'ann))) "agent : ne descend pas de ANN")
    (is (mode-agent a) nil "agent : MAKE-AGENT sans mode, un AGENT simple")
    (ok (handler-case (progn (make-agent :mode :inconnu) nil) (error () t)) "agent : mode inconnu, erreur")
    (is (osc-decode (osc-encode (list "/neuromuse/control" "état" 1.0))) (list "/neuromuse/control" "état" 1.0)
        "osc : chaines en UTF-8 (accents)")
    (defclass agent-essai (agent) ((pas-essai :initform 3 :accessor pas-essai)))
    (definir-mode-agent :essai 'agent-essai)
    (let ((e (make-agent :mode :essai :name 'essai)))
      (ok (and (typep e 'agent-essai) (eq (mode-agent e) :essai)) "agent : MAKE-AGENT :MODE choisit la sous-classe")
      (setf *modes-agent* (remove :essai *modes-agent* :key #'car))
      (setf (temp a) .25)
      (let ((s (make-instance 'sb-bsd-sockets:inet-socket :type :datagram :protocol :udp)))
        (unwind-protect
             (progn
               (sb-bsd-sockets:socket-bind s #(127 0 0 1) 9113)
               (setf (sb-bsd-sockets:non-blocking-mode s) t)
               (let ((*osc-expediteur* (list #(127 0 0 1) 50000)))
                 (osc-control a (list "/neuromuse/control" "état" "temp" "superdaemon" "chemins" 9113.0))
                 (osc-control a (list "/neuromuse/control/etat" "inexistant" 9113.0))
                 (osc-control a (osc-decode (osc-encode (list "/neuromuse/control" "état-réseaux" "rmlp" "in-size" 9113.0))))
                 (etat e 9113))
               (sleep .1)
               (let ((r (recevoir-osc-test s)))
                 (is (first r) '("/neuromuse/valeur" "INTERROGE" "temp" 0.25) "etat : un reglage, a l'expediteur")
                 (is (second r) '("/neuromuse/valeur" "INTERROGE" "superdaemon" 0) "etat : NIL -> 0")
                 (is (third r) '("/neuromuse/valeur" "INTERROGE" "chemins" "(CHEF RMLP)") "etat : une liste, en chaines")
                 (is (subseq (fourth r) 0 3) '("/neuromuse/erreur" "INTERROGE" "inexistant") "etat : nom inconnu, /erreur")
                 (is (fifth r) '("/neuromuse/valeur" "INTERROGE=CHEF-RMLP" "in-size" 2) "etat-reseaux (accents, UTF-8) : un par reseau vise")
                 (ok (and (equal (subseq (sixth r) 0 2) '("/neuromuse/reglages" "ESSAI"))
                          (member "pas-essai" (sixth r) :test #'equal) (member "temp" (sixth r) :test #'equal))
                     "etat sans nom : la liste des reglages de la classe")))
          (sb-bsd-sockets:socket-close s))))))

(defun lenet-test-perte (c entree)
  "1/2 |but - sortie|^2 sur toutes les positions de sortie de C."
  (run-lenet c :in entree)
  (let ((buts (if (eq (sortie c) :sequence) (list (goal c)) (last (goal c) (length (outputs c))))))
    (loop for y in (outputs c) for g in buts sum (* .5 (loop for a in y for b in g sum (expt (- a b) 2))))))

(defun lenet-test-gradient (c entree)
  "Plus grand ecart relatif entre la correction de BACKPROPAGATE (LEARN-FACT
1 : moins le gradient) et le gradient par differences finies, sur quelques
poids de chaque couche."
  (setf (learn-fact c) 1.0 (net-temp c) 0.0 (temp c) 0.0)
  (let ((w0 (copy-tree (net c))) (pire 0.0))
    (backpropagate c entree)
    (let ((analytique (net c)))
      (loop for l from 0 below (length w0)
            when (nth l w0)
              do (dotimes (essai 4)
                   (let ((i (random (length (nth l w0)))) (j (random (length (first (nth l w0)))))
                         (wp (copy-tree w0)) (wm (copy-tree w0)))
                     (incf (nth j (nth i (nth l wp))) 1d-4)
                     (decf (nth j (nth i (nth l wm))) 1d-4)
                     (let ((num (/ (- (progn (setf (net c) wp) (lenet-test-perte c entree))
                                      (progn (setf (net c) wm) (lenet-test-perte c entree)))
                                   2d-4))
                           (ana (- (nth j (nth i (nth l w0))) (nth j (nth i (nth l analytique))))))
                       (setf pire (max pire (/ (abs (- num ana)) (max 1d-8 (+ (abs num) (abs ana)))))))))))
    (setf (net c) w0)
    pire))

(subtest "cnn (lenet) : geometrie, gradient, apprentissage"
  (let ((*random-state* (sb-ext:seed-random-state 42)))
    (flet ((trames (n k) (loop repeat n collect (loop repeat k collect (random 1d0)))))
      (is (formes-couches '((:conv 4 3) (:conv 2 3 :dilatation 2 :remplissage :valid) (:pool 2))
                          '(10) 1 1 :causal)
          '(((10) 1) ((10) 4) ((6) 2) ((3) 2))
          "formes-couches : causal garde la longueur, valid la reduit, pool divise")
      (is (formes-couches '((:conv 2 5 :remplissage :valid) (:pool 4)) '(6) 1 1 :causal) nil
          "formes-couches : architecture impossible -> NIL")
      (is (nth-value 1 (plan-fenetres '(5) '(3) 2 1 :causal)) '((nil nil 0) (nil nil 1) (nil 0 2) (nil 1 3) (0 2 4))
          "plan-fenetres : causal dilate, la position t ne voit que t, t-2, t-4")
      (ok (handler-case (progn (make-instance 'lenet :couches '((:dense 3))) nil) (error () t))
          "lenet : module inconnu, erreur a la construction")
      (let ((c (make-instance 'lenet :in-size 3 :out-size 2 :out-fun #'linear
                                   :couches '((:conv 4 3) (:conv 5 3 :dilatation 2 :fonction relu)))))
        (setf (goal c) (trames 10 2))
        (ok (< (lenet-test-gradient c (trames 10 3)) 1d-5) "lenet 1D causal (logistic, relu, sortie lineaire) : gradient exact"))
      (let ((c (make-instance 'lenet :in-size 2 :out-size 3 :sortie :sequence
                                   :couches '((:conv 4 3 :remplissage :same) (:pool 2)
                                              (:conv 3 2 :pas 2 :remplissage :valid) (:global :mode :max)))))
        (setf (goal c) '(.2 .9 .4))
        (ok (< (lenet-test-gradient c (trames 13 2)) 1d-5) "lenet pool max, pas, global max, :sequence : gradient exact"))
      (let ((c (make-instance 'lenet :in-size 1 :out-size 2 :dimension 2 :sortie :sequence
                                   :couches '((:conv 3 (3 2)) (:pool 2 :mode :moyenne) (:conv 4 3)))))
        (setf (goal c) '(.1 .8))
        (ok (< (lenet-test-gradient c (loop repeat 7 collect (loop repeat 6 collect (random 1d0)))) 1d-5)
            "lenet 2D, pool moyenne : gradient exact")))
    ;; un geste montant ou descendant, n'importe ou dans 16 trames
    (flet ((geste (monte) (let ((d (random 10)))
                            (loop for i below 16
                                  collect (list (if (< d i (+ d 5))
                                                    (if monte (/ (- i d) 5.0) (- 1 (/ (- i d) 5.0)))
                                                    0.0))))))
      (let ((c (make-instance 'lenet :in-size 1 :out-size 2 :sortie :sequence :remplissage :same
                                   :couches '((:conv 4 3 :fonction relu) (:pool 2) (:conv 4 3) (:global :mode :max)))))
        (setf (stop c) 200 (learn-fact c) .2)
        (train-lenet c (loop repeat 20 append (list (geste t) (geste nil))) (loop repeat 20 append (list '(1 0) '(0 1))))
        (is (+ (loop repeat 20 count (= 0 (progn (run-lenet c :in (geste t)) (etat-symbolique c))))
               (loop repeat 20 count (= 1 (progn (run-lenet c :in (geste nil)) (etat-symbolique c)))))
            40 "lenet :sequence : gestes nouveaux reconnus ou qu'ils soient")))
    (let ((c (make-instance 'lenet :in-size 2 :out-size 2 :couches '((:conv 3 3) (:conv 3 3 :dilatation 2))))
          (c2 (make-instance 'lenet :in-size 2 :out-size 2 :couches '((:conv 3 3) (:conv 4 3)))))
      (is (signature-poids c) '(lenet ((3 7) (3 10) (2 4))) "lenet : signature des poids")
      (is (nth-value 1 (transferer-poids c c2)) 1 "transferer-poids : seule la couche de meme forme")
      (is (length (push-input c '(.1 .2))) 2 "lenet : push-input, une trame")
      (let ((chemin (format nil "/tmp/neuromuse-test-lenet-~D.lisp" (random 1000000))))
        (save c chemin)
        (let ((c3 (with-open-file (f chemin) (read f) (eval (read f)))))
          (is (run-lenet c3 :in '((.1 .2) (.3 .4))) (run-lenet c :in '((.1 .2) (.3 .4))) "lenet : save puis rechargement"))
        (delete-file chemin)))))

(subtest "neocognitron (Fukushima 1980) : auto-organisation, invariance au decalage"
  (let ((*random-state* (sb-ext:seed-random-state 2)))
    (flet ((grille (forme dx dy)
             (loop for i below 9
                   collect (loop for j below 9
                                 collect (if (member (list (- i dy) (- j dx)) forme :test #'equal) 1.0 0.0)))))
      (let ((formes '(((0 0) (0 1) (0 2) (0 3)) ((0 0) (1 0) (2 0) (3 0))
                      ((0 0) (1 1) (2 2) (3 3)) ((0 3) (1 2) (2 1) (3 0))))
            (neo (make-instance 'neocognitron :in-size 1 :dimension 2
                                              :couches '((:s 12 3 :r 10.0 :q 5.0) (:c 5 :pas 2)
                                                         (:s 8 3 :r 1.5 :q 20.0) (:c 3)))))
        (multiple-value-bind (n categories)
            (train-neocognitron neo (mapcar #'(lambda (f) (grille f 2 2)) formes) :epoques 20)
          (declare (ignore n))
          (is (length (remove-duplicates categories)) 4 "neocognitron : quatre traits, quatre categories, sans professeur")
          (ok (>= (loop for f in formes
                        for c in categories
                        sum (loop for dx below 6
                                  sum (loop for dy below 6
                                            count (progn (run-neocognitron neo :in (grille f dx dy))
                                                         (eql c (etat-symbolique neo))))))
                  (* .9 4 36))
              "neocognitron : chaque trait reconnu a (presque) tous ses decalages")
          (is (signature-poids neo) '(neocognitron (((12 9) 12) nil ((8 108) 8) nil)) "neocognitron : signature des poids"))))))

(finalize)
