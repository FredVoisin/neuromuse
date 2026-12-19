;; Recurrent Self-Organizing Map (RSOM)
;; d'apres : T. Koskela, M. Varsta, J. Heikkonen, K. Kaski, "Temporal Sequence
;; Processing using Recurrent SOM", Helsinki University of Technology, Laboratory
;; of Computational Engineering (vers 1998) ; M. Varsta, J. del R. Millan,
;; J. Heikkonen, "A recurrent Self-Organizing Map for temporal sequence
;; processing", ICANN'97, p. 421-426.
;; Dec. 2026. Numeros d'equations de Koskela et al.

(in-package :neuromuse)

;;;; Une SOM dont chaque cellule i integre avec fuite son ecart a l'entree :
;;;;   (9)  y_i(n) = (1 - a) y_i(n-1) + a (x(n) - w_i(n))     a = FUITE, 0 < a <= 1
;;;;   (11) gagnant b = argmin_i |y_i(n)|
;;;;   (2)  w_i <- w_i + lf h_ib y_i(n)      (x - w remplace par y_i)
;;;; a = 1 : la SOM de Kohonen ; a petit : longue memoire. Les poids optimaux
;;;; sont des moyennes exponentielles des entrees passees (eq. 14),
;;;; w = sum_k (1-a)^(n-k) x(k) / sum_k (1-a)^k : une cellule represente un
;;;; passe recent, pas une trame seule. Contrairement a la TKM (Chappell & Taylor
;;;; 1993), qui integre la sortie, la RSOM integre un vecteur : elle sait d'ou
;;;; vient l'ecart, et l'apprentissage va vers lui.
;;;;
;;;; Tout le reste vient de SOM : INIT (une NEURON par case, ses poids sur
;;;; l'entree), TOPOLOGY (taille, dimension, :LATTICE, :BOUNDARY), NEIGHBOURHOOD
;;;; (VOISINS), GRID-DISTANCE, la largeur du voisinage (NEIGHBOURHOOD-WIDTH,
;;;; ERROR-SCALING, MAX-ERROR, RADIUS), LEARN-FACT, la fenetre (gui.lisp, qui lit
;;;; (DISTANCE neuron) et (OUTPUT neuron)), ACTIVATION-STATE, ETAT-SYMBOLIQUE,
;;;; EDGES, SAVE (qui ecrit aussi FUITE), les serveurs UDP/OSC (via FIND-WINNER
;;;; et RANG-GAGNANT). Pas repris : DISTANCE (la distance est |y|, euclidienne,
;;;; comme dans l'article), NOISE (pas de bruit de sortie), STDP.
;;;;
;;;; Un pas de temps = une nouvelle entree : (SETF INPUT) le marque, et le
;;;; premier FIND-WINNER qui suit (LEARN l'appelle) fait avancer les y d'un pas.
;;;; Les appels suivants sur la meme entree recalculent ce pas (avec les poids
;;;; du moment) sans avancer la memoire une seconde fois -- meme convention que
;;;; MEME-PAS du RMLP. Reconnaitre sans apprendre : LEARN avec LEARN-FACT a 0, ou
;;;; FIND-WINNER seul. Entre deux sequences independantes : OUBLIER-ECARTS
;;;; (l'article remet les y a zero a la fin de chaque episode).

(defclass rsom (som)
  ((fuite :initform 0.8 :initarg :fuite :accessor fuite :type number
          :documentation "a, coefficient de fuite (0 < a <= 1) : 1 = SOM ordinaire, petit = longue
memoire. 0.8 : l'optimum de Koskela et al. pour distinguer des paires.")
   (ecarts-integres :initform nil :accessor ecarts-integres
                :documentation "y_i(n) : une liste par cellule, dans l'ordre de NET ; NIL = zero.")
   (ecarts-avant :initform nil :accessor ecarts-avant
                      :documentation "y_i(n-1), la base du pas en cours.")
   (nouvelle-entree :initform t :accessor nouvelle-entree
                    :documentation "T apres un (SETF INPUT) : le prochain FIND-WINNER avance d'un pas."))
  (:documentation "rsom : recurrent self-organizing map (Varsta et al. 1997, Koskela et al.)"))

;; Comme ROSOM : le nom d'une instance anonyme est RSOM-n, pas SOM-n.
(defmethod initialize-instance :after ((self rsom) &key name)
  (unless name
    (let ((n (make-new-symbol 'rsom)))
      (setf (slot-value self 'name) n
            (symbol-value n) self))))

(defmethod print-object ((self rsom) stream)
  (format stream "<RSOM ~S>" (name self)))

(defun oublier-ecarts (self)
  "Remet a zero la memoire de la RSOM SELF (les y_i), entre deux sequences."
  (setf (ecarts-integres self) nil
        (ecarts-avant self) nil
        (nouvelle-entree self) t)
  self)

(defmethod init :after ((self rsom) &key size input)
  (declare (ignore size input))
  (oublier-ecarts self))

(defmethod (setf input) :after (valeur (self rsom))
  "Une nouvelle entree commence un nouveau pas de temps."
  (declare (ignore valeur))
  (setf (nouvelle-entree self) t))

(defun rsom-avancer (self)
  "Calcule les y_i du pas en cours (equation 9) et les range dans ECARTS-INTEGRES.
Apres un (SETF INPUT), la base est le pas precedent ; sinon le meme pas est
recalcule depuis la meme base. Avec TEMPERATURE, chaque poids recoit, pour ce
calcul, un tirage uniforme entre -TEMPERATURE et +TEMPERATURE (doc/temperature.md)."
  (when (nouvelle-entree self)
    (setf (ecarts-avant self) (ecarts-integres self)
          (nouvelle-entree self) nil))
  (let ((a (fuite self))
        (x (input self))
        (b (float (or (temperature self) 0.0))))
    (setf (ecarts-integres self)
          (loop for nr in (net self)
                for avant = (ecarts-avant self) then (rest avant)
                collect (let ((y0 (first avant)))
                          (loop for syn in (net nr)
                                for i from 0
                                collect (+ (* (- 1 a) (if y0 (pop y0) 0.0))
                                           (* a (- (elt x i) (noise (cadr syn) b))))))))))

(defmethod find-winner ((ann rsom) &key (inf #'<) (equality #'=))
  "(neurone |y|) : la cellule de plus petit |y_i| (equation 11), au hasard entre
ex aequo exacts, comme pour SOM. Fait avancer la memoire si l'entree est
nouvelle (cf. RSOM-AVANCER). Ecrit, comme celui de SOM, (DISTANCE neuron) = |y_i|
et (OUTPUT neuron) = l'activation entree*poids, que lisent la fenetre et
TRACE-ACTIVATION ; range le rang du gagnant dans WINNER."
  (check-shape ann :input (input ann))
  (let ((x (input ann))
        (win '()) (best nil))
    (loop for nr in (net ann)
          for y in (rsom-avancer ann)
          for k from 0
          do (let ((norme (sqrt (apply #'+ (mapcar (lambda (v) (expt v 2)) y)))))   ; comme EUCLIDIAN
               (setf (distance nr) norme
                     (output nr) (loop for syn in (net nr) for i from 0
                                       collect (* (elt x i) (cadr syn))))
               (cond ((or (null best) (funcall inf norme best))
                      (setf best norme win (list k)))
                     ((funcall equality norme best)
                      (push k win)))))
    (let ((k (if (rest win) (nth (random (length win)) (reverse win)) (first win))))
      (setf (winner ann) k)
      (list (nth k (net ann)) best))))

(defmethod learn ((ann rsom))
  "Un pas de la RSOM : FIND-WINNER (qui avance les y), puis chaque voisin du
gagnant va vers son propre y_i, au taux du voisinage de SOM (equation 2 avec
y_i). Rend ANN."
  (let* ((gagnant (find-winner ann))
         (n (length (net ann)))
         (k-g (winner ann))
         (topos (topology ann))
         (side (floor (expt n (/ 1 (cadr topos)))))
         (lattice (getf (cddr topos) :lattice :square))
         (boundary (getf (cddr topos) :boundary :bounded))
         (coord-w (2d k-g n))
         (learn (learn-fact ann))
         (ys (ecarts-integres ann)))
    (setf (max-error ann) (max (max-error ann) (second gagnant)))
    (unless (zerop learn)
      (dolist (voisin (funcall (neighbourhood ann) coord-w (radius ann) side :boundary boundary))
        (let* ((k (d2 (car voisin) (cadr voisin) n))
               (vn (nth k (net ann)))
               (correction (neighbourhood-correction
                            learn
                            (neighbourhood-width ann (distance vn))
                            (funcall (grid-distance ann) voisin coord-w
                                     :side side :lattice lattice :boundary boundary))))
          (loop for syn in (net vn)
                for y in (nth k ys)
                do (incf (cadr syn) (* correction y))))))
    (when (verbose ann)
      (format t "~&gagnant ~D  |y| ~,4F~%" k-g (second gagnant)))
    (setf (current-error ann) (second gagnant))
    (incf (epoch ann))
    ann))

;; (make-instance 'rsom :name 'r :size 25 :input 1 :fuite 0.8)
;; (setf (learn-fact r) .1 (radius r) 2)
;; (dolist (x '(1 6 11 6 21)) (setf (input r) (vector x)) (learn r))
;; (oublier-ecarts r)
