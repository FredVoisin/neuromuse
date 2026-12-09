;;;; fidelite.lisp
;;;; Mesurer la fidelite d'un chant rejoue a un chant appris,
;;;; avec les outils de refrains (https://github.com/FredVoisin/refrains) :
;;;; transcription commune par les nuees dynamiques (class-num), distance
;;;; d'edition (dist-edit), structure des notes (dist-structure), entropie
;;;; (entropy).
;;;;
;;;; Systeme optionnel neuromuse/fidelite (neuromuse.asd), comme neuromuse/gui :
;;;; le coeur de neuromuse ne depend pas de refrains.
;;;;
;;;; Un chant est une liste de trames, une trame une liste de bandes (dB
;;;; normalises, -50 dB -> 0.0, 0 dB -> 1.0), comme *CHANTS* de
;;;; fred/stimuli/chants/transcription/chants_vecteurs.lisp.
;;;;
;;;; Principe (rapport GP, section 6) :
;;;;  - chaque bande est ramenee a un niveau 0..5 (0 sous -40 dB, puis par 8 dB),
;;;;    d'apres rougequeue-noir-sv-niveaux de refrains ;
;;;;  - les trames non silencieuses des VRAIS chants d'une espece sont classees
;;;;    UNE fois (ALPHABET-CHANTS) ; chaque trame, vraie ou jouee, prend ensuite
;;;;    le numero du centre le plus proche (0 = silence) : vrai et joue s'ecrivent
;;;;    avec le meme alphabet ;
;;;;  - chaque mesure est normalisee par sa valeur pour le silence : 0 = parfait,
;;;;    1 = pas mieux que le silence (peut depasser 1).
;;;; Pas de DTW, ni de distance de Hamming des frontieres de notes (60 %
;;;; d'inversions dans la batterie : a 17 ms, un decalage d'une trame manque
;;;; toutes les frontieres) -- decisions de Fred, nov. 2026.
;;;; La combinaison retenue (*POIDS-FIDELITE*) et le nombre de classes
;;;; (*CLASSES-FIDELITE*) sont ceux qui rangent le mieux la batterie
;;;; (fred/examples/fidelite-batterie.lisp, depot prive).

(in-package :neuromuse)

;;; ------------------------------------------------------------------
;;; 1. Niveaux et alphabet

(defparameter *niveau-seuil* 0.2
  "En dessous (-40 dB sur l'echelle -50..0 dB), une bande est au niveau 0.")

(defparameter *niveau-pas* 0.16
  "Largeur d'un niveau (8 dB sur l'echelle -50..0 dB).")

(defun niveau (x)
  "Niveau 0..5 d'une bande de valeur X (0..1)."
  (if (< x *niveau-seuil*)
      0
      (min 5 (1+ (floor (- x *niveau-seuil*) *niveau-pas*)))))

(defun niveaux-bandes (trame)
  "Une trame de bandes (chants_vecteurs.lisp) : le niveau 0..5 de chaque bande."
  (mapcar #'niveau trame))

(defparameter *hauteur-classes* 12
  "Nombre de niveaux de hauteur d'une trame (h n) : 12 sur 1600-8800 Hz, soit
environ 2,5 demi-tons chacun.")

(defun niveaux-hauteur-niveau (trame)
  "Une trame (h n) (chants_hauteurs.lisp) : (niveau de hauteur 1..*HAUTEUR-CLASSES*,
niveau 0..5 de N) ; (0 0), le silence, quand N est sous le seuil."
  (destructuring-bind (h n) trame
    (if (< n *niveau-seuil*)
        (list 0 0)
        (list (1+ (min (1- *hauteur-classes*) (max 0 (floor (* h *hauteur-classes*)))))
              (niveau n)))))

(defparameter *niveaux-trame* 'niveaux-bandes
  "La fonction trame -> niveaux de la representation des chants :
NIVEAUX-BANDES (16 bandes) ou NIVEAUX-HAUTEUR-NIVEAU (trames (h n)).
Les alphabets, transcriptions et references sont faits avec celle en vigueur.")

(defun niveaux (trame)
  (funcall *niveaux-trame* trame))

(defparameter *representations*
  '(:bandes (:niveaux niveaux-bandes :variable *chants*
             :fichier "fred/stimuli/chants/transcription/chants_vecteurs.lisp")
    :hauteur-niveau (:niveaux niveaux-hauteur-niveau :variable *chants-hn*
                     :fichier "fred/stimuli/chants/transcription/chants_hauteurs.lisp"))
  "Les representations des chants : fonction de niveaux, variable de la plist
des chants (nom -> trames), fichier qui la definit (chemin relatif au depot).")

(defvar *chants*)
(defvar *chants-hn*)

(defun representation-chants (representation)
  "La plist des chants de REPRESENTATION (:BANDES ou :HAUTEUR-NIVEAU), son
fichier charge s'il ne l'est pas encore."
  (let ((r (or (getf *representations* representation)
               (error "Representation inconnue : ~S" representation))))
    (unless (boundp (getf r :variable)) (load (getf r :fichier)))
    (symbol-value (getf r :variable))))

(defun representation-niveaux (representation)
  (getf (getf *representations* representation) :niveaux))

(defmacro avec-representation ((representation) &body body)
  "BODY avec les niveaux de REPRESENTATION (alphabets, references, mesures)."
  `(let ((*niveaux-trame* (representation-niveaux ,representation)))
     ,@body))

(defun trame-silence-p (niv)
  (every #'zerop niv))

(defun distance-carre (a b)
  (loop for x in a for y in b sum (let ((d (- x y))) (* d d))))

(defstruct alphabet
  "Les centres des classes, dans l'espace des niveaux. La classe i+1 est
le centre i ; 0 est le silence."
  centres)

(defun alphabet-chants (chants n-classes)
  "Classe par les nuees dynamiques (refrains:class-num, distance euclidienne)
les trames non silencieuses des CHANTS, en N-CLASSES classes. Les centres
initiaux sont des trames prises a intervalles reguliers dans l'ordre des
energies croissantes : le resultat est reproductible, sans tirage."
  (let* ((points (loop for c in chants
                       nconc (loop for tr in c
                                   for niv = (niveaux tr)
                                   unless (trame-silence-p niv) collect niv)))
         (tries (sort (copy-list points) #'< :key (lambda (p) (reduce #'+ p))))
         (n (length tries))
         (init (loop for i below n-classes
                     collect (nth (floor (* (+ i 0.5) n) n-classes) tries)))
         (resultat (refrains:class-num points init :centroids)))
    (make-alphabet :centres (second resultat))))

(defun lettre (niv alphabet)
  "Numero (1..n) du centre le plus proche des niveaux NIV, 0 pour le silence."
  (if (trame-silence-p niv)
      0
      (loop with meilleur = 0 and dmin = nil
            for c in (alphabet-centres alphabet)
            for i from 1
            for d = (distance-carre niv c)
            when (or (null dmin) (< d dmin))
              do (setf dmin d meilleur i)
            finally (return meilleur))))

(defun transcrire (chant alphabet)
  "La transcription d'un CHANT : une lettre par trame."
  (mapcar (lambda (tr) (lettre (niveaux tr) alphabet)) chant))

(defun notes (transcription)
  "Les notes : les suites de lettres entre deux silences."
  (let ((notes '()) (courante '()))
    (dolist (l transcription)
      (if (zerop l)
          (when courante (push (nreverse courante) notes) (setf courante '()))
          (push l courante)))
    (when courante (push (nreverse courante) notes))
    (nreverse notes)))

;;; ------------------------------------------------------------------
;;; 2. Les mesures. Chacune compare un chant joue a une REFERENCE (le vrai
;;; chant, avec ce qui ne se calcule qu'une fois), et rend une distance >= 0.

(defstruct (reference (:constructor %make-reference))
  chant transcription notes entropie entropie-cond
  transitions alphabet silence)

(defun matrice-transitions (transcription alphabet)
  (transition-matrix transcription (1+ (length (alphabet-centres alphabet)))))

(defun entropie-chant (transcription mode)
  (if (null transcription) 0.0 (refrains:entropy transcription :mode mode)))

(defparameter *cout-insertion* 1.5
  "Cout d'insertion et de suppression de la distance d'edition (les couts de
2011 dans refrains, la substitution coutant 1).")

(defparameter *mesures*
  '(:euclidienne :edition :entropie :entropie-cond :structure :transitions)
  "Les mesures disponibles, dans l'ordre ou les rend MESURES-BRUTES.")

(defun mesures-brutes (chant ref)
  "La liste des distances brutes de CHANT (joue) a REF, dans l'ordre de *MESURES*.
CHANT et le vrai chant ont le meme nombre de trames."
  (let* ((alphabet (reference-alphabet ref))
         (tr (transcrire chant alphabet)))
    (list
     ;; euclidienne trame a trame, moyennee
     (/ (loop for a in chant for b in (reference-chant ref)
              sum (sqrt (distance-carre a b)))
        (max 1 (length chant)))
     ;; edition des transcriptions
     (refrains:dist-edit tr (reference-transcription ref)
                         :ins *cout-insertion* :del *cout-insertion* :norm t)
     ;; ecarts d'entropie
     (abs (- (entropie-chant tr :shannon-2) (reference-entropie ref)))
     (abs (- (entropie-chant tr :conditional) (reference-entropie-cond ref)))
     ;; structure des notes (le silence n'a pas de note : distance maximale)
     (let ((n (notes tr)))
       (if (or (null n) (null (reference-notes ref)))
           (if (eq (null n) (null (reference-notes ref))) 0.0 1.0)
           (refrains:dist-structure n (reference-notes ref))))
     ;; transitions entre lettres, 1 - cosinus
     (- 1.0 (cos-similarity (matrice-transitions tr alphabet)
                            (reference-transitions ref))))))

(defun make-reference (chant alphabet)
  "La reference d'un vrai CHANT, avec ses mesures pour le silence."
  (let* ((tr (transcrire chant alphabet))
         (ref (%make-reference
               :chant chant :alphabet alphabet :transcription tr
               :notes (notes tr)
               :entropie (entropie-chant tr :shannon-2)
               :entropie-cond (entropie-chant tr :conditional)
               :transitions (matrice-transitions tr alphabet))))
    (setf (reference-silence ref)
          (mesures-brutes (mapcar (lambda (x) (make-list (length x) :initial-element 0.0))
                                  chant)
                          ref))
    ref))

(defun mesures (chant ref)
  "Les distances de CHANT a REF, chacune divisee par sa valeur pour le silence
(0 = parfait, 1 = comme le silence). Une mesure nulle pour le silence (par
exemple l'ecart d'entropie d'un chant d'une seule lettre) reste brute."
  (mapcar (lambda (d s) (if (> s 1e-9) (/ d s) d))
          (mesures-brutes chant ref) (reference-silence ref)))

(defparameter *classes-fidelite* 24
  "Nombre de classes de l'alphabet d'une espece (ALPHABET-CHANTS) : 24 range
la batterie un peu mieux que 10 (29 inversions contre 32 sur 1380 paires).")

(defparameter *poids-fidelite* '(:euclidienne 2 :edition 1 :entropie 2)
  "La fidelite composee retenue (nov. 2026) : 5 inversions sur 1092 paires
dans la batterie, avec 24 classes.")

(defun fidelite (chant ref &optional (poids *poids-fidelite*))
  "Fidelite composee : moyenne des MESURES ponderee par POIDS, une plist
(:edition 1 :entropie 2 ...) ; les mesures absentes ont un poids nul."
  (let ((total (loop for (nil w) on poids by #'cddr sum w)))
    (/ (loop for m in *mesures*
             for f in (mesures chant ref)
             sum (* f (getf poids m 0)))
       (max 1e-9 total))))
