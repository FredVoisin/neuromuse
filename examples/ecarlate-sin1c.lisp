;;; ecarlate-sin1c.lisp -- rejoue sin1C, le MLP recurrent de L'Ecarlate (2001)
;;; (doc/MLP-exemples.md, section 4).
;;;
;;; sin1C est sauvegarde dans legacy/neuromuse-2001-concert/sin1C, au format MCL de 2001 (classe
;;; MLPJ, fins de ligne CR) : ce script n'en lit que les poids, et refait le calcul de RUN-MLPJ
;;; (ANN 1.4.lisp) -- logistique de seuil 1 et de pente 1 sur toutes les couches, contexte = la
;;; derniere couche cachee (RECURRENT-LAYER 3) --, en double precision comme MCL. Il suit la
;;; boucle de run-ecsin.lisp, sans temperature (*TEMP* 0) : entree = (0.05, sortie precedente),
;;; depart (.01 .2 .95), contexte nul ; chaque pas dure 1 + 19 x (3e sortie) secondes, jusqu'a
;;; 1200 s.
;;;
;;; Apres (asdf:load-system :neuromuse) et (in-package :neuromuse), depuis le repertoire neuromuse :
;;;   (load "examples/ecarlate-sin1c.lisp")
;;;   (rejouer-sin1c)                       ; => liste de (temps-s y0 y1 y2 duree-s), un par pas
;;;   (ecrire-svg-sin1c "img/ecarlate-sin1c-forme.svg")

(in-package :neuromuse)

(defparameter *chemin-sin1c* "legacy/neuromuse-2001-concert/sin1C")

(defun lire-poids-sin1c (&optional (chemin *chemin-sin1c*))
  "Les matrices de poids de sin1C (liste de tableaux 2D, une par transition de couche)."
  (let* ((texte (with-open-file (f chemin :external-format :latin-1)
                  (let ((s (make-string (file-length f))))
                    (substitute #\Newline #\Return (subseq s 0 (read-sequence s f))))))
         (debut (search ":net '" texte)))
    (let ((*read-default-float-format* 'double-float))
      (read-from-string texte t nil :start (+ debut (length ":net '"))))))

(defun couche-sin1c (matrice entree)
  "Logistique de seuil 1, pente 1, de MATRICE x ENTREE (comme RUN-MLPJ en 2001)."
  (loop for i below (array-dimension matrice 0)
        collect (let ((s (loop for j below (array-dimension matrice 1)
                               sum (* (aref matrice i j) (nth j entree)))))
                  (/ 1 (+ 1 (exp (- (- s 1))))))))

(defun rejouer-sin1c (&key (duree-totale 1200) (chemin *chemin-sin1c*))
  "Un pas par element : (temps-de-fin duree y0 y1 y2), temps en secondes. y0 : la frequence ;
y1 : l'amplitude du signal audio, lue dans la table des ecarts de la danse ; y2 : la duree du
pas, 1 + 19 y2 s."
  (let ((net (lire-poids-sin1c chemin))
        (contexte (make-list 8 :initial-element 0d0))
        (sortie (list .01d0 .2d0 .95d0))
        (temps 0d0)
        (pas '()))
    (loop until (> temps duree-totale)
          do (let* ((cachees (loop for m in (butlast net)
                                   for h = (couche-sin1c m (append (list .05d0) sortie contexte))
                                     then (couche-sin1c m h)
                                   collect h))
                    (y (couche-sin1c (car (last net)) (car (last cachees))))
                    (duree (+ 1 (* 19 (third y)))))
               (setf contexte (nth 3 cachees)   ; RECURRENT-LAYER 3 : la 4e couche cachee
                     sortie y)
               (incf temps duree)
               (push (list temps duree (first y) (second y) (third y)) pas)))
    (nreverse pas)))

(defun ecrire-svg-sin1c (chemin &key (pas (rejouer-sin1c)))
  "Les trois sorties de sin1C sur la duree de la piece, trois panneaux en marches d'escalier
(chaque valeur tient jusqu'au pas suivant), dans le fichier SVG CHEMIN."
  (let* ((l 640) (g 70) (d 20) (h-panneau 110) (ecart 34) (haut 30)
         (largeur (- l g d))
         (tmax (/ (first (car (last pas))) 60))
         (panneaux `(("frequency (output 1)" ,(lambda (p) (third p)) 0 1 "0" "1")
                     ("amplitude, read through the dance deviation table (output 2)" ,(lambda (p) (fourth p)) 0 1 "0" "1")
                     ("step duration, seconds (output 3)" ,(lambda (p) (second p)) 0 20 "0" "20")))
         (hauteur (+ haut (* 3 (+ h-panneau ecart)) 20)))
    (with-open-file (f chemin :direction :output :if-exists :supersede :external-format :utf-8)
      (format f "<svg xmlns=\"http://www.w3.org/2000/svg\" width=\"~D\" height=\"~D\" viewBox=\"0 0 ~D ~D\" font-family=\"Helvetica, Arial, sans-serif\">~%"
              l hauteur l hauteur)
      (format f "<rect width=\"100%\" height=\"100%\" fill=\"#ffffff\"/>~%")
      (format f "<text x=\"~D\" y=\"18\" font-size=\"13\" fill=\"#191919\">sin1C replayed without temperature: ~D steps over 20 minutes</text>~%"
              g (length pas))
      (loop for (titre lire vmin vmax etiq-min etiq-max) in panneaux
            for k from 0
            for y0 = (+ haut (* k (+ h-panneau ecart)))
            do (flet ((px (temps) (+ g (* largeur (/ temps tmax))))
                      (py (v) (+ y0 14 (* (- h-panneau 14) (- 1 (/ (- v vmin) (- vmax vmin)))))))
                 (format f "<text x=\"~D\" y=\"~D\" font-size=\"12\" fill=\"#191919\">~A</text>~%" g (+ y0 8) titre)
                 ;; grille et axes, discrets
                 (dolist (v (list vmin vmax))
                   (format f "<line x1=\"~D\" x2=\"~D\" y1=\"~,1F\" y2=\"~,1F\" stroke=\"#e0e0e0\" stroke-width=\"1\"/>~%"
                           g (- l d) (py v) (py v)))
                 (format f "<text x=\"~D\" y=\"~,1F\" font-size=\"10\" fill=\"#666666\" text-anchor=\"end\">~A</text>~%"
                         (- g 6) (+ 3 (py vmin)) etiq-min)
                 (format f "<text x=\"~D\" y=\"~,1F\" font-size=\"10\" fill=\"#666666\" text-anchor=\"end\">~A</text>~%"
                         (- g 6) (+ 3 (py vmax)) etiq-max)
                 ;; la courbe : chaque valeur tient de la fin du pas precedent a la fin du sien
                 (format f "<polyline fill=\"none\" stroke=\"#257de0\" stroke-width=\"2\" stroke-linejoin=\"round\" points=\"")
                 (let ((debut 0))
                   (dolist (p pas)
                     (let ((fin (/ (first p) 60)) (v (funcall lire p)))
                       (format f "~,1F,~,1F ~,1F,~,1F " (px debut) (py v) (px (min fin tmax)) (py v))
                       (setf debut fin))))
                 (format f "\"/>~%")
                 ;; graduations du temps sous le dernier panneau
                 (when (= k 2)
                   (loop for minute from 0 to 20 by 5
                         do (format f "<text x=\"~,1F\" y=\"~,1F\" font-size=\"10\" fill=\"#666666\" text-anchor=\"middle\">~D'</text>~%"
                                    (px (min minute tmax)) (+ (py vmin) 14) minute)))))
      (format f "</svg>~%"))
    chemin))
