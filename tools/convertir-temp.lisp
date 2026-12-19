;;;; convertir-temp.lisp
;;;; Convertir un reseau sauvegarde par neuromuse v2026.12.2 ou avant, qui emploie
;;;; TEMP et NET-TEMP, aux noms actuels : TEMPERATURE et NOISE (doc/temperature.md).
;;;;
;;;;   (asdf:load-system :neuromuse)
;;;;   (load "tools/convertir-temp.lisp")
;;;;   (neuromuse::convertir-temp "mon-mlp.lisp")             ; -> mon-mlp-converti.lisp
;;;;   (neuromuse::convertir-temp "mon-mlp.lisp" "autre.lisp")
;;;;
;;;; L'original n'est jamais modifie. Traite les formes ecrites par SAVE : les
;;;; initargs de MAKE-INSTANCE et les (SETF (TEMP it) x ...). Les commentaires du
;;;; fichier ne sont pas gardes. Tout ancien nom trouve ailleurs (une cle dans une
;;;; liste, un appel) est laisse tel quel et signale : a corriger a la main.
;;;;
;;;;   NET-TEMP               -> TEMPERATURE
;;;;   TEMP                   -> NOISE
;;;;   SOM, RSOM, ROSOM :
;;;;     TEMP et NET-TEMP     -> TEMPERATURE : NET-TEMP s'il n'est pas nul, sinon TEMP/2
;;;;     BRUIT-POIDS          -> TEMPERATURE (il l'emporte)
;;;;     TEMP-SOM, TEMP-ROSOM -> NOISE-SOM, NOISE-ROSOM

(in-package :neuromuse)

(defparameter *anciens-noms-temp* '("TEMP" "NET-TEMP" "TEMP-SOM" "TEMP-ROSOM" "BRUIT-POIDS"))

(defun ancien-nom-temp (x)
  "Le nom de X (symbole, mot-cle) si c'est un ancien reglage, sinon NIL."
  (and x (symbolp x) (find (symbol-name x) *anciens-noms-temp* :test #'string=)))

(defun convertir-paires (paires carte-p)
  "PAIRES, liste de (NOM-OU-AUTRE . VALEUR), l'ancien nom etant une chaine : la
liste aux nouveaux noms, dans l'ordre."
  (flet ((v (nom) (cdr (assoc nom paires :test #'equal)))
         (positif (x) (and (numberp x) (plusp x))))
    (let ((temperature-faite nil))
      (loop for (nom . valeur) in paires
            if (not (stringp nom)) collect (cons nom valeur)
            else if (string= nom "TEMP-SOM") collect (cons "NOISE-SOM" valeur)
            else if (string= nom "TEMP-ROSOM") collect (cons "NOISE-ROSOM" valeur)
            else if (and (not carte-p) (string= nom "TEMP")) collect (cons "NOISE" valeur)
            else if (not temperature-faite)
                   collect (progn
                             (setf temperature-faite t)
                             (cons "TEMPERATURE"
                                   (cond ((not carte-p) (v "NET-TEMP"))
                                         ((positif (v "BRUIT-POIDS")) (v "BRUIT-POIDS"))
                                         ((positif (v "NET-TEMP")) (v "NET-TEMP"))
                                         ((positif (v "TEMP")) (/ (v "TEMP") 2))
                                         (t 0.0))))))))

(defun classe-de-carte-p (forme)
  "FORME contient-elle (MAKE-INSTANCE 'SOM ...), ou une sous-classe ?"
  (and (consp forme)
       (or (and (eq (car forme) 'make-instance)
                (consp (cdr forme)) (consp (second forme)) (eq (car (second forme)) 'quote)
                (let ((c (find-class (second (second forme)) nil)))
                  (and c (subtypep c 'som))))
           (loop for reste = forme then (cdr reste)
                 while (consp reste) thereis (classe-de-carte-p (car reste))))))

(defun convertir-forme-temp (forme &optional carte-p)
  (cond ((atom forme) forme)
        ((eq (car forme) 'quote) forme)
        ((eq (car forme) 'make-instance)
         (list* (first forme) (second forme)
                (loop for (nom . valeur)
                        in (convertir-paires (loop for (k v) on (cddr forme) by #'cddr
                                                   collect (cons (or (ancien-nom-temp k) k) v))
                                             (classe-de-carte-p forme))
                      collect (if (stringp nom) (intern nom :keyword) nom)
                      collect valeur)))
        ((eq (car forme) 'setf)
         ;; (SETF (TEMP it) x ...) : les reglages d'un meme SETF sont traites ensemble
         (let* ((places (loop for (p) on (cdr forme) by #'cddr collect p))
                (cible (second (find-if (lambda (p) (and (consp p) (ancien-nom-temp (car p)))) places))))
           (cons 'setf
                 (loop for (nom . valeur)
                         in (convertir-paires
                             (loop for (p v) on (cdr forme) by #'cddr
                                   collect (cons (or (and (consp p) (ancien-nom-temp (car p))) p)
                                                 (convertir-forme-temp v carte-p)))
                             carte-p)
                       collect (if (stringp nom) (list (intern nom :neuromuse) cible) nom)
                       collect valeur))))
        (t (let ((carte-p (or carte-p (classe-de-carte-p forme))))
             (loop for f in forme collect (convertir-forme-temp f carte-p))))))

(defun restes-temp (forme)
  "Les anciens noms encore presents dans FORME."
  (cond ((ancien-nom-temp forme) (list forme))
        ((consp forme) (union (restes-temp (car forme)) (restes-temp (cdr forme))))))

(defun convertir-temp (fichier &optional (sortie (make-pathname :name (format nil "~A-converti" (pathname-name fichier))
                                                                :defaults fichier)))
  "Ecrit dans SORTIE une copie de FICHIER aux noms actuels ; erreur si SORTIE
existe deja. Rend SORTIE et la liste des anciens noms laisses tels quels."
  (let ((*package* (find-package :neuromuse)) (*read-eval* nil) (restes '()))
    (with-open-file (in fichier)
      (with-open-file (out sortie :direction :output :if-exists :error)
        (let ((*print-pretty* nil) (*print-length* nil) (*print-level* nil))
          (loop for forme = (read in nil in)
                until (eq forme in)
                do (when (and (consp forme) (eq (car forme) 'in-package))
                     (setf *package* (or (find-package (second forme)) *package*)))
                   (let ((f (convertir-forme-temp forme)))
                     (setf restes (union restes (restes-temp f)))
                     (format out "~S~%" f))))))
    (when restes
      (warn "~A : ancien~P nom~:*~P a corriger a la main : ~{~S~^, ~}." sortie (length restes) restes))
    (values sortie restes)))
