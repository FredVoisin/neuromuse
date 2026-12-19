;;; -*- Mode: Lisp; Package: NEUROMUSE -*-
;;; bruit.lisp : regler la temperature et le bruit d'un reseau ou d'un agent,
;;; quelle que soit sa classe (decembre 2026 ; doc/temperature.md).
;;;
;;; Chaque classe lit ses propres reglages de hasard : TEMPERATURE (les connexions)
;;; et NOISE (les sorties) pour la plupart, TEMPERATURE seule pour la SOM et le
;;; RSOM, NOISE-SOM et NOISE-ROSOM en plus pour le ROSOM, BRUIT-FORCAGE en plus pour
;;; le RMLP. NOISE-SETTINGS dit lesquels un reseau lit ; NOISER applique a un reseau,
;;; ou a chacun des reseaux d'un agent, ceux qu'il lit parmi les reglages donnes :
;;;
;;;   (noiser r :temperature 0.05 :noise-som 0.1)
;;;   (noiser agent :noise-som (lambda (x) (* x 0.5)))  ; chacun la moitie du sien
;;;   /neuromuse/control noiser temperature 0.05 noise-som 0.1     (OSC)
;;;   /neuromuse/control état noise-settings                         (OSC)
;;;
;;; Une classe qui lit un autre reglage de hasard ajoute une methode a
;;; NOISE-SETTINGS ; chaque reglage est le nom d'un accesseur SETF-able.
;;;
;;; NOISER-FCT, le programme de hasard (fin du fichier), recalcule un reglage par
;;; une fonction du reseau au debut de chaque pas.

(in-package :neuromuse)

(defgeneric noise-settings (cible)
  (:documentation "Les reglages de hasard que CIBLE prend en compte, en mots-cles
(:TEMPERATURE, :NOISE, ...), chacun le nom d'un accesseur SETF-able. Pour un agent :
NOISE et TEMPERATURE, qu'il propage, et ceux de ses reseaux."))

(defmethod noise-settings ((r ann))
  (list :temperature :noise))

(defmethod noise-settings ((r perceptron))
  ;; NOISE passe par OUT-FUN : BINARY, le defaut, l'ignore.
  (if (member (out-fun r) (list #'binary 'binary))
      (list :temperature)
      (list :temperature :noise)))

(defmethod noise-settings ((r rmlp))
  ;; BRUIT-FORCAGE n'agit qu'avec FORCAGE.
  (append (call-next-method) (list :bruit-forcage)))

(defmethod noise-settings ((r som))
  ;; RSOM compris : pas de bruit de sortie.
  (list :temperature))

(defmethod noise-settings ((r rosom))
  ;; TEMPERATURE : ACTIVATION, lue par les serveurs, et pour :KAIPAINEN-1997 les
  ;; poids a chaque LEARN (eq. 9) ; NOISE-SOM, NOISE-ROSOM : le choix du gagnant des
  ;; deux autres modeles.
  (if (eq (model r) :kaipainen-1997)
      (list :temperature)
      (list :temperature :noise-som :noise-rosom)))

(defmethod noise-settings ((a agent))
  (let ((reglages (list :temperature :noise)))
    (loop for (nil . r) in (reseaux a)
          do (dolist (k (noise-settings r))
               (pushnew k reglages)))
    (sort-reglages-bruit reglages)))

(defun sort-reglages-bruit (reglages)
  "REGLAGES dans un ordre stable : TEMPERATURE, NOISE, puis les autres par nom."
  (let ((ordre '(:temperature :noise)))
    (sort (copy-list reglages)
          (lambda (a b)
            (let ((pa (position a ordre)) (pb (position b ordre)))
              (cond ((and pa pb) (< pa pb))
                    (pa t)
                    (pb nil)
                    (t (string< a b))))))))

(defun cle-bruit (k)
  "Le mot-cle d'un reglage donne en mot-cle, symbole ou chaine (OSC : casse et
accents ignores)."
  (intern (string-upcase (nom-sans-accents (string k))) :keyword))

(defun lire-reglages-bruit (reglages)
  "REGLAGES (cle valeur ...) en liste de (mot-cle . valeur), dans l'ordre."
  (unless (evenp (length reglages))
    (error "Reglages de hasard : un nombre impair d'elements, ~S." reglages))
  (loop for (k v) on reglages by #'cddr
        collect (cons (cle-bruit k) v)))

(defun appliquer-reglage-bruit (cible cle valeur)
  "CLE := VALEUR sur CIBLE ; si VALEUR est une fonction, CLE := (VALEUR valeur
actuelle de CLE)."
  (let ((lecteur (intern (symbol-name cle) :neuromuse)))
    (funcall (fdefinition (list 'setf lecteur))
             (if (functionp valeur) (funcall valeur (funcall lecteur cible)) valeur)
             cible)))

(defgeneric noiser (cible &rest reglages)
  (:documentation "Applique a CIBLE, parmi REGLAGES (cle valeur ...), ceux qu'elle
lit (NOISE-SETTINGS), et ignore les autres avec un avertissement. Une valeur
peut etre une fonction de la valeur actuelle : (noiser r :noise (lambda (x)
(* x 0.5))) ; sur un agent, chaque reseau applique la fonction a sa propre
valeur. Les cles sont
des mots-cles, des symboles ou des chaines (OSC). Pour un agent : TEMPERATURE et
NOISE sont regles sur l'agent, qui les propage selon ses regles ; les autres vont
a chacun de ses reseaux qui les lit. Rend CIBLE, et en second la liste des cles
que personne n'a lues."))

(defmethod noiser ((r ann) &rest reglages)
  (let ((permis (noise-settings r))
        (ignores '()))
    (loop for (cle . valeur) in (lire-reglages-bruit reglages)
          do (if (member cle permis)
                 (appliquer-reglage-bruit r cle valeur)
                 (push cle ignores)))
    (setf ignores (nreverse ignores))
    (when ignores
      (warn "~A ne lit pas ~{~(~A~)~^, ~} (il lit ~{~(~A~)~^, ~})." (name r) ignores permis))
    (values r ignores)))

(defmethod noiser ((a agent) &rest reglages)
  (let ((ignores '()))
    (loop for (cle . valeur) in (lire-reglages-bruit reglages)
          do (if (member cle '(:temperature :noise))
                 (appliquer-reglage-bruit a cle valeur)
                 (let ((lu nil))
                   (loop for (nil . r) in (reseaux a)
                         when (member cle (noise-settings r))
                           do (noiser r cle valeur)
                              (setf lu t))
                   (unless lu (push cle ignores)))))
    (setf ignores (nreverse ignores))
    (when ignores
      (warn "Aucun reseau de ~A ne lit ~{~(~A~)~^, ~}." (name a) ignores))
    (values a ignores)))

;;; Le programme de hasard, NOISER-FCT : (cle fonction ...), comme les arguments de
;;; NOISER, mais chaque fonction recoit le reseau et rend la valeur du reglage, au
;;; debut de chaque pas (LEARN, RUN-MLP, FIND-WINNER... : les moments d'info.lisp).
;;; Une fonction qui rend NIL laisse le reglage tel quel.
;;;
;;;   (setf (noiser-fct r) (list :temperature (lambda (r) (/ 0.1 (1+ (epoch r))))))  ; recuit
;;;   (setf (noiser-fct r) nil)                                                  ; arret
;;;
;;; Pour un agent, chacun de ses reseaux recoit les entrees qu'il lit (y compris
;;; TEMPERATURE et NOISE : le programme ne passe pas par les regles de propagation) ;
;;; chaque fonction recoit alors le reseau, pas l'agent.

(defun fonction-programme-p (f)
  (or (functionp f) (and (symbolp f) f (fboundp f))))

(defun lire-programme-bruit (programme)
  "PROGRAMME (cle fonction ...) en liste de (mot-cle . fonction) ; erreur si une
valeur n'est pas une fonction."
  (let ((entrees (lire-reglages-bruit programme)))
    (loop for (cle . f) in entrees
          unless (fonction-programme-p f)
            do (error "Programme de hasard : ~(~A~) n'a pas de fonction (~S)." cle f))
    entrees))

(defmethod (setf noiser-fct) :around (programme (r ann))
  "Garde les entrees que R lit (NOISE-SETTINGS), cles en mots-cles ; ignore les
autres avec un avertissement."
  (let ((permis (noise-settings r))
        (garde '())
        (ignores '()))
    (loop for (cle . f) in (lire-programme-bruit programme)
          do (if (member cle permis)
                 (setf garde (append garde (list cle f)))
                 (push cle ignores)))
    (when ignores
      (warn "~A ne lit pas ~{~(~A~)~^, ~} : ignore par son programme de hasard." (name r) (nreverse ignores)))
    (call-next-method garde r)))

(defmethod (setf noiser-fct) :around (programme (a agent))
  "Garde les entrees qu'au moins un reseau d'A lit."
  (let ((permis (noise-settings a))
        (garde '())
        (ignores '()))
    (loop for (cle . f) in (lire-programme-bruit programme)
          do (if (member cle permis)
                 (setf garde (append garde (list cle f)))
                 (push cle ignores)))
    (when ignores
      (warn "Aucun reseau de ~A ne lit ~{~(~A~)~^, ~} : ignore par le programme de hasard." (name a) (nreverse ignores)))
    (call-next-method garde a)))

(defmethod (setf noiser-fct) :after (programme (a agent))
  "Donne a chaque reseau d'A les entrees de PROGRAMME qu'il lit."
  (loop for (nil . r) in (reseaux a)
        for permis = (noise-settings r)
        do (setf (noiser-fct r)
                 (loop for (cle f) on programme by #'cddr
                       when (member cle permis) append (list cle f)))))

(defun appliquer-noiser-fct (r)
  "Regle la temperature et le bruit de R selon son programme (NOISER-FCT) : chaque reglage recoit
(fonction R), sauf si elle rend NIL. Une fonction qui signale une erreur est
retiree du programme, avec un avertissement, et le pas continue. Rend R."
  (let ((echecs '()))
    (loop for (cle f) on (noiser-fct r) by #'cddr
          do (handler-case
                 (let ((v (funcall f r)))
                   (when v (appliquer-reglage-bruit r cle v)))
               (error (c)
                 (push cle echecs)
                 (warn "Programme de hasard de ~A, ~(~A~) : ~A ; entree retiree." (name r) cle c))))
    (when echecs
      (setf (slot-value r 'noiser-fct)
            (loop for (cle f) on (noiser-fct r) by #'cddr
                  unless (member cle echecs) append (list cle f))))
    r))
