#|
  This file is a part of neuromuse project.
|#

(defsystem "neuromuse"
  :version "2026.12.3"
  :author "Fred Voisin"
  :license " GNU GENERAL PUBLIC LICENSE V3"
  :depends-on (:sb-bsd-sockets)
  :components ((:module "src"
                :components
                ((:file "neuromuse")
		 (:file	"neuromuse-main")
		 (:file "utils")
		 (:file "maths")
		 (:file "information")
		 (:file	"mlp")
		 (:file "perceptron")
		 (:file "hopfield")
		 (:file "auto-assoc")
		 (:file "som")
		 (:file "rosom")
		 (:file "rsom")
		 (:file "transformer")
		 (:file "cnn")
		 (:file "esn")
		 (:file "midi")
		 (:file "read-write")
		 (:file "agent")
		 (:file "bruit")
		 (:file "observateur")
		 (:file "info")
		 (:file "osc")
		 (:file "udp"))))
  :description "Neural nets for experiments in music prod by Fred Voisin, since 1999."
  :long-description
  #.(uiop:read-file-string
     (uiop:subpathname *load-pathname* "README.md"))
  :in-order-to ((test-op (test-op "neuromuse-test"))))

#|
Optional Ltk/Tk visualisation of an MLP (src/gui.lisp), in its own system and
its own package (:neuromuse-gui) so that :ltk stays out of the library's own
:depends-on -- neuromuse must remain loadable and usable headless.
  (ql:quickload :ltk)                    ; once, needs Tk installed
  (asdf:load-system "neuromuse/gui")     ; the package it defines is :neuromuse-gui
Named neuromuse/gui, and not neuromuse-gui, so that ASDF resolves it to this
file (primary system neuromuse) and finds it even in a fresh image.
|#
(defsystem "neuromuse/gui"
  :depends-on (:neuromuse :ltk)
  :components ((:module "src"
                :components
                ((:file "gui"))))
  :description "Ltk visualisation of an MLP's synaptic weights and error curve.")

#|
Optional fidelity measures for bird songs played by an agent (src/fidelite.lisp),
built on refrains (https://github.com/FredVoisin/refrains, GPL-3.0, depends only
on uiop), kept out of the core system like neuromuse/gui.
  (asdf:load-system "neuromuse/fidelite")
|#
(defsystem "neuromuse/fidelite"
  :depends-on (:neuromuse :refrains)
  :components ((:module "src"
                :components
                ((:file "fidelite"))))
  :description "Fidelity of a played song to a learned one, via refrains transcriptions.")

(defsystem "neuromuse-test"
  :depends-on (:neuromuse :prove)
  :components ((:module "tests"
                :components
                ((:file "neuromuse"))))
  :description "Test suite for neuromuse.")
