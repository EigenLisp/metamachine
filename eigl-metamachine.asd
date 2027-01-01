;;;; eigl-metamachine.asd
;;;; System definitions of the EigenLisp Metamachine.
;;;;
;;;; Copyright (c) 2026 The EigenLisp Contributors. MIT License.

(defsystem "eigl-metamachine"
  :description "The EigenLisp Metamachine: generates a Virtual Lisp Machine for a
target architecture from a description of the machine and of the target."
  :author "Claude (Anthropic)"
  :maintainer "\"the Phoeron\" Colin J.E. Lupton <thephoeron@protonmail.com>"
  :license "MIT"
  :version "0.13.0"
  :depends-on ("uiop")
  :serial t
  :components ((:module "src"
                :serial t
                :components ((:file "package")
                             (:file "description")
                             (:file "expansion")
                             (:file "codec")
                             (:file "encoding")
                             (:file "lowering")
                             (:file "selector")
                             (:file "actions")
                             (:file "kernel"))))
  :in-order-to ((test-op (test-op "eigl-metamachine/test"))))

(defsystem "eigl-metamachine/test"
  :description "Tests of the EigenLisp Metamachine."
  :author "Claude (Anthropic)"
  :license "MIT"
  :depends-on ("eigl-metamachine")
  :serial t
  :components ((:module "test"
                :serial t
                :components ((:file "harness")
                             (:file "tests"))))
  :perform (test-op (operation component)
             (unless (uiop:symbol-call '#:eigl-metamachine-test '#:run-tests)
               (error "Tests of eigl-metamachine failed."))))
