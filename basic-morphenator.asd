(defsystem "basic-morphenator"
  :version "0.0.1"
  :author "https://github.com/bigos"
  :license "Unlicense"
  :depends-on (#:clops-gui        ; provides `boxes` package
               #:sycamore
               #:closer-mop
               #:defclass-std)
  :pathname "src/"
  :serial T
:components ((:module "src"
                :serial t
                :components ((:file "packages")
                             (:file "helpers")
                             (:file "classes")
                             (:file "basic-morphenator")
                             (:file "geometry")
                             (:file "damage")
                             (:file "text")
                             (:file "drawing")
                             (:file "protocols")
                             (:file "layout")
                             (:file "events")
                             (:file "rendering")
                             (:file "menus")
                             (:file "text-editing"))))
  :in-order-to ((test-op (test-op "basic-morphenator/tests")))
  :description "Cuis-style Morphic GUI foundation for clops (framework only).")

(defsystem "basic-morphenator/tests"
  :depends-on (#:basic-morphenator #:fiveam)
  :pathname "tests/"
  :serial T
  :components ((:file "test-packages")
               (:file "basic-morphenator-tests"))
  :perform (test-op (op c)
                    (uiop:symbol-call :fiveam :run!
                                      (uiop:find-symbol*
                                       :basic-morphenator-suite
                                       :basic-morphenator-test))))
