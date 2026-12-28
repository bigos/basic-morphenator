(defsystem "basic-morphenator"
  :version "0.0.1"
  :author "Jacek Podkanski <https://github.com/bigos>"
  :license "Unlicense"
  :depends-on (#:morphenator-core
               #:sycamore
               #:closer-mop
               #:defclass-std)
  :pathname "src/"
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
               (:file "stepping")
               (:file "layout")
               (:file "events")
               (:file "rendering")
               (:file "menus"))
  :in-order-to ((test-op (test-op "basic-morphenator/tests"))))

(defsystem "basic-morphenator/tests"
  :depends-on (#:basic-morphenator #:fiveam)
  :pathname "tests/"
  :serial T
  :components ((:file "test-packages")
               (:file "basic-morphenator-tests"))
  :perform (test-op (op c)
             (unless (uiop:symbol-call :fiveam :run!
                                       (uiop:find-symbol*
                                        :basic-morphenator-suite
                                        :basic-morphenator-test))
               (error "basic-morphenator tests failed"))))
