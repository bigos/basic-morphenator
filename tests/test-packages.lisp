(defpackage #:basic-morphenator-test
  (:use #:cl #:basic-morphenator #:fiveam)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:local-nicknames (#:bm #:basic-morphenator))
  (:export #:run-all-tests
           #:basic-morphenator-suite))
