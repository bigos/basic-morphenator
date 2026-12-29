(defpackage #:basic-morphenator-test
  (:use #:cl #:basic-morphenator #:fiveam)
  (:shadowing-import-from #:basic-morphenator #:step)
  (:local-nicknames (#:bm #:basic-morphenator))
  (:export #:run-the-tests
           #:run-all-tests
           #:basic-morphenator-suite))

(in-package #:basic-morphenator-test)

(def-suite basic-morphenator-suite
  :description "Framework-only tests for basic-morphenator (no GTK window, no scenes).")

(defun run-the-tests ()
  (let ((results (run 'basic-morphenator-suite)))
    (explain! results)
    (results-status results)))

(defun run-all-tests ()
  (run-the-tests))
