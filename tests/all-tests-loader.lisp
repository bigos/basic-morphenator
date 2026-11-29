;;; all rests loader

;;; in this folder, run with:
;; cd ~/Programming/Lisp/basic-morphenator/tests/
;; sbcl --load ./all-tests-loader.lisp

;;; all-tests-loader.lisp (basic-morphenator standalone)
;;; Run with:
;;;   cd ~/Programming/Lisp/basic-morphenator/tests/
;;;   sbcl --load ./all-tests-loader.lisp

(defun in-repl-p ()
  (or (find-package :swank)
      (find-package :slynk)))

(setf 5am:*on-error* (if (in-repl-p) :debug :backtrace))

(let ((ok (5am:run! 'basic-morphenator-test:basic-morphenator-suite)))
  (if (in-repl-p)
      (warn "Finished running basic-morphenator tests in REPL (all passed: ~A)" ok)
      (progn
        (warn "Finished running basic-morphenator tests in terminal, quitting (all passed: ~A)" ok)
        (sb-ext:exit :code (if ok 0 1)))))
