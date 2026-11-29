(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

(defun return-key-p (key-name entered)
  (or (and (stringp key-name)
           (or (string-equal key-name "Return")
               (string-equal key-name "KP_Enter")))
      (and (stringp entered)
           (= (length entered) 1)
           (member (char entered 0) '(#\Return #\Newline #\Linefeed)
                   :test #'char=))))

(defun delete-last-char (str)
  (let ((s (or str "")))
    (if (> (length s) 0)
        (subseq s 0 (1- (length s)))
        "")))

(defun backspace-key-p (key-name)
  (and (stringp key-name)
       (string-equal key-name "BackSpace")))

(defun find-the-morph (x y)
  "Return the innermost morph at global coordinates (X, Y), or NIL."
  (let ((world (current-world)))
    (when world
      (car (last (morphs-at world x y))))))

(defun find-text-morph (morph)
  "Return the first text-model-morph in MORPH's submorph hierarchy, or NIL."
  (when morph
    (if (typep morph 'text-model-morph)
        morph
        (loop for sub in (submorphs morph)
              for found = (find-text-morph sub)
              when found return found))))

(defun printable-input-p (entered ctrl-p)
  (and (not ctrl-p)
       entered
       (stringp entered)
       (> (length entered) 0)
       (not (member (char entered 0)
                    '(#\Escape #\Return #\Newline #\Rubout)
                    :test #'char=))))

;;; TODO implement if needed later
(defgeneric new-file (model)
  (:method ((model t))
    (declare (ignore model))
    nil))

;;; debugging helper
(defvar *debug-hover-dump* nil)

(defun dump-morph-hover-state (world &key label)
  (when *debug-hover-dump*
    (when label
      (format *trace-output* "~&=== ~A ===~%" label))
    (if (and world (typep world 'world-morph))
        (labels ((walk (m depth)
                   (let ((indent (make-string (* 2 depth) :initial-element #\Space))
                         (has-owner (slot-boundp m 'owner))
                         (own (when (slot-boundp m 'owner) (owner m)))
                         (has-loc (and (typep m 'placed-morph) (slot-boundp m 'location) (location m)))
                         (has-ext (and (typep m 'boxed-morph) (slot-boundp m 'extent) (extent m))))
                     (multiple-value-bind (gx gy)
                         (if (typep m 'placed-morph)
                             (morph-global-offset m)
                             (values nil nil))
                       (format *trace-output*
                               "~&~A~S owner-bound=~S owner=~S loc=~S ext=~S global=(~S,~S) dmg=~S~%"
                               indent
                               m
                               has-owner
                               own
                               (when has-loc (list (x (location m)) (y (location m))))
                               (when has-ext (list (x (extent m)) (y (extent m))))
                               gx gy
                               (when (typep m 'world-morph) (damage-recorder m)))))
                   (dolist (sub (submorphs m))
                     (walk sub (1+ depth)))))
          (walk world 0))
        (format *trace-output* "~&No world-morph: ~S~%" world))
    (finish-output *trace-output*)))

(defun record-damage-rect (world x y w h)
  "Record a dirty rectangle (X, Y, W, H) on WORLD and mark WORLD needing redraw."
  (when (and world (typep world 'world-morph))
    (multiple-value-bind (cx cy cw ch) (clamp-rect-to-viewport x y w h world)
      (when *debug-hover-dump*
        (format *trace-output*
                "~&[record-damage-rect] in=(~S ~S ~S ~S) clamped=(~S ~S ~S ~S) dmg-before=~S~%"
                x y w h cx cy cw ch (damage-recorder world))
        (finish-output *trace-output*))
      (when cx
        (let ((rect (list :x cx :y cy :w cw :h ch))
              (existing (damage-recorder world)))
          (unless (member rect existing :test #'equal)
            (setf (damage-recorder world)
                  (coalesce-damage-rects (append existing (list rect))))))))
    (mark-needs-redraw world)))
