(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

;;; ---------------- mouse-over tracking ---------------------------------------
(defun process-mouse-over (handler new-chain)
  (let* ((old (mouse-over-morphs handler))
         (left    (remove-if (lambda (m) (member m new-chain)) old))
         (entered (remove-if (lambda (m) (member m old)) new-chain))
         (changed-p (or left entered (not (equal old new-chain)))))
    (dolist (m (reverse left))
      (when (handles-mouse-over-p m)
        (mouse-leave m)
        (record-morph-damage m)))
    (dolist (m entered)
      (when (handles-mouse-over-p m)
        (mouse-enter m)
        (record-morph-damage m)))
    (setf (mouse-over-morphs handler) new-chain)
    changed-p))

;;; --------------- focus ------------------------------------------------------
(defun world-keyboard-focus (world)
  (when (and world (active-hand world))
    (keyboard-focus (active-hand world))))

(defun (setf world-keyboard-focus) (morph world)
  (when (and world (active-hand world))
    (let ((next-focus (if (and morph (accepts-keyboard-focus-p morph))
                          morph
                          nil)))
      (setf (keyboard-focus (active-hand world)) next-focus))))

(defun current-keyboard-focus ()
  (let ((w (current-world)))
    (and w (world-keyboard-focus w))))

(defun morph-has-focus-p (morph)
  (let ((w (morph-target-world morph)))
    (and w (eq (world-keyboard-focus w) morph))))

(defun active-text-morph ()
  (let ((fm (current-keyboard-focus)))
    (when (and fm (typep fm 'text-model-morph))
      fm)))

;;; ================= events ===================================================
(defun release-world-pressed-morph (world)
  (when (and world (pressed-morph world))
    (let ((prev (pressed-morph world)))
      (setf (is-pressed prev) nil
            (pressed-morph world) nil)
      (record-morph-damage prev))))

(defun handle-unhandled-mouse-button (morph event x y world)
  (declare (ignore morph x y))
  (when (and world (eq event :released))
    (release-world-pressed-morph world)))

(defmethod handle-event-mouse-button ((morph morph) (event symbol) button x y)
  (declare (ignore button))
  (let ((w (morph-target-world morph)))
    (when (eq event :pressed)
      (when w
        (setf (world-keyboard-focus w) nil)
        (mark-needs-redraw w)))
    (when (and w (eq event :released) (pressed-morph w))
      (mark-needs-redraw w))
    (handle-unhandled-mouse-button morph event x y w)))

(defgeneric trigger-button-action (morph)
  (:documentation "Invoke MORPH's click action(s) after a valid press-and-release.")
  (:method ((morph pluggable-button-morph))
    (when (action-selector morph)
      (funcall (action-selector morph)))
    (when (secondary-action-selector morph)
      (funcall (secondary-action-selector morph)))))

(defmethod handle-event-mouse-button ((morph pluggable-button-morph) (event symbol) button x y)
  (declare (ignore button))
  (let ((w (morph-target-world morph)))
    (case event
      (:pressed
       (setf (is-pressed morph) t)
       (when w
         (setf (pressed-morph w) morph
               (world-keyboard-focus w) nil))
       (record-morph-damage morph))
      (:released
       (let ((was-pressed (and w (eq (pressed-morph w) morph)))
             (inside-p    (contains-point-p morph x y)))
         (release-world-pressed-morph w)
         (record-morph-damage morph)
         (when (and was-pressed inside-p)
           (trigger-button-action morph)))))))

(defmethod handle-event-mouse-button ((morph text-model-morph) (event symbol) button x y)
  (declare (ignore button y))
  (let ((w (morph-target-world morph)))
    (case event
      (:pressed
       (when w
         (setf (world-keyboard-focus w) morph))
       (multiple-value-bind (dx dy) (morph-global-offset morph)
         (declare (ignore dy))
         (let ((idx (cursor-index-at-local-x morph (- x dx))))
           (setf (cursor-pos morph) idx
                 (selection-start morph) idx
                 (is-selecting morph) t)))
       (record-morph-damage morph))
      (:released
       (finish-text-selection morph)
       (record-morph-damage morph)))))

(defun update-text-drag-selection (x)
  (let ((fm (current-keyboard-focus)))
    (when (and (typep fm 'text-model-morph) (is-selecting fm))
      (multiple-value-bind (dx dy) (morph-global-offset fm)
        (declare (ignore dy))
        (let* ((old-pos (cursor-pos fm))
               (new-pos (cursor-index-at-local-x fm (- x dx))))
          (unless (eql old-pos new-pos)
            (setf (cursor-pos fm) new-pos)
            (record-morph-damage fm)
            t))))))
