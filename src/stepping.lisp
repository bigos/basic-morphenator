(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

(defun morphic-now-ms ()
  "Return current monotonic time in milliseconds."
  (floor (* 1000.0d0 (get-internal-real-time))
         internal-time-units-per-second))

(defgeneric invoke-message-send (msg)
  (:documentation "Execute MSG's selector on MSG's receiver with MSG's arguments.")
  (:method ((msg message-send))
    (let ((fn (selector msg))
          (args (arguments msg)))
      (cond
        ((functionp fn)
         (apply fn (or args '())))
        ((and (symbolp fn) (fboundp fn))
         (apply fn (receiver msg) (or args '())))
        (t
         (error "Invalid message-send selector ~S on ~S." fn msg))))))

(defun alarm-receiver-matches-subtree-p (receiver target)
  "Return T if RECEIVER is TARGET or a morph inside TARGET's owner chain."
  (and receiver
       target
       (or (eq receiver target)
           (and (typep receiver 'morph)
                (typep target 'morph)
                (morph-ancestor-p receiver target)))))

(defun sort-world-alarms (world)
  "Sort WORLD's alarms in ascending order of schedule-time."
  (setf (alarms world)
        (sort (copy-list (alarms world))
              #'<
              :key (lambda (a) (or (schedule-time a) 0)))))

(defmethod schedule-alarm ((world world-morph) (alarm morphic-alarm) &key at-ms in-ms)
  (let* ((now (morphic-now-ms))
         (due (cond
                (at-ms at-ms)
                (in-ms (+ now in-ms))
                ((and (slot-boundp alarm 'schedule-time)
                      (schedule-time alarm))
                 (schedule-time alarm))
                (t now))))
    (setf (schedule-time alarm) due)
    (unless (member alarm (alarms world) :test #'eq)
      (push alarm (alarms world)))
    (sort-world-alarms world))
  alarm)

(defmethod cancel-alarm ((world world-morph) (alarm morphic-alarm))
  (setf (alarms world) (remove alarm (alarms world) :test #'eq))
  alarm)

(defmethod remove-alarms-for ((world world-morph) target)
  (setf (alarms world)
        (remove-if (lambda (a)
                     (alarm-receiver-matches-subtree-p (receiver a) target))
                   (alarms world))))

(defun cancel-all-alarms (world)
  "Remove all scheduled alarms on WORLD."
  (when (and world (typep world 'world-morph))
    (setf (alarms world) nil))
  nil)

(defmethod register-step ((world world-morph) (morph morph) &key step-time)
  (when (wants-steps-p morph)
    (let* ((interval (or step-time (basic-morphenator:step-time morph) 1000))
           (existing (find morph (step-list world) :key #'receiver :test #'eq)))
      (if existing
          (setf (step-time existing) interval)
          (let ((msg (make-instance 'step-message
                                    :receiver morph
                                    :selector #'step
                                    :arguments (list morph)
                                    :step-time interval
                                    :last-evaluation-time (morphic-now-ms))))
            (push msg (step-list world))))))
  morph)

(defmethod unregister-step ((world world-morph) (morph morph))
  (setf (step-list world)
        (remove-if (lambda (sm)
                     (alarm-receiver-matches-subtree-p (receiver sm) morph))
                   (step-list world)))
  morph)

(defun unregister-all-steps (world)
  "Remove all periodic step registrations on WORLD."
  (when (and world (typep world 'world-morph))
    (setf (step-list world) nil))
  nil)

(defmethod run-alarms ((world world-morph) &optional (now-ms (morphic-now-ms)))
  (sort-world-alarms world)
  (let ((due (remove-if-not (lambda (a) (<= (or (schedule-time a) 0) now-ms))
                            (alarms world))))
    ;; Remove due alarms before running them, so that alarms they schedule or
    ;; cancel are not overwritten afterwards.
    (setf (alarms world) (remove-if (lambda (a) (member a due)) (alarms world))
          (last-alarm-time world) now-ms)
    (mapc #'invoke-message-send due)
    (not (null due))))

(defmethod run-steps ((world world-morph) &optional (now-ms (morphic-now-ms)))
  (let ((changed-p nil))
    (dolist (sm (step-list world))
      (let* ((target (receiver sm))
             (interval (or (step-time sm) 1000))
             (last-eval (or (last-evaluation-time sm) 0)))
        (when (and target
                   (eq (morph-world target) world)
                   (>= (max 0 (- now-ms last-eval)) interval))
          (setf (last-evaluation-time sm) now-ms)
          (when (step target now-ms)
            (setf changed-p t)))))
    changed-p))

(defmethod advance-world-clock ((world world-morph) &optional (now-ms (morphic-now-ms)))
  (setf (last-cycle-time world) now-ms)
  (let* ((alarm-fired (run-alarms world now-ms))
         (step-changed (run-steps world now-ms))
         (any-change (or alarm-fired step-changed)))
    (setf (last-cycle-had-any-event world) any-change)
    (when any-change
      (mark-needs-redraw world))
    any-change))
