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

;;; ---------------- button enable state ---------------------------------------
(defun button-enabled-p (morph)
  "Return T if MORPH is enabled (or has no ENABLE-SELECTOR), NIL otherwise."
  (let ((sel (and (slot-boundp morph 'enable-selector)
                  (enable-selector morph))))
    (if sel
        (not (null (funcall sel)))
        t)))

;;; ---------------- scrollbar helpers & event handling ------------------------
(defun scrollbar-track-length (sb)
  (let ((ext (and (typep sb 'boxed-morph) (extent sb))))
    (if (eq (orientation sb) :horizontal)
        (max 0.0d0 (float (or (and ext (x ext)) 0) 0.0d0))
        (max 0.0d0 (float (or (and ext (y ext)) 0) 0.0d0)))))

(defmethod scrollbar-max-scroll ((sb scrollbar-morph))
  (max 0.0d0
       (float (- (or (content-extent sb) 0)
                 (or (viewport-extent sb) 0))
              0.0d0)))

(defmethod scrollbar-thumb-metrics ((sb scrollbar-morph))
  (let* ((track-len (scrollbar-track-length sb))
         (content (max 0.0d0 (float (or (content-extent sb) 0) 0.0d0)))
         (viewport (max 0.0d0 (float (or (viewport-extent sb) 0) 0.0d0)))
         (max-scroll (scrollbar-max-scroll sb))
         (val (max 0.0d0 (min max-scroll (float (or (scroll-value sb) 0) 0.0d0))))
         (min-thumb (min track-len (max 6.0d0 (float (or (min-thumb-size sb) 18) 0.0d0))))
         (thumb-size (if (or (<= content 0.0d0)
                             (<= content viewport)
                             (<= max-scroll 0.0d0))
                         track-len
                         (max min-thumb
                              (min track-len
                                   (* track-len (/ viewport content))))))
         (travel (max 0.0d0 (- track-len thumb-size)))
         (thumb-pos (if (and (plusp travel) (plusp max-scroll))
                        (* travel (/ val max-scroll))
                        0.0d0)))
    (values thumb-pos thumb-size track-len max-scroll)))

(defmethod set-scrollbar-range ((sb scrollbar-morph) content-extent viewport-extent
                                &key page-size step-size)
  (setf (content-extent sb) (max 0 (or content-extent 0))
        (viewport-extent sb) (max 0 (or viewport-extent 0)))
  (when page-size
    (setf (page-size sb) (max 1 page-size)))
  (when step-size
    (setf (step-size sb) (max 1 step-size)))
  (let ((max-scroll (scrollbar-max-scroll sb)))
    (setf (scroll-value sb)
          (max 0.0d0 (min max-scroll (float (or (scroll-value sb) 0) 0.0d0)))))
  (scroll-value sb))

(defmethod set-scrollbar-value ((sb scrollbar-morph) value &key (notify-p t))
  (let* ((max-scroll (scrollbar-max-scroll sb))
         (old-val (float (or (scroll-value sb) 0) 0.0d0))
         (clamped (max 0.0d0 (min max-scroll (float (or value 0) 0.0d0)))))
    (setf (scroll-value sb) clamped)
    (when (and notify-p (/= clamped old-val))
      (let ((cb (on-scroll sb)))
        (when (functionp cb)
          (funcall cb sb clamped))))
    clamped))

(defmethod scroll-by-delta ((sb scrollbar-morph) delta &key (notify-p t))
  (set-scrollbar-value sb (+ (float (or (scroll-value sb) 0) 0.0d0)
                             (float (or delta 0) 0.0d0))
                       :notify-p notify-p))

(defun %scrollbar-axis-coords (sb x y)
  (multiple-value-bind (gx gy) (morph-global-offset sb)
    (if (eq (orientation sb) :horizontal)
        (- x gx)
        (- y gy))))

(defun %scrollbar-value-from-thumb-pos (sb thumb-pos)
  (multiple-value-bind (_old-pos thumb-size track-len max-scroll)
      (scrollbar-thumb-metrics sb)
    (declare (ignore _old-pos))
    (let ((travel (- track-len thumb-size)))
      (if (or (<= travel 0.0d0) (<= max-scroll 0.0d0))
          0.0d0
          (* max-scroll (/ (max 0.0d0 (min travel thumb-pos)) travel))))))

(defmethod handle-event-mouse-button ((sb scrollbar-morph) (event symbol) button x y)
  (let ((w (morph-target-world sb)))
    (case event
      (:pressed
       (when (eql button 1)
         (multiple-value-bind (gx gy) (morph-global-offset sb)
           (let* ((coord (%scrollbar-axis-coords sb x y))
                  (local-x (- x gx))
                  (local-y (- y gy))
                  (ext (extent sb))
                  (inside-p (and ext
                                 (<= 0 local-x) (< local-x (x ext))
                                 (<= 0 local-y) (< local-y (y ext)))))
             (multiple-value-bind (thumb-pos thumb-size track-len max-scroll)
                 (scrollbar-thumb-metrics sb)
               (declare (ignore track-len))
               (when (and inside-p (plusp max-scroll))
                 (if (and (>= coord thumb-pos)
                          (<= coord (+ thumb-pos thumb-size)))
                     (progn
                       (setf (dragging-p sb) t
                             (drag-offset sb) (- coord thumb-pos))
                       (when w
                         (setf (pressed-morph w) sb)))
                     (let* ((page (max 1.0d0 (float (or (page-size sb) 10) 0.0d0)))
                            (delta (if (< coord thumb-pos) (- page) page)))
                       (scroll-by-delta sb delta :notify-p t)))
                 (record-morph-damage sb))))))
       t)
      (:released
       (when (eql button 1)
         (let ((was-dragging (dragging-p sb)))
           (setf (dragging-p sb) nil
                 (drag-offset sb) 0)
           (when (and w (eq (pressed-morph w) sb))
             (setf (pressed-morph w) nil))
           (when was-dragging
             (record-morph-damage sb))))
       t)
      (otherwise nil))))

(defmethod handle-event-mouse-motion ((sb scrollbar-morph) x y)
  (when (dragging-p sb)
    (let* ((coord (%scrollbar-axis-coords sb x y))
           (desired-thumb-pos (- coord (drag-offset sb)))
           (new-val (%scrollbar-value-from-thumb-pos sb desired-thumb-pos)))
      (set-scrollbar-value sb new-val :notify-p t)
      (record-morph-damage sb)
      t)))

;;; ---------------- list state & helpers --------------------------------------
(defun list-items (morph)
  "Return the sequence of items displayed by PLUGGABLE-LIST-MORPH."
  (if (list-getter morph)
      (funcall (list-getter morph) (model morph))
      (items morph)))

(defun list-selected-index (morph)
  "Return the 1-based selected item index (or 0 when unselected) for MORPH."
  (if (index-getter morph)
      (or (funcall (index-getter morph) (model morph)) 0)
      (selected-index morph)))

(defun ensure-list-selection-visible (morph)
  "Adjust SCROLL-Y so the currently selected row in MORPH is visible within its extent."
  (let* ((idx (list-selected-index morph))
         (ext (extent morph))
         (h (if (and ext (y ext)) (y ext) 0))
         (ih (max 1 (item-height morph)))
         (count (length (list-items morph)))
         (max-scroll (max 0 (- (* count ih) h))))
    (when (plusp idx)
      (let* ((top (* (1- idx) ih))
             (bot (+ top ih)))
        (cond
          ((< top (scroll-y morph))
           (setf (scroll-y morph) top))
          ((> bot (+ (scroll-y morph) h))
           (setf (scroll-y morph) (- bot h))))))
    (setf (scroll-y morph) (max 0 (min (scroll-y morph) max-scroll)))))

(defun (setf list-selected-index) (idx morph)
  "Set 1-based selected item index (or 0 to clear selection) on MORPH."
  (let* ((all (list-items morph))
         (count (length all))
         (clamped (if (zerop count)
                      0
                      (max 0 (min idx count)))))
    (if (index-setter morph)
        (funcall (index-setter morph) clamped (model morph))
        (setf (selected-index morph) clamped))
    (ensure-list-selection-visible morph)
    clamped))

(defun handle-list-key-pressed (list-morph entered key-name)
  "Handle Up/Down/Home/End navigation and prefix type-ahead for PLUGGABLE-LIST-MORPH."
  (let* ((all (list-items list-morph))
         (count (length all))
         (cur (list-selected-index list-morph)))
    (cond
      ((zerop count) nil)
      ((string-equal key-name "Up")
       (setf (list-selected-index list-morph) (if (zerop cur) 1 (max 1 (1- cur))))
       t)
      ((string-equal key-name "Down")
       (setf (list-selected-index list-morph) (if (zerop cur) 1 (min count (1+ cur))))
       t)
      ((string-equal key-name "Home")
       (setf (list-selected-index list-morph) 1)
       t)
      ((string-equal key-name "End")
       (setf (list-selected-index list-morph) count)
       t)
      ((printable-input-p entered nil)
       (let* ((now (morphic-now-ms))
              (buf (if (> (- now (last-typeahead-ms list-morph)) 800)
                       entered
                       (concatenate 'string (typeahead-buffer list-morph) entered)))
              (match-pos (position-if (lambda (item)
                                        (let ((s (format nil "~A" item)))
                                          (and (>= (length s) (length buf))
                                               (string-equal buf s :end2 (length buf)))))
                                      all)))
         (setf (last-typeahead-ms list-morph) now
               (typeahead-buffer list-morph) buf)
         (when match-pos
           (setf (list-selected-index list-morph) (1+ match-pos)))
         t))
      (t nil))))

;;; ================= events ===================================================
(defun release-world-pressed-morph (world)
  (when (and world (pressed-morph world))
    (let ((prev (pressed-morph world)))
      (if (typep prev 'scrollbar-morph)
          (setf (dragging-p prev) nil
                (drag-offset prev) 0)
          (when (slot-exists-p prev 'is-pressed)
            (setf (is-pressed prev) nil)))
      (setf (pressed-morph world) nil)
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
    (unless (button-enabled-p morph)
      (when (and w (eq event :released))
        (release-world-pressed-morph w))
      (return-from handle-event-mouse-button nil))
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

(defmethod handle-event-mouse-button ((morph pluggable-list-morph) (event symbol) button x y)
  (declare (ignore button x))
  (let ((w (morph-target-world morph)))
    (when (eq event :pressed)
      (when w
        (setf (world-keyboard-focus w) morph))
      (multiple-value-bind (dx dy) (morph-global-offset morph)
        (declare (ignore dx))
        (let* ((local-y (+ (- y dy) (scroll-y morph)))
               (ih (max 1 (item-height morph)))
               (all (list-items morph))
               (clicked (1+ (floor local-y ih))))
          (setf (list-selected-index morph)
                (if (and (>= clicked 1) (<= clicked (length all)))
                    clicked
                    0))
          (record-morph-damage morph))))))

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
