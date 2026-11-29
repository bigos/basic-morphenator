(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

(declaim (ftype (function (t) t) clear-tooltip-anchor))

(defvar *deferred-layout-morphs* nil
  "When non-NIL (a hash-table of morph -> t), defer immediate layout-submorphs calls
during add-morph and flush them at the end of with-deferred-layout.")

(defun note-deferred-layout (morph)
  (when (and *deferred-layout-morphs* (typep morph 'layout-morph))
    (setf (gethash morph *deferred-layout-morphs*) t)))

(defun flush-deferred-layouts (table)
  (when table
    (maphash (lambda (morph presentp)
               (declare (ignore presentp))
               (when (typep morph 'layout-morph)
                 (layout-submorphs morph)
                 (record-morph-damage morph)))
             table)))

(defmacro with-deferred-layout ((&key) &body body)
  "Batch add-morph operations, running layout-submorphs once per touched layout-morph
after BODY completes."
  `(let ((*deferred-layout-morphs* (or *deferred-layout-morphs*
                                       (make-hash-table :test #'eq))))
     (unwind-protect
          (progn ,@body)
       (flush-deferred-layouts *deferred-layout-morphs*))))

(defmethod print-object ((obj location) stream)
  (print-object-inner obj stream))

(defmethod print-object ((obj boxed-morph) stream)
  (print-unreadable-object (obj stream :type t :identity t)
    (format stream "~s" (list
                         :id
                         (id obj)
                         :color
                         (if (slot-boundp obj 'color)
                             (color obj)
                             nil)))))

;;; =============== add / remove morph =========================================
(defun cleanup-detached-subtree-state (submorph world)
  "Clear pressed, keyboard-focus, hover, and tooltip state on WORLD if any
active target lies inside SUBMORPH's subtree."
  (when (and world (typep world 'world-morph))
    (let ((pressed (pressed-morph world)))
      (when (and pressed (morph-ancestor-p pressed submorph))
        (setf (is-pressed pressed) nil
              (pressed-morph world) nil)))
    (let ((focus (world-keyboard-focus world)))
      (when (and focus (morph-ancestor-p focus submorph))
        (setf (world-keyboard-focus world) nil)))
    (let* ((hand (active-hand world))
           (handler (and hand (mouse-over-handler hand))))
      (when handler
        (setf (mouse-over-morphs handler)
              (remove-if (lambda (m) (morph-ancestor-p m submorph))
                         (mouse-over-morphs handler))))
      (when (and hand (tooltip-morph hand)
                 (morph-ancestor-p (tooltip-morph hand) submorph))
        (clear-tooltip-anchor world)))))

(defmethod remove-morph ((morph morph) (submorph morph) &key (relayout-p t))
  "Detach SUBMORPH from MORPH, clean up transient world state, and optionally
re-layout and record damage on MORPH."
  (when (and (eq (owner submorph) morph)
             (member submorph (submorphs morph) :test #'eq))
    (let ((w (morph-world morph)))
      (record-morph-damage submorph)
      (cleanup-detached-subtree-state submorph w)
      (setf (submorphs morph) (remove submorph (submorphs morph) :test #'eq)
            (owner submorph) nil)
      (when relayout-p
        (if *deferred-layout-morphs*
            (note-deferred-layout morph)
            (progn
              (layout-submorphs morph)
              (record-morph-damage morph))))))
  submorph)

(defmethod add-morph ((morph morph) (submorph morph))
  ;; 1. Cycle: submorph is morph, or an ancestor of morph.
  (when (morph-ancestor-p morph submorph)
    (error "Cannot add ~S to ~S: would create a cycle." submorph morph))

  ;; 2. Duplicate: already a direct child of morph.
  (when (member submorph (submorphs morph) :test #'eq)
    (error "~S is already a submorph of ~S." submorph morph))

  ;; 3. Detach from old owner (handles re-layout and damage on old owner).
  (let ((old-owner (owner submorph)))
    (when old-owner
      (remove-morph old-owner submorph :relayout-p t)))

  ;; 4. Attach to new parent without O(n^2) append copies.
  (setf (owner submorph) morph)
  (setf (submorphs morph)
        (if (submorphs morph)
            (nconc (submorphs morph) (list submorph))
            (list submorph)))
  (refresh-location submorph)
  ;; Assign per-world ids if the tree is now rooted at a world.
  (let ((w (morph-world morph)))
    (when w (ensure-subtree-has-ids submorph w)))

  ;; 5. Layout immediately unless inside with-deferred-layout.
  (if *deferred-layout-morphs*
      (note-deferred-layout morph)
      (progn
        (layout-submorphs morph)
        (record-morph-damage morph)))

  submorph)

(defun ensure-subtree-has-ids (morph world)
  "Assign fresh per-world ids to MORPH and any submorphs that lack one.
  Morphs already carrying an id (e.g. reparented from another world) keep it."
  (unless (id morph)
    (incf (morph-id-counter world))
    (setf (id morph) (morph-id-counter world)))
  (dolist (sub (submorphs morph))
    (ensure-subtree-has-ids sub world)))

;;; ================== location ================================================
;;; Ensure every placed-morph starts with a valid (0, 0) location
(defmethod initialize-instance :after ((morph placed-morph) &key)
  (unless (location morph)
    (setf (location morph) (build-location 0 0))))

;;; ================== layout ==================================================
(defun set-layout-alignment (morph &key horizontal vertical)
  "Set alignment preferences (:left/:center/:right for HORIZONTAL,
:top/:center/:bottom for VERTICAL) on layout MORPH."
  (when (and morph (typep morph 'layout-morph))
    (when horizontal
      (setf (h-align morph) horizontal))
    (when vertical
      (setf (v-align morph) vertical)))
  morph)

(defun mark-proportional-gaps (morph &optional (prop-p t))
  "Configure layout MORPH to keep outer padding fixed while splitting
remaining main-axis space evenly across inner gaps."
  (when (and morph (typep morph 'layout-morph))
    (setf (proportional-gaps morph) prop-p))
  morph)

(defun resolved-h-align (morph)
  (let ((a (and (slot-boundp morph 'h-align) (h-align morph))))
    (if (member a '(:left :center :right)) a :left)))

(defun resolved-v-align (morph default)
  (let ((a (and (slot-boundp morph 'v-align) (v-align morph))))
    (if (member a '(:top :center :bottom)) a default)))

(defun layout-child-main-size (sub dir)
  "Return SUB's main-axis contribution along DIR: proportional weight or fixed/current size."
  (let ((spec (layout-spec sub))
        (ext  (extent sub)))
    (if (eq dir :horizontal)
        (cond
          ((and spec (proportional-width spec)) (values :proportional (proportional-width spec)))
          ((and spec (fixed-width spec))        (values :fixed (fixed-width spec)))
          (t                                    (values :fixed (if ext (x ext) 0))))
        (cond
          ((and spec (proportional-height spec)) (values :proportional (proportional-height spec)))
          ((and spec (fixed-height spec))        (values :fixed (fixed-height spec)))
          (t                                     (values :fixed (if ext (y ext) 0)))))))

(defun layout-tally-children (subs dir)
  "Return (VALUES fixed-sum prop-sum max-child-w max-child-h) for SUBS along DIR."
  (let ((fixed-sum 0)
        (prop-sum 0.0)
        (max-child-w 0)
        (max-child-h 0))
    (dolist (sub subs)
      (multiple-value-bind (kind val) (layout-child-main-size sub dir)
        (ecase kind
          (:proportional (incf prop-sum val))
          (:fixed        (incf fixed-sum val))))
      (let ((ext (extent sub)))
        (setf max-child-w (max max-child-w (if ext (x ext) 0))
              max-child-h (max max-child-h (if ext (y ext) 0)))))
    (values fixed-sum prop-sum max-child-w max-child-h)))

(defun layout-fit-cross-axis (morph dir max-child-w max-child-h)
  "Grow MORPH's cross-axis extent if unconstrained by a fixed or proportional spec."
  (let ((spec-self (layout-spec morph))
        (pad-x (layout-padding-x morph))
        (pad-y (layout-padding-y morph)))
    (when (and (eq dir :horizontal)
               (not (and spec-self (fixed-height spec-self)))
               (not (and spec-self (proportional-height spec-self))))
      (let* ((ext (ensure-extent morph))
             (needed-h (+ max-child-h (* 2 pad-y))))
        (when (< (y ext) needed-h)
          (setf (y ext) needed-h))))
    (when (and (eq dir :vertical)
               (not (and spec-self (fixed-width spec-self)))
               (not (and spec-self (proportional-width spec-self))))
      (let* ((ext (ensure-extent morph))
             (needed-w (+ max-child-w (* 2 pad-x))))
        (when (< (x ext) needed-w)
          (setf (x ext) needed-w))))))

(defun layout-child-dimensions (sub dir inner-w inner-h rem prop-sum)
  "Return (VALUES new-w new-h) for SUB inside a container with inner size (INNER-W, INNER-H).
  Falls back to 0 when SUB has no EXTENT, rather than signaling."
  (let ((spec (layout-spec sub))
        (ext  (extent sub)))
    (values
     (cond
       ((and (eq dir :horizontal) spec (proportional-width spec) (> prop-sum 0))
        (round (* rem (/ (proportional-width spec) prop-sum))))
       ((and spec (fixed-width spec))
        (fixed-width spec))
       ((and (eq dir :vertical) spec (proportional-width spec))
        (round (* inner-w (proportional-width spec))))
       (t (if ext (x ext) 0)))
     (cond
       ((and (eq dir :vertical) spec (proportional-height spec) (> prop-sum 0))
        (round (* rem (/ (proportional-height spec) prop-sum))))
       ((and spec (fixed-height spec))
        (fixed-height spec))
       ((and (eq dir :horizontal) spec (proportional-height spec))
        (round (* inner-h (proportional-height spec))))
       (t (if ext (y ext) 0))))))

(defun cross-axis-offset (align pad inner-size child-size)
  (ecase align
    ((:top :left)      pad)
    (:center           (+ pad (max 0 (round (- inner-size child-size) 2))))
    ((:bottom :right)  (+ pad (max 0 (- inner-size child-size))))))

(defun main-axis-start-and-gap (morph dir subs inner-w inner-h fixed-sum prop-sum)
  "Return (VALUES start-cursor effective-gap) for SUBS inside MORPH."
  (let* ((n (length subs))
         (pad (if (eq dir :horizontal) (layout-padding-x morph) (layout-padding-y morph)))
         (inner-main (if (eq dir :horizontal) inner-w inner-h))
         (num-gaps (max 0 (1- n))))
    (if (and (slot-boundp morph 'proportional-gaps)
             (proportional-gaps morph)
             (zerop prop-sum))
        (let ((gap (if (plusp num-gaps)
                       (max 0 (/ (- inner-main fixed-sum) num-gaps))
                       0)))
          (values (float pad 1.0d0) gap))
        (let* ((gap (layout-gap morph))
               (total-gap (* gap num-gaps))
               (used-main (if (> prop-sum 0)
                              inner-main
                              (+ fixed-sum total-gap)))
               (align (if (eq dir :horizontal)
                          (resolved-h-align morph)
                          (resolved-v-align morph :top)))
               (start (ecase align
                        ((:left :top)     pad)
                        (:center          (+ pad (max 0 (round (- inner-main used-main) 2))))
                        ((:right :bottom) (+ pad (max 0 (- inner-main used-main)))))))
          (values start gap)))))

(defun layout-place-children (morph subs dir fixed-sum prop-sum)
  "Resize and position SUBS inside MORPH along DIR and recursively layout each child."
  (let* ((base-gap (layout-gap morph))
         (pad-x (layout-padding-x morph))
         (pad-y (layout-padding-y morph))
         (n (length subs))
         (total-gap (* base-gap (max 0 (1- n))))
         (owner-ext (ensure-extent morph))
         (inner-w (max 0 (- (x owner-ext) (* 2 pad-x))))
         (inner-h (max 0 (- (y owner-ext) (* 2 pad-y))))
         (avail-w (max 0 (- inner-w (if (eq dir :horizontal) total-gap 0))))
         (avail-h (max 0 (- inner-h (if (eq dir :vertical) total-gap 0))))
         (rem (max 0 (- (if (eq dir :horizontal) avail-w avail-h) fixed-sum))))
    (multiple-value-bind (cursor step-gap)
        (main-axis-start-and-gap morph dir subs inner-w inner-h fixed-sum prop-sum)
      (dolist (sub subs)
        (multiple-value-bind (new-w new-h)
            (layout-child-dimensions sub dir inner-w inner-h rem prop-sum)
          (let ((ext (ensure-extent sub)))
            (setf (x ext) new-w
                  (y ext) new-h))
          (ecase dir
            (:horizontal
             (let ((y-pos (cross-axis-offset (resolved-v-align morph :center)
                                             pad-y inner-h new-h)))
               (set-location-xy sub (round cursor) y-pos)
               (incf cursor (+ new-w step-gap))))
            (:vertical
             (let ((x-pos (cross-axis-offset (resolved-h-align morph)
                                             pad-x inner-w new-w)))
               (set-location-xy sub x-pos (round cursor))
               (incf cursor (+ new-h step-gap)))))
          (layout-submorphs sub))))))

(defmethod layout-submorphs ((morph layout-morph))
  (let* ((subs (submorphs morph))
         (dir (direction morph)))
    (when (> (length subs) 0)
      (multiple-value-bind (fixed-sum prop-sum max-child-w max-child-h)
          (layout-tally-children subs dir)
        (layout-fit-cross-axis morph dir max-child-w max-child-h)
        (layout-place-children morph subs dir fixed-sum prop-sum)))))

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

(defun current-keyboard-focus ()
  (let ((w (current-world)))
    (and w (world-keyboard-focus w))))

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

;;; ---------------focus -------------------------------------------------------
(defun world-keyboard-focus (world)
  (when (and world (active-hand world))
    (keyboard-focus (active-hand world))))

(defun (setf world-keyboard-focus) (morph world)
  (when (and world (active-hand world))
    (let ((next-focus (if (and morph (accepts-keyboard-focus-p morph))
                          morph
                          nil)))
      (setf (keyboard-focus (active-hand world)) next-focus))))

(defun morph-has-focus-p (morph)
  (let ((w (morph-target-world morph)))
    (and w (eq (world-keyboard-focus w) morph))))

(defun active-text-morph ()
  (let ((fm (current-keyboard-focus)))
    (when (and fm (typep fm 'text-model-morph))
      fm)))

;;; ============= render =======================================================
(defmethod render ((morph placed-morph))
  (draw-morph-box morph))

(defmethod render-morph ((morph placed-morph) &optional (ox 0) (oy 0))
  (when (morph-visible-p morph ox oy)
    (multiple-value-bind (nx ny) (morph-child-offset morph ox oy)
      (let ((lx (- nx ox))
            (ly (- ny oy)))
        (cairo:save)
        (cairo:translate lx ly)
        (unwind-protect
             (progn
               (render morph)
               (dolist (sub (submorphs morph))
                 (render-morph sub nx ny)))
          (cairo:restore))))))

(defmethod render ((morph label-morph))
  (let ((txt (render-text-for-color morph)))
    (when (and (slot-boundp morph 'color) (color morph))
      (call-next-method))
    (draw-morph-label morph txt)))

(defmethod render ((morph pluggable-button-morph))
  (let* ((toggled-p (and (state-selector morph)
                         (funcall (state-selector morph))))
         (fill (cond
                 ((is-pressed morph) "red")
                 ((mouse-is-over morph) (or (mouse-over-color morph) (color morph)))
                 (toggled-p (or (mouse-over-color morph) "lime"))
                 (t (color morph)))))
    (draw-morph-box morph fill))
  (draw-morph-label morph (label morph)))

(defun active-tooltip-morph (world)
  (let* ((hand (and world (active-hand world)))
         (handler (and hand (mouse-over-handler hand))))
    (when handler
      (find-if (lambda (m)
                 (and (typep m 'placed-morph)
                      (tooltip m)
                      (plusp (length (tooltip m)))))
               (reverse (mouse-over-morphs handler))))))

(defmethod widget-text ((morph text-model-morph))
  (cond
    ((text-getter morph)
     (funcall (text-getter morph) (model morph)))
    ((and (model morph) (typep (model morph) 'basic-morphenator-model))
     (or (entered (model morph)) ""))
    (t
     (or (text morph) ""))))

(defmethod (setf widget-text) (value (morph text-model-morph))
  (let ((str (or value "")))
    (cond
      ((text-setter morph)
       (funcall (text-setter morph) str (model morph)))
      ((and (model morph) (typep (model morph) 'basic-morphenator-model))
       (setf (entered (model morph)) str))
      (t
       (setf (text morph) str)))
    str))

(defmethod (setf widget-text) :after (value (morph text-model-morph))
  (declare (ignore value))
  (invalidate-text-metrics morph))

(defmethod render ((morph text-model-morph))
  (call-next-method)
  (let* ((ext (extent morph))
         (w (x ext))
         (h (y ext))
         (pad 4)
         (txt (format nil "~A" (widget-text morph))))
    (clamp-cursor morph)
    (cairo:save)
    (cairo:rectangle pad 0 (max 0 (- w (* 2 pad))) h)
    (cairo:clip)
    (render-prepare-to-show-text morph)
    (let* ((prefix (subseq txt 0 (cursor-pos morph)))
           (cursor-x (safe-text-advance-width morph prefix))
           (total-w (safe-text-advance-width morph txt))
           (inner-w (max 0 (- w (* 2 pad))))
           (max-scroll (max 0 (- total-w inner-w))))
      (when (> (- cursor-x (scroll-x morph)) inner-w)
        (setf (scroll-x morph) (- cursor-x inner-w)))
      (when (< (- cursor-x (scroll-x morph)) 0)
        (setf (scroll-x morph) cursor-x))
      (setf (scroll-x morph)
            (max 0 (min (scroll-x morph) max-scroll)))
      (let ((draw-x (- pad (scroll-x morph)))
            (baseline-y (font-baseline-y (nth-value 1 (resolve-font-spec morph)))))
        (multiple-value-bind (sel-s sel-e) (selection-bounds morph)
          (when sel-s
            (let* ((x1 (+ draw-x (safe-text-advance-width morph (subseq txt 0 sel-s))))
                   (x2 (+ draw-x (safe-text-advance-width morph (subseq txt 0 sel-e)))))
              (gui-color:set-rgba "light blue")
              (cairo:rectangle x1 3 (- x2 x1) (- h 6))
              (cairo:fill-path))))
        (gui-color:set-rgba "red")
        (cairo:move-to draw-x baseline-y)
        (cairo:show-text txt)
        (when (morph-has-focus-p morph)
          (let ((caret-x (+ draw-x cursor-x)))
            (gui-color:set-rgba "black")
            (cairo:set-line-width 1.5)
            (cairo:move-to caret-x 3)
            (cairo:line-to caret-x (- h 3))
            (cairo:stroke)))))
    (cairo:restore))
  (when (morph-has-focus-p morph)
    (let ((ext (extent morph)))
      (gui-color:set-rgba "blue")
      (cairo:set-line-width 2.0)
      (cairo:rectangle 1 1 (- (x ext) 2) (- (y ext) 2))
      (cairo:stroke))))

;;; ------------ world & tooltips ----------------------------------------------
(defmethod initialize-instance :after ((morph world-morph) &key)
  (setf (id morph) 1
        (owner morph) nil
        (pressed-morph morph) nil
        (damage-recorder morph) nil
        (location morph) (build-location 0 0)
        (extent morph) (make-instance 'extent
                                      :x (or (car *window-size*) 600)
                                      :y (or (cdr *window-size*) 400)))
  (unless (active-hand morph)
    (setf (active-hand morph)
          (make-instance 'hand-morph
                         :mouse-over-handler (make-instance 'mouse-over-handler)))))

(defun tooltip-box-rect (world target pos)
  "Return (VALUES bx by box-w box-h) for TARGET's tooltip anchored at POS."
  (let* ((text (tooltip target))
         (pad-x 6)
         (text-w (ceiling (safe-text-advance-width target text)))
         (box-w (+ text-w (* 2 pad-x)))
         (box-h 22)
         (world-ext (extent world))
         (max-x (max 0 (- (x world-ext) box-w)))
         (max-y (max 0 (- (y world-ext) box-h))))
    (values (min max-x (max 0 (+ (car pos) 12)))
            (min max-y (max 0 (+ (cdr pos) 16)))
            box-w
            box-h)))

(defun record-tooltip-damage (world)
  "Record the current tooltip's bounding box (including 1px stroke) on WORLD."
  (let* ((hand (and world (active-hand world)))
         (target (and hand (tooltip-morph hand)))
         (pos (and hand (tooltip-position hand))))
    (when (and target pos (tooltip target) (plusp (length (tooltip target))))
      (multiple-value-bind (bx by bw bh) (tooltip-box-rect world target pos)
        (record-damage-rect world (1- bx) (1- by) (+ bw 2) (+ bh 2))))))

(defun render-tooltip-overlay (world)
  (let* ((hand (and world (active-hand world)))
         (target (and hand (tooltip-morph hand)))
         (pos (and hand (tooltip-position hand))))
    (when (and target pos (tooltip target) (plusp (length (tooltip target))))
      (multiple-value-bind (bx by box-w box-h) (tooltip-box-rect world target pos)
        (let ((pad-x 6)
              (pad-y 4))
          (cairo:save)
          (draw-box-rect bx by box-w box-h "light yellow")
          (gui-color:set-rgba "black")
          (cairo:set-line-width 1.0)
          (cairo:rectangle bx by box-w box-h)
          (cairo:stroke)
          (cairo:move-to (+ bx pad-x) (+ by pad-y 12))
          (cairo:show-text (tooltip target))
          (cairo:restore))))))

(defun update-tooltip-anchor (world x y)
  "Anchor tooltip at (X, Y) when entering a tooltip-bearing morph, or clear it on exit.
Record damage for old/new tooltip rects and return T if the visible tooltip target changed."
  (let* ((hand (and world (active-hand world)))
         (target (active-tooltip-morph world))
         (prev-target (and hand (tooltip-morph hand))))
    (when hand
      (setf (hover-position hand) (cons x y))
      (cond
        ((null target)
         (when prev-target
           (record-tooltip-damage world)
           (setf (tooltip-morph hand) nil
                 (tooltip-position hand) nil)))
        ((not (eq target prev-target))
         (when prev-target
           (record-tooltip-damage world))
         (setf (tooltip-morph hand) target
               (tooltip-position hand) (cons x y))
         (record-tooltip-damage world))))
    (not (eq target prev-target))))

(defun clear-tooltip-anchor (world)
  "Clear any active tooltip on WORLD and record damage for its old bounding box."
  (let ((hand (and world (active-hand world))))
    (when (and hand (tooltip-morph hand))
      (record-tooltip-damage world)
      (setf (tooltip-morph hand) nil
            (tooltip-position hand) nil)
      t)))

(defmethod render-world ((morph world-morph))
  (let ((ext (extent morph))
        (rects (damage-recorder morph)))
    (when ext
      (if (and rects (active-cairo-context))
          (progn
            (cairo:save)
            (unwind-protect
                 (progn
                   (apply-damage-clip rects)
                   (draw-box-rect 0 0 (x ext) (y ext) "grey")
                   (dolist (m (submorphs morph))
                     (render-morph m 0 0)))
              (cairo:restore))
            (render-tooltip-overlay morph))
          (progn
            (draw-box-rect 0 0 (x ext) (y ext) "grey")
            (dolist (m (submorphs morph))
              (render-morph m 0 0))
            (render-tooltip-overlay morph)))))
  (clear-needs-redraw morph))

(defmethod resize ((morph world-morph) w h)
  "Resize the world on window resize"
  (let ((world-ext (ensure-extent morph)))
    (setf (x world-ext) w
          (y world-ext) h))
  (dolist (sub (submorphs morph))
    (let ((spec (layout-spec sub)))
      (when spec
        (let ((ext (ensure-extent sub)))
          (when (proportional-width spec)
            (setf (x ext) (round (* w (proportional-width spec)))))
          (when (proportional-height spec)
            (setf (y ext) (round (* h (proportional-height spec))))))))
    (layout-submorphs sub))
  (record-damage-rect morph 0 0 w h))

;;; =================== menus ==================================================
(defmethod initialize-instance :after ((morph menu-morph) &key)
  (setf (direction morph) :vertical)
  (unless (slot-boundp morph 'separation)
    (setf (separation morph) 2))
  (when (zerop (layout-padding-x morph))
    (setf (padding-x morph) 6))
  (when (zerop (layout-padding-y morph))
    (setf (padding-y morph) 6))
  (unless (and (slot-boundp morph 'color) (color morph))
    (setf (color morph) "light yellow"))
  (unless (and (slot-boundp morph 'border-width) (border-width morph))
    (setf (border-width morph) 1))
  (unless (and (slot-boundp morph 'border-color) (border-color morph))
    (setf (border-color morph) "black"))
  (set-layout-alignment morph :horizontal :left :vertical :top))

(defmethod handles-mouse-over-p ((morph menu-item-morph))
  t)

(defmethod mouse-enter ((morph menu-item-morph))
  (setf (mouse-is-over morph) t
        (is-selected morph) t))

(defmethod mouse-leave ((morph menu-item-morph))
  (setf (mouse-is-over morph) nil
        (is-selected morph) nil))

(defmethod render ((morph menu-morph))
  (call-next-method)
  (let ((ext (extent morph))
        (bw (and (slot-boundp morph 'border-width) (border-width morph)))
        (bc (and (slot-boundp morph 'border-color) (border-color morph))))
    (when (and ext bw (plusp bw) bc)
      (gui-color:set-rgba bc)
      (cairo:set-line-width bw)
      (cairo:rectangle 0.5 0.5 (max 0 (1- (x ext))) (max 0 (1- (y ext))))
      (cairo:stroke))))

(defmethod render ((morph menu-item-morph))
  (let* ((highlighted-p (or (is-pressed morph) (mouse-is-over morph) (is-selected morph)))
         (fill (if highlighted-p
                   (or (mouse-over-color morph) "light blue")
                   (color morph))))
    (when fill
      (draw-morph-box morph fill)))
  (render-prepare-to-show-text morph)
  (multiple-value-bind (family size slant weight default-color)
      (resolve-font-spec morph)
    (declare (ignore family slant weight))
    (gui-color:set-rgba default-color)
    (cairo:move-to 8 (font-baseline-y size))
    (cairo:show-text (or (label morph) ""))))

(defun menu-text-width (text &optional (size 15))
  (ceiling (safe-text-advance-width (list :family "Ubuntu Mono" :size size)
                                    (or text ""))))

(defun resize-menu-to-fit (menu)
  "Compute minimal width and height to fit all items and padding."
  (let* ((subs (submorphs menu))
         (pad-x (layout-padding-x menu))
         (pad-y (layout-padding-y menu))
         (gap (layout-gap menu))
         (max-w 120)
         (total-h (* 2 pad-y)))
    (loop for sub in subs
          for idx from 0
          for ext = (ensure-extent sub)
          do (setf max-w (max max-w (+ (x ext) (* 2 pad-x))))
             (incf total-h (+ (y ext) (if (> idx 0) gap 0))))
    (let ((inner-w (max 0 (- max-w (* 2 pad-x)))))
      (dolist (sub subs)
        (let ((ext (ensure-extent sub)))
          (setf (x ext) inner-w))))
    (let ((mext (ensure-extent menu)))
      (setf (x mext) max-w
            (y mext) total-h))
    (layout-submorphs menu)
    menu))

(defun add-menu-line (menu)
  "Add a 1px horizontal divider bar to MENU."
  (let ((line (make-instance 'boxed-morph
                             :color "gray"
                             :extent (make-instance 'extent :x 120 :y 1))))
    (add-morph menu line)
    (resize-menu-to-fit menu)))

(defun add-menu-title (menu text)
  "Add a bold header banner and divider line at the top of MENU."
  (setf (title menu) text)
  (let* ((w (+ (menu-text-width text) 24))
         (header (make-instance 'label-morph
                                :color "khaki"
                                :emphasis :bold
                                :font '(:family "Ubuntu Mono" :size 15 :color "black")
                                :extent (make-instance 'extent :x w :y 24)
                                :contents text)))
    (add-morph menu header)
    (add-menu-line menu)
    (resize-menu-to-fit menu)))

(defun add-menu-item (menu label action &key tooltip)
  "Append a clickable MENU-ITEM-MORPH to MENU."
  (let* ((w (+ (menu-text-width label) 24))
         (item (make-instance 'menu-item-morph
                              :menu menu
                              :color nil
                              :mouse-over-color "light sky blue"
                              :font '(:family "Ubuntu Mono" :size 15 :color "black")
                              :extent (make-instance 'extent :x w :y 24)
                              :label label
                              :tooltip tooltip
                              :action-selector action)))
    (add-morph menu item)
    (resize-menu-to-fit menu)
    item))

(defun dismiss-menu (menu)
  "Remove MENU from its owner world and record damage."
  (when (and menu (owner menu))
    (remove-morph (owner menu) menu :relayout-p nil))
  menu)

(defun active-menus (&optional (world (current-world)))
  "Return all top-level MENU-MORPH instances currently open in WORLD."
  (when world
    (remove-if-not (lambda (m) (typep m 'menu-morph))
                   (submorphs world))))

(defun pop-up-in-world (menu &optional (world (current-world)) x y)
  "Open MENU in WORLD at (X, Y), clamped within viewport bounds."
  (when (and menu world)
    (resize-menu-to-fit menu)
    (let* ((w-ext (extent world))
           (m-ext (extent menu))
           (raw-x (or x 180))
           (raw-y (or y 110))
           (max-x (if w-ext (max 0 (- (x w-ext) (x m-ext))) raw-x))
           (max-y (if w-ext (max 0 (- (y w-ext) (y m-ext))) raw-y))
           (px (max 0 (min raw-x max-x)))
           (py (max 0 (min raw-y max-y))))
      (set-location-xy menu px py)
      (if (eq (owner menu) world)
          (record-morph-damage menu)
          (add-morph world menu))))
  menu)

(defmethod trigger-button-action ((morph menu-item-morph))
  (let ((parent-menu (menu morph)))
    (when (and parent-menu (not (stays-up parent-menu)))
      (dismiss-menu parent-menu)))
  (call-next-method))

(defmethod handle-event-mouse-button :before ((morph morph) (event symbol) button x y)
  (declare (ignore button))
  (when (eq event :pressed)
    (let ((w (morph-target-world morph)))
      (when w
        (clear-tooltip-anchor w)
        (dolist (m (copy-list (active-menus w)))
          (unless (or (stays-up m)
                      (morph-ancestor-p morph m)
                      (contains-point-p m x y))
            (dismiss-menu m)))))))
