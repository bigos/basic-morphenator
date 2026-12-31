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
  "Clear pressed, keyboard-focus, hover, tooltip, alarm, and step state on WORLD
  if any active target lies inside SUBMORPH's subtree."
  (when (and world (typep world 'world-morph))
    (remove-alarms-for world submorph)
    (unregister-step world submorph)
    (let ((pressed (pressed-morph world)))
      (when (and pressed (morph-ancestor-p pressed submorph))
        (if (typep pressed 'scrollbar-morph)
            (setf (dragging-p pressed) nil
                  (drag-offset pressed) 0)
            (when (slot-exists-p pressed 'is-pressed)
              (setf (is-pressed pressed) nil)))
        (setf (pressed-morph world) nil)))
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
        (record-morph-damage sub)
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
          (record-morph-damage sub)
          (layout-submorphs sub))))))

(defmethod layout-submorphs ((morph layout-morph))
  (let* ((subs (submorphs morph))
         (dir (direction morph)))
    (when (> (length subs) 0)
      (multiple-value-bind (fixed-sum prop-sum max-child-w max-child-h)
          (layout-tally-children subs dir)
        (layout-fit-cross-axis morph dir max-child-w max-child-h)
        (layout-place-children morph subs dir fixed-sum prop-sum)))))

;;; =============== pluggable-scroll-pane L-shaped layout ====================
(defun %scroll-bar-visible-p (pane bar orientation)
  "Return T if BAR should be visible in PANE for ORIENTATION (:VERTICAL or :HORIZONTAL)."
  (declare (ignore orientation))
  (when (and bar (typep bar 'boxed-morph))
    (let* ((mode (and (slot-boundp pane 'hides-scroll-bars)
                      (hides-scroll-bars pane)))
           (content (or (content-extent bar) 0))
           (viewport (or (viewport-extent bar) 0))
           (needs-scroll (> content viewport)))
      (ecase mode
        ((nil :never) t)
        ((t :auto) needs-scroll)
        (:always t)
        (:hidden nil)))))

(defmethod layout-submorphs ((pane pluggable-scroll-pane))
  (let* ((ext (ensure-extent pane))
         (w (max 0 (or (x ext) 0)))
         (h (max 0 (or (y ext) 0)))
         (vbar (and (slot-boundp pane 'v-scroll-bar) (v-scroll-bar pane)))
         (hbar (and (slot-boundp pane 'h-scroll-bar) (h-scroll-bar pane)))
         (scroller (and (slot-boundp pane 'scroller) (scroller pane)))
         (v-thick (if vbar (max 1 (round (or (thickness vbar) 14))) 14))
         (h-thick (if hbar (max 1 (round (or (thickness hbar) 14))) 14))
         (show-v (and vbar (%scroll-bar-visible-p pane vbar :vertical)))
         (show-h (and hbar (%scroll-bar-visible-p pane hbar :horizontal)))
         (vw (max 0 (- w (if show-v v-thick 0))))
         (vh (max 0 (- h (if show-h h-thick 0)))))
    (when scroller
      (let ((sext (ensure-extent scroller)))
        (setf (x sext) vw
              (y sext) vh))
      (set-location-xy scroller 0 0)
      (when (typep scroller 'scrollbar-morph)
        nil)
      (layout-submorphs scroller))
    (when vbar
      (let ((vext (ensure-extent vbar)))
        (if show-v
            (progn
              (setf (x vext) v-thick
                    (y vext) vh)
              (set-location-xy vbar vw 0)
              (setf (viewport-extent vbar) vh))
            (progn
              (setf (x vext) 0
                    (y vext) 0
                    (dragging-p vbar) nil
                    (drag-offset vbar) 0)))))
    (when hbar
      (let ((hext (ensure-extent hbar)))
        (if show-h
            (progn
              (setf (x hext) vw
                    (y hext) h-thick)
              (set-location-xy hbar 0 vh)
              (setf (viewport-extent hbar) vw))
            (progn
              (setf (x hext) 0
                    (y hext) 0
                    (dragging-p hbar) nil
                    (drag-offset hbar) 0)))))))
