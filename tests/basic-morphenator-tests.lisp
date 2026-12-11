(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator-test)

;;; =========================== fixtures =======================================
(def-fixture prepare-variables (n)
  (let ((a n)
        (b 2)
        (c 3)
        (expected 6))
    (&body)))

;;; ======================= trivial sanity =====================================
(fiveam:test basic-equalities
  "basic equalities"
  (with-fixture prepare-variables (1)
    (is (eq a 1))
    (is (eq b 2))
    (is (eq c 3))
    (is (eq (+ a b c) expected))))

(def-suite basic-morphenator-suite
  :description "Framework-only tests for basic-morphenator (no GTK window, no scenes).")

(in-suite basic-morphenator-suite)

;;; ======================= input helpers ======================================
(test printable-input-validation
  "Verify printable-input-p filters control keys and non-printable characters."
  (is-true  (bm:printable-input-p "a" nil))
  (is-false (bm:printable-input-p "a" t))
  (is-false (bm:printable-input-p "" nil))
  (is-false (bm:printable-input-p nil nil))
  (is-false (bm:printable-input-p (string #\Escape) nil))
  (is-false (bm:printable-input-p (string #\Return) nil))
  (is-false (bm:printable-input-p (string #\Rubout) nil)))

(test input-and-string-helpers-handle-keys-and-backspace
  "Verify return-key-p, backspace-key-p, printable-input-p, and delete-last-char."
  (is-true  (bm::return-key-p "Return" ""))
  (is-true  (bm::return-key-p "KP_Enter" ""))
  (is-true  (bm::return-key-p "x" (string #\Return)))
  (is-false (bm::return-key-p "a" "a"))
  (is-true  (bm::backspace-key-p "BackSpace"))
  (is-false (bm::backspace-key-p "Delete"))
  (is-true  (bm::printable-input-p "x" nil))
  (is-false (bm::printable-input-p "x" t))
  (is-false (bm::printable-input-p (string #\Rubout) nil))
  (is-false (bm::printable-input-p (string #\Escape) nil))
  (is (string= "ab" (bm::delete-last-char "abc")))
  (is (string= "" (bm::delete-last-char "a")))
  (is (string= "" (bm::delete-last-char ""))))

;;; ======================= text editing (no window) ===========================
(test text-cursor-selection-and-editing
  "Verify cursor movement, shift selection, insertion, and backspace deletion."
  (let ((tm (make-instance 'bm:text-model-morph :text "hello")))
    (setf (bm:cursor-pos tm) 5)
    (bm:move-text-cursor tm 2 t)
    (is (= 2 (bm:cursor-pos tm)))
    (is (= 5 (bm:selection-start tm)))
    (bm:insert-at-cursor tm "XY")
    (is (string= "heXY" (bm:widget-text tm)))
    (is (= 4 (bm:cursor-pos tm)))
    (is (null (bm:selection-start tm)))
    (bm:delete-before-cursor tm)
    (is (string= "heX" (bm:widget-text tm)))
    (is (= 3 (bm:cursor-pos tm)))))

(test invalidate-text-metrics-clears-cached-widths
  "Verify text mutations and explicit invalidation clear cached prefix widths."
  (let ((tm (make-instance 'bm:text-model-morph :text "abcdef")))
    (bm::ensure-prefix-widths tm "abcdef")
    (is-true (gethash tm bm::*text-width-caches*))
    (bm:insert-at-cursor tm "!")
    (is (null (gethash tm bm::*text-width-caches*)))
    (bm::ensure-prefix-widths tm (bm:widget-text tm))
    (is-true (gethash tm bm::*text-width-caches*))
    (bm:invalidate-text-metrics tm)
    (is (null (gethash tm bm::*text-width-caches*)))))

(test invalidate-text-metrics-clears-cached-widths-2
  "Verify invalidating text metrics clears cached prefix widths while keeping text intact."
  (let ((tm (make-instance 'bm:text-model-morph
                           :text "hello world"
                           :extent (make-instance 'bm:extent :x 200 :y 40))))
    (bm::ensure-prefix-widths tm "hello world")
    (is-true (gethash tm bm::*text-width-caches*))
    (bm:invalidate-text-metrics tm)
    (is (null (gethash tm bm::*text-width-caches*)))
    (is (string= "hello world" (bm:widget-text tm)))))

;;; ======================= layout (no window) ================================
(test layout-submorphs-horizontal-and-vertical
  "Verify horizontal and vertical layout sizing and gap placement without overflow."
  (let* ((container (make-instance 'bm:layout-morph
                                   :direction :horizontal
                                   :separation 10
                                   :extent (make-instance 'bm:extent :x 320 :y 40)))
         (left (make-instance 'bm:boxed-morph
                              :color "red"
                              :extent (make-instance 'bm:extent :x 60 :y 40)
                              :layout-spec (make-instance 'bm:layout-spec :fixed-width 60)))
         (right (make-instance 'bm:boxed-morph
                               :color "blue"
                               :extent (make-instance 'bm:extent :x 50 :y 40)
                               :layout-spec (make-instance 'bm:layout-spec :proportional-width 1.0))))
    (bm:add-morph container left)
    (bm:add-morph container right)
    (is (= 0 (bm:x (bm:location left))))
    (is (= 60 (bm:x (bm:extent left))))
    (is (= 70 (bm:x (bm:location right))))
    (is (= 250 (bm:x (bm:extent right))))
    (is (<= (+ (bm:x (bm:location right)) (bm:x (bm:extent right)))
            (bm:x (bm:extent container))))))

(test layout-submorphs-vertical-and-proportional
  "Verify vertical layout stacking, gap placement, and proportional height sizing."
  (let* ((col (make-instance 'bm:layout-morph
                             :direction :vertical
                             :separation 6
                             :extent (make-instance 'bm:extent :x 120 :y 206)))
         (top (make-instance 'bm:boxed-morph
                             :color "red"
                             :extent (make-instance 'bm:extent :x 40 :y 40)
                             :layout-spec (make-instance 'bm:layout-spec :fixed-height 40)))
         (bottom (make-instance 'bm:boxed-morph
                                :color "blue"
                                :extent (make-instance 'bm:extent :x 40 :y 20)
                                :layout-spec (make-instance 'bm:layout-spec :proportional-height 1.0))))
    (bm:add-morph col top)
    (bm:add-morph col bottom)
    (is (= 0 (bm:y (bm:location top))))
    (is (= 40 (bm:y (bm:extent top))))
    (is (= 46 (bm:y (bm:location bottom))))
    (is (= 160 (bm:y (bm:extent bottom))))
    (is (<= (+ (bm:y (bm:location bottom)) (bm:y (bm:extent bottom)))
            (bm:y (bm:extent col))))))

(test layout-submorphs-handles-zero-proportional-sum-safely
  "Verify a proportional child in a non-proportional container does not divide by zero."
  (let* ((row (make-instance 'bm:layout-morph
                             :direction :horizontal
                             :extent (make-instance 'bm:extent :x 200 :y 30)))
         (child (make-instance 'bm:boxed-morph
                               :extent (make-instance 'bm:extent :x 50 :y 20)
                               :layout-spec (make-instance 'bm:layout-spec :proportional-width 1.0))))
    (bm:add-morph row child)
    (is (numberp (bm:x (bm:extent child))))
    (is (<= 0 (bm:x (bm:extent child))))))

(test sync-label-extent-and-layout-updates-width-and-relayouts
  "Verify label resizing respects min-width and updates sibling layout positions."
  (let* ((row (make-instance 'bm:layout-morph
                             :direction :horizontal
                             :separation 10
                             :extent (make-instance 'bm:extent :x 400 :y 30)))
         (lbl (make-instance 'bm:label-morph
                             :contents "Hi"
                             :extent (make-instance 'bm:extent :x 20 :y 20)))
         (box (make-instance 'bm:boxed-morph
                             :extent (make-instance 'bm:extent :x 50 :y 20))))
    (bm:add-morph row lbl)
    (bm:add-morph row box)
    (bm::sync-label-extent-and-layout lbl :pad-x 8 :min-width 50 :height 20)
    (is (= 50 (bm:x (bm:extent lbl))))
    (is (= 60 (bm:x (bm:location box))))

    (setf (bm::contents lbl) "A much longer greeting string")
    (bm::sync-label-extent-and-layout lbl :pad-x 8 :min-width 50 :height 20)
    (is (> (bm:x (bm:extent lbl)) 50))
    (is (= (+ (bm:x (bm:extent lbl)) 10)
           (bm:x (bm:location box))))))

;;; ======================= morph tree invariants =============================
(test add-morph-rejects-self
  (let ((m (make-instance 'bm:boxed-morph)))
    (signals error (bm:add-morph m m))))

(test add-morph-rejects-cycle
  (let ((a (make-instance 'bm:boxed-morph))
        (b (make-instance 'bm:boxed-morph))
        (c (make-instance 'bm:boxed-morph)))
    (bm:add-morph a b)
    (bm:add-morph b c)
    (signals error (bm:add-morph c a))))

(test add-morph-rejects-duplicate-child
  (let ((a (make-instance 'bm:boxed-morph))
        (b (make-instance 'bm:boxed-morph)))
    (bm:add-morph a b)
    (signals error (bm:add-morph a b))))

(test add-morph-reparents-and-relayouts-old-owner
  "Moving a child out of a layout-morph must re-flow the remaining siblings."
  (let ((row  (make-instance 'bm:layout-morph
                             :direction :horizontal
                             :separation 0
                             :extent (make-instance 'bm:extent :x 300 :y 30)))
        (a    (make-instance 'bm:boxed-morph
                             :extent (make-instance 'bm:extent :x 100 :y 30)))
        (b    (make-instance 'bm:boxed-morph
                             :extent (make-instance 'bm:extent :x 100 :y 30)))
        (c    (make-instance 'bm:boxed-morph
                             :extent (make-instance 'bm:extent :x 100 :y 30))))
    (bm:add-morph row a)
    (bm:add-morph row b)
    (bm:add-morph row c)
    (is (= 0   (bm:x (bm:location a))))
    (is (= 100 (bm:x (bm:location b))))
    (is (= 200 (bm:x (bm:location c))))

    ;; Move `a` out — b and c must shift left.
    (bm:add-morph (make-instance 'bm:world-morph) a)
    (is (= 0   (bm:x (bm:location b))))
    (is (= 100 (bm:x (bm:location c))))))

;;; ======================= id assignment =====================================
(test next-morph-id-per-world
  "Pin: worlds get id 1; morphs receive per-world ids on add-morph;
   counters are independent per world; standalone morphs have no id."
  (let* ((w1 (make-instance 'bm:world-morph))
         (a  (make-instance 'bm:boxed-morph))
         (b  (make-instance 'bm:boxed-morph))
         (w2 (make-instance 'bm:world-morph))
         (c  (make-instance 'bm:boxed-morph))
         (d  (make-instance 'bm:boxed-morph)))
    (is (= 1 (bm::id w1)))
    (is (= 1 (bm::id w2)))
    (is (null (bm::id a)))
    (is (null (bm::id b)))
    (is (null (bm::id c)))
    (is (null (bm::id d)))
    ;; w1 issues 2, 3
    (bm:add-morph w1 a)
    (bm:add-morph w1 b)
    (is (= 2 (bm::id a)))
    (is (= 3 (bm::id b)))
    ;; w2 restarts at 2 — independent counter
    (bm:add-morph w2 c)
    (is (= 2 (bm::id c)))
    ;; w1 continues 4
    (bm:add-morph w1 d)
    (is (= 4 (bm::id d)))))

;;; ======================= deferred layout ===================================
(test with-deferred-layout-batches-child-placement
  "Verify with-deferred-layout updates locations/extents once after body completes."
  (let* ((container (make-instance 'bm:layout-morph
                                   :direction :horizontal
                                   :separation 5
                                   :extent (make-instance 'bm:extent :x 210 :y 30)))
         (m1 (make-instance 'bm:boxed-morph
                            :extent (make-instance 'bm:extent :x 100 :y 30)))
         (m2 (make-instance 'bm:boxed-morph
                            :extent (make-instance 'bm:extent :x 100 :y 30))))
    (bm:with-deferred-layout ()
      (bm:add-morph container m1)
      (bm:add-morph container m2))
    (is (= 0 (bm:x (bm:location m1))))
    (is (= 105 (bm:x (bm:location m2))))))

(test with-deferred-layout-batches-and-updates-old-owner
  "Verify deferred layout defers intermediate relayouts and updates previous owners on reparenting."
  (let* ((old-row (make-instance 'bm:layout-morph
                                 :direction :horizontal
                                 :separation 10
                                 :extent (make-instance 'bm:extent :x 300 :y 40)))
         (new-row (make-instance 'bm:layout-morph
                                 :direction :horizontal
                                 :separation 5
                                 :extent (make-instance 'bm:extent :x 300 :y 40)))
         (m1 (make-instance 'bm:boxed-morph
                            :extent (make-instance 'bm:extent :x 40 :y 20)))
         (m2 (make-instance 'bm:boxed-morph
                            :extent (make-instance 'bm:extent :x 50 :y 20))))
    (bm:add-morph old-row m1)
    (bm:add-morph old-row m2)
    (is (= 50 (bm:x (bm:location m2))))
    (bm::with-deferred-layout ()
      (bm:add-morph new-row m1)
      (is (eq new-row (bm::owner m1))))
    (is (= 0 (bm:x (bm:location m2))))))

;;; ======================= viewport / rect helpers (headless) ================
(test clamp-rect-to-viewport-and-overlap-predicates
  "Verify viewport clamping and rectangle overlap/touch checks on edges and outside bounds."
  (let ((world (make-instance 'bm:world-morph)))
    (multiple-value-bind (cx cy cw ch)
        (bm::clamp-rect-to-viewport -10 -5 30 15 world)
      (is (= 0 cx))
      (is (= 0 cy))
      (is (= 20 cw))
      (is (= 10 ch)))
    (is (null (bm::clamp-rect-to-viewport 1200 1200 20 20 world))))
  (is-true  (bm::rects-overlap-or-touch-p '(:x 0 :y 0 :w 10 :h 10)
                                          '(:x 10 :y 0 :w 10 :h 10)))
  (is-false (bm::rects-overlap-or-touch-p '(:x 0 :y 0 :w 10 :h 10)
                                          '(:x 11 :y 0 :w 10 :h 10))))

;;; ======================= pop-up menu tests ================================
(test menu-morph-build-and-pop-up-in-world
  "Verify add-menu-title, add-menu-item, add-menu-line, and viewport clamping on pop-up."
  (let* ((world (make-instance 'bm:world-morph))
         (menu (make-instance 'bm:menu-morph))
         (chosen nil))
    (bm:add-menu-title menu "Choices")
    (let ((item1 (bm:add-menu-item menu "Inform" (lambda () (setf chosen :inform))))
          (item2 (bm:add-menu-item menu "Confirm" (lambda () (setf chosen :confirm)))))
      (is (string= "Choices" (bm:title menu)))
      (is (eq menu (bm:menu item1)))
      (is (eq menu (bm:menu item2)))
      ;; Pop up near bottom-right corner to verify viewport clamping
      (bm:pop-up-in-world menu world 590 390)
      (is (eq world (bm:owner menu)))
      (is (member menu (bm:active-menus world)))
      (is (<= (+ (bm:x (bm:location menu)) (bm:x (bm:extent menu)))
              (bm:x (bm:extent world))))
      (is (<= (+ (bm:y (bm:location menu)) (bm:y (bm:extent menu)))
              (bm:y (bm:extent world))))
      (is (null chosen)))))

(test menu-item-click-triggers-action-and-dismisses-menu
  "Verify pressing and releasing a menu-item-morph runs its action and closes the menu."
  (let* ((model (make-instance 'bm:basic-morphenator-model))
         (world (make-instance 'bm:world-morph))
         (menu (make-instance 'bm:menu-morph))
         (fired nil)
         (item (bm:add-menu-item menu "Run" (lambda () (setf fired t)))))
    (setf bm:*basic-morphenator-model* model
          (bm:world model) world)
    (unwind-protect
         (progn
           (bm:pop-up-in-world menu world 50 50)
           (is-true (bm:active-menus world))
           (multiple-value-bind (ix iy) (bm:morph-global-offset item)
             (bm:handle-event-mouse-button item :pressed 1 (+ ix 5) (+ iy 5))
             (is-false fired)
             (bm:handle-event-mouse-button item :released 1 (+ ix 5) (+ iy 5))
             (is-true fired)
             (is (null (bm:owner menu)))
             (is (null (bm:active-menus world)))))
      (setf bm:*basic-morphenator-model* nil))))

(test clicking-outside-menu-dismisses-it
  "Verify pressing a morph outside a transient menu dismisses the menu."
  (let* ((model (make-instance 'bm:basic-morphenator-model))
         (world (make-instance 'bm:world-morph))
         (bg (make-instance 'bm:boxed-morph
                            :color "gray"
                            :location (make-instance 'bm:location :x 0 :y 0)
                            :extent (make-instance 'bm:extent :x 600 :y 400)))
         (menu (make-instance 'bm:menu-morph)))
    (setf bm:*basic-morphenator-model* model
          (bm:world model) world)
    (unwind-protect
         (progn
           (bm:add-morph world bg)
           (bm:add-menu-item menu "Option" (lambda () nil))
           (bm:pop-up-in-world menu world 200 200)
           (is (= 1 (length (bm:active-menus world))))
           ;; Click at (10, 10), well outside the menu at (200, 200)
           (bm:handle-event-mouse-button bg :pressed 1 10 10)
           (is (null (bm:active-menus world)))
           (is (null (bm:owner menu))))
      (setf bm:*basic-morphenator-model* nil))))

(test remove-morph-detaches-relayouts-and-clears-focus
  "Verify remove-morph detaches child, re-flows siblings, and clears keyboard focus."
  (let* ((world (make-instance 'bm:world-morph))
         (row (make-instance 'bm:layout-morph
                             :direction :horizontal
                             :separation 0
                             :extent (make-instance 'bm:extent :x 300 :y 30)))
         (tm (make-instance 'bm:text-model-morph
                            :extent (make-instance 'bm:extent :x 100 :y 30)))
         (b (make-instance 'bm:boxed-morph
                           :extent (make-instance 'bm:extent :x 100 :y 30))))
    (bm:add-morph world row)
    (bm:add-morph row tm)
    (bm:add-morph row b)
    (setf (bm:world-keyboard-focus world) tm)
    (is (eq tm (bm:world-keyboard-focus world)))
    (is (= 100 (bm:x (bm:location b))))

    (bm:remove-morph row tm)
    (is (null (bm:owner tm)))
    (is (null (bm:world-keyboard-focus world)))
    (is (= 0 (bm:x (bm:location b))))))

;;; ======================= stepping and alarms ================================
(defclass ticking-morph (bm:boxed-morph)
  ((ticks :initarg :ticks :initform 0 :accessor ticks)
   (step-interval :initarg :step-interval :initform 500 :accessor step-interval)
   (active-stepping :initarg :active-stepping :initform t :accessor active-stepping)))

(defmethod bm:wants-steps-p ((morph ticking-morph))
  (active-stepping morph))

(defmethod bm:step-time ((morph ticking-morph))
  (step-interval morph))

(defmethod bm:step ((morph ticking-morph) &optional now-ms)
  (declare (ignore now-ms))
  (when (active-stepping morph)
    (incf (ticks morph))
    t))

(test invoke-message-send-supports-functions-and-symbols
  "Verify invoke-message-send calls function selectors and symbol selectors on receiver."
  (let ((called-with nil))
    (let ((fn-msg (make-instance 'bm:message-send
                                 :receiver nil
                                 :selector (lambda (a b)
                                             (setf called-with (list :fn a b)))
                                 :arguments '(1 2))))
      (bm:invoke-message-send fn-msg)
      (is (equal '(:fn 1 2) called-with)))

    (let* ((m (make-instance 'ticking-morph))
           (sym-msg (make-instance 'bm:message-send
                                  :receiver m
                                  :selector 'bm:step
                                  :arguments '(1000))))
      (bm:invoke-message-send sym-msg)
      (is (= 1 (ticks m)))))

  (let ((bad-msg (make-instance 'bm:message-send
                                :receiver nil
                                :selector :not-a-function)))
    (signals error (bm:invoke-message-send bad-msg))))

(test alarms-schedule-fire-cancel-and-subtree-cleanup
  "Verify alarm ordering, firing at due time, cancellation, and subtree removal."
  (let* ((world (make-instance 'bm:world-morph))
         (parent (make-instance 'bm:boxed-morph))
         (child (make-instance 'bm:boxed-morph))
         (log '())
         (a-late (make-instance 'bm:morphic-alarm
                                :selector (lambda () (push :late log))))
         (a-early (make-instance 'bm:morphic-alarm
                                 :selector (lambda () (push :early log))))
         (a-cancel (make-instance 'bm:morphic-alarm
                                  :selector (lambda () (push :cancel log))))
         (a-child (make-instance 'bm:morphic-alarm
                                 :receiver child
                                 :selector (lambda (r)
                                             (declare (ignore r))
                                             (push :child log)))))
    (bm:add-morph world parent)
    (bm:add-morph parent child)

    (bm:schedule-alarm world a-late :at-ms 2000)
    (bm:schedule-alarm world a-early :at-ms 1000)
    (bm:schedule-alarm world a-cancel :at-ms 1500)
    (bm:schedule-alarm world a-child :at-ms 1200)

    (bm:cancel-alarm world a-cancel)
    ;; Before 1000ms: nothing fires
    (is-false (bm:run-alarms world 999))
    (is (null log))

    ;; At 1000ms: only a-early fires
    (is-true (bm:run-alarms world 1000))
    (is (equal '(:early) log))

    ;; Removing parent subtree removes child's alarm too
    (bm:remove-alarms-for world parent)
    (is-false (bm:run-alarms world 1500))
    (is (equal '(:early) log))

    ;; At 2000ms: a-late fires
    (is-true (bm:run-alarms world 2000))
    (is (equal '(:late :early) log))
    (is (null (bm:alarms world)))))

(test step-registration-execution-and-unregister
  "Verify wants-steps-p gating, step-time intervals, unregistering, and subtree cleanup."
  (let* ((world (make-instance 'bm:world-morph))
         (container (make-instance 'bm:boxed-morph))
         (ticker (make-instance 'ticking-morph :step-interval 500))
         (inactive (make-instance 'ticking-morph :active-stepping nil)))
    (bm:add-morph world container)
    (bm:add-morph container ticker)
    (bm:add-morph container inactive)

    (bm:register-step world ticker)
    (bm:register-step world inactive)
    ;; Inactive morph is not registered because wants-steps-p returns NIL
    (is (= 1 (length (bm:step-list world))))

    (let ((t0 (bm:morphic-now-ms)))
      ;; Set deterministic baseline via run-steps at t0
      (bm:run-steps world t0)
      (is (= 0 (ticks ticker)))
      (is-false (bm:run-steps world (+ t0 400)))
      (is (= 0 (ticks ticker)))

      ;; After 500ms interval (t0 + 500): ticker steps and returns T (changed)
      (is-true (bm:run-steps world (+ t0 500)))
      (is (= 1 (ticks ticker)))

      ;; Removing container cleans up step messages for descendants
      (bm:remove-morph world container)
      (is (null (bm:step-list world)))
      (is-false (bm:run-steps world (+ t0 1500)))
      (is (= 1 (ticks ticker))))))

(test advance-world-clock-runs-due-work-and-marks-redraw
  "Verify advance-world-clock updates clock/redraw flag only when alarms or steps fire."
  (let* ((world (make-instance 'bm:world-morph))
         (ticker (make-instance 'ticking-morph :step-interval 200))
         (fired nil)
         (t0 (bm:morphic-now-ms))
         (alarm (make-instance 'bm:morphic-alarm
                               :selector (lambda () (setf fired t)))))
    (bm:add-morph world ticker)
    (bm:register-step world ticker)
    (bm:schedule-alarm world alarm :at-ms (+ t0 500))
    ;; Initialize last-evaluation-time at t0
    (bm:run-steps world t0)
    (bm:clear-needs-redraw world)

    ;; t0 + 100: alarm not due (+500), step not due (+200)
    (is-false (bm:advance-world-clock world (+ t0 100)))
    (is (= (+ t0 100) (bm:last-cycle-time world)))
    (is-false (bm:last-cycle-had-any-event world))
    (is-false (bm:world-needs-redraw-p world))

    ;; t0 + 500: alarm fires and step runs (500 >= 200)
    (is-true (bm:advance-world-clock world (+ t0 500)))
    (is-true fired)
    (is (= 1 (ticks ticker)))
    (is-true (bm:last-cycle-had-any-event world))
    (is-true (bm:world-needs-redraw-p world))))
;;; ========================= damage flush bridge ============================
(test flush-world-damage-to-window-no-op-when-clean
  "FLUSH-WORLD-DAMAGE-TO-WINDOW returns NIL and does not redraw when world needs no redraw."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app))
         (world (make-instance 'world-morph))
         (win (make-instance 'gui-window:lisp-window :gir-window :dmg-clean-win))
         (draw-count 0)
         (gui-app:*client*
           (make-instance 'gui-app:client
                          :draw (lambda (w)
                                  (declare (ignore w))
                                  (incf draw-count)))))
    (clear-needs-redraw world)
    (is-false (flush-world-damage-to-window world win))
    (is (= 0 draw-count))
    (is (null (gui-window:pending-damage win)))))

(test flush-world-damage-to-window-full-redraw-when-flagged-without-rects
  "FLUSH-WORLD-DAMAGE-TO-WINDOW triggers a full redraw (NIL damage-rects) and clears flag."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app))
         (world (make-instance 'world-morph))
         (win (make-instance 'gui-window:lisp-window :gir-window :dmg-full-win))
         (seen-rects :unset)
         (gui-app:*client*
           (make-instance 'gui-app:client
                          :draw (lambda (w)
                                  (declare (ignore w))
                                  (setf seen-rects gui-drawing:*last-damage-rects*)))))
    (gui-window-gtk:window-creation-from-simulation :dmg-full-win win)
    (gui-window:window-resize 300 200 win)
    (mark-needs-redraw world)
    (setf (damage-recorder world) nil)

    (is-true (flush-world-damage-to-window world win))
    (is (null seen-rects))
    (is-false (world-needs-redraw-p world))
    (is (null (damage-recorder world)))
    (is (null (gui-window:pending-damage win)))))

(test flush-world-damage-to-window-forwards-and-clears-recorded-rects
  "FLUSH-WORLD-DAMAGE-TO-WINDOW forwards recorded damage rects to REDRAW-CANVAS and clears world state."
  (let* ((gui-app:*lisp-app* (gui-app:make-lisp-app))
         (world (make-instance 'world-morph))
         (win (make-instance 'gui-window:lisp-window :gir-window :dmg-partial-win))
         (seen-rects :unset)
         (gui-app:*client*
           (make-instance 'gui-app:client
                          :draw (lambda (w)
                                  (declare (ignore w))
                                  (setf seen-rects gui-drawing:*last-damage-rects*)))))
    (gui-window-gtk:window-creation-from-simulation :dmg-partial-win win)
    (gui-window:window-resize 300 200 win)
    (clear-needs-redraw world)
    (record-damage-rect world 10 20 30 40)
    (record-damage-rect world 100 110 25 15)

    (is-true (flush-world-damage-to-window world win))
    (is (equal '((:x 10 :y 20 :w 30 :h 40)
                 (:x 100 :y 110 :w 25 :h 15))
               seen-rects))
    (is-false (world-needs-redraw-p world))
    (is (null (damage-recorder world)))
    (is (null (gui-window:pending-damage win)))))
