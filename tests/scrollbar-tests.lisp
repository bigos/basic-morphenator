(in-package #:basic-morphenator-test)

(in-suite basic-morphenator-suite)

(test scrollbar-thumb-metrics-and-clamping
  (let ((sb (make-instance 'scrollbar-morph
                           :orientation :vertical
                           :extent (make-instance 'extent :x 14 :y 100)
                           :min-thumb-size 18)))
    ;; Content fits in viewport: no scroll range, thumb fills track.
    (set-scrollbar-range sb 50 100 :page-size 100 :step-size 1)
    (is (= 0.0d0 (scrollbar-max-scroll sb)))
    (multiple-value-bind (pos size track max-s) (scrollbar-thumb-metrics sb)
      (is (= 0.0d0 pos))
      (is (= 100.0d0 size))
      (is (= 100.0d0 track))
      (is (= 0.0d0 max-s)))

    ;; Content larger than viewport: proportional thumb & clamped value.
    (set-scrollbar-range sb 400 100 :page-size 100 :step-size 10)
    (is (= 300.0d0 (scrollbar-max-scroll sb)))
    (multiple-value-bind (pos size track max-s) (scrollbar-thumb-metrics sb)
      (is (= 0.0d0 pos))
      (is (= 25.0d0 size))
      (is (= 100.0d0 track))
      (is (= 300.0d0 max-s)))

    (is (= 300.0d0 (set-scrollbar-value sb 999 :notify-p nil)))
    (multiple-value-bind (pos size _track _max-s) (scrollbar-thumb-metrics sb)
      (declare (ignore _track _max-s))
      (is (= 75.0d0 pos))
      (is (= 25.0d0 size)))

    (is (= 0.0d0 (set-scrollbar-value sb -50 :notify-p nil)))))

(test scrollbar-drag-page-and-callback
  (let* ((world (make-instance 'world-morph))
         (sb (make-instance 'scrollbar-morph
                            :orientation :vertical
                            :extent (make-instance 'extent :x 14 :y 100)
                            :min-thumb-size 20))
         (calls '()))
    (setf (on-scroll sb) (lambda (bar val)
                           (push (cons bar val) calls)))
    (set-scrollbar-range sb 200 100 :page-size 25 :step-size 5)
    (add-morph world sb)

    ;; :notify-p nil does not fire callback.
    (set-scrollbar-value sb 10 :notify-p nil)
    (is (= 0 (length calls)))

    ;; Track click below thumb pages down.
    (handle-event-mouse-button sb :pressed 1 7 80)
    (is (= 35.0d0 (scroll-value sb)))
    (is (= 1 (length calls)))

    ;; Track click above thumb pages up.
    (handle-event-mouse-button sb :pressed 1 7 0)
    (is (= 10.0d0 (scroll-value sb)))
    (is (= 2 (length calls)))

    ;; Thumb drag: at value 10 of 100, thumb starts at 5 (travel=50, thumb=50).
    (handle-event-mouse-button sb :pressed 1 7 15)
    (is-true (dragging-p sb))
    (is (eq sb (pressed-morph world)))
    (handle-event-mouse-motion sb 7 40)
    (is (> (scroll-value sb) 10.0d0))
    (handle-event-mouse-button sb :released 1 7 40)
    (is (not (dragging-p sb)))
    (is (null (pressed-morph world)))))

(test scroll-pane-l-shaped-layout-and-hides-scroll-bars
  (let* ((pane (make-instance 'pluggable-scroll-pane
                              :extent (make-instance 'extent :x 200 :y 100)
                              :hides-scroll-bars :auto))
         (scroller (make-instance 'boxed-morph))
         (vbar (make-instance 'scrollbar-morph :orientation :vertical :thickness 14))
         (hbar (make-instance 'scrollbar-morph :orientation :horizontal :thickness 14)))
    (setf (scroller pane) scroller
          (v-scroll-bar pane) vbar
          (h-scroll-bar pane) hbar)
    (with-deferred-layout ()
      (add-morph pane scroller)
      (add-morph pane vbar)
      (add-morph pane hbar))

    ;; Neither bar needed: scroller takes full pane.
    (set-scrollbar-range vbar 50 100)
    (set-scrollbar-range hbar 50 200)
    (layout-submorphs pane)
    (is (= 200 (x (extent scroller))))
    (is (= 100 (y (extent scroller))))
    (is (= 0 (x (extent vbar))))
    (is (= 0 (y (extent hbar))))

    ;; Both bars needed: L-shaped layout reserves 14px on right and bottom.
    (set-scrollbar-range vbar 400 100)
    (set-scrollbar-range hbar 500 200)
    (layout-submorphs pane)
    (is (= 186 (x (extent scroller))))
    (is (= 86 (y (extent scroller))))
    (is (= 186 (x (location vbar))))
    (is (= 14 (x (extent vbar))))
    (is (= 86 (y (extent vbar))))
    (is (= 86 (y (location hbar))))
    (is (= 186 (x (extent hbar))))
    (is (= 14 (y (extent hbar))))))
