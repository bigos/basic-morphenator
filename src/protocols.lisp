(declaim (optimize (speed 1) (safety 3) (debug 3)))
(in-package #:basic-morphenator)

(defun refresh-world-labels (&optional (world (current-world)))
  (labels ((walk (m)
             (when (typep m 'label-morph)
               (sync-label-extent-and-layout m))
             (dolist (sub (submorphs m))
               (walk sub))))
    (when world
      (walk world))))

;;; ---------------- generics whose methods are spread across files -----------
(defgeneric greet-me (model))
(defmethod greet-me ((model basic-morphenator-model))
  (setf (greeted model) (entered model))
  (refresh-world-labels))

(defgeneric widget-text (morph)
  (:documentation "Return the current text displayed by MORPH."))
(defgeneric (setf widget-text) (value morph)
  (:documentation "Update the text stored or bound by MORPH."))

(defgeneric render (morph))
(defgeneric render-morph (morph &optional ox oy)
  (:method ((morph morph) &optional (ox 0) (oy 0))
    (declare (ignore ox oy))
    nil))

(defgeneric render-prepare-to-show-text (morph-or-plist)
  (:method ((morph-or-plist t))
    (when (active-cairo-context)
      (multiple-value-bind (family size slant weight color)
          (resolve-font-spec morph-or-plist)
        (declare (ignore color))
        (cairo:select-font-face family slant weight)
        (cairo:set-font-size size)
        (cairo:move-to 0 (font-baseline-y size))))))

(defgeneric layout-submorphs (morph)
  (:method ((morph morph)) nil))

(defgeneric accepts-keyboard-focus-p (morph)
  (:documentation "Return T if MORPH can hold keyboard focus.")
  (:method ((morph morph)) nil)
  (:method ((morph text-model-morph)) t))

(defgeneric handles-mouse-over-p (morph)
  (:method ((morph morph))
    (and (typep morph 'placed-morph)
         (not (null (tooltip morph)))))
  (:method ((morph pluggable-button-morph)) t))

(defgeneric mouse-enter (morph)
  (:method ((morph morph)) nil))
(defgeneric mouse-leave (morph)
  (:method ((morph morph)) nil))
(defmethod mouse-enter ((morph pluggable-button-morph))
  (setf (mouse-is-over morph) t))
(defmethod mouse-leave ((morph pluggable-button-morph))
  (setf (mouse-is-over morph) nil))

(defgeneric label-text (morph))
(defmethod label-text ((morph label-morph))
  (let ((c (contents morph)))
    (if (functionp c) (funcall c) c)))

(defgeneric render-text-for-color (morph))
(defmethod render-text-for-color ((morph label-morph))
  (or (label-text morph) ""))

;;; ---------------- hit-testing primitives -----------------------------------
(defun morph-rect-in-viewport-p (dx dy w h vw vh)
  "Return T if rectangle [DX, DX+W) x [DY, DY+H) overlaps viewport [0, VW) x [0, VH)."
  (and (> w 0) (> h 0)
       (or (null vw) (< dx vw))
       (or (null vh) (< dy vh))
       (or (null vw) (> (+ dx w) 0))
       (or (null vh) (> (+ dy h) 0))))

(defun morph-visible-p (morph ox oy)
  "Return T if MORPH overlaps the viewport given parent offset (OX, OY)."
  (if (typep morph 'boxed-morph)
      (let ((ext (extent morph)))
        (if (and ext (x ext) (y ext))
            (multiple-value-bind (vw vh) (viewport-bounds (morph-target-world morph))
              (multiple-value-bind (dx dy) (morph-child-offset morph ox oy)
                (morph-rect-in-viewport-p dx dy (x ext) (y ext) vw vh)))
            t))
      t))

(defun point-in-viewport-p (x y morph)
  "Return T if (X, Y) is inside MORPH's viewport, or if viewport bounds are unknown."
  (multiple-value-bind (vw vh) (viewport-bounds (morph-target-world morph))
    (and (or (null vw) (and (<= 0 x) (< x vw)))
         (or (null vh) (and (<= 0 y) (< y vh))))))

(defgeneric contains-point-p (morph x y &optional ox oy)
  (:method ((morph morph) x y &optional (ox 0) (oy 0))
    (declare (ignore x y ox oy))
    nil)
  (:method ((morph boxed-morph) x y &optional ox oy)
    (let ((ext (extent morph)))
      (when ext
        (multiple-value-bind (dx dy)
            (if (and ox oy)
                (morph-child-offset morph ox oy)
                (morph-global-offset morph))
          (let ((lx (- x dx)) (ly (- y dy)))
            (and (<= 0 lx) (< lx (x ext))
                 (<= 0 ly) (< ly (y ext)))))))))

(defgeneric morphs-at (morph x y &optional offset-x offset-y)
  (:documentation "Morphs containing the point (X, Y), ordered outermost to innermost.")
  (:method ((morph morph) x y &optional (offset-x 0) (offset-y 0))
    (declare (ignore x y offset-x offset-y))
    nil)
  (:method ((morph placed-morph) x y &optional (offset-x 0) (offset-y 0))
    (when (or (not (and (zerop offset-x) (zerop offset-y)))
              (point-in-viewport-p x y morph))
      (when (and (morph-visible-p morph offset-x offset-y)
                 (contains-point-p morph x y offset-x offset-y))
        (multiple-value-bind (nx ny) (morph-child-offset morph offset-x offset-y)
          (cons morph
                (loop for sub in (reverse (submorphs morph))
                      for sub-chain = (morphs-at sub x y nx ny)
                      when sub-chain append sub-chain)))))))
```[cite: 25]

### Verification
Save this as `basic-morphenator/src/protocols.lisp` and run `(asdf:test-system :basic-morphenator)` followed by `(asdf:test-system :demo-morphenator)`[cite: 1, 7]. Both suites should compile cleanly with no duplicate-definition warnings and pass 100% of checks[cite: 1, 7].
