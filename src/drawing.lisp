(declaim (optimize (speed 1) (safety 3) (debug 3)))
(in-package #:basic-morphenator)

(defun draw-box-rect (x y w h color)
  (gui-color:set-rgba (or color "yellow"))
  (cairo:rectangle x y w h)
  (cairo:fill-path))

(defun draw-morph-box (morph &optional color)
  (let ((ext (extent morph))
        (fill-color (if (and (null color) (slot-boundp morph 'color))
                        (color morph)
                        color)))
    (when (and ext fill-color)
      (draw-box-rect 0 0 (x ext) (y ext) fill-color))))

(defun draw-morph-label (morph text &key color)
  (render-prepare-to-show-text morph)
  (multiple-value-bind (family size slant weight default-color)
      (resolve-font-spec morph)
    (declare (ignore family slant weight))
    (let* ((resolved-color (or color default-color))
           (str (or text ""))
           (ext (and (typep morph 'boxed-morph) (extent morph)))
           (text-w (if (active-cairo-context)
                       (nth-value 4 (cairo:text-extents str))
                       0))
           (offset-x (if (and ext (plusp (x ext)))
                         (max 0 (/ (- (x ext) text-w) 2.0))
                         0)))
      (cairo:move-to offset-x (font-baseline-y size))
      (gui-color:set-rgba resolved-color)
      (cairo:show-text str))))

(defun make-layout-spec (&key fixed-width fixed-height
                           proportional-width proportional-height
                           (off-axis-edge-width 0))
  (make-instance 'layout-spec
                 :fixed-width fixed-width
                 :fixed-height fixed-height
                 :proportional-width proportional-width
                 :proportional-height proportional-height
                 :off-axis-edge-width off-axis-edge-width))

(defun button-corner-radius (morph w h)
  "Return corner radius for MORPH when ROUND-BUTTON-STYLE is enabled, or 0."
  (let ((style (and (slot-boundp morph 'round-button-style)
                    (round-button-style morph))))
    (cond
      ((null style) 0)
      ((numberp style) (max 0 (min style (/ (min w h) 2.0))))
      (t (min 6.0 (/ (min w h) 2.0))))))

(defun trace-rect-or-rounded-path (x y w h radius)
  "Trace a rectangle or rounded rectangle path into the active Cairo context."
  (if (and radius (> radius 0))
      (let* ((r (min radius (/ w 2.0) (/ h 2.0)))
             (pi/2 (/ pi 2.0)))
        (cairo:new-sub-path)
        (cairo:arc (+ x w (- r)) (+ y r) r (- pi/2) 0.0)
        (cairo:arc (+ x w (- r)) (+ y h (- r)) r 0.0 pi/2)
        (cairo:arc (+ x r) (+ y h (- r)) r pi/2 pi)
        (cairo:arc (+ x r) (+ y r) r pi (+ pi pi/2))
        (cairo:close-path))
      (cairo:rectangle x y w h)))

(defun draw-button-box (morph fill-color)
  "Fill and optionally stroke MORPH's button box using FILL-COLOR and border slots."
  (let ((ext (and (typep morph 'boxed-morph) (extent morph))))
    (when (and ext (x ext) (y ext))
      (let* ((w (x ext))
             (h (y ext))
             (radius (button-corner-radius morph w h))
             (bw (or (and (slot-boundp morph 'border-width) (border-width morph)) 0))
             (bc (and (slot-boundp morph 'border-color) (border-color morph))))
        (when fill-color
          (gui-color:set-rgba fill-color)
          (trace-rect-or-rounded-path 0 0 w h radius)
          (cairo:fill-path))
        (when (and (numberp bw) (> bw 0) bc)
          (let ((inset (/ bw 2.0)))
            (gui-color:set-rgba bc)
            (cairo:set-line-width bw)
            (trace-rect-or-rounded-path inset inset
                                        (max 0 (- w bw))
                                        (max 0 (- h bw))
                                        (max 0 (- radius inset)))
            (cairo:stroke)))))))
