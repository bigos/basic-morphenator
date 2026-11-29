(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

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
    (let* ((old-owner (owner menu))
           (world (morph-world old-owner))
           (ext (and (typep menu 'boxed-morph) (extent menu))))
      (multiple-value-bind (gx gy) (morph-global-offset menu)
        (remove-morph old-owner menu :relayout-p nil)
        (when (and world ext (x ext) (y ext))
          (record-damage-rect world gx gy (x ext) (y ext))))))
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
