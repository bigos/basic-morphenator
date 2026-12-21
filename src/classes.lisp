(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

(defclass basic-morphenator-model ()
  ((world :initarg :world :initform nil :accessor world)))

(defclass/std location ()
  ((x :std 0)
   (y :std 0)))

(defclass/std extent ()
  ((x :std 0 :documentation "x is the width of the widget")
   (y :std 0 :documentation "y is the height of the widget")))

;;; kernel - objects -----------------------------------------------------------
(defclass/std message-send ()
  ((receiver)
   (selector)
   (arguments)))

;;; morphic - kernel -----------------------------------------------------------
(defclass/std drop-files-action ()
  ((drop-files-event)
   (selected-file-entry)
   (should-ask-to-stop)
   (stop-here-block)))

(defclass/std morph ()
  ((owner)
   (submorphs)
   (properties)
   (id :std nil)
   (private-display-bounds)))

(defclass/std placed-morph (morph)
  ((location)
   (layout-spec)
   (tooltip :std nil)))

(defclass/std boxed-morph (placed-morph)
  ((extent)                             ;width and height
   (color)
   (border-width)
   (border-color)))

(defclass/std hand-morph (boxed-morph)
  ((mouse-focus)
   (keyboard-focus)
   (mouse-click-state)
   (mouse-over-handler)
   (last-mouse-event)
   (has-changed)
   (saved-patch)
   (last-event-buffer)
   (last-key-down-value)
   (last-mouse-event-time)
   (prev-full-bounds)
   (grab-morph-data)
   (last-position)
   (hover-position :std nil)
   (tooltip-morph :std nil)
   (tooltip-position :std nil)))

(defclass/std paste-up-morph (boxed-morph)
  ((background-image)
   (background-image-data)))

(defclass/std world-morph (paste-up-morph)
  ((active-hand)
   (pressed-morph :std nil)
   (needs-redraw-p :std t)
   (morph-id-counter :std 1)
   (canvas)
   (damage-recorder)
   (step-list)
   (last-cycle-time)
   (alarms)
   (last-alarm-time)
   (deferred-ui-messages)
   (drawing-failing-morphs)
   (wait-delay)
   (pause)
   (last-cycle-had-any-event)
   (taskbar)
   (scale-factor :allocation :class :std 1.0)))

;;; morphic - layouts ----------------------------------------------------------
(defclass/std layout-adjusting-morph (boxed-morph)
  ((hand)))

(defclass/std window-edge-adjusting-morph (layout-adjusting-morph)
  ((selector)
   (cursor-key)))

(defclass/std layout-morph (boxed-morph)
  ((direction)
   (separation)
   (padding-x :std 0)
   (padding-y :std 0)
   (h-align :std :left)
   (v-align :std nil)
   (proportional-gaps :std nil)
   (axis-edge-weight)
   (do-adopt-widgets-colour)))

(defclass/std layout-spec ()
  ((morph)
   (fixed-width)
   (fixed-height)
   (off-axis-edge-width)
   (proportional-width)
   (proportional-height)))

;;; morphic - events -----------------------------------------------------------
(defclass/std morphic-alarm (message-send)
  ((schedule-time)
   (num-args)))

(defclass/std step-message (morphic-alarm)
  ((step-time)
   (last-evaluation-time)))

(defclass/std morphic-event ()
  ((timestamp :type integer :documentation "The millisecond clock time stamp")
   (source :documentation "if non nil the hand that generated the event")))

(defclass/std drop-event (morphic-event)
  ((position2)
   (contents)
   (was-handled)
   (former-owner)
   (former-position)))

(defclass/std drop-files-event (morphic-event)
  ((position2)
   (was-handled)
   (number-of-files)))

(defclass/std user-input-event (morphic-event)
  ((buttons)
   (position2)                          ;Lisp does not like position
   (was-handled)))

(defclass/std keyboard-event (user-input-event)
  ((key-event-type)
   (key-value)))

(defclass/std mouse-event (user-input-event)
  ())

(defclass/std mouse-button-event (mouse-event)
  ((button-event-type)
   (which-button)))

(defclass/std mouse-enter-event (mouse-event)
  ())

(defclass/std mouse-leave-event (mouse-event)
  ())

(defclass/std mouse-move-event (mouse-event)
  ())

(defclass/std mouse-over-event (mouse-event)
  ())

(defclass/std mouse-scroll-event (mouse-event)
  ((direction)
   (delta)))

(defclass/std window-event (morphic-event)
  ((action)
   (rectangle)))

(defclass/std mouse-over-handler ()
  ((mouse-over-morphs)
   (entered-morphs)
   (over-morphs)
   (left-morphs)))

;;; morphic - widgets ----------------------------------------------------------
(defclass/std pluggable-list-morph (pluggable-scroll-pane)
  ((list-getter :type (or null function))
   (index-getter :type (or null function))
   (index-setter :type (or null function))
   (items :std nil)
   (selected-index :std 0 :type integer)
   (scroll-y :std 0 :type number)
   (item-height :std 22 :type integer)
   (font)
   (selection-color :std "light steel blue")
   (typeahead-buffer :std "")
   (last-typeahead-ms :std 0)))

(defclass/std label-morph (boxed-morph)
  ((font)
   (emphasis)
   (contents)))

(defclass/std pluggable-morph (boxed-morph)
  ((model)
   (menu-n-shortcuts-key)))

(defclass/std image-morph (boxed-morph)
  ((image-path :std nil)
   (image-surface :std nil)))

(defclass/std pluggable-button-morph (pluggable-morph)
  ((label)
   (font)
   (icon)
   (state-selector)
   (enable-selector)                    ; enabled/disabled
   (action-selector :documentation "action on mouse press")
   (secondary-action-selector :documentation "action on mouse release")
   (is-pressed)
   (mouse-is-over)
   (magnified-icon)
   (act-when)
   (round-button-style)
   (icon-name)
   (state-argument)
   (action-argument)
   (mouse-over-color)))

(defclass checkbox-morph (pluggable-button-morph)
  ((box-size :initarg :box-size :initform 18 :accessor box-size)
   (checked-color :initarg :checked-color :initform "lime green" :accessor checked-color)
   (border-color :initarg :border-color :initform "black" :accessor border-color)))

(defclass radio-button-morph (checkbox-morph)
  ((group :initarg :group :initform nil :accessor radio-group)
   (value :initarg :value :initform nil :accessor radio-value)))

(defclass/std radio-group ()
  ((buttons :std '())
   (selected-button :std nil)
   (selected-value :std nil)
   (on-change :std nil :documentation "Optional (lambda (value) ...) callback.")))

(defclass/std pluggable-scroll-pane (pluggable-morph)
  ((scroll-pane)
   (scroller)
   (h-scroll-bar)
   (hides-scroll-bars)
   (draw-keyboard-focus-indicator)
   (scroller-scale)
   (scroller-radians)
   (the-scroller-extent)))

(defclass/std text-model-morph (pluggable-scroll-pane)
  ((text :std "")
   (text-getter :type (or null function))
   (text-setter :type (or null function))
   (cursor-pos :std 0 :type integer)
   (selection-start :std nil :type (or null integer))
   (is-selecting :std nil :type boolean)
   (scroll-x :std 0 :type number)))

;;; morphic - composite widgets ------------------------------------------------
(defclass/std menu-morph (layout-morph)
  ((title :std nil)
   (stays-up :std nil :type boolean)
   (target-morph :std nil)))

(defclass/std menu-item-morph (pluggable-button-morph)
  ((menu :std nil)
   (is-selected :std nil :type boolean)))
