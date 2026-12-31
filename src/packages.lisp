(defpackage #:basic-morphenator
  (:use #:cl #:morphenator-core)
  (:local-nicknames (#:mc #:morphenator-core))
  (:import-from #:defclass-std #:defclass/std)
  (:shadow #:step)
  (:export
   ;; Special variables & world/model lookup
   #:*basic-morphenator-model*
   #:*environment*
   #:*window-size*
   #:the-model
   #:the-handler
   #:current-world
   #:morph-world
   #:morph-target-world

   ;; Classes
   #:basic-morphenator-model
   #:location
   #:extent
   #:morph
   #:placed-morph
   #:boxed-morph
   #:hand-morph
   #:paste-up-morph
   #:world-morph
   #:layout-adjusting-morph
   #:window-edge-adjusting-morph
   #:layout-morph
   #:layout-spec
   #:label-morph
   #:pluggable-morph
   #:image-morph
   #:pluggable-button-morph
   #:checkbox-morph
   #:radio-button-morph
   #:radio-group
   #:scrollbar-morph
   #:pluggable-scroll-pane
   #:text-model-morph
   #:message-send
   #:morphic-alarm
   #:step-message

   ;; Slot accessors (also exports their (setf ...) functions)
   #:image-path
   #:image-surface
   #:x
   #:y
   #:world
   #:owner
   #:submorphs
   #:properties
   #:id
   #:location
   #:layout-spec
   #:tooltip
   #:extent
   #:color
   #:border-width
   #:border-color
   #:active-hand
   #:keyboard-focus
   #:pressed-morph
   #:needs-redraw-p
   #:morph-id-counter
   #:damage-recorder
   #:step-list
   #:last-cycle-time
   #:alarms
   #:last-alarm-time
   #:schedule-time
   #:step-time
   #:last-evaluation-time
   #:receiver
   #:selector
   #:arguments
   #:hover-position
   #:direction
   #:separation
   #:padding-x
   #:padding-y
   #:font
   #:contents
   #:model
   #:label
   #:state-selector
   #:enable-selector
   #:action-selector
   #:secondary-action-selector
   #:is-pressed
   #:mouse-is-over
   #:round-button-style
   #:mouse-over-color
   #:box-size
   #:checked-color
   #:radio-group
   #:radio-value
   #:buttons
   #:selected-button
   #:selected-value
   #:on-change
   #:text
   #:cursor-pos
   #:selection-start
   #:is-selecting
   #:scroll-x

   ;; Scrollbar & scroll-pane accessors / protocol
   #:orientation
   #:scroll-value
   #:content-extent
   #:viewport-extent
   #:step-size
   #:page-size
   #:thickness
   #:min-thumb-size
   #:dragging-p
   #:drag-offset
   #:track-color
   #:thumb-color
   #:thumb-hover-color
   #:thumb-drag-color
   #:thumb-hovered-p
   #:on-scroll
   #:scroll-pane
   #:scroller
   #:v-scroll-bar
   #:h-scroll-bar
   #:hides-scroll-bars
   #:scrollbar-max-scroll
   #:scrollbar-thumb-metrics
   #:set-scrollbar-range
   #:set-scrollbar-value
   #:scroll-by-delta
   #:handle-event-mouse-motion

   ;; Tree, geometry & layout operations
   #:add-morph
   #:remove-morph
   #:layout-submorphs
   #:with-deferred-layout
   #:set-location-xy
   #:ensure-extent
   #:morph-global-offset
   #:layout-gap
   #:layout-padding-x
   #:layout-padding-y
   #:make-layout-spec
   #:find-the-morph
   #:find-text-morph
   #:h-align
   #:v-align
   #:proportional-gaps
   #:set-layout-alignment
   #:mark-proportional-gaps

   ;; Rendering, damage & hit-testing
   #:render
   #:render-morph
   #:render-world
   #:resize
   #:viewport-bounds
   #:morph-visible-p
   #:point-in-viewport-p
   #:morphs-at
   #:contains-point-p
   #:mark-needs-redraw
   #:clear-needs-redraw
   #:world-needs-redraw-p
   #:record-damage-rect
   #:record-morph-damage
   #:reset-damage-recorder
   #:refresh-world-labels
   #:active-tooltip-morph
   #:morph-has-focus-p

   ;; Events, focus, stepping & text helpers
   #:process-mouse-over
   #:handle-event-mouse-button
   #:accepts-keyboard-focus-p
   #:world-keyboard-focus
   #:morphic-now-ms
   #:invoke-message-send
   #:wants-steps-p
   #:step-time
   #:step
   #:schedule-alarm
   #:cancel-alarm
   #:cancel-all-alarms
   #:remove-alarms-for
   #:register-step
   #:unregister-step
   #:unregister-all-steps
   #:run-alarms
   #:run-steps
   #:advance-world-clock
   #:widget-text
   #:active-text-morph
   #:move-text-cursor
   #:insert-at-cursor
   #:delete-before-cursor
   #:delete-char-at-cursor
   #:clear-text-morph
   #:update-text-drag-selection
   #:finish-text-selection
   #:printable-input-p
   #:backspace-key-p
   #:return-key-p
   #:flush-world-damage-to-window
   #:snapshot-world-png

   ;; Menu classes & helpers
   #:menu-morph
   #:menu-item-morph
   #:title
   #:stays-up
   #:target-morph
   #:menu
   #:is-selected
   #:add-menu-title
   #:add-menu-item
   #:add-menu-line
   #:pop-up-in-world
   #:dismiss-menu
   #:active-menus
   #:update-tooltip-anchor
   #:clear-tooltip-anchor

   ;; Radio buttons
   #:select-radio-button
   #:make-radio-button

   ;; List
   #:pluggable-list-morph
   #:list-getter
   #:index-getter
   #:index-setter
   #:items
   #:selected-index
   #:scroll-y
   #:item-height
   #:selection-color
   #:list-items
   #:list-selected-index
   #:handle-list-key-pressed))
