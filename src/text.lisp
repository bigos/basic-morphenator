(declaim (optimize (speed 1) (safety 3) (debug 3)))
(in-package #:basic-morphenator)

(defparameter *default-font-family* "Ubuntu Mono")
(defparameter *default-font-size* 15)
(defparameter *default-text-color* "black")

(defvar *text-width-caches* (make-hash-table :test #'eq)
  "Maps a text-model-morph to a cache entry (:key KEY :widths VECTOR).")

(defun morph-font-plist (morph)
  "Return MORPH's font plist if present and valid, otherwise NIL."
  (when (and morph (slot-exists-p morph 'font) (slot-boundp morph 'font))
    (let ((f (slot-value morph 'font)))
      (when (listp f) f))))

(defun morph-emphasis (morph)
  "Return MORPH's emphasis keyword if present, otherwise :NORMAL."
  (if (and morph (slot-exists-p morph 'emphasis) (slot-boundp morph 'emphasis))
      (or (slot-value morph 'emphasis) :normal)
      :normal))

(defun emphasis-to-cairo-style (emphasis)
  "Map an emphasis keyword to (VALUES slant weight) for CAIRO:SELECT-FONT-FACE."
  (ecase (or emphasis :normal)
    (:normal      (values :normal  :normal))
    (:bold        (values :normal  :bold))
    (:italic      (values :italic  :normal))
    (:oblique     (values :oblique :normal))
    (:bold-italic (values :italic  :bold))))

(defun resolve-font-spec (morph)
  "Return (VALUES family size slant weight color) for MORPH."
  (let* ((plist (morph-font-plist morph))
         (family (or (getf plist :family) *default-font-family*))
         (size (or (getf plist :size) *default-font-size*))
         (color (or (getf plist :color) *default-text-color*)))
    (multiple-value-bind (slant weight)
        (emphasis-to-cairo-style (morph-emphasis morph))
      (values family size slant weight color))))

(defun font-baseline-y (size)
  "Compute a clean text baseline y-offset from font SIZE."
  (max 1 (round (* size 0.8))))

(defun font-line-height (size &key (pad-y 4))
  "Compute line box height from font SIZE plus vertical padding."
  (+ (max 1 (ceiling (* size 1.2))) (* 2 pad-y)))

(defun text-metrics-cache-key (morph str)
  (declare (ignore morph))
  (cons str (and (active-cairo-context) t)))

(defun invalidate-text-metrics (morph)
  "Clear cached prefix advance widths for MORPH."
  (when (typep morph 'text-model-morph)
    (remhash morph *text-width-caches*))
  morph)

(defun ensure-prefix-widths (morph str)
  (let* ((key (text-metrics-cache-key morph str))
         (entry (gethash morph *text-width-caches*)))
    (if (and entry (equal (getf entry :key) key))
        (getf entry :widths)
        (let* ((len (length str))
               (widths (make-array (1+ len) :initial-element 0.0d0)))
          (loop for i from 1 to len
                do (setf (aref widths i)
                         (float (safe-text-advance-width morph (subseq str 0 i))
                                0.0d0)))
          (setf (gethash morph *text-width-caches*)
                (list :key key :widths widths))
          widths))))

(defun safe-text-advance-width (morph-or-plist str)
  "Measure STR width via cl-cairo2 when actively drawing, otherwise estimate from font size."
  (let* ((s (or str ""))
         (size (nth-value 1 (resolve-font-spec morph-or-plist)))
         (fallback (* (length s) size 0.5d0)))
    (if (zerop (length s))
        0.0d0
        (let ((measured
                (when (active-cairo-context)
                  (render-prepare-to-show-text morph-or-plist)
                  (nth-value 4 (cairo:text-extents s)))))
          (if (and (numberp measured) (plusp measured))
              measured
              fallback)))))

(defun clamp-cursor (morph)
  (let ((len (length (widget-text morph))))
    (setf (cursor-pos morph) (max 0 (min (cursor-pos morph) len)))))

(defun selection-bounds (morph)
  (clamp-cursor morph)
  (let ((anchor (selection-start morph))
        (cur (cursor-pos morph)))
    (if (and anchor (/= anchor cur))
        (values (min anchor cur) (max anchor cur))
        (values nil nil))))

(defun clear-selection (morph)
  (setf (selection-start morph) nil
        (is-selecting morph) nil))

(defun move-text-cursor (morph new-pos shift-p)
  (clamp-cursor morph)
  (if shift-p
      (unless (selection-start morph)
        (setf (selection-start morph) (cursor-pos morph)))
      (clear-selection morph))
  (setf (cursor-pos morph)
        (max 0 (min (length (widget-text morph)) new-pos))))

(defun cursor-index-at-local-x (morph local-x)
  (let* ((txt (widget-text morph))
         (len (length txt))
         (pad 4)
         (target-x (+ (- local-x pad) (scroll-x morph))))
    (if (or (<= target-x 0) (zerop len))
        0
        (let ((widths (ensure-prefix-widths morph txt)))
          (loop for i from 1 to len
                for prev-w = (aref widths (1- i))
                for w = (aref widths i)
                when (< target-x (/ (+ prev-w w) 2.0))
                  return (1- i)
                finally (return len))))))

(defun finish-text-selection (morph)
  (when (typep morph 'text-model-morph)
    (setf (is-selecting morph) nil)
    (when (eql (selection-start morph) (cursor-pos morph))
      (setf (selection-start morph) nil))))

(defun sync-label-extent-and-layout (morph &key (pad-x 4) (min-width 0) height)
  "Resize MORPH's extent to fit its current text while respecting MIN-WIDTH and any
FIXED-WIDTH on its layout-spec, then re-layout its owner if present."
  (when (and morph (typep morph 'label-morph))
    (let* ((txt (or (render-text-for-color morph) ""))
           (text-w (ceiling (safe-text-advance-width morph txt)))
           (spec (and (slot-boundp morph 'layout-spec) (layout-spec morph)))
           (spec-fixed-w (and spec (fixed-width spec)))
           (effective-min-w (max (or min-width 0) (or spec-fixed-w 0)))
           (new-w (max effective-min-w (+ text-w (* 2 pad-x))))
           (ext (ensure-extent morph))
           (new-h (or height
                      (and spec (fixed-height spec))
                      (and (plusp (y ext)) (y ext))
                      20)))
      (setf (x ext) new-w
            (y ext) new-h)
      (when (owner morph)
        (layout-submorphs (owner morph))
        (record-morph-damage (owner morph))))
    morph))

(defun replace-text-range (morph start end replacement new-cursor-pos &key clear-sel-p)
  "Replace text in MORPH over half-open range [START, END) with REPLACEMENT,
set CURSOR-POS to NEW-CURSOR-POS, optionally clear selection, and invalidate metrics."
  (let* ((txt (widget-text morph))
         (len (length txt))
         (s (max 0 (min start len)))
         (e (max s (min end len))))
    (setf (widget-text morph)
          (concatenate 'string (subseq txt 0 s) replacement (subseq txt e)))
    (when clear-sel-p
      (clear-selection morph))
    (setf (cursor-pos morph)
          (max 0 (min new-cursor-pos (length (widget-text morph)))))
    (invalidate-text-metrics morph)))

(defun delete-selection (morph)
  (multiple-value-bind (s e) (selection-bounds morph)
    (when s
      (replace-text-range morph s e "" s :clear-sel-p t)
      t)))

(defun insert-at-cursor (morph str)
  (if (delete-selection morph)
      (let ((pos (cursor-pos morph)))
        (replace-text-range morph pos pos str (+ pos (length str))))
      (progn
        (clamp-cursor morph)
        (let ((pos (cursor-pos morph)))
          (replace-text-range morph pos pos str (+ pos (length str)))))))

(defun delete-before-cursor (morph)
  (unless (delete-selection morph)
    (clamp-cursor morph)
    (let ((pos (cursor-pos morph)))
      (when (> pos 0)
        (replace-text-range morph (1- pos) pos "" (1- pos))))))

(defun delete-char-at-cursor (text-morph)
  (unless (delete-selection text-morph)
    (clamp-cursor text-morph)
    (let* ((pos (cursor-pos text-morph))
           (len (length (widget-text text-morph))))
      (when (< pos len)
        (replace-text-range text-morph pos (1+ pos) "" pos)))))

(defun clear-text-morph (morph)
  "Replace all text in MORPH with the empty string, reset cursor and selection,
  and return MORPH."
  (when (typep morph 'text-model-morph)
    (setf (widget-text morph) "")
    (clear-selection morph)
    (setf (cursor-pos morph) 0))
  morph)

(defun active-cairo-context ()
  "Return the active Cairo context when drawing, or NIL."
  (and (boundp 'cairo:*context*) cairo:*context*))

(defun resolve-font-spec (morph-or-plist)
  "Return (VALUES family size slant weight color) for MORPH-OR-PLIST."
  (let* ((plist (if (and morph-or-plist (listp morph-or-plist))
                    morph-or-plist
                    (morph-font-plist morph-or-plist)))
         (emphasis (if (and morph-or-plist (not (listp morph-or-plist)))
                       (morph-emphasis morph-or-plist)
                       :normal))
         (family (or (getf plist :family) *default-font-family*))
         (size (or (getf plist :size) *default-font-size*))
         (color (or (getf plist :color) *default-text-color*)))
    (multiple-value-bind (slant weight)
        (emphasis-to-cairo-style emphasis)
      (values family size slant weight color))))
