(declaim (optimize (speed 1) (safety 3) (debug 3)))

(in-package #:basic-morphenator)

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

;;; =============== add morph ==================================================
(defmethod add-morph ((morph morph) (submorph morph))
  ;; 1. Cycle: submorph is morph, or an ancestor of morph.
  (when (morph-ancestor-p morph submorph)
    (error "Cannot add ~S to ~S: would create a cycle." submorph morph))

  ;; 2. Duplicate: already a direct child of morph.
  (when (member submorph (submorphs morph) :test #'eq)
    (error "~S is already a submorph of ~S." submorph morph))

  ;; 3. Detach from old owner (remember it for re-layout).
  (let ((old-owner (owner submorph)))
    (when old-owner
      (setf (submorphs old-owner)
            (remove submorph (submorphs old-owner) :test #'eq))
      (setf (owner submorph) nil))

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
        (progn
          (note-deferred-layout morph)
          (when old-owner
            (note-deferred-layout old-owner)))
        (progn
          (layout-submorphs morph)
          (record-morph-damage morph)
          (when old-owner
            (layout-submorphs old-owner)
            (record-morph-damage old-owner)))))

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
  (let ((a (
