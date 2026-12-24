;;; extents.el --- miscellaneous extent functions not written in C

;; Copyright (C) 1993-4, 1997 Free Software Foundation, Inc.
;; Copyright (C) 2000 Ben Wing.

;; Keywords: internal, dumped

;; This file is part of SXEmacs.

;; SXEmacs is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; SXEmacs is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Synched up with: Not in FSF.

;;; Commentary:

;;; Authorship:

;; Created 1995 Ben Wing.
;; mapcar-extents (and extent-list?) from stig@hackvan.com, c. 1996.

;;; Code:

;; an alternative to map-extents.
(defun mapcar-extents (function &optional predicate buffer-or-string from to
				flags property value)
  "Apply FUNCTION to all extents which overlap a region in BUFFER-OR-STRING.
The region is delimited by FROM and TO.  FUNCTION is called with
one argument, the extent.  A list of the values returned by FUNCTION
is returned.  An optional PREDICATE may be used to further limit the
extents over which FUNCTION is mapped.  The optional arguments FLAGS,
PROPERTY, and VALUE may also be used to control the extents passed to
PREDICATE or FUNCTION.  See also `map-extents'."
  (let (*result*)
    (map-extents (if predicate
		     #'(lambda (ex junk)
			 (and (funcall predicate ex)
			      (setq *result* (cons (funcall function ex)
						   *result*)))
			 nil)
		   #'(lambda (ex junk)
			 (setq *result* (cons (funcall function ex)
					      *result*))
			 nil))
		 buffer-or-string from to nil flags property value)
    (nreverse *result*)))

(defun extent-list (&optional buffer-or-string from to flags property value)
  "Return a list of the extents in BUFFER-OR-STRING.
BUFFER-OR-STRING defaults to the current buffer if omitted.
FROM and TO can be used to limit the range over which extents are
returned; if omitted, all extents in the buffer or string are returned.

More specifically, if a range is specified using FROM and TO, only
extents that overlap the range (i.e. begin or end inside of the range)
are included in the list.  FROM and TO default to the beginning and
end of BUFFER-OR-STRING, respectively.

FLAGS controls how end cases are treated.  For a discussion of this,
and exactly what ``overlap'' means, see `map-extents'.  PROPERTY and VALUE
are also as in `map-extents'.

If you want to map a function over the extents in a buffer or string,
consider using `map-extents' or `mapcar-extents' instead.

See also `extents-at'."
  (mapcar-extents 'identity nil buffer-or-string from to flags property value))

(defun extent-at-event (event &optional property before at-flag)
  "Return the smallest extent under EVENT, if any.
PROPERTY, BEFORE, and AT-FLAG are as in `extent-at'."
  (let* ((win (event-window event))
	 (p (event-point event)))
    (and win p (extent-at p (window-buffer win) property before at-flag))))

(defun extents-at-event (event &optional property before at-flag)
  "Return a list of all extents under EVENT.
PROPERTY, BEFORE, and AT-FLAG are as in `extent-at'."
  (let* ((win (event-window event))
	 (p (event-point event)))
    (and win p (extents-at p (window-buffer win) property before at-flag))))

(defun extent-string (extent)
  "Return the string delimited by the bounds of EXTENT."
  (let ((object (extent-object extent)))
    (if (bufferp object)
	(buffer-substring (extent-start-position extent)
			  (extent-end-position extent)
			  object)
      (substring object
		 (extent-start-position extent)
		 (extent-end-position extent)))))

(defun extent-descendants (extent)
  "Return a list of all descendants of EXTENT, including EXTENT.
This recursively applies `extent-children' to any children of
EXTENT, until no more children can be found."
  (let ((children (extent-children extent)))
    (if children
	(apply 'nconc (mapcar 'extent-descendants children))
      (list extent))))

(defun set-extent-keymap (extent keymap)
  "Set EXTENT's `keymap' property to KEYMAP."
  (set-extent-property extent 'keymap keymap))

(defun extent-keymap (extent)
  "Return EXTENT's `keymap' property."
  (extent-property extent 'keymap))



;; GNU overlays are a distinct subset of extents. Never enumerate text
;; property runs or the editor's selection as overlays.
(defun overlayp (object)
  (and (extentp object) (extent-live-p object)
       (extent-property object 'sxcl-overlay)))

(defun overlay--check (overlay)
  (unless (overlayp overlay)
    (signal 'wrong-type-argument (list 'overlayp overlay)))
  overlay)

(defun overlay-start (overlay)
  (extent-start-position (overlay--check overlay)))

(defun overlay-end (overlay)
  (extent-end-position (overlay--check overlay)))

(defun overlay-buffer (overlay)
  (unless (extent-detached-p (overlay--check overlay))
    (extent-object overlay)))

(defun overlay--position (position buffer)
  "Clamp POSITION to the full text of BUFFER, including hidden text."
  (with-current-buffer buffer
    (save-restriction
      (widen)
      (max (point-min) (min (point-max) position)))))

(defun move-overlay (overlay beg end &optional buffer)
  "Attach OVERLAY to BEG through END, retaining its endpoint behavior."
  (overlay--check overlay)
  (setq buffer (or buffer (overlay-buffer overlay) (current-buffer))
        beg (overlay--position beg buffer)
        end (overlay--position end buffer))
  (when (and (overlay-buffer overlay) (not (eq buffer (overlay-buffer overlay))))
    (detach-extent overlay))
  (set-extent-endpoints overlay (min beg end) (max beg end) buffer)
  overlay)

(defun make-overlay (beg end &optional buffer front-advance rear-advance)
  "Make a non-copying extent whose endpoints track edits in BUFFER."
  (let* ((buffer (or buffer (current-buffer)))
         (beg (overlay--position beg buffer))
         (end (overlay--position end buffer))
         (ov (make-extent (min beg end) (max beg end) buffer)))
    (set-extent-property ov 'sxcl-overlay t)
    (set-extent-property ov 'detachable nil)
    (set-extent-property ov 'start-open (and front-advance t))
    (set-extent-property ov 'end-open (not rear-advance))
    ov))

(defun delete-overlay (overlay)
  "Detach OVERLAY.  Its properties survive for a future move."
  (when (overlay-buffer overlay) (detach-extent overlay))
  nil)

(defun overlay-properties (overlay)
  "Return a fresh plist containing only the client's properties."
  (copy-sequence (extent-property (overlay--check overlay) 'sxcl-overlay-plist)))

(defun overlay-get (overlay name)
  (let* ((props (extent-property (overlay--check overlay) 'sxcl-overlay-plist))
         (category (plist-get props 'category)))
    (if (and category (not (plist-member props name)))
        (get category name)
      (plist-get props name))))

(defun overlay-put (overlay name value)
  "Set NAME on OVERLAY and forward display properties to redisplay."
  (let ((props (extent-property (overlay--check overlay) 'sxcl-overlay-plist)))
    (cond ((eq name 'category)
           ;; The native display engine reads extent properties directly.
           ;; Keep inherited values out of the explicit overlay plist.
           (let ((old (plist-get props 'category)))
             (dolist (key '(face invisible mouse-face priority keymap help-echo read-only))
               (unless (plist-member props key)
                 (let ((before (and old (get old key))) (after (and value (get value key))))
                   (unless (equal before after)
                     (set-extent-property overlay key (or after (and (eq key 'priority) 0)))))))))
          ((eq name 'evaporate)
           (set-extent-property overlay 'detachable (and value t))
           (when (and value (overlay-buffer overlay)
                      (= (overlay-start overlay) (overlay-end overlay)))
             (delete-overlay overlay)))
          ((memq name '(face invisible mouse-face priority keymap help-echo read-only))
           (set-extent-property overlay name value)))
    (set-extent-property overlay 'sxcl-overlay-plist (plist-put props name value))
    value))

(defun overlays-in (beg end)
  "Return GNU overlays overlapping BEG through END in the current buffer."
  (let (found)
    ;; Extent openness governs insertion, not GNU range membership.
    (dolist (ov (extent-list nil beg end '(all-extents-closed end-closed) 'sxcl-overlay))
      (let ((a (overlay-start ov)) (b (overlay-end ov)))
        (when (if (= a b)
                  (and (>= a beg) (or (< a end) (= beg end) (= end (point-max))))
                (and (< a end) (> b beg)))
          (push ov found))))
    found))

(defun get-pos-property (position prop &optional object)
  "Return PROP inherited by an insertion at POSITION in OBJECT."
  (let* ((source (if (windowp object) (window-buffer object) object))
         (string (stringp source))
         (begin (if string 0 (with-current-buffer (or source (current-buffer)) (point-min))))
         (end (if string (length source)
                (with-current-buffer (or source (current-buffer)) (point-max))))
         best value)
    (unless string
      (dolist (ov (extent-list source position position
                               '(all-extents-closed end-closed) 'sxcl-overlay))
        (let ((priority (or (overlay-get ov 'priority) 0)))
          (when (and (or (not best) (> priority best))
                     (or (not (extent-property ov 'start-open)) (< (overlay-start ov) position))
                     (or (not (extent-property ov 'end-open)) (> (overlay-end ov) position))
                     (or (null (overlay-get ov 'window)) (eq (overlay-get ov 'window) object))
                     (overlay-get ov prop))
            (setq best priority value (overlay-get ov prop))))))
    (or value
        (and (> position begin)
             (let ((skip (get-text-property (1- position) 'rear-nonsticky source)))
               (unless (or (eq skip t) (and (listp skip) (memq prop skip)))
                 (get-text-property (1- position) prop source))))
        (and (< position end)
             (let ((front (get-text-property position 'front-sticky source)))
               (when (or (eq front t) (and (listp front) (memq prop front)))
                 (get-text-property position prop source)))))))

(defun get-char-property-and-overlay (position prop &optional object)
  "Return (VALUE . OVERLAY) for PROP at POSITION in OBJECT."
  (let* ((source (if (windowp object) (window-buffer object) object))
         (extent (extent-at position source prop)))
    (cons (get-char-property position prop source)
          (and (overlayp extent) extent))))

(defun next-single-char-property-change (position prop &optional object limit)
  "Find the next change in PROP, including overlay properties."
  (next-single-property-change position prop object
    (or limit (if (stringp object) (length object)
                (with-current-buffer (or object (current-buffer)) (point-max))))))

(defun previous-single-char-property-change (position prop &optional object limit)
  "Find the preceding change in PROP, including overlay properties."
  (previous-single-property-change position prop object
    (or limit (if (stringp object) 0
                (with-current-buffer (or object (current-buffer)) (point-min))))))

(defvar inhibit-field-text-motion nil
  "When non-nil, ignore field boundaries during constrained motion.")

(defun field-at-pos (&optional pos)
  "Return the field at POS, accounting for property stickiness at edges."
  (setq pos (or pos (point)))
  (cond ((= pos (point-min)) (get-char-property pos 'field))
        ((= pos (point-max)) (get-char-property (1- pos) 'field))
        (t (let ((left (get-char-property (1- pos) 'field))
                 (right (get-char-property pos 'field)))
             (if (or (eq left right) (eq right 'boundary)) left
               (get-pos-property pos 'field))))))

(defun field-beginning (&optional pos escape-from-edge limit)
  "Return the left edge of the field at POS, stopping at LIMIT.
With ESCAPE-FROM-EDGE include the neighboring field at a boundary."
  (setq pos (or pos (point)) limit (or limit (point-min)))
  (let ((left (and (> pos limit) (get-char-property (1- pos) 'field))))
    (when (and escape-from-edge (eq left 'boundary))
      (setq pos (previous-single-char-property-change pos 'field nil limit)))
    (if (and (> pos limit) (or escape-from-edge (eq left (field-at-pos pos))))
        (previous-single-char-property-change pos 'field nil limit)
      pos)))

(defun field-end (&optional pos escape-from-edge limit)
  "Return the right edge of the field at POS, stopping at LIMIT.
With ESCAPE-FROM-EDGE include the neighboring field at a boundary."
  (setq pos (or pos (point)) limit (or limit (point-max)))
  (let ((right (and (< pos limit) (get-char-property pos 'field))))
    (when (and escape-from-edge (eq right 'boundary))
      (setq pos (next-single-char-property-change pos 'field nil limit)))
    (if (and (< pos limit) (or escape-from-edge (eq right 'boundary)
                               (eq right (field-at-pos pos))))
        (next-single-char-property-change pos 'field nil limit)
      pos)))

(defun field-string (&optional pos)
  "Return the field containing POS, including text properties."
  (buffer-substring (field-beginning pos) (field-end pos)))

(defun field-string-no-properties (&optional pos)
  "Return the field containing POS without text properties."
  (buffer-substring-no-properties (field-beginning pos) (field-end pos)))

(defun delete-field (&optional pos)
  "Delete the field at POS."
  (delete-region (field-beginning pos) (field-end pos)))

(defun constrain-to-field (new old &optional escape-from-edge only-in-line inhibit-capture-property)
  "Constrain NEW to the field at OLD.  If NEW is nil, adjust point.
ESCAPE-FROM-EDGE allows moving into either neighboring field.
ONLY-IN-LINE prevents a constraint from changing the destination line.
Ignore fields if OLD inherits INHIBIT-CAPTURE-PROPERTY."
  (let* ((target (or new (point)))
         (edge (cond ((or inhibit-field-text-motion (= target old)
                          (and inhibit-capture-property
                               (get-pos-property old inhibit-capture-property))) target)
                     ((< target old) (field-beginning old escape-from-edge target))
                     (t (field-end old escape-from-edge target)))))
    (when (and only-in-line (/= target edge)
               (save-excursion
                 (goto-char (min target edge))
                 (search-forward "\n" (max target edge) t)))
      (setq edge target))
    (unless new (goto-char edge))
    edge))

(defun overlays-at (pos &optional sorted)
  "Return overlays covering POS. Sort numeric priorities highest first if SORTED."
  (let (found)
    (dolist (ov (extent-list nil pos pos '(all-extents-closed end-closed) 'sxcl-overlay))
      (when (and (<= (overlay-start ov) pos) (< pos (overlay-end ov)))
        (push ov found)))
    (if sorted
        (sort found (lambda (a b)
                      (> (or (overlay-get a 'priority) 0)
                         (or (overlay-get b 'priority) 0))))
      found)))

(defun remove-overlays (&optional beg end name val)
  "Remove matching portions of overlays, retaining both outside pieces."
  (setq beg (or beg (point-min)) end (or end (point-max)))
  (dolist (ov (overlays-in beg end))
    (when (or (null name) (eq val (overlay-get ov name)))
      (let ((a (overlay-start ov)) (b (overlay-end ov)))
        (cond ((< a beg)
               (when (> b end)
                 (let ((right (make-overlay end b nil (extent-property ov 'start-open)
                                            (not (extent-property ov 'end-open))))
                       (properties (overlay-properties ov)))
                   (while properties
                     (overlay-put right (car properties) (cadr properties))
                     (setq properties (cddr properties)))))
               (move-overlay ov a beg))
              ((> b end) (move-overlay ov end b))
              (t (delete-overlay ov)))))))

;;; extents.el ends here
