;;; magit-review-render.el --- Render review data in diff buffers  -*- lexical-binding: t -*-

;; This file is part of magit-review.

;;; Commentary:

;; Display comments and viewed state in Magit diff buffers with
;; overlays, and keep the display alive across Magit refreshes.
;; Magit erases and rebuilds the buffer on every refresh, so this
;; file re-applies all overlays from `magit-refresh-buffer-hook'.

;;; Code:

(require 'magit-review-core)
(require 'magit-review-anchor)

(defvar-local magit-review--session nil
  "The review session attached to this diff buffer, or nil.")

(defvar magit-review--decorating nil
  "Non-nil while `magit-review--decorate' runs, to prevent re-entry.")

(when (fboundp 'define-fringe-bitmap)
  (ignore-errors
    (define-fringe-bitmap 'magit-review-fringe-bitmap
      [#b00000000
       #b00111100
       #b01111110
       #b01111110
       #b01111110
       #b00111100
       #b00011000
       #b00110000])))

;;; Decoration

(defun magit-review--clear ()
  "Delete all magit-review overlays in the current buffer."
  (dolist (overlay (overlays-in (point-min) (point-max)))
    (when (overlay-get overlay 'magit-review)
      (delete-overlay overlay))))

(defun magit-review--decorate ()
  "Re-apply all review overlays in the current buffer."
  (unless magit-review--decorating
    (let ((magit-review--decorating t))
      (magit-review--clear)
      (when-let ((session magit-review--session))
        (magit-review--decorate-summary session)
        (dolist (file-section (magit-review--file-sections))
          (magit-review--decorate-file session file-section))
        (magit-review--decorate-comments session)))))

(defun magit-review--decorate-summary (session)
  "Show SESSION's review summary above the first file section."
  (when-let* ((notes (magit-review-session-notes session))
              (first-file (car (magit-review--file-sections))))
    (unless (string-empty-p notes)
      (let ((overlay (make-overlay (oref first-file start)
                                   (oref first-file start)))
            (block (concat "    ┌─ review summary\n"
                           (mapconcat (lambda (line) (concat "    │ " line))
                                      (split-string notes "\n")
                                      "\n")
                           "\n    └─\n")))
        (add-face-text-property 0 (length block)
                                'magit-review-comment 'append block)
        (overlay-put overlay 'magit-review t)
        (overlay-put overlay 'magit-review-summary t)
        (overlay-put overlay 'priority 6)
        (overlay-put overlay 'before-string block)))))

(defun magit-review--decorate-file (session file-section)
  "Annotate the headings of FILE-SECTION with SESSION data."
  (let* ((path (oref file-section value))
         (entry (magit-review-session-file-entry session path))
         (count (length (magit-review-session-file-comments session path))))
    (when (or entry (> count 0))
      (let* ((viewed (and entry (magit-review-file-entry-viewed entry)))
             (current-hash (and viewed (magit-review-file-hash file-section)))
             (stale (and viewed current-hash
                         (not (equal current-hash
                                     (magit-review-file-entry-hash entry)))))
             (parts (delq nil
                          (list (and (> count 0)
                                     (format "%d comment%s" count
                                             (if (= count 1) "" "s")))
                                (cond ((and viewed stale) "viewed (stale)")
                                      (viewed "viewed"))))))
        (when parts
          (magit-review--heading-annotation
           file-section
           (format "  [%s]" (string-join parts " · ")))))
      (when (and entry (not (oref file-section washer)))
        (dolist (hunk (magit-review--hunk-sections file-section))
          (when (member (magit-review-hunk-hash hunk)
                        (magit-review-file-entry-viewed-hunks entry))
            (magit-review--heading-annotation hunk "  ✓ viewed")))))))

(defun magit-review--heading-annotation (section text)
  "Append TEXT to the heading line of SECTION as an overlay."
  (save-excursion
    (goto-char (oref section start))
    (let ((overlay (make-overlay (line-end-position) (line-end-position)
                                 nil t nil)))
      (overlay-put overlay 'magit-review t)
      (overlay-put overlay 'priority 4)
      (overlay-put overlay 'after-string
                   (propertize text 'face 'magit-review-heading-annotation))
      overlay)))

(defun magit-review--decorate-comments (session)
  "Insert comment block overlays for all locatable comments in SESSION."
  (let ((groups (make-hash-table :test #'equal))
        (order nil))
    (dolist (comment (magit-review-session-comments session))
      (unless (eq (magit-review-comment-level comment) 'review)
        (when-let ((location (magit-review-locate-comment comment)))
          (let ((key (cons (plist-get location :beg)
                           (plist-get location :end))))
            (unless (gethash key groups)
              (push key order))
            (push (cons comment (plist-get location :state))
                  (gethash key groups))))))
    (dolist (key (nreverse order))
      (magit-review--comment-overlay (car key) (cdr key)
                                     (nreverse (gethash key groups))))))

(defun magit-review--comment-overlay (beg end items)
  "Create the comment overlay from BEG to END for ITEMS.
ITEMS is a list of (COMMENT . STATE) conses."
  (let ((overlay (make-overlay beg end nil t nil)))
    (overlay-put overlay 'magit-review t)
    (overlay-put overlay 'magit-review-comments (mapcar #'car items))
    (overlay-put overlay 'evaporate t)
    (overlay-put overlay 'priority 5)
    (overlay-put overlay 'after-string
                 (concat "\n"
                         (mapconcat (lambda (item)
                                      (magit-review--format-comment
                                       (car item) (cdr item)))
                                    items "\n")))
    (if (display-graphic-p)
        (overlay-put overlay 'before-string
                     (propertize "!" 'display
                                 `(left-fringe magit-review-fringe-bitmap
                                               ,(nth 3 (magit-review-type-spec
                                                        (magit-review-comment-type
                                                         (caar items)))))))
      (overlay-put overlay 'face 'magit-review-commented-line))
    overlay))

(defun magit-review--format-comment (comment state)
  "Return the display block for COMMENT with location STATE."
  (let* ((spec (magit-review-type-spec (magit-review-comment-type comment)))
         (label (nth 1 spec))
         (face (nth 3 spec))
         (created (magit-review-comment-created-at comment))
         (date (if (and created (>= (length created) 10))
                   (substring created 0 10)
                 ""))
         (header (concat "    ┌─ "
                         (unless (string-empty-p label)
                           (concat (propertize label 'face face) " · "))
                         (or (magit-review-comment-author comment) "?")
                         " · " date
                         (and (eq state 'moved) " (moved)")
                         (and (eq state 'file) " (file)")))
         (body (mapconcat (lambda (line) (concat "    │ " line))
                          (split-string (magit-review-comment-content comment)
                                        "\n")
                          "\n"))
         (block (concat header "\n" body "\n    └─")))
    (add-face-text-property 0 (length block) 'magit-review-comment 'append block)
    block))

;;; Lifecycle

(defun magit-review--refresh-hook ()
  "Re-apply review overlays after Magit rebuilt this buffer."
  (when (and (bound-and-true-p magit-review-mode)
             magit-review--session
             (derived-mode-p 'magit-diff-mode))
    (magit-review--decorate)))

(add-hook 'magit-refresh-buffer-hook #'magit-review--refresh-hook)

(defun magit-review--after-wash (&rest _)
  "Re-apply review overlays after a section was washed lazily."
  (when (and (bound-and-true-p magit-review-mode)
             magit-review--session
             (derived-mode-p 'magit-diff-mode))
    (magit-review--decorate)))

(advice-add 'magit-section--opportunistic-wash :after #'magit-review--after-wash)

;;; Motion over comment blocks
;;
;; A multi-line `after-string' adds screen rows that all map to one
;; buffer position, so a down-motion command needs one press per row
;; to cross a comment block, and point appears stuck.  Detect that
;; case after the command and finish the crossing.  Upward motion
;; crosses the block in one step already, so it needs no help.

(defvar-local magit-review--pre-command-line nil)

(defconst magit-review--down-commands
  '(next-line evil-next-line evil-next-visual-line)
  "Down-motion commands that can get stuck on a comment block.")

(defun magit-review--pre-command ()
  "Record the current line before a down-motion command."
  (setq magit-review--pre-command-line
        (and (memq this-command magit-review--down-commands)
             (line-beginning-position))))

(defun magit-review--post-command ()
  "Cross a comment block when a down-motion command got stuck on it."
  (when (and magit-review--pre-command-line
             (memq this-command magit-review--down-commands)
             (eq (line-beginning-position) magit-review--pre-command-line)
             (not (eobp))
             (magit-review--comment-block-end-p (line-end-position)))
    (forward-line 1))
  (setq magit-review--pre-command-line nil))

(defun magit-review--comment-block-end-p (pos)
  "Return non-nil if a review comment block ends at POS."
  (cl-some (lambda (overlay)
             (and (overlay-get overlay 'magit-review-comments)
                  (overlay-get overlay 'after-string)
                  (= (overlay-end overlay) pos)))
           (overlays-in (line-beginning-position)
                        (min (1+ pos) (point-max)))))

;;; Navigation

(defun magit-review--comment-overlays ()
  "Return all comment overlays in the buffer, sorted by position."
  (sort (cl-remove-if-not (lambda (overlay)
                            (overlay-get overlay 'magit-review-comments))
                          (overlays-in (point-min) (point-max)))
        (lambda (a b) (< (overlay-start a) (overlay-start b)))))

(defun magit-review--comments-at-point ()
  "Return the comments anchored on the current line."
  (let (result)
    (dolist (overlay (overlays-in (line-beginning-position)
                                  (line-end-position)))
      (when-let ((comments (overlay-get overlay 'magit-review-comments)))
        (setq result (append result comments))))
    result))

(defun magit-review-next-comment ()
  "Move point to the next comment in the buffer."
  (interactive)
  (let* ((overlays (magit-review--comment-overlays))
         (next (cl-find-if (lambda (overlay)
                             (> (overlay-start overlay) (point)))
                           overlays)))
    (cond (next (goto-char (overlay-start next)))
          (overlays (goto-char (overlay-start (car overlays)))
                    (message "Wrapped to first comment"))
          (t (message "No comments in this buffer")))))

(defun magit-review-previous-comment ()
  "Move point to the previous comment in the buffer."
  (interactive)
  (let* ((overlays (magit-review--comment-overlays))
         (previous (cl-find-if (lambda (overlay)
                                 (< (overlay-start overlay)
                                    (line-beginning-position)))
                               (reverse overlays))))
    (cond (previous (goto-char (overlay-start previous)))
          (overlays (goto-char (overlay-start (car (last overlays))))
                    (message "Wrapped to last comment"))
          (t (message "No comments in this buffer")))))

(provide 'magit-review-render)
;;; magit-review-render.el ends here
