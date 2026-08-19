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

(defvar magit-review--decorating nil
  "Non-nil while `magit-review--decorate' runs, to prevent re-entry.")

(defvar-local magit-review--decorated-width nil
  "The fill width used by the last decoration pass.")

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
  "Re-apply all review overlays in the current buffer.
This is a pure redraw; reconciling the session with the diff
happens in `magit-review--refresh'."
  (unless magit-review--decorating
    (let ((magit-review--decorating t)
          (magit-review--file-sections-cache (magit-review--file-sections)))
      (magit-review--clear)
      (when-let ((session magit-review--session))
        (setq magit-review--decorated-width (magit-review--fill-width))
        (magit-review--decorate-summary session)
        (dolist (file-section (magit-review--file-sections))
          (magit-review--decorate-file session file-section))
        (magit-review--decorate-comments session)))))

(defun magit-review--window-change ()
  "Re-wrap the comment cards when the window width changed."
  (when (and (bound-and-true-p magit-review-mode)
             magit-review--session
             (not (eql (magit-review--fill-width)
                       magit-review--decorated-width)))
    (magit-review--decorate)))

(defun magit-review--decorate-summary (session)
  "Show SESSION's review summary above the first file section."
  (when-let* ((notes (magit-review-session-notes session))
              (first-file (car (magit-review--file-sections))))
    (unless (string-empty-p notes)
      (let ((overlay (make-overlay (oref first-file start)
                                   (oref first-file start)))
            (block (concat
                    (magit-review--card
                     'magit-review-heading-annotation
                     (magit-review--card-header "summary" nil nil nil)
                     notes)
                    "\n")))
        (overlay-put overlay 'magit-review t)
        (overlay-put overlay 'magit-review-summary t)
        (overlay-put overlay 'priority 6)
        (overlay-put overlay 'before-string block)))))

;;; Worktree session sync
;;
;; When reviewed uncommitted changes get committed, the worktree
;; diff no longer contains them.  Instead of showing outdated
;; comments, move the ones whose change landed in HEAD to that
;; commit's session, and discard the ones whose change is gone.

(defun magit-review--commit-session (toplevel oid)
  "Return the session for commit OID in TOPLEVEL, creating it if needed."
  (magit-review-session-get-or-create toplevel (list :kind 'revision :rev oid)))

(defun magit-review--commit-membership-fn (rev)
  "Return a predicate telling whether a comment's change is in REV.
The predicate runs git once for the commit's file list and once
per distinct file, no matter how many comments it is asked about."
  (let ((files (magit-git-items "diff-tree" "--no-commit-id"
                                "--name-only" "-z" "-r" rev))
        (shown (make-hash-table :test #'equal)))
    (lambda (comment)
      (when-let* ((file (magit-review-comment-file comment)))
        (if (eq (magit-review-comment-level comment) 'file)
            (and (member file files) t)
          (when-let* ((expected (car (magit-review-comment-line-contents
                                      comment))))
            (let ((content (or (gethash file shown)
                               (puthash file
                                        (with-temp-buffer
                                          (magit-git-insert
                                           "show" "--format=" rev "--" file)
                                          (buffer-string))
                                        shown))))
              (and (string-search (concat "\n" expected "\n") content)
                   t))))))))

(defun magit-review--sync-worktree-session ()
  "Reconcile a worktree session with the current diff.
Move comments whose change was committed into the session of
HEAD, and discard comments whose change no longer exists.  Delete
the worktree session when everything moved away."
  (let ((session magit-review--session))
    (when (and session
               (eq (plist-get (magit-review-session-spec session) :kind)
                   'worktree))
      (when-let* ((unresolved
                   (cl-remove-if (lambda (comment)
                                   (or (eq (magit-review-comment-level comment)
                                           'review)
                                       (magit-review-locate-comment comment)))
                                 (magit-review-session-comments session)))
                  (toplevel (magit-toplevel))
                  (oid (magit-rev-verify "HEAD")))
        (let* ((move (cl-remove-if-not
                      (magit-review--commit-membership-fn oid)
                      unresolved))
               (drop (cl-set-difference unresolved move))
               (target nil))
          (when move
            (setq target (magit-review--commit-session toplevel oid))
            (setf (magit-review-session-comments target)
                  (nconc (magit-review-session-comments target)
                         (copy-sequence move)))
            (dolist (comment move)
              (let ((file (magit-review-comment-file comment)))
                (when-let* ((entry (magit-review-session-file-entry
                                    session file)))
                  (unless (magit-review-session-file-entry target file)
                    (puthash file entry
                             (magit-review-session-files target)))))))
          (setf (magit-review-session-comments session)
                (cl-set-difference (magit-review-session-comments session)
                                   unresolved))
          (if (and move (null (magit-review-session-comments session)))
              (progn
                (when-let* ((notes (magit-review-session-notes session)))
                  (setf (magit-review-session-notes target)
                        (if (magit-review-session-notes target)
                            (concat (magit-review-session-notes target)
                                    "\n\n" notes)
                          notes)))
                (magit-review-session-delete session)
                (setq magit-review--session nil))
            (magit-review--touch session))
          (when target
            (magit-review--touch target)
            (magit-review-session-save target))
          (message "magit-review: %s"
                   (string-join
                    (delq nil
                          (list (and move
                                     (format "moved %d %s to %s"
                                             (length move)
                                             (ngettext "comment" "comments"
                                                       (length move))
                                             (magit-rev-abbrev oid)))
                                (and drop
                                     (format "discarded %d stale %s"
                                             (length drop)
                                             (ngettext "comment" "comments"
                                                       (length drop))))))
                    ", ")))))))

;;; Comment cards
;;
;; A comment renders as a card: every line starts with a colored
;; accent bar and ends with a stretch glyph that paints the
;; background band to the window edge.  The band comes from the
;; stretch glyphs, not from :extend, so it also covers the last
;; line of the block reliably.  The body is hard-wrapped at render
;; time because overlay-string lines truncate under `truncate-lines'.

(defun magit-review--fill-width ()
  "Return the width at which comment bodies are wrapped."
  (let ((window (get-buffer-window nil t)))
    (max 40 (min (- (if window (window-body-width window) fill-column) 6)
                 fill-column))))

(defun magit-review--wrap (text width)
  "Wrap the long lines of TEXT at WIDTH.
Keep intentional short lines and blank lines unchanged."
  (mapconcat (lambda (line)
               (if (> (length line) width)
                   (string-fill line width)
                 line))
             (split-string text "\n")
             "\n"))

(defun magit-review--card-line (accent-face content)
  "Return one card line with an ACCENT-FACE bar and CONTENT."
  (let ((line (concat
               (propertize (if (char-displayable-p ?▎) "▎ " "| ")
                           'face accent-face)
               content
               (propertize " " 'display '(space :align-to (- right 1))))))
    (add-face-text-property 0 (length line) 'magit-review-comment 'append line)
    line))

(defun magit-review--card (accent-face header body)
  "Return a full card with ACCENT-FACE, a HEADER line, and BODY text."
  (mapconcat (lambda (content)
               (magit-review--card-line accent-face content))
             (cons header
                   (split-string
                    (magit-review--wrap body
                                        (or magit-review--decorated-width
                                            (magit-review--fill-width)))
                    "\n"))
             "\n"))

(defun magit-review--card-header (label label-face author date)
  "Return the header content of a card.
LABEL is badged in LABEL-FACE when non-empty; AUTHOR and DATE
follow in the forge header style."
  (concat
   (unless (string-empty-p label)
     (concat (propertize (concat " " (upcase label) " ")
                         'face (if label-face
                                   (list label-face 'magit-review-badge)
                                 'magit-review-badge))
             "  "))
   (when author
     (propertize author 'face 'magit-review-author))
   (when date
     (propertize (concat (if author " · " "") date)
                 'face 'magit-review-date))))

(defun magit-review--age (timestamp)
  "Return TIMESTAMP as a relative age like \"3 days ago\"."
  (condition-case nil
      (apply #'format "%s %s ago"
             (magit--age (float-time (date-to-time timestamp))))
    (error (if (and timestamp (>= (length timestamp) 10))
               (substring timestamp 0 10)
             ""))))

(defun magit-review--decorate-file (session file-section)
  "Annotate the headings of FILE-SECTION with SESSION data."
  (let* ((path (oref file-section value))
         (entry (magit-review-session-file-entry session path))
         (count (length (magit-review-session-file-comments session path))))
    (when (or entry (> count 0))
      (let* ((washed (and entry (not (oref file-section washer))))
             (hunks (and washed (magit-review--hunk-sections file-section)))
             (hunk-hashes (mapcar #'magit-review-hunk-hash hunks))
             (viewed (and entry (magit-review-file-entry-viewed entry)))
             (current-hash (and viewed washed
                                (magit-review-file-hash file-section
                                                        hunk-hashes)))
             (stale (and viewed current-hash
                         (not (equal current-hash
                                     (magit-review-file-entry-hash entry)))))
             (parts (delq nil
                          (list (and (> count 0)
                                     (format "%d %s" count
                                             (ngettext "comment" "comments"
                                                       count)))
                                (cond ((and viewed stale) "viewed (stale)")
                                      (viewed "viewed"))))))
        (when parts
          (magit-review--heading-annotation
           file-section
           (format "  [%s]" (string-join parts " · "))))
        (cl-mapc (lambda (hunk hash)
                   (when (member hash
                                 (magit-review-file-entry-viewed-hunks entry))
                     (magit-review--heading-annotation hunk "  ✓ viewed")))
                 hunks hunk-hashes)))))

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
                 (concat (propertize "\n" 'cursor t 'line-height 1.15)
                         (mapconcat (lambda (item)
                                      (magit-review--format-comment
                                       (car item) (cdr item)))
                                    items "\n")))
    (if (display-graphic-p)
        (overlay-put overlay 'before-string
                     (propertize "!" 'display
                                 `(left-fringe magit-review-fringe-bitmap
                                               ,(magit-review-type-face
                                                 (magit-review-comment-type
                                                  (caar items))))))
      (overlay-put overlay 'face 'magit-review-commented-line))
    overlay))

(defun magit-review--format-comment (comment state)
  "Return the display card for COMMENT with location STATE."
  (let* ((type (magit-review-comment-type comment))
         (label (magit-review-type-label type))
         (face (magit-review-type-face type))
         (date (concat (magit-review--age
                        (magit-review-comment-created-at comment))
                       (pcase state
                         ('moved " (moved)")
                         ('file " (file)"))))
         (accent-face (if (string-empty-p label)
                          'magit-review-heading-annotation
                        face)))
    (magit-review--card
     accent-face
     (magit-review--card-header label face
                                (or (magit-review-comment-author comment) "?")
                                date)
     (magit-review-comment-content comment))))

;;; Lifecycle

(defun magit-review--refresh (&rest _)
  "Reconcile the session and re-apply review overlays.
Runs after Magit rebuilt this buffer and after a section was
washed lazily."
  (when (and (bound-and-true-p magit-review-mode)
             magit-review--session
             (magit-review--buffer-supported-p))
    (let ((magit-review--file-sections-cache (magit-review--file-sections)))
      (magit-review--sync-worktree-session)
      (magit-review--decorate))))

(add-hook 'magit-refresh-buffer-hook #'magit-review--refresh)

(advice-add 'magit-section--opportunistic-wash :after #'magit-review--refresh)

;;; Motion over comment blocks
;;
;; A multi-line `after-string' adds screen rows that all map to one
;; buffer position, so a down-motion command needs one press per row
;; to cross a comment block, and point appears stuck.  Detect that
;; case after the command and finish the crossing.  Upward motion
;; crosses the block in one step already, so it needs no help.

(defvar-local magit-review--pre-command-line nil)

(defcustom magit-review-down-commands
  '(next-line evil-next-line evil-next-visual-line)
  "Down-motion commands that can get stuck on a comment block."
  :group 'magit-review
  :type '(repeat function))

(defun magit-review--pre-command ()
  "Record the current line before a down-motion command."
  (setq magit-review--pre-command-line
        (and (memq this-command magit-review-down-commands)
             (line-beginning-position))))

(defun magit-review--post-command ()
  "Cross a comment block when a down-motion command got stuck on it."
  (when (and magit-review--pre-command-line
             (memq this-command magit-review-down-commands)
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
