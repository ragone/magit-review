;;; magit-review.el --- Code review layer for Magit diffs  -*- lexical-binding: t -*-

;; Author: Alexander Ragone
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1") (magit "4.0") (transient "0.7") (compat "30"))
;; Keywords: git, tools, vc
;; Homepage: https://github.com/ragone/magit-review

;; SPDX-License-Identifier: MIT

;;; Commentary:

;; magit-review adds a code review layer to Magit diff buffers:
;;
;; - Line, range, file, and review-level comments with types.
;; - Per-file and per-hunk viewed tracking with staleness detection.
;; - Persistent sessions keyed by repository and diff identity.
;; - Markdown export to the kill-ring, structured for AI agents.
;;
;; Press ' in any Magit diff or revision buffer to open the review
;; transient.  The first comment starts a session; sessions resume
;; automatically when you open the same diff again.
;;
;; Note: the ' binding shadows `forge-dispatch' in diff and revision
;; buffers only; forge keeps its N binding there.  Customize
;; `magit-review-dispatch-key' to change or remove the binding.

;;; Code:

(require 'cl-lib)
(require 'magit)
(require 'transient)

(require 'magit-review-core)
(require 'magit-review-anchor)
(require 'magit-review-render)
(require 'magit-review-export)

(defcustom magit-review-dispatch-key "'"
  "Key bound to `magit-review-dispatch' in `magit-diff-mode-map'.
Set to nil to not bind a key.  Takes effect at load time."
  :group 'magit-review
  :type '(choice (const :tag "None" nil) key))

;;; Session plumbing

(defun magit-review--session-for-buffer (&optional create)
  "Return the session for the current diff buffer.
When CREATE is non-nil, create a missing session."
  (let* ((toplevel (or (magit-toplevel)
                       (user-error "Not inside a Git repository")))
         (spec (or (magit-review--diff-spec)
                   (user-error "Not a Magit diff buffer")))
         (key (magit-review--session-key toplevel spec))
         (session (magit-review-session-load key)))
    (cond
     (session
      (let ((oids (and (boundp 'magit-buffer-diff-range-oids)
                       magit-buffer-diff-range-oids)))
        (when (and oids
                   (not (equal oids (magit-review-session-range-oids session))))
          (setf (magit-review-session-range-oids session) oids)
          (magit-review--touch session)))
      session)
     (create
      (let ((session (magit-review-session-create
                      :key key
                      :repo (abbreviate-file-name toplevel)
                      :spec spec
                      :range-oids (and (boundp 'magit-buffer-diff-range-oids)
                                       magit-buffer-diff-range-oids)
                      :files (make-hash-table :test #'equal)
                      :comments nil
                      :created-at (magit-review--timestamp)
                      :updated-at (magit-review--timestamp))))
        (puthash key session magit-review--sessions)
        session)))))

;;;###autoload
(define-minor-mode magit-review-mode
  "Review the diff in this buffer with persistent comments."
  :lighter " Review"
  (cond
   (magit-review-mode
    (unless (magit-review--buffer-supported-p)
      (setq magit-review-mode nil)
      (user-error "This mode only works in Magit diff and status buffers"))
    (unless magit-review--session
      (setq magit-review--session (magit-review--session-for-buffer t)))
    (add-hook 'kill-buffer-hook #'magit-review--flush-saves nil t)
    (add-hook 'pre-command-hook #'magit-review--pre-command nil t)
    (add-hook 'post-command-hook #'magit-review--post-command nil t)
    (add-hook 'window-configuration-change-hook
              #'magit-review--window-change nil t)
    (magit-review--decorate))
   (t
    (remove-hook 'pre-command-hook #'magit-review--pre-command t)
    (remove-hook 'post-command-hook #'magit-review--post-command t)
    (remove-hook 'window-configuration-change-hook
                 #'magit-review--window-change t)
    (magit-review--flush-saves)
    (magit-review--clear)
    (setq magit-review--session nil))))

(defun magit-review--ensure ()
  "Return the session for this buffer, starting a review if needed."
  (unless (magit-review--buffer-supported-p)
    (user-error "Not a Magit diff or status buffer"))
  (unless magit-review-mode
    (magit-review-mode 1))
  (unless magit-review--session
    (setq magit-review--session (magit-review--session-for-buffer t)))
  magit-review--session)

(defun magit-review--auto-resume ()
  "Enable `magit-review-mode' when a session exists for this buffer."
  (when (and magit-review-auto-resume
             (not (bound-and-true-p magit-review-mode))
             (magit-review--buffer-supported-p))
    (when-let* ((toplevel (magit-toplevel))
                (spec (magit-review--diff-spec))
                (key (magit-review--session-key toplevel spec)))
      (when (or (gethash key magit-review--sessions)
                (file-exists-p (magit-review--session-file key)))
        (magit-review-mode 1)))))

;; Buffer-local diff variables are only set after the mode hook ran,
;; so resume from the refresh hook instead of the mode hook.
(add-hook 'magit-refresh-buffer-hook #'magit-review--auto-resume)

;;; Descriptions

(defun magit-review--anchor-description (anchor)
  "Return a short description of ANCHOR for the edit buffer."
  (pcase (plist-get anchor :level)
    ('review "Review summary")
    ('file (format "%s (file)" (plist-get anchor :file)))
    ('line (format "%s:%d (%s)"
                   (plist-get anchor :file)
                   (plist-get anchor :line)
                   (plist-get anchor :side)))
    ('range (format "%s:%d-%d (%s)"
                    (plist-get anchor :file)
                    (plist-get anchor :line)
                    (plist-get anchor :end-line)
                    (plist-get anchor :side)))))

(defun magit-review--comment-description (comment)
  "Return a short description of COMMENT."
  (pcase (magit-review-comment-level comment)
    ('review "Review summary")
    ('file (format "%s (file)" (magit-review-comment-file comment)))
    (_ (format "%s:%s (%s)"
               (magit-review-comment-file comment)
               (if (magit-review-comment-end-line comment)
                   (format "%d-%d"
                           (magit-review-comment-line comment)
                           (magit-review-comment-end-line comment))
                 (format "%d" (magit-review-comment-line comment)))
               (magit-review-comment-side comment)))))

(defun magit-review--read-type (&optional default)
  "Read a comment type in the minibuffer; DEFAULT is preselected."
  (let* ((candidates (mapcar (lambda (spec)
                               (cons (symbol-name (car spec)) (car spec)))
                             magit-review-comment-types))
         (completion-extra-properties
          (list :annotation-function
                (lambda (candidate)
                  (when-let* ((spec (assq (intern candidate)
                                          magit-review-comment-types)))
                    (concat "  " (nth 2 spec))))))
         (choice (completing-read
                  (format "Comment type (default %s): " (or default 'none))
                  candidates nil t nil nil
                  (symbol-name (or default 'none)))))
    (cdr (assoc choice candidates))))

(defun magit-review--read-comment (session)
  "Read one of SESSION's comments in the minibuffer."
  (let* ((comments (or (magit-review-session-comments session)
                       (user-error "No comments in this session")))
         (candidates
          (mapcar (lambda (comment)
                    (cons (format "%s  %s"
                                  (magit-review--comment-description comment)
                                  (truncate-string-to-width
                                   (replace-regexp-in-string
                                    "\n" " "
                                    (magit-review-comment-content comment))
                                   60 nil nil t))
                          comment))
                  comments)))
    (cdr (assoc (completing-read "Comment: " candidates nil t) candidates))))

;;; Edit buffer

(defvar-local magit-review--edit-callback nil)
(defvar-local magit-review--edit-type nil)
(defvar-local magit-review--edit-target nil)
(defvar-local magit-review--edit-origin nil)

(defvar-keymap magit-review-edit-mode-map
  "C-c C-c" #'magit-review-edit-finish
  "C-c C-k" #'magit-review-edit-abort
  "C-c C-t" #'magit-review-edit-set-type)

(define-derived-mode magit-review-edit-mode text-mode "MagitReviewEdit"
  "Major mode for editing a review comment.
\\{magit-review-edit-mode-map}")

(defun magit-review--edit-header ()
  "Return the header line for the edit buffer."
  (concat " " magit-review--edit-target
          (when magit-review--edit-type
            (format " · type: %s" magit-review--edit-type))
          "  (C-c C-c: save, C-c C-k: cancel, C-c C-t: type)"))

(defun magit-review--edit (init type target on-finish)
  "Pop up an edit buffer for a comment.
INIT is the initial content, TYPE the initial comment type (nil
when types do not apply), TARGET a description shown in the
header line.  ON-FINISH is called with (CONTENT TYPE) in the
originating buffer."
  (let ((origin (current-buffer))
        (buffer (get-buffer-create "*magit-review edit*")))
    (with-current-buffer buffer
      (magit-review-edit-mode)
      (erase-buffer)
      (when init (insert init))
      (setq magit-review--edit-callback on-finish
            magit-review--edit-type type
            magit-review--edit-target target
            magit-review--edit-origin origin)
      (setq header-line-format '(:eval (magit-review--edit-header))))
    (select-window
     (display-buffer buffer
                     '(display-buffer-in-side-window
                       (side . bottom)
                       (window-height . 0.25))))))

(defun magit-review--edit-close ()
  "Close the edit buffer and its window."
  (let ((buffer (current-buffer)))
    (when-let* ((window (get-buffer-window buffer)))
      (quit-window nil window))
    (kill-buffer buffer)))

(defun magit-review-edit-finish ()
  "Save the comment being edited."
  (interactive)
  (let ((content (string-trim (buffer-substring-no-properties
                               (point-min) (point-max))))
        (callback magit-review--edit-callback)
        (type magit-review--edit-type)
        (origin magit-review--edit-origin))
    (magit-review--edit-close)
    (if (string-empty-p content)
        (message "Empty comment, cancelled")
      (when (buffer-live-p origin)
        (with-current-buffer origin
          (funcall callback content type))))))

(defun magit-review-edit-abort ()
  "Abort editing the comment."
  (interactive)
  (magit-review--edit-close)
  (message "Comment cancelled"))

(defun magit-review-edit-set-type ()
  "Choose the type of the comment being edited."
  (interactive)
  (setq magit-review--edit-type
        (magit-review--read-type magit-review--edit-type))
  (force-mode-line-update))

;;; Comment commands

(defun magit-review--add-comment (anchor arg)
  "Create a comment for ANCHOR via the edit buffer.
With prefix ARG, read the type first."
  (let ((session (magit-review--ensure))
        (type (if arg (magit-review--read-type) 'none))
        (buffer (current-buffer)))
    (deactivate-mark)
    (magit-review--edit
     nil type (magit-review--anchor-description anchor)
     (lambda (content type)
       (magit-review-session-add-comment
        session
        (magit-review-comment-create
         :id (magit-review--comment-id)
         :level (plist-get anchor :level)
         :file (plist-get anchor :file)
         :old-file (plist-get anchor :old-file)
         :side (plist-get anchor :side)
         :line (plist-get anchor :line)
         :end-line (plist-get anchor :end-line)
         :type type
         :content content
         :author user-login-name
         :created-at (magit-review--timestamp)
         :updated-at (magit-review--timestamp)
         :hunk-header (plist-get anchor :hunk-header)
         :line-contents (plist-get anchor :line-contents)
         :lifecycle 'local))
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (magit-review--decorate)))
       (message "Added %s comment: %s"
                (plist-get anchor :level)
                (magit-review--anchor-description anchor))))))

;;;###autoload
(defun magit-review-comment (&optional arg)
  "Add a review comment at point.
The active region gives a range comment, point inside a hunk a
line comment, a file or hunk heading a file comment, and any
other position edits the review summary.  With prefix ARG,
choose the comment type first."
  (interactive "P")
  (magit-review--ensure)
  (let ((anchor (magit-review-anchor-at-point)))
    (if (eq (plist-get anchor :level) 'review)
        (magit-review-edit-summary)
      (magit-review--add-comment anchor arg))))

;;;###autoload
(defun magit-review-comment-on-file (&optional arg)
  "Add a file-level comment on the file at point.
With prefix ARG, choose the comment type first."
  (interactive "P")
  (magit-review--ensure)
  (let ((file-section (or (magit-diff--file-section)
                          (user-error "No file at point"))))
    (magit-review--add-comment
     (list :level 'file
           :file (oref file-section value)
           :old-file (oref file-section source))
     arg)))

;;;###autoload
(defun magit-review-edit-summary ()
  "Edit the review-level summary of this session."
  (interactive)
  (let ((session (magit-review--ensure)))
    (magit-review--edit
     (magit-review-session-notes session) nil "Review summary"
     (lambda (content _type)
       (setf (magit-review-session-notes session) content)
       (magit-review--touch session)
       (message "Review summary saved")))))

(defun magit-review--comment-at-point-or-read (session)
  "Return the comment at point, or read one of SESSION's comments."
  (or (car (magit-review--comments-at-point))
      (magit-review--read-comment session)))

;;;###autoload
(defun magit-review-edit-comment ()
  "Edit the comment at point."
  (interactive)
  (let* ((session (magit-review--ensure))
         (comment (magit-review--comment-at-point-or-read session))
         (buffer (current-buffer)))
    (magit-review--edit
     (magit-review-comment-content comment)
     (magit-review-comment-type comment)
     (magit-review--comment-description comment)
     (lambda (content type)
       (setf (magit-review-comment-content comment) content)
       (setf (magit-review-comment-type comment) type)
       (setf (magit-review-comment-updated-at comment)
             (magit-review--timestamp))
       (magit-review--touch session)
       (when (buffer-live-p buffer)
         (with-current-buffer buffer
           (magit-review--decorate)))))))

;;;###autoload
(defun magit-review-delete-comment ()
  "Delete the comment at point."
  (interactive)
  (let* ((session (magit-review--ensure))
         (comment (magit-review--comment-at-point-or-read session)))
    (when (y-or-n-p (format "Delete comment on %s? "
                            (magit-review--comment-description comment)))
      (magit-review-session-remove-comment
       session (magit-review-comment-id comment))
      (magit-review--decorate)
      (message "Comment deleted"))))

;;;###autoload
(defun magit-review-set-type ()
  "Change the type of the comment at point."
  (interactive)
  (let* ((session (magit-review--ensure))
         (comment (magit-review--comment-at-point-or-read session)))
    (setf (magit-review-comment-type comment)
          (magit-review--read-type (magit-review-comment-type comment)))
    (setf (magit-review-comment-updated-at comment)
          (magit-review--timestamp))
    (magit-review--touch session)
    (magit-review--decorate)))

;;; Viewed tracking

;;;###autoload
(defun magit-review-toggle-file-viewed ()
  "Toggle the viewed state of the file at point."
  (interactive)
  (let* ((session (magit-review--ensure))
         (file-section (or (magit-diff--file-section)
                           (user-error "No file at point")))
         (path (oref file-section value))
         (entry (magit-review-session-file-entry session path t)))
    (if (magit-review-file-entry-viewed entry)
        (setf (magit-review-file-entry-viewed entry) nil
              (magit-review-file-entry-hash entry) nil)
      (magit-review--force-washed file-section)
      (setf (magit-review-file-entry-viewed entry) t
            (magit-review-file-entry-hash entry)
            (magit-review-file-hash file-section)))
    (magit-review--touch session)
    (magit-review--decorate)
    (message "%s marked as %s" path
             (if (magit-review-file-entry-viewed entry)
                 "viewed"
               "not viewed"))))

;;;###autoload
(defun magit-review-toggle-hunk-viewed ()
  "Toggle the viewed state of the hunk at point."
  (interactive)
  (let* ((session (magit-review--ensure))
         (hunk (or (magit-diff--hunk-section)
                   (user-error "No hunk at point")))
         (file-section (oref hunk parent))
         (entry (magit-review-session-file-entry
                 session (oref file-section value) t))
         (hash (magit-review-hunk-hash hunk))
         (viewed (member hash (magit-review-file-entry-viewed-hunks entry))))
    (setf (magit-review-file-entry-viewed-hunks entry)
          (if viewed
              (delete hash (magit-review-file-entry-viewed-hunks entry))
            (cons hash (magit-review-file-entry-viewed-hunks entry))))
    (magit-review--touch session)
    (magit-review--decorate)
    (message "Hunk marked as %s" (if viewed "not viewed" "viewed"))))

;;; Session commands

;;;###autoload
(defun magit-review-delete-session ()
  "Delete this buffer's review session and all its comments."
  (interactive)
  (let ((session (or magit-review--session
                     (user-error "No review session in this buffer"))))
    (when (yes-or-no-p "Delete this review session and all its comments? ")
      (magit-review-session-delete session)
      (setq magit-review--session nil)
      (magit-review-mode -1)
      (message "Review session deleted"))))

;;;###autoload
(defun magit-review-migrate (rev)
  "Move this buffer's review session onto commit REV.
Use this after committing reviewed uncommitted changes: the
worktree diff is empty afterwards, but the same anchors resolve
in the commit's diff, so the comments follow the work into the
commit.  Comments, summary, and viewed state merge into the
session for REV, the source session is deleted, and the commit's
revision buffer opens with the review enabled."
  (interactive
   (list (magit-read-branch-or-commit "Migrate review to commit" "HEAD")))
  (let* ((source (or magit-review--session
                     (user-error "No review session in this buffer")))
         (oid (or (magit-rev-verify rev)
                  (user-error "Not a valid commit: %s" rev)))
         (toplevel (magit-toplevel))
         (spec (list :kind 'revision :rev oid))
         (key (magit-review--session-key toplevel spec)))
    (when (equal key (magit-review-session-key source))
      (user-error "The session already belongs to %s" rev))
    (let ((target (or (magit-review-session-load key)
                      (let ((session (magit-review-session-create
                                      :key key
                                      :repo (abbreviate-file-name toplevel)
                                      :spec spec
                                      :files (make-hash-table :test #'equal)
                                      :comments nil
                                      :created-at (magit-review--timestamp)
                                      :updated-at (magit-review--timestamp))))
                        (puthash key session magit-review--sessions)
                        session))))
      (setf (magit-review-session-comments target)
            (nconc (magit-review-session-comments target)
                   (magit-review-session-comments source)))
      (when-let* ((notes (magit-review-session-notes source)))
        (setf (magit-review-session-notes target)
              (if (magit-review-session-notes target)
                  (concat (magit-review-session-notes target) "\n\n" notes)
                notes)))
      (maphash (lambda (path entry)
                 (puthash path entry (magit-review-session-files target)))
               (magit-review-session-files source))
      (magit-review--touch target)
      (magit-review-session-save target)
      (magit-review-session-delete source)
      (setq magit-review--session nil)
      (magit-review-mode -1)
      (magit-show-commit oid)
      (message "Review migrated to %s" (magit-rev-abbrev oid)))))

;;; Comments list buffer

(defvar-local magit-review--list-session nil)
(defvar-local magit-review--list-diff-buffer nil)

(defvar-keymap magit-review-list-mode-map
  :parent magit-section-mode-map
  "RET" #'magit-review-visit-comment
  "g" #'magit-review-list-refresh)

(define-derived-mode magit-review-list-mode magit-section-mode "MagitReviewList"
  "Major mode listing the comments of a review session.
\\{magit-review-list-mode-map}")

;;;###autoload
(defun magit-review-list-comments ()
  "List all comments of this buffer's review session."
  (interactive)
  (let* ((session (magit-review--ensure))
         (diff-buffer (current-buffer))
         (buffer (get-buffer-create
                  (format "*magit-review: %s*"
                          (magit-review-session-repo session)))))
    (with-current-buffer buffer
      (magit-review-list-mode)
      (setq magit-review--list-session session
            magit-review--list-diff-buffer diff-buffer)
      (magit-review-list-refresh))
    (pop-to-buffer buffer)))

(defun magit-review-list-refresh ()
  "Rebuild the comments list buffer."
  (interactive)
  (let* ((session magit-review--list-session)
         (diff-buffer magit-review--list-diff-buffer)
         (locate (lambda (comment)
                   (and (buffer-live-p diff-buffer)
                        (with-current-buffer diff-buffer
                          (magit-review-locate-comment comment)))))
         (comments (cl-remove-if (lambda (comment)
                                   (eq (magit-review-comment-level comment)
                                       'review))
                                 (magit-review-session-comments session)))
         (orphans (cl-remove-if locate comments))
         (anchored (cl-set-difference comments orphans))
         (files (sort (delete-dups (mapcar #'magit-review-comment-file
                                           anchored))
                      #'string<))
         (inhibit-read-only t))
    (erase-buffer)
    (magit-insert-section (review-list)
      (magit-insert-heading
        (format "Review: %s (%s)"
                (magit-review-session-repo session)
                (magit-review--spec-description
                 (magit-review-session-spec session))))
      (insert "\n")
      (when-let* ((notes (magit-review-session-notes session)))
        (magit-insert-section (review-summary)
          (magit-insert-heading "Summary")
          (insert notes "\n\n")))
      (dolist (file files)
        (magit-insert-section (review-file file)
          (magit-insert-heading (propertize file 'face 'magit-filename))
          (dolist (comment (cl-remove-if-not
                            (lambda (c)
                              (equal (magit-review-comment-file c) file))
                            anchored))
            (magit-review--list-insert-comment comment))
          (insert "\n")))
      (when orphans
        (magit-insert-section (review-orphans)
          (magit-insert-heading "Orphaned (position outdated)")
          (dolist (comment orphans)
            (magit-review--list-insert-comment comment)))))
    (goto-char (point-min))))

(defun magit-review--list-insert-comment (comment)
  "Insert a section for COMMENT into the list buffer."
  (magit-insert-section (review-comment comment)
    (let* ((spec (magit-review-type-spec (magit-review-comment-type comment)))
           (label (nth 1 spec)))
      (magit-insert-heading
        (concat "  "
                (unless (string-empty-p label)
                  (concat (propertize (format "[%s]" label)
                                      'face (nth 3 spec))
                          " "))
                (magit-review--comment-description comment)))
      (dolist (line (split-string (magit-review-comment-content comment)
                                  "\n"))
        (insert "    " line "\n")))))

(defun magit-review-visit-comment ()
  "Jump to the comment at point in the diff buffer."
  (interactive)
  (let* ((section (magit-current-section))
         (comment (and section
                       (magit-review-comment-p (oref section value))
                       (oref section value))))
    (unless comment
      (user-error "No comment at point"))
    (let ((diff-buffer magit-review--list-diff-buffer))
      (unless (buffer-live-p diff-buffer)
        (user-error "The diff buffer is gone"))
      (pop-to-buffer diff-buffer)
      (when-let* ((file (magit-review-comment-file comment))
                  (file-section (magit-review--file-section
                                 file
                                 (magit-review-comment-old-file comment))))
        (magit-review--force-washed file-section)
        (magit-section-show file-section))
      (if-let* ((location (magit-review-locate-comment comment)))
          (goto-char (plist-get location :beg))
        (message "Comment position is outdated")))))

;;; Sessions list buffer

(defvar-keymap magit-review-sessions-mode-map
  :parent tabulated-list-mode-map
  "RET" #'magit-review-sessions-visit
  "d" #'magit-review-sessions-delete)

(define-derived-mode magit-review-sessions-mode tabulated-list-mode
  "MagitReviewSessions"
  "Major mode listing all stored review sessions.
\\{magit-review-sessions-mode-map}"
  (setq tabulated-list-format
        [("Repo" 28 t)
         ("Scope" 28 t)
         ("Comments" 9 nil)
         ("Viewed" 7 nil)
         ("Updated" 24 t)])
  (setq tabulated-list-sort-key '("Updated" . t))
  (tabulated-list-init-header))

(defun magit-review--sessions-entries ()
  "Return `tabulated-list-entries' for all stored sessions."
  (mapcar
   (lambda (session)
     (let ((viewed 0))
       (maphash (lambda (_path entry)
                  (when (magit-review-file-entry-viewed entry)
                    (cl-incf viewed)))
                (magit-review-session-files session))
       (list (magit-review-session-key session)
             (vector (or (magit-review-session-repo session) "?")
                     (magit-review--spec-description
                      (magit-review-session-spec session))
                     (number-to-string
                      (length (magit-review-session-comments session)))
                     (number-to-string viewed)
                     (or (magit-review-session-updated-at session) "")))))
   (magit-review--all-sessions)))

;;;###autoload
(defun magit-review-sessions ()
  "List all stored review sessions."
  (interactive)
  (let ((buffer (get-buffer-create "*magit-review sessions*")))
    (with-current-buffer buffer
      (magit-review-sessions-mode)
      (setq tabulated-list-entries #'magit-review--sessions-entries)
      (tabulated-list-print))
    (pop-to-buffer buffer)))

(defun magit-review--session-at-point ()
  "Return the session on the current sessions-list line."
  (or (magit-review-session-load (tabulated-list-get-id))
      (user-error "No session at point")))

(defun magit-review-sessions-visit ()
  "Open the Magit diff the session at point reviews."
  (interactive)
  (let* ((session (magit-review--session-at-point))
         (repo (expand-file-name (magit-review-session-repo session)))
         (spec (magit-review-session-spec session)))
    (unless (file-directory-p repo)
      (user-error "Repository %s does not exist" repo))
    (let ((default-directory repo))
      (pcase (plist-get spec :kind)
        ('revision (magit-show-commit (plist-get spec :rev)))
        ('range (magit-diff-range (plist-get spec :range)
                                  (and (plist-get spec :typearg)
                                       (list (plist-get spec :typearg)))))
        ('worktree (magit-status-setup-buffer))))))

(defun magit-review-sessions-delete ()
  "Delete the session at point."
  (interactive)
  (let ((session (magit-review--session-at-point)))
    (when (yes-or-no-p (format "Delete review session for %s (%s)? "
                               (magit-review-session-repo session)
                               (magit-review--spec-description
                                (magit-review-session-spec session))))
      (magit-review-session-delete session)
      (tabulated-list-print t))))

;;; Transient

(defun magit-review--transient-heading ()
  "Return the heading for `magit-review-dispatch'."
  (let ((buffer (or transient--original-buffer (current-buffer))))
    (with-current-buffer buffer
      (if-let* ((session (and (magit-review--buffer-supported-p)
                              magit-review--session)))
          (let ((viewed 0))
            (maphash (lambda (_path entry)
                       (when (magit-review-file-entry-viewed entry)
                         (cl-incf viewed)))
                     (magit-review-session-files session))
            (format "Review: %s (%d comments, %d files viewed)"
                    (magit-review--spec-description
                     (magit-review-session-spec session))
                    (length (magit-review-session-comments session))
                    viewed))
        "Review"))))

;;;###autoload (autoload 'magit-review-dispatch "magit-review" nil t)
(transient-define-prefix magit-review-dispatch ()
  "Review the current diff."
  [:description magit-review--transient-heading
   ["Comment"
    ("a" "Add (dwim)" magit-review-comment)
    ("f" "Add on file" magit-review-comment-on-file)
    ("r" "Edit summary" magit-review-edit-summary)
    ("e" "Edit at point" magit-review-edit-comment)
    ("t" "Set type" magit-review-set-type)
    ("k" "Delete" magit-review-delete-comment)]
   ["Viewed"
    ("v" "Toggle file" magit-review-toggle-file-viewed)
    ("V" "Toggle hunk" magit-review-toggle-hunk-viewed)]
   ["Navigate"
    ("n" "Next comment" magit-review-next-comment :transient t)
    ("p" "Previous comment" magit-review-previous-comment :transient t)
    ("l" "List comments" magit-review-list-comments)]
   ["Session"
    ("x" "Export to kill-ring" magit-review-export)
    ("X" "Export to buffer" magit-review-export-to-buffer)
    ("m" "Migrate to commit" magit-review-migrate)
    ("s" "All sessions" magit-review-sessions)
    ("D" "Delete session" magit-review-delete-session)]])

;;; Key bindings

(declare-function evil-define-key* "evil-core")

(defun magit-review--evil-bind (&rest _)
  "Bind the dispatch key in the evil states of Magit review buffers.
evil-collection binds ' to `magit-submodule' in its normal-state
keymaps, which shadow the plain mode maps, so the key must also
be bound at the state level."
  (when (and magit-review-dispatch-key (fboundp 'evil-define-key*))
    (dolist (map (list magit-diff-mode-map magit-status-mode-map))
      (evil-define-key* '(normal visual) map
        (kbd magit-review-dispatch-key) #'magit-review-dispatch))))

(defun magit-review--evil-collection-setup (mode &rest _)
  "Re-assert the dispatch key after evil-collection set up MODE."
  (when (eq mode 'magit)
    (magit-review--evil-bind)))

(when magit-review-dispatch-key
  (keymap-set magit-diff-mode-map magit-review-dispatch-key
              #'magit-review-dispatch)
  (keymap-set magit-status-mode-map magit-review-dispatch-key
              #'magit-review-dispatch)
  (with-eval-after-load 'evil
    (magit-review--evil-bind))
  (with-eval-after-load 'evil-collection
    (add-hook 'evil-collection-setup-hook
              #'magit-review--evil-collection-setup)))

(unless (ignore-errors (transient-get-suffix 'magit-dispatch "'"))
  (transient-append-suffix 'magit-dispatch "!"
    '("'" "Review diff" magit-review-dispatch)))

(provide 'magit-review)
;;; magit-review.el ends here
