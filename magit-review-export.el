;;; magit-review-export.el --- Export review sessions as markdown  -*- lexical-binding: t -*-

;; This file is part of magit-review.

;;; Commentary:

;; Collect a review session into plain records and render them as
;; markdown for the kill-ring, the clipboard, or a buffer.  The
;; collect step is the boundary a future forge submission module
;; will consume.

;;; Code:

(require 'magit-review-core)
(require 'magit-review-anchor)
(require 'magit-review-render)

(defcustom magit-review-export-include-legend t
  "Whether exports include a legend of the used comment types."
  :group 'magit-review
  :type 'boolean)

(defun magit-review--spec-description (spec)
  "Return a short human-readable description of SPEC."
  (pcase (plist-get spec :kind)
    ('revision (format "commit %s"
                       (let ((rev (plist-get spec :rev)))
                         (if (and rev (> (length rev) 10))
                             (substring rev 0 10)
                           rev))))
    ('range (plist-get spec :range))
    ('worktree (if (equal (plist-get spec :typearg) "--cached")
                   "staged changes"
                 "uncommitted changes"))
    (_ "diff")))

(defun magit-review-export--collect (session &optional orphaned-p)
  "Collect SESSION into a plist of export records.
ORPHANED-P, when given, is called with each comment and returns
non-nil when its position no longer resolves in the diff.  The
result plist has the keys :repo :scope :summary :legend :groups
:orphans and :stats."
  (let* ((comments (cl-remove-if (lambda (comment)
                                   (eq (magit-review-comment-level comment)
                                       'review))
                                 (magit-review-session-comments session)))
         (orphans (if orphaned-p
                      (cl-remove-if-not orphaned-p comments)
                    nil))
         (anchored (cl-set-difference comments orphans))
         (files (sort (delete-dups
                       (mapcar #'magit-review-comment-file anchored))
                      #'string<))
         (groups
          (mapcar
           (lambda (file)
             (cons file
                   (sort (cl-remove-if-not
                          (lambda (comment)
                            (equal (magit-review-comment-file comment) file))
                          anchored)
                         (lambda (a b)
                           (< (or (magit-review-comment-line a) 0)
                              (or (magit-review-comment-line b) 0))))))
           files))
         (used-types (delete-dups
                      (mapcar #'magit-review-comment-type
                              (magit-review-session-comments session))))
         (legend (cl-remove-if
                  (lambda (spec)
                    (or (eq (car spec) 'none)
                        (not (memq (car spec) used-types))))
                  magit-review-comment-types))
         (viewed 0))
    (maphash (lambda (_path entry)
               (when (magit-review-file-entry-viewed entry)
                 (cl-incf viewed)))
             (magit-review-session-files session))
    (list :repo (magit-review-session-repo session)
          :scope (magit-review--spec-description
                  (magit-review-session-spec session))
          :summary (magit-review-session-notes session)
          :legend legend
          :groups groups
          :orphans orphans
          :stats (list :comments (length comments)
                       :viewed viewed
                       :author user-login-name))))

(defun magit-review-export--comment-md (number comment &optional outdated)
  "Render COMMENT as markdown item NUMBER.
Mark the position as outdated when OUTDATED is non-nil."
  (let* ((type (magit-review-comment-type comment))
         (label (nth 1 (magit-review-type-spec type)))
         (prefix (if (string-empty-p label)
                     ""
                   (format "**[%s]** " label)))
         (file (magit-review-comment-file comment))
         (line (magit-review-comment-line comment))
         (end-line (magit-review-comment-end-line comment))
         (side (magit-review-comment-side comment))
         (anchor
          (pcase (magit-review-comment-level comment)
            ('file (format "`%s` (file-level%s)"
                           file (if outdated ", position outdated" "")))
            (_ (format "`%s:%s` (%s%s)"
                       file
                       (if end-line (format "%d-%d" line end-line)
                         (format "%d" line))
                       (if (eq side 'old) "old" "new")
                       (if outdated ", position outdated" "")))))
         (contents (magit-review-comment-line-contents comment))
         (fence (and contents
                     (memq (magit-review-comment-level comment) '(line range))
                     (format "   ```\n%s\n   ```\n\n"
                             (mapconcat (lambda (l) (concat "   " l))
                                        contents "\n"))))
         (body (mapconcat (lambda (l) (concat "   " l))
                          (split-string (magit-review-comment-content comment)
                                        "\n")
                          "\n")))
    (format "%d. %s%s\n\n%s%s\n" number prefix anchor (or fence "") body)))

(defun magit-review-export--markdown (collected)
  "Render the COLLECTED records as a markdown string."
  (let ((number 0))
    (concat
     (format "# Code review: %s (%s)\n\n"
             (file-name-nondirectory
              (directory-file-name (plist-get collected :repo)))
             (plist-get collected :scope))
     (format "Reviewed %s by %s. %d comments, %d files viewed.\n\n"
             (format-time-string "%F")
             (plist-get (plist-get collected :stats) :author)
             (plist-get (plist-get collected :stats) :comments)
             (plist-get (plist-get collected :stats) :viewed))
     (when-let ((summary (plist-get collected :summary)))
       (format "## Summary\n\n%s\n\n" summary))
     (when (and magit-review-export-include-legend
                (plist-get collected :legend))
       (concat "## Comment types\n\n"
               (mapconcat (lambda (spec)
                            (format "- **%s**: %s" (nth 1 spec) (nth 2 spec)))
                          (plist-get collected :legend)
                          "\n")
               "\n\n"))
     "## Comments\n\n"
     (mapconcat
      (lambda (group)
        (concat (format "### %s\n\n" (car group))
                (mapconcat (lambda (comment)
                             (magit-review-export--comment-md
                              (cl-incf number) comment))
                           (cdr group)
                           "\n")))
      (plist-get collected :groups)
      "\n")
     (when-let ((orphans (plist-get collected :orphans)))
       (concat "\n### Outdated positions\n\n"
               (mapconcat (lambda (comment)
                            (magit-review-export--comment-md
                             (cl-incf number) comment t))
                          orphans
                          "\n"))))))

(defun magit-review--export-string ()
  "Return the markdown export for the current buffer's session."
  (let ((session (or magit-review--session
                     (user-error "No review session in this buffer"))))
    (magit-review-export--markdown
     (magit-review-export--collect
      session
      (lambda (comment)
        (not (magit-review-locate-comment comment)))))))

;;;###autoload
(defun magit-review-export ()
  "Copy the review as markdown to the kill ring and the clipboard."
  (interactive)
  (let ((markdown (magit-review--export-string)))
    (kill-new markdown)
    (message "Copied review (%d characters) to the kill-ring"
             (length markdown))))

;;;###autoload
(defun magit-review-export-to-buffer ()
  "Show the review as markdown in a buffer."
  (interactive)
  (let ((markdown (magit-review--export-string))
        (buffer (get-buffer-create "*magit-review export*")))
    (with-current-buffer buffer
      (let ((inhibit-read-only t))
        (erase-buffer)
        (insert markdown))
      (goto-char (point-min))
      (when (fboundp 'markdown-mode)
        (markdown-mode))
      (view-mode 1))
    (pop-to-buffer buffer)))

(provide 'magit-review-export)
;;; magit-review-export.el ends here
