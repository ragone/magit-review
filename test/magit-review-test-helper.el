;;; magit-review-test-helper.el --- Test helpers for magit-review  -*- lexical-binding: t -*-

;;; Commentary:

;; Helpers that build a scripted temporary git repository and open a
;; real Magit diff buffer for integration tests.

;;; Code:

(require 'ert)
(require 'magit)
(require 'magit-review)

(defun magit-review-test--git (&rest args)
  "Run git with ARGS in `default-directory'."
  (let ((exit (apply #'call-process "git" nil nil nil args)))
    (unless (zerop exit)
      (error "git %s failed with %s" (string-join args " ") exit))))

(defun magit-review-test--populate-repo ()
  "Create two commits with a modification, a rename, and a chmod."
  (magit-review-test--git "init" "-b" "main")
  (magit-review-test--git "config" "user.email" "test@example.com")
  (magit-review-test--git "config" "user.name" "Test User")
  (magit-review-test--git "config" "commit.gpgsign" "false")
  (make-directory "src" t)
  (write-region "line1\nline2\nline3\nline4\nline5\nline6\nline7\nline8\n"
                nil "src/foo.el" nil 'silent)
  (write-region "unchanged content\n" nil "src/old-name.el" nil 'silent)
  (write-region "#!/bin/sh\necho hi\n" nil "script.sh" nil 'silent)
  (magit-review-test--git "add" "-A")
  (magit-review-test--git "commit" "-m" "initial")
  (write-region (concat "line1\nline2\nline3\nline4-changed\nline5\n"
                        "line6\nnew-line\nline7\nline8\n")
                nil "src/foo.el" nil 'silent)
  (magit-review-test--git "mv" "src/old-name.el" "src/new-name.el")
  (set-file-modes "script.sh" #o755)
  (magit-review-test--git "add" "-A")
  (magit-review-test--git "commit" "-m" "second"))

(defmacro magit-review-test--with-repo (&rest body)
  "Run BODY inside a temporary git repository with a fresh store."
  (declare (indent 0) (debug t))
  `(let* ((repo-dir (make-temp-file "magit-review-test-repo" t))
          (store-dir (make-temp-file "magit-review-test-store" t))
          (magit-review-store-directory (file-name-as-directory store-dir))
          (magit-review--sessions (make-hash-table :test #'equal))
          (magit-review--save-timer nil)
          (default-directory (file-name-as-directory repo-dir)))
     (unwind-protect
         (progn
           (magit-review-test--populate-repo)
           ,@body)
       (delete-directory repo-dir t)
       (delete-directory store-dir t))))

(defmacro magit-review-test--with-diff-buffer (range &rest body)
  "Open a Magit diff buffer for RANGE and run BODY in it."
  (declare (indent 1) (debug t))
  `(progn
     (magit-diff-range ,range)
     (let ((buffer (magit-get-mode-buffer 'magit-diff-mode)))
       (unless buffer
         (error "Magit did not create a diff buffer"))
       (unwind-protect
           (with-current-buffer buffer
             ,@body)
         (when (buffer-live-p buffer)
           (kill-buffer buffer))))))

(defun magit-review-test--goto (string)
  "Move point to the start of the first occurrence of STRING."
  (goto-char (point-min))
  (search-forward string)
  (goto-char (match-beginning 0)))

(defun magit-review-test--make-comment (anchor content &optional type)
  "Build a comment struct from ANCHOR with CONTENT and TYPE."
  (magit-review-comment-create
   :id (magit-review--comment-id)
   :level (plist-get anchor :level)
   :file (plist-get anchor :file)
   :old-file (plist-get anchor :old-file)
   :side (plist-get anchor :side)
   :line (plist-get anchor :line)
   :end-line (plist-get anchor :end-line)
   :type (or type 'none)
   :content content
   :author "tester"
   :created-at (magit-review--timestamp)
   :updated-at (magit-review--timestamp)
   :hunk-header (plist-get anchor :hunk-header)
   :line-contents (plist-get anchor :line-contents)
   :lifecycle 'local))

(provide 'magit-review-test-helper)
;;; magit-review-test-helper.el ends here
