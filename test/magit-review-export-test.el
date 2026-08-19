;;; magit-review-export-test.el --- Tests for magit-review-export  -*- lexical-binding: t -*-

;;; Commentary:

;; Unit tests for the export collect and markdown steps, from a
;; hand-built session.  No git repository is needed.

;;; Code:

(require 'ert)
(require 'magit-review-test-helper)

(defun magit-review-export-test--session ()
  "Build a session with line, range, and file comments."
  (let ((files (make-hash-table :test #'equal)))
    (puthash "src/foo.el"
             (magit-review-file-entry-create :viewed t :hash "h")
             files)
    (magit-review-session-create
     :key "exportkey"
     :repo "~/code/example"
     :spec '(:kind range :range "main...feature" :typearg nil)
     :notes "Thin error handling."
     :files files
     :comments
     (list (magit-review-comment-create
            :id "c1" :level 'line :file "src/foo.el"
            :side 'new :line 42 :type 'issue
            :content "This can nil-error." :author "tester"
            :created-at "2026-08-17T10:00:00+0200"
            :line-contents '("+  (bar (car baz))")
            :lifecycle 'local)
           (magit-review-comment-create
            :id "c2" :level 'range :file "src/foo.el"
            :side 'new :line 10 :end-line 18 :type 'question
            :content "Why bypass the cache?" :author "tester"
            :created-at "2026-08-17T10:02:00+0200"
            :lifecycle 'local)
           (magit-review-comment-create
            :id "c3" :level 'file :file "src/bar.el"
            :type 'none :content "Consider splitting this file."
            :author "tester"
            :created-at "2026-08-17T10:03:00+0200"
            :lifecycle 'local))
     :created-at "2026-08-17T09:00:00+0200"
     :updated-at "2026-08-17T10:03:00+0200")))

(ert-deftest magit-review-export-collect ()
  (let* ((session (magit-review-export-test--session))
         (collected (magit-review-export--collect session)))
    (should (equal (plist-get collected :scope) "main...feature"))
    (should (equal (plist-get collected :summary) "Thin error handling."))
    ;; Groups are sorted by file name, comments by line.
    (should (equal (mapcar #'car (plist-get collected :groups))
                   '("src/bar.el" "src/foo.el")))
    (let ((foo (cdr (assoc "src/foo.el" (plist-get collected :groups)))))
      (should (equal (mapcar #'magit-review-comment-id foo) '("c2" "c1"))))
    ;; The legend contains only used types, and never `none'.
    (should (equal (mapcar #'car (plist-get collected :legend))
                   '(issue question)))
    (should (= (plist-get (plist-get collected :stats) :comments) 3))
    (should (= (plist-get (plist-get collected :stats) :viewed) 1))))

(ert-deftest magit-review-export-collect-orphans ()
  (let* ((session (magit-review-export-test--session))
         (collected (magit-review-export--collect
                     session
                     (lambda (comment)
                       (equal (magit-review-comment-id comment) "c1")))))
    (should (= (length (plist-get collected :orphans)) 1))
    (should (equal (magit-review-comment-id
                    (car (plist-get collected :orphans)))
                   "c1"))
    (let ((foo (cdr (assoc "src/foo.el" (plist-get collected :groups)))))
      (should (equal (mapcar #'magit-review-comment-id foo) '("c2"))))))

(ert-deftest magit-review-export-markdown ()
  (let* ((session (magit-review-export-test--session))
         (markdown (magit-review-export--markdown
                    (magit-review-export--collect session))))
    (should (string-search "# Code review: example (main...feature)" markdown))
    (should (string-search "## Summary\n\nThin error handling." markdown))
    (should (string-search "- **issue**: A problem that must be fixed"
                           markdown))
    (should (string-search "### src/foo.el" markdown))
    (should (string-search "**[issue]** `src/foo.el:42` (new)" markdown))
    (should (string-search "+  (bar (car baz))" markdown))
    (should (string-search "**[question]** `src/foo.el:10-18` (new)" markdown))
    ;; File-level comment of type `none' has no bold type prefix.
    (should (string-search "`src/bar.el` (file-level)" markdown))
    (should-not (string-search "**[]**" markdown))
    ;; Global numbering across files.
    (should (string-search "1. " markdown))
    (should (string-search "3. " markdown))))

(ert-deftest magit-review-export-markdown-outdated ()
  (let* ((session (magit-review-export-test--session))
         (markdown (magit-review-export--markdown
                    (magit-review-export--collect
                     session
                     (lambda (comment)
                       (equal (magit-review-comment-id comment) "c1"))))))
    (should (string-search "### Outdated positions" markdown))
    (should (string-search "`src/foo.el:42` (new, position outdated)"
                           markdown))))

(ert-deftest magit-review-export-legend-can-be-disabled ()
  (let* ((magit-review-export-include-legend nil)
         (session (magit-review-export-test--session))
         (markdown (magit-review-export--markdown
                    (magit-review-export--collect session))))
    (should-not (string-search "## Comment types" markdown))))

(provide 'magit-review-export-test)
;;; magit-review-export-test.el ends here
