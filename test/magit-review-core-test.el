;;; magit-review-core-test.el --- Tests for magit-review-core  -*- lexical-binding: t -*-

;;; Commentary:

;; Unit tests for the data model, JSON round-trip, and session keys.
;; These tests do not need a git repository.

;;; Code:

(require 'ert)
(require 'magit-review-test-helper)

(defun magit-review-test--sample-session ()
  "Build a fully populated in-memory session."
  (let ((files (make-hash-table :test #'equal)))
    (puthash "src/foo.el"
             (magit-review-file-entry-create
              :viewed t
              :hash "abc123"
              :viewed-hunks '("hunk1" "hunk2"))
             files)
    (magit-review-session-create
     :key "testkey"
     :repo "~/code/example"
     :spec '(:kind range :range "main...feature" :typearg nil)
     :range-oids "aaa..bbb"
     :notes "Solid change overall."
     :files files
     :comments (list (magit-review-comment-create
                      :id "c1" :level 'line :file "src/foo.el"
                      :old-file nil :side 'new :line 42 :end-line nil
                      :type 'issue :content "This can nil-error."
                      :author "tester"
                      :created-at "2026-08-17T10:00:00+0200"
                      :updated-at "2026-08-17T10:00:00+0200"
                      :hunk-header "@@ -38,7 +40,9 @@"
                      :line-contents '("+  (bar (car baz))")
                      :lifecycle 'local)
                     (magit-review-comment-create
                      :id "c2" :level 'file :file "src/foo.el"
                      :type 'note :content "Split this file."
                      :author "tester"
                      :created-at "2026-08-17T10:01:00+0200"
                      :updated-at "2026-08-17T10:01:00+0200"
                      :lifecycle 'local))
     :created-at "2026-08-17T09:00:00+0200"
     :updated-at "2026-08-17T10:01:00+0200")))

(ert-deftest magit-review-core-json-round-trip ()
  (let* ((session (magit-review-test--sample-session))
         (json (magit-review--session-to-json session))
         (restored (magit-review--session-from-json "testkey" json)))
    (should (equal (magit-review-session-repo restored) "~/code/example"))
    (should (equal (magit-review-session-spec restored)
                   '(:kind range :range "main...feature" :typearg nil)))
    (should (equal (magit-review-session-range-oids restored) "aaa..bbb"))
    (should (equal (magit-review-session-notes restored)
                   "Solid change overall."))
    (let ((entry (gethash "src/foo.el"
                          (magit-review-session-files restored))))
      (should entry)
      (should (eq (magit-review-file-entry-viewed entry) t))
      (should (equal (magit-review-file-entry-hash entry) "abc123"))
      (should (equal (magit-review-file-entry-viewed-hunks entry)
                     '("hunk1" "hunk2"))))
    (let ((c1 (car (magit-review-session-comments restored)))
          (c2 (cadr (magit-review-session-comments restored))))
      (should (eq (magit-review-comment-level c1) 'line))
      (should (eq (magit-review-comment-side c1) 'new))
      (should (= (magit-review-comment-line c1) 42))
      (should-not (magit-review-comment-end-line c1))
      (should (eq (magit-review-comment-type c1) 'issue))
      (should (equal (magit-review-comment-line-contents c1)
                     '("+  (bar (car baz))")))
      (should (eq (magit-review-comment-lifecycle c1) 'local))
      (should (eq (magit-review-comment-level c2) 'file))
      (should-not (magit-review-comment-side c2))
      (should-not (magit-review-comment-line c2)))))

(ert-deftest magit-review-core-json-tolerates-unknown-keys ()
  (let* ((session (magit-review-test--sample-session))
         (json (magit-review--session-to-json session))
         (data (json-parse-string json :object-type 'alist))
         (extended (json-serialize (cons '(future-field . "x") data)))
         (restored (magit-review--session-from-json "testkey" extended)))
    (should (equal (magit-review-session-repo restored) "~/code/example"))))

(ert-deftest magit-review-core-session-key-stability ()
  (let ((spec-a '(:kind range :range "main...feature" :typearg nil))
        (spec-b '(:kind range :range "main...other" :typearg nil))
        (spec-c '(:kind worktree :typearg "--cached")))
    (should (equal (magit-review--session-key "/tmp" spec-a)
                   (magit-review--session-key "/tmp" spec-a)))
    (should-not (equal (magit-review--session-key "/tmp" spec-a)
                       (magit-review--session-key "/tmp" spec-b)))
    (should-not (equal (magit-review--session-key "/tmp" spec-a)
                       (magit-review--session-key "/tmp" spec-c)))))

(ert-deftest magit-review-core-store-save-load-delete ()
  (let* ((store (make-temp-file "magit-review-store" t))
         (magit-review-store-directory (file-name-as-directory store))
         (magit-review--sessions (make-hash-table :test #'equal))
         (session (magit-review-test--sample-session)))
    (unwind-protect
        (progn
          (magit-review-session-save session)
          (should (file-exists-p (magit-review--session-file "testkey")))
          (remhash "testkey" magit-review--sessions)
          (let ((loaded (magit-review-session-load "testkey")))
            (should loaded)
            (should (equal (magit-review-session-notes loaded)
                           "Solid change overall.")))
          (should (= (length (magit-review--all-sessions)) 1))
          (magit-review-session-delete session)
          (should-not (file-exists-p (magit-review--session-file "testkey")))
          (should-not (magit-review-session-load "testkey")))
      (delete-directory store t))))

(ert-deftest magit-review-core-mutation ()
  (let* ((magit-review--save-timer t)  ; suppress timer scheduling
         (session (magit-review-test--sample-session))
         (comment (magit-review-comment-create
                   :id "c3" :level 'line :file "src/bar.el"
                   :side 'new :line 1 :type 'praise :content "Nice"
                   :lifecycle 'local)))
    (magit-review-session-add-comment session comment)
    (should (= (length (magit-review-session-comments session)) 3))
    (should (eq (magit-review-session-comment session "c3") comment))
    (should (= (length (magit-review-session-file-comments
                        session "src/foo.el"))
               2))
    (magit-review-session-remove-comment session "c3")
    (should-not (magit-review-session-comment session "c3"))
    (should (magit-review-session-dirty-p session))))

(provide 'magit-review-core-test)
;;; magit-review-core-test.el ends here
