;;; magit-review-anchor-test.el --- Tests for magit-review-anchor  -*- lexical-binding: t -*-

;;; Commentary:

;; Integration tests that anchor comments in a real Magit diff buffer
;; over a scripted temporary repository.

;;; Code:

(require 'ert)
(require 'magit-review-test-helper)

(ert-deftest magit-review-anchor-added-line ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "+line4-changed")
      (let ((anchor (magit-review-anchor-at-point)))
        (should (eq (plist-get anchor :level) 'line))
        (should (equal (plist-get anchor :file) "src/foo.el"))
        (should (eq (plist-get anchor :side) 'new))
        (should (= (plist-get anchor :line) 4))
        (should-not (plist-get anchor :end-line))
        (should (string-prefix-p "@@" (plist-get anchor :hunk-header)))
        (should (equal (car (plist-get anchor :line-contents))
                       "+line4-changed"))))))

(ert-deftest magit-review-anchor-removed-line ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "-line4")
      (let ((anchor (magit-review-anchor-at-point)))
        (should (eq (plist-get anchor :level) 'line))
        (should (eq (plist-get anchor :side) 'old))
        (should (= (plist-get anchor :line) 4))))))

(ert-deftest magit-review-anchor-context-line ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto " line5")
      (let ((anchor (magit-review-anchor-at-point)))
        (should (eq (plist-get anchor :level) 'line))
        (should (eq (plist-get anchor :side) 'new))
        (should (= (plist-get anchor :line) 5))))))

(ert-deftest magit-review-anchor-region-range ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "+line4-changed")
      (let ((beg (point)))
        (search-forward "line5")
        (let* ((end (line-end-position))
               (anchor (magit-review--region-anchor beg end)))
          (should (eq (plist-get anchor :level) 'range))
          (should (eq (plist-get anchor :side) 'new))
          (should (= (plist-get anchor :line) 4))
          (should (= (plist-get anchor :end-line) 5)))))))

(ert-deftest magit-review-anchor-region-outside-hunk-errors ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (let ((beg (point-min)))
        (magit-review-test--goto "+line4-changed")
        (should-error (magit-review--region-anchor beg (point))
                      :type 'user-error)))))

(ert-deftest magit-review-anchor-file-heading ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "src/foo.el")
      (let ((anchor (magit-review-anchor-at-point)))
        (should (eq (plist-get anchor :level) 'file))
        (should (equal (plist-get anchor :file) "src/foo.el"))))))

(ert-deftest magit-review-anchor-rename-has-source ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (let ((section (magit-review--file-section "src/new-name.el")))
        (should section)
        (should (equal (oref section source) "src/old-name.el"))
        ;; The same section resolves via its old path too.
        (should (eq (magit-review--file-section "src/old-name.el")
                    section))))))

(ert-deftest magit-review-anchor-locate-round-trip ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "+line4-changed")
      (let* ((expected (line-beginning-position))
             (anchor (magit-review-anchor-at-point))
             (comment (magit-review-test--make-comment anchor "test"))
             (location (magit-review-locate-comment comment)))
        (should location)
        (should (= (plist-get location :beg) expected))
        (should (eq (plist-get location :state) 'ok))))))

(ert-deftest magit-review-anchor-locate-old-side ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "-line4")
      (let* ((expected (line-beginning-position))
             (anchor (magit-review-anchor-at-point))
             (comment (magit-review-test--make-comment anchor "test"))
             (location (magit-review-locate-comment comment)))
        (should location)
        (should (= (plist-get location :beg) expected))))))

(ert-deftest magit-review-anchor-orphaned-comment ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (let ((comment (magit-review-comment-create
                      :id "x" :level 'line :file "does/not/exist.el"
                      :side 'new :line 1 :content "gone"
                      :lifecycle 'local)))
        (should-not (magit-review-locate-comment comment))))))

(ert-deftest magit-review-anchor-moved-comment ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (let* ((comment (magit-review-comment-create
                       :id "x" :level 'line :file "src/foo.el"
                       :side 'new :line 4 :content "text"
                       :line-contents '("+something else entirely")
                       :lifecycle 'local))
             (location (magit-review-locate-comment comment)))
        (should location)
        (should (eq (plist-get location :state) 'moved))))))

(ert-deftest magit-review-anchor-region-mixed-contents-match ()
  ;; A region covering both removed and added lines must store its
  ;; context lines from the first counted (non-removed) line, so the
  ;; located comment is not falsely tagged as moved.
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "-line4")
      (let ((beg (point)))
        (search-forward "line5")
        (let* ((anchor (magit-review--region-anchor beg (line-end-position)))
               (comment (magit-review-test--make-comment anchor "mixed"))
               (location (magit-review-locate-comment comment)))
          (should (eq (plist-get anchor :side) 'new))
          (should (equal (car (plist-get anchor :line-contents))
                         "+line4-changed"))
          (should location)
          (should (eq (plist-get location :state) 'ok)))))))

(ert-deftest magit-review-anchor-revision-buffer-with-diffstat ()
  ;; Revision buffers contain a diffstat whose entries are also `file'
  ;; sections.  Those must not shadow the real diff file sections.
  (magit-review-test--with-repo
    (magit-show-commit "HEAD")
    (let ((buffer (magit-get-mode-buffer 'magit-revision-mode)))
      (should buffer)
      (unwind-protect
          (with-current-buffer buffer
            (should (cl-notany (lambda (section)
                                 (magit-section-match [file diffstat] section))
                               (magit-review--file-sections)))
            (let ((section (magit-review--file-section "src/foo.el")))
              (should section)
              (should (> (length (magit-review--hunk-sections section)) 0)))
            (magit-review-test--goto "+line4-changed")
            (let* ((anchor (magit-review-anchor-at-point))
                   (comment (magit-review-test--make-comment anchor "rev"))
                   (location (magit-review-locate-comment comment)))
              (should (eq (plist-get anchor :side) 'new))
              (should location)
              (should (eq (plist-get location :state) 'ok))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest magit-review-status-buffer-review ()
  ;; Reviews work in the status buffer, and the status buffer shares
  ;; its worktree session with the staged/unstaged diff buffers.
  (magit-review-test--with-repo
    (write-region (concat "line1\nline2-w\nline3\nline4-changed\nline5\n"
                          "line6\nnew-line\nline7\nline8\n")
                  nil "src/foo.el" nil 'silent)
    (write-region "staged content\n" nil "src/new-name.el" nil 'silent)
    (magit-review-test--git "add" "src/new-name.el")
    (magit-status-setup-buffer default-directory)
    (let ((buffer (magit-get-mode-buffer 'magit-status-mode)))
      (should buffer)
      (unwind-protect
          (with-current-buffer buffer
            (magit-review-mode 1)
            (should magit-review--session)
            (should (equal (magit-review--diff-spec) '(:kind worktree)))
            (magit-review-test--goto "+line2-w")
            (let* ((anchor (magit-review-anchor-at-point))
                   (comment (magit-review-test--make-comment
                             anchor "status comment" 'issue)))
              (should (equal (plist-get anchor :file) "src/foo.el"))
              (should (eq (plist-get anchor :side) 'new))
              (magit-review-session-add-comment magit-review--session comment)
              (magit-review--decorate)
              (should (= (length (magit-review--comment-overlays)) 1))
              (let ((location (magit-review-locate-comment comment)))
                (should location)
                (should (eq (plist-get location :state) 'ok)))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))
    ;; The standalone staged diff buffer derives the same spec, so it
    ;; resolves to the same session key.
    (magit-diff-staged)
    (let ((buffer (magit-get-mode-buffer 'magit-diff-mode)))
      (should buffer)
      (unwind-protect
          (with-current-buffer buffer
            (should (equal (magit-review--diff-spec) '(:kind worktree))))
        (when (buffer-live-p buffer)
          (kill-buffer buffer))))))

(ert-deftest magit-review-anchor-rehomes-by-content ()
  ;; A comment whose stored line number went stale re-anchors to the
  ;; nearest occurrence of its stored line content, and the comment
  ;; heals its line number to the new position.
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-test--goto "+line4-changed")
      (let* ((expected-beg (line-beginning-position))
             (comment (magit-review-comment-create
                       :id "x" :level 'line :file "src/foo.el"
                       :side 'new :line 2 :content "stale line number"
                       :line-contents '("+line4-changed")
                       :lifecycle 'local))
             (location (magit-review-locate-comment comment)))
        (should location)
        (should (eq (plist-get location :state) 'ok))
        (should (= (plist-get location :beg) expected-beg))
        ;; Self-healed to the real position.
        (should (= (magit-review-comment-line comment) 4))))))

(ert-deftest magit-review-auto-sync-after-commit ()
  ;; After the reviewed uncommitted changes are committed, a refresh
  ;; moves committed-away comments to HEAD's session automatically
  ;; and discards comments whose change no longer exists anywhere.
  (magit-review-test--with-repo
    (write-region (concat "line1\nline2\nline3\nline4-changed\nline5\n"
                          "line6\nnew-line\nline7\nline8\ntail-marker\n")
                  nil "src/foo.el" nil 'silent)
    (magit-diff-unstaged)
    (let ((diff-buffer (magit-get-mode-buffer 'magit-diff-mode)))
      (unwind-protect
          (with-current-buffer diff-buffer
            (magit-review-mode 1)
            (magit-review-test--goto "+tail-marker")
            (magit-review-session-add-comment
             magit-review--session
             (magit-review-test--make-comment
              (magit-review-anchor-at-point) "follow me" 'issue))
            ;; A comment whose change will exist nowhere after commit.
            (magit-review-session-add-comment
             magit-review--session
             (magit-review-comment-create
              :id "stale" :level 'line :file "src/foo.el"
              :side 'new :line 99 :content "gone"
              :line-contents '("+never-existed")
              :lifecycle 'local))
            (magit-review-test--git "add" "-A")
            (magit-review-test--git "commit" "-m" "reviewed work")
            (magit-refresh-buffer)
            ;; The worktree session emptied and was deleted.
            (should-not magit-review--session)
            (let ((sessions (magit-review--all-sessions)))
              (should (= (length sessions) 1))
              (let ((target (car sessions)))
                (should (eq (plist-get (magit-review-session-spec target)
                                       :kind)
                            'revision))
                (should (= (length (magit-review-session-comments target)) 1))
                (should (equal (magit-review-comment-content
                                (car (magit-review-session-comments target)))
                               "follow me")))))
        (when (buffer-live-p diff-buffer)
          (kill-buffer diff-buffer))))))

(ert-deftest magit-review-migrate-worktree-to-commit ()
  ;; Review an unstaged change, commit it, migrate the session onto
  ;; the new commit, and check that the comment resolves there.
  (magit-review-test--with-repo
    (write-region (concat "line1\nline2\nline3\nline4-changed\nline5\n"
                          "line6\nnew-line\nline7\nline8\ntail-marker\n")
                  nil "src/foo.el" nil 'silent)
    (magit-diff-unstaged)
    (let ((diff-buffer (magit-get-mode-buffer 'magit-diff-mode))
          rev-buffer)
      (with-current-buffer diff-buffer
        (magit-review-mode 1)
        (magit-review-test--goto "+tail-marker")
        (magit-review-session-add-comment
         magit-review--session
         (magit-review-test--make-comment
          (magit-review-anchor-at-point) "follow me" 'issue))
        (magit-review-test--git "add" "-A")
        (magit-review-test--git "commit" "-m" "reviewed work")
        ;; `magit-review-migrate' pops the revision buffer, which
        ;; stays current for the rest of this body.
        (magit-review-migrate "HEAD")
        (setq rev-buffer (current-buffer)))
      (should-not (buffer-local-value 'magit-review--session diff-buffer))
      (unwind-protect
          (with-current-buffer rev-buffer
            (should (derived-mode-p 'magit-revision-mode))
            (unless magit-review-mode
              (magit-review-mode 1))
            (let ((comments (magit-review-session-comments
                             magit-review--session)))
              (should (= (length comments) 1))
              (let ((location (magit-review-locate-comment (car comments))))
                (should location)
                (should (eq (plist-get location :state) 'ok)))))
        (when (buffer-live-p diff-buffer)
          (kill-buffer diff-buffer))
        (when (buffer-live-p rev-buffer)
          (kill-buffer rev-buffer))))
    ;; The worktree session is gone.
    (should (= (length (magit-review--all-sessions)) 1))))

(ert-deftest magit-review-anchor-file-hashes-stable ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (let ((section (magit-review--file-section "src/foo.el")))
        (should (equal (magit-review-file-hash section)
                       (magit-review-file-hash section)))
        (should (magit-review-file-hash section))))))

(ert-deftest magit-review-render-decorate-and-refresh ()
  (magit-review-test--with-repo
    (magit-review-test--with-diff-buffer "HEAD~1..HEAD"
      (magit-review-mode 1)
      (let ((session magit-review--session))
        (should session)
        (magit-review-test--goto "+line4-changed")
        (magit-review-session-add-comment
         session
         (magit-review-test--make-comment
          (magit-review-anchor-at-point) "inline comment" 'issue))
        (magit-review--decorate)
        (should (= (length (magit-review--comment-overlays)) 1))
        ;; Overlays must survive a full Magit refresh.
        (magit-refresh-buffer)
        (should (= (length (magit-review--comment-overlays)) 1))
        ;; A saved summary renders above the first file section.
        (setf (magit-review-session-notes session) "Overall fine.")
        (magit-review--decorate)
        (should (cl-find-if (lambda (overlay)
                              (overlay-get overlay 'magit-review-summary))
                            (overlays-in (point-min) (point-max))))
        ;; A stuck down-motion command crosses the comment block.
        (magit-review-test--goto "+line4-changed")
        (goto-char (line-beginning-position))
        (let ((commented-line (line-beginning-position))
              (this-command 'next-line))
          (setq magit-review--pre-command-line commented-line)
          (goto-char (line-end-position))  ; where a stuck motion parks point
          (magit-review--post-command)
          (should (> (line-beginning-position) commented-line)))
        ;; No adjustment on a line without a comment block.
        (magit-review-test--goto " line5")
        (goto-char (line-beginning-position))
        (let ((before (line-beginning-position))
              (this-command 'next-line))
          (setq magit-review--pre-command-line before)
          (magit-review--post-command)
          (should (= (line-beginning-position) before)))
        ;; Viewed toggle stores a hash and renders an annotation.
        (magit-review-test--goto "src/foo.el")
        (magit-review-toggle-file-viewed)
        (let ((entry (magit-review-session-file-entry session "src/foo.el")))
          (should (magit-review-file-entry-viewed entry))
          (should (magit-review-file-entry-hash entry)))))))

(provide 'magit-review-anchor-test)
;;; magit-review-anchor-test.el ends here
