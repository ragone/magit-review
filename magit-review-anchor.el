;;; magit-review-anchor.el --- Anchor comments in Magit diff buffers  -*- lexical-binding: t -*-

;; This file is part of magit-review.

;;; Commentary:

;; Translate point or the active region in a Magit diff buffer into a
;; stable comment anchor (file, side, line range), and translate a
;; stored anchor back into buffer positions after the buffer was
;; rebuilt.  Also compute content hashes for viewed tracking.

;;; Code:

(require 'magit-review-core)

;;; Section helpers

(defvar magit-review--file-sections-cache nil
  "When non-nil, the precomputed result of `magit-review--file-sections'.
Bound around a decoration pass so that per-comment lookups reuse
one section-tree walk.")

(defun magit-review--file-sections ()
  "Return all diff file sections in the current buffer, in order.
Exclude the file sections that make up a diffstat, which have no
hunk children."
  (or magit-review--file-sections-cache
      (let (result)
        (magit-map-sections
         (lambda (section)
           (when (and (magit-section-match 'file section)
                      (not (magit-section-match [file diffstat] section)))
             (push section result))))
        (nreverse result))))

(defun magit-review--file-section-candidates (file &optional old-file)
  "Return all file sections matching FILE, in buffer order.
Also match a section whose new path is OLD-FILE or whose rename
source is FILE.  A status buffer can return more than one match
when a file has both staged and unstaged changes."
  (cl-remove-if-not (lambda (section)
                      (or (equal (oref section value) file)
                          (and old-file (equal (oref section value) old-file))
                          (equal (oref section source) file)))
                    (magit-review--file-sections)))

(defun magit-review--file-section (file &optional old-file)
  "Return the first file section for FILE in the current buffer.
OLD-FILE is an alternative path to match, see
`magit-review--file-section-candidates'."
  (car (magit-review--file-section-candidates file old-file)))

(defun magit-review--meta-hunk-p (section)
  "Return non-nil when SECTION is a pseudo-hunk.
Magit inserts hunk sections whose value is (chmod) or (rename)
for mode-change and rename lines; they have no diff body.  Real
hunks carry (ABOUT RANGE...).  Same as `magit--meta-hunk-p',
which only exists in Magit 4.6 and later."
  (not (cdr (oref section value))))

(defun magit-review--hunk-sections (file-section)
  "Return the real hunk children of FILE-SECTION.
Exclude pseudo-hunks and combined hunks."
  (cl-remove-if-not (lambda (section)
                      (and (magit-section-match 'hunk section)
                           (not (magit-review--meta-hunk-p section))
                           (not (oref section combined))))
                    (oref file-section children)))

(defun magit-review--force-washed (section)
  "Wash SECTION now if its body was deferred.
Preserve the visibility of SECTION.  Only call this for explicit
user actions; rendering must never force a wash."
  (when (oref section washer)
    (if (oref section hidden)
        (progn (magit-section-show section)
               (magit-section-hide section))
      (magit-section--opportunistic-wash section))))

(defun magit-review--hunk-body-p (section pos)
  "Return non-nil if POS is inside the body of hunk SECTION."
  (and section
       (magit-section-match 'hunk section)
       (not (magit-review--meta-hunk-p section))
       (oref section content)
       (>= pos (oref section content))))

(defun magit-review--hunk-heading (section)
  "Return the first heading line of hunk SECTION."
  (save-excursion
    (goto-char (oref section start))
    (buffer-substring-no-properties (point) (line-end-position))))

(defun magit-review--line-contents (beg end)
  "Return up to 3 raw lines between positions BEG and END."
  (save-excursion
    (goto-char beg)
    (goto-char (line-beginning-position))
    (let (lines)
      (while (and (< (length lines) 3)
                  (<= (point) end)
                  (not (eobp)))
        (push (buffer-substring-no-properties (point) (line-end-position))
              lines)
        (forward-line 1))
      (nreverse lines))))

;;; Point/region -> anchor

(defun magit-review-anchor-at-point ()
  "Return an anchor plist for point or the active region.
The plist has the keys :level :file :old-file :side :line
:end-line :hunk-header and :line-contents.  Signal `user-error'
when the region cannot be anchored."
  (if (use-region-p)
      (magit-review--region-anchor (region-beginning) (region-end))
    (magit-review--point-anchor (point))))

(defun magit-review--point-anchor (pos)
  "Return the anchor plist for position POS."
  (let ((section (magit-section-at pos)))
    (cond
     ((magit-review--hunk-body-p section pos)
      (when (oref section combined)
        (user-error "Cannot comment on combined diff hunks"))
      (save-excursion
        (goto-char pos)
        (let* ((side (if (eq (char-after (line-beginning-position)) ?-)
                         'old
                       'new))
               (line (magit-diff-hunk-line section (eq side 'old))))
          (magit-review--hunk-anchor section side line nil pos pos))))
     ((and section (magit-section-match 'hunk section))
      ;; Hunk heading or pseudo-hunk: comment on the file.
      (magit-review--file-anchor (oref section parent)))
     ((and section (magit-section-match 'file section))
      (magit-review--file-anchor section))
     (t
      (list :level 'review)))))

(defun magit-review--file-anchor (file-section)
  "Return a file-level anchor for FILE-SECTION."
  (list :level 'file
        :file (oref file-section value)
        :old-file (oref file-section source)))

(defun magit-review--hunk-anchor (section side line end-line beg end)
  "Return a line or range anchor inside hunk SECTION.
SIDE, LINE and END-LINE are the coordinates; BEG and END are the
buffer positions the anchor covers."
  (let ((file-section (oref section parent)))
    (list :level (if end-line 'range 'line)
          :file (oref file-section value)
          :old-file (oref file-section source)
          :side side
          :line line
          :end-line end-line
          :hunk-header (magit-review--hunk-heading section)
          :line-contents (magit-review--line-contents beg end))))

(defun magit-review--region-anchor (beg end)
  "Return a range anchor for the region between BEG and END."
  (let* ((end (if (and (> end beg)
                       (save-excursion (goto-char end) (bolp)))
                  (1- end)
                end))
         (beg-section (magit-section-at beg))
         (end-section (magit-section-at end)))
    (unless (and (eq beg-section end-section)
                 (magit-review--hunk-body-p beg-section beg)
                 (magit-review--hunk-body-p end-section end))
      (user-error "Region must lie within a single hunk"))
    (when (oref beg-section combined)
      (user-error "Cannot comment on combined diff hunks"))
    (let ((all-removed t)
          first-new last-new)
      (save-excursion
        (goto-char beg)
        (goto-char (line-beginning-position))
        (while (and (<= (point) end) (not (eobp)))
          (unless (memq (char-after) '(?- ?\\))
            (setq all-removed nil)
            (unless first-new (setq first-new (point)))
            (setq last-new (point)))
          (forward-line 1)))
      (save-excursion
        (let (side line end-line)
          (if all-removed
              (progn
                (setq side 'old)
                (goto-char beg)
                (setq line (magit-diff-hunk-line beg-section t))
                (goto-char end)
                (setq end-line (magit-diff-hunk-line beg-section t)))
            (setq side 'new)
            (goto-char first-new)
            (setq line (magit-diff-hunk-line beg-section nil))
            (goto-char last-new)
            (setq end-line (magit-diff-hunk-line beg-section nil)))
          ;; Start the stored context lines at the first counted line,
          ;; so that `magit-review-locate-comment' compares the right
          ;; line when the region also covers removed lines.
          (magit-review--hunk-anchor beg-section side line
                                     (and (/= line end-line) end-line)
                                     (if all-removed beg (or first-new beg))
                                     end))))))

;;; Anchor -> buffer positions

(defun magit-review--covering-hunk (file-section side line)
  "Return the hunk in FILE-SECTION whose SIDE range covers LINE."
  (cl-find-if (lambda (hunk)
                (pcase-let ((`(,start ,count)
                             (if (eq side 'old)
                                 (oref hunk from-range)
                               (oref hunk to-range))))
                  (and start count
                       (<= start line)
                       (< line (+ start count)))))
              (magit-review--hunk-sections file-section)))

(defun magit-review--map-hunk-lines (hunk side fn)
  "Call FN on each line of HUNK counted in SIDE's file coordinates.
FN is called with the position of the beginning of the buffer
line and the line number, with point at that position.  Lines
that belong only to the other side and \\=`\\ No newline' markers
are skipped.  Stop and return FN's value as soon as it is
non-nil; return nil otherwise."
  (when (oref hunk content)
    (save-excursion
      (goto-char (oref hunk content))
      (let ((line (car (if (eq side 'old)
                           (oref hunk from-range)
                         (oref hunk to-range))))
            (skip (list (if (eq side 'old) ?+ ?-) ?\\))
            (end (oref hunk end))
            result)
        (while (and (not result) (< (point) end))
          (unless (memq (char-after) skip)
            (setq result (funcall fn (point) line))
            (cl-incf line))
          (forward-line 1))
        result))))

(defun magit-review--hunk-line-pos (hunk side line)
  "Return the position of LINE (SIDE coordinates) in HUNK, or nil.
The returned position is the beginning of the buffer line."
  (magit-review--map-hunk-lines
   hunk side (lambda (pos n) (and (= n line) pos))))

(defun magit-review-locate-comment (comment)
  "Locate COMMENT in the current buffer.
Return a plist (:beg BEG :end END :state STATE).  STATE is `file'
for file-level comments, `ok' for a clean match, and `moved' when
the position resolves but the line content changed.  When the file
appears more than once, as in a status buffer with staged and
unstaged changes, prefer the section whose content matches.
Return nil when the comment is orphaned."
  (unless (eq (magit-review-comment-level comment) 'review)
    (let ((candidates (magit-review--file-section-candidates
                       (magit-review-comment-file comment)
                       (magit-review-comment-old-file comment)))
          (fallback nil))
      (catch 'located
        (dolist (file-section candidates)
          (when-let* ((location
                       (magit-review--locate-in-file comment file-section)))
            (if (memq (plist-get location :state) '(ok file))
                (throw 'located location)
              (unless fallback
                (setq fallback location)))))
        fallback))))

(defun magit-review--locate-in-file (comment file-section)
  "Locate COMMENT inside FILE-SECTION, or return nil.
When the stored line number no longer matches the stored line
content, fall back to a content search, so comments follow their
lines when the diff shifts."
  (if (eq (magit-review-comment-level comment) 'file)
      (save-excursion
        (goto-char (oref file-section start))
        (list :beg (point) :end (line-end-position) :state 'file))
    (let ((exact (magit-review--locate-at-line comment file-section)))
      (if (and exact (eq (plist-get exact :state) 'ok))
          exact
        (or (magit-review--locate-by-content comment file-section)
            exact)))))

(defun magit-review--locate-at-line (comment file-section)
  "Locate COMMENT inside FILE-SECTION at its stored line number."
  (let* ((side (magit-review-comment-side comment))
         (line (magit-review-comment-line comment))
         (end-line (or (magit-review-comment-end-line comment) line))
         (hunk (magit-review--covering-hunk file-section side line))
         (beg (and hunk (magit-review--hunk-line-pos hunk side line))))
    (when beg
      (let* ((end-bol (or (magit-review--hunk-line-pos hunk side end-line)
                          beg))
             (end (save-excursion
                    (goto-char end-bol)
                    (line-end-position)))
             (expected (car (magit-review-comment-line-contents comment)))
             (actual (save-excursion
                       (goto-char beg)
                       (buffer-substring-no-properties
                        (point) (line-end-position)))))
        (list :beg beg :end end
              :state (if (or (null expected) (equal expected actual))
                         'ok
                       'moved))))))

(defun magit-review--locate-by-content (comment file-section)
  "Locate COMMENT inside FILE-SECTION by its stored line content.
Search the hunks for the first stored context line and pick the
occurrence closest to the stored line number.  On success, update
the comment's line numbers to the new position and return a
location plist with state `ok'."
  (when-let* ((expected (car (magit-review-comment-line-contents comment)))
              (target (magit-review-comment-line comment)))
    (let* ((side (magit-review-comment-side comment))
           (span (if (magit-review-comment-end-line comment)
                     (- (magit-review-comment-end-line comment)
                        (magit-review-comment-line comment))
                   0))
           best best-hunk best-distance)
      (dolist (hunk (magit-review--hunk-sections file-section))
        (magit-review--map-hunk-lines
         hunk side
         (lambda (pos n)
           (when (and (equal (buffer-substring-no-properties
                              pos (line-end-position))
                             expected)
                      (or (null best-distance)
                          (< (abs (- n target)) best-distance)))
             (setq best (cons pos n)
                   best-hunk hunk
                   best-distance (abs (- n target))))
           nil)))
      (when best
        (let* ((beg (car best))
               (new-line (cdr best))
               (end-bol (or (and (> span 0)
                                 (magit-review--hunk-line-pos
                                  best-hunk side (+ new-line span)))
                            beg))
               (end (save-excursion
                      (goto-char end-bol)
                      (line-end-position))))
          ;; Self-heal: store the position the content was found at.
          (setf (magit-review-comment-line comment) new-line)
          (when (magit-review-comment-end-line comment)
            (setf (magit-review-comment-end-line comment)
                  (+ new-line span)))
          (when magit-review--session
            (magit-review--touch magit-review--session))
          (list :beg beg :end end :state 'ok))))))

;;; Content hashing

(defun magit-review-hunk-hash (hunk)
  "Return the sha1 of HUNK's text, including its heading."
  (secure-hash 'sha1
               (buffer-substring-no-properties (oref hunk start)
                                               (oref hunk end))))

(defun magit-review-file-hash (file-section &optional hunk-hashes)
  "Return the sha1 of FILE-SECTION's diff content.
Return nil when the section body is not washed yet.  HUNK-HASHES,
when given, are the precomputed `magit-review-hunk-hash' values
of the section's hunks."
  (unless (oref file-section washer)
    (secure-hash 'sha1
                 (apply #'concat
                        (or hunk-hashes
                            (mapcar #'magit-review-hunk-hash
                                    (magit-review--hunk-sections
                                     file-section)))))))

(provide 'magit-review-anchor)
;;; magit-review-anchor.el ends here
