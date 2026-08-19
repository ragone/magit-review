;;; magit-review-core.el --- Data model and store for magit-review  -*- lexical-binding: t -*-

;; This file is part of magit-review.

;;; Commentary:

;; Data model (sessions, file entries, comments), comment types,
;; faces, the JSON session store, and session keying derived from
;; the identity of a Magit diff buffer.

;;; Code:

(require 'cl-lib)
(require 'magit)

;;; Magit compatibility

;; Magit 4.6 renamed the buffer-local variables this package reads.
;; The old names of `magit-buffer-diff-typearg',
;; `magit-buffer-diff-range-oids', and `magit-buffer-revision-oid'
;; survive there as obsolete aliases, but `magit-buffer-range' got no
;; forward alias, so on an older Magit define aliases for all of them.
(defvar magit-buffer-diff-range)
(defvar magit-buffer-diff-range-oids)
(defvar magit-buffer-diff-typearg)
(defvar magit-buffer-revision-oid)
(unless (boundp 'magit-buffer-diff-range)
  (defvaralias 'magit-buffer-diff-range 'magit-buffer-range)
  (defvaralias 'magit-buffer-diff-range-oids 'magit-buffer-range-hashed)
  (defvaralias 'magit-buffer-diff-typearg 'magit-buffer-typearg)
  (defvaralias 'magit-buffer-revision-oid 'magit-buffer-revision-hash))

;;; Group, options, faces

(defgroup magit-review nil
  "Code review layer for Magit diff buffers."
  :group 'magit-extensions
  :prefix "magit-review-")

(defcustom magit-review-store-directory
  (locate-user-emacs-file "magit-review/")
  "Directory in which review session files are stored."
  :group 'magit-review
  :type 'directory)

(defcustom magit-review-comment-types
  '((none       ""           "General comment"                        magit-review-type-none)
    (issue      "issue"      "A problem that must be fixed"           magit-review-type-issue)
    (suggestion "suggestion" "A concrete improvement proposal"        magit-review-type-suggestion)
    (question   "question"   "Something unclear that needs an answer" magit-review-type-question)
    (note       "note"       "Neutral observation, no action needed"  magit-review-type-note)
    (praise     "praise"     "Something done well"                    magit-review-type-praise))
  "Available comment types.
Each element has the form (ID LABEL DEFINITION FACE).  ID is a
symbol, LABEL is the short string shown in the buffer and in
exports, DEFINITION explains the type, and FACE is used to
display the label."
  :group 'magit-review
  :type '(repeat (list (symbol :tag "Id")
                       (string :tag "Label")
                       (string :tag "Definition")
                       (face :tag "Face"))))

(defcustom magit-review-auto-resume t
  "Whether to resume an existing review session automatically.
When non-nil, opening a Magit diff buffer for which a session
file exists enables `magit-review-mode' in that buffer.  A new
session is never created automatically."
  :group 'magit-review
  :type 'boolean)

(defface magit-review-type-none
  '((t :inherit default))
  "Face for the `none' comment type."
  :group 'magit-review)

(defface magit-review-type-issue
  '((t :inherit error))
  "Face for the `issue' comment type."
  :group 'magit-review)

(defface magit-review-type-suggestion
  '((t :inherit warning))
  "Face for the `suggestion' comment type."
  :group 'magit-review)

(defface magit-review-type-question
  '((t :inherit font-lock-constant-face))
  "Face for the `question' comment type."
  :group 'magit-review)

(defface magit-review-type-note
  '((t :inherit shadow))
  "Face for the `note' comment type."
  :group 'magit-review)

(defface magit-review-type-praise
  '((t :inherit success))
  "Face for the `praise' comment type."
  :group 'magit-review)

(defface magit-review-comment
  '((((class color) (background light)) :background "#f3e8ee" :extend t)
    (((class color) (background dark))  :background "#3a2f36" :extend t))
  "Face for the body of an inline comment block."
  :group 'magit-review)

(defface magit-review-heading-annotation
  '((t :inherit shadow))
  "Face for review annotations on file and hunk headings."
  :group 'magit-review)

(defface magit-review-author
  '((t :inherit bold))
  "Face for the author in a comment header."
  :group 'magit-review)

(defface magit-review-date
  '((t :inherit (italic shadow)))
  "Face for the date and status markers in a comment header."
  :group 'magit-review)

(defface magit-review-badge
  '((((supports (:box t))) :box (:line-width (-1 . -1)))
    (t :inverse-video t))
  "Face layered over a comment-type label to draw it as a badge.
The negative box line width keeps the line height unchanged.  On
displays without box support the badge uses inverse video."
  :group 'magit-review)

(defface magit-review-commented-line
  '((t :inherit magit-diff-context-highlight))
  "Face used to mark commented lines on terminal displays."
  :group 'magit-review)

(defun magit-review-type-spec (type)
  "Return the (ID LABEL DEFINITION FACE) entry for TYPE.
Fall back to a generic entry when TYPE is not configured."
  (or (assq (or type 'none) magit-review-comment-types)
      (list type (symbol-name type) "" 'magit-review-type-none)))

(defun magit-review-type-label (type)
  "Return the label string for comment TYPE."
  (nth 1 (magit-review-type-spec type)))

(defun magit-review-type-definition (type)
  "Return the definition string for comment TYPE."
  (nth 2 (magit-review-type-spec type)))

(defun magit-review-type-face (type)
  "Return the face for comment TYPE."
  (nth 3 (magit-review-type-spec type)))

;;; Structs

(cl-defstruct (magit-review-session
               (:constructor magit-review-session-create)
               (:copier nil))
  key         ; string, sha1 of "TOPLEVEL|SPEC"; also the file name
  repo        ; abbreviated absolute toplevel path
  spec        ; plist, see `magit-review--diff-spec'
  range-oids  ; string or nil, metadata only, never part of the key
  notes       ; string or nil, review-level summary
  files       ; hash table, path -> magit-review-file-entry
  comments    ; list of magit-review-comment, insertion order
  created-at
  updated-at
  dirty-p)    ; not serialized

(cl-defstruct (magit-review-file-entry
               (:constructor magit-review-file-entry-create)
               (:copier nil))
  viewed        ; boolean
  hash          ; sha1 of the file's diff content when viewed was set
  viewed-hunks) ; list of hunk sha1 strings

(cl-defstruct (magit-review-comment
               (:constructor magit-review-comment-create)
               (:copier nil))
  id            ; string
  level         ; symbol: line | range | file | review
  file          ; new path relative to toplevel, nil for review level
  old-file      ; source path on rename, else nil
  side          ; symbol old | new, nil for file/review level
  line          ; integer in old/new file coordinates, per side
  end-line      ; integer or nil (nil for line level)
  type          ; symbol, an id from `magit-review-comment-types'
  content       ; string
  author        ; string
  created-at
  updated-at
  hunk-header   ; string, the @@ line, re-anchoring context
  line-contents ; list of raw diff-line strings (max 3)
  lifecycle)    ; symbol, always `local' in v1

(defun magit-review--timestamp ()
  "Return the current time as an ISO 8601 string."
  (format-time-string "%FT%T%z"))

(defun magit-review--comment-id ()
  "Return a new unique comment id."
  (format "%08x-%04x" (floor (float-time)) (random 65536)))

(defun magit-review-comment-from-anchor (anchor content type author)
  "Build a comment struct from the ANCHOR plist.
CONTENT, TYPE, and AUTHOR fill the corresponding slots."
  (let ((now (magit-review--timestamp)))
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
     :author author
     :created-at now
     :updated-at now
     :hunk-header (plist-get anchor :hunk-header)
     :line-contents (plist-get anchor :line-contents)
     :lifecycle 'local)))

;;; Session keying

(defun magit-review--buffer-supported-p ()
  "Return non-nil when the current buffer supports reviews."
  (derived-mode-p 'magit-diff-mode 'magit-status-mode))

(defun magit-review--diff-spec ()
  "Return a plist identifying the current buffer's diff, or nil.
Must be called in a `magit-diff-mode', `magit-revision-mode', or
`magit-status-mode' buffer.  Status buffers and staged, unstaged,
and working-tree diff buffers all share one `worktree' spec, so
one session covers the uncommitted work of a repository."
  (cond
   ((derived-mode-p 'magit-revision-mode)
    (list :kind 'revision
          :rev (or magit-buffer-revision-oid magit-buffer-revision)))
   ((derived-mode-p 'magit-diff-mode)
    (if magit-buffer-diff-range
        (list :kind 'range
              :range magit-buffer-diff-range
              :typearg magit-buffer-diff-typearg)
      (list :kind 'worktree)))
   ((derived-mode-p 'magit-status-mode)
    (list :kind 'worktree))))

(defun magit-review--session-key (toplevel spec)
  "Return the session key for TOPLEVEL and SPEC."
  (secure-hash 'sha1 (format "%s|%S" (file-truename toplevel) spec)))

;;; Store

(defvar magit-review--sessions (make-hash-table :test #'equal)
  "Cache of loaded sessions, keyed by session key.")

(defvar-local magit-review--session nil
  "The review session attached to this diff buffer, or nil.")

(defvar magit-review--save-timer nil)

(defun magit-review--session-file (key)
  "Return the store file for the session with KEY."
  (expand-file-name (concat key ".json") magit-review-store-directory))

(defun magit-review--spec-to-alist (spec)
  "Convert SPEC plist to an alist for JSON serialization."
  (let (result)
    (while spec
      (let ((prop (pop spec))
            (value (pop spec)))
        (push (cons (intern (substring (symbol-name prop) 1))
                    (cond ((null value) :null)
                          ((symbolp value) (symbol-name value))
                          (t value)))
              result)))
    (nreverse result)))

(defun magit-review--spec-from-alist (alist)
  "Convert ALIST back to a spec plist."
  (let (result)
    (pcase-dolist (`(,key . ,value) alist)
      (push (intern (concat ":" (symbol-name key))) result)
      (push (if (and (stringp value) (memq key '(kind)))
                (intern value)
              value)
            result))
    (nreverse result)))

(defun magit-review--comment-to-alist (comment)
  "Convert COMMENT struct to an alist for JSON serialization."
  (let ((side (magit-review-comment-side comment)))
    `((id            . ,(magit-review-comment-id comment))
      (level         . ,(symbol-name (magit-review-comment-level comment)))
      (file          . ,(or (magit-review-comment-file comment) :null))
      (old-file      . ,(or (magit-review-comment-old-file comment) :null))
      (side          . ,(if side (symbol-name side) :null))
      (line          . ,(or (magit-review-comment-line comment) :null))
      (end-line      . ,(or (magit-review-comment-end-line comment) :null))
      (type          . ,(symbol-name (or (magit-review-comment-type comment) 'none)))
      (content       . ,(magit-review-comment-content comment))
      (author        . ,(magit-review-comment-author comment))
      (created-at    . ,(magit-review-comment-created-at comment))
      (updated-at    . ,(magit-review-comment-updated-at comment))
      (hunk-header   . ,(or (magit-review-comment-hunk-header comment) :null))
      (line-contents . ,(vconcat (magit-review-comment-line-contents comment)))
      (lifecycle     . ,(symbol-name (or (magit-review-comment-lifecycle comment)
                                         'local))))))

(defun magit-review--comment-from-alist (alist)
  "Convert ALIST back to a comment struct."
  (let ((get (lambda (key) (alist-get key alist)))
        (sym (lambda (value) (and value (intern value)))))
    (magit-review-comment-create
     :id            (funcall get 'id)
     :level         (funcall sym (funcall get 'level))
     :file          (funcall get 'file)
     :old-file      (funcall get 'old-file)
     :side          (funcall sym (funcall get 'side))
     :line          (funcall get 'line)
     :end-line      (funcall get 'end-line)
     :type          (or (funcall sym (funcall get 'type)) 'none)
     :content       (or (funcall get 'content) "")
     :author        (funcall get 'author)
     :created-at    (funcall get 'created-at)
     :updated-at    (funcall get 'updated-at)
     :hunk-header   (funcall get 'hunk-header)
     :line-contents (funcall get 'line-contents)
     :lifecycle     (or (funcall sym (funcall get 'lifecycle)) 'local))))

(defun magit-review--session-to-json (session)
  "Serialize SESSION to a JSON string."
  (let (files)
    (maphash (lambda (path entry)
               (push `((path . ,path)
                       (viewed . ,(if (magit-review-file-entry-viewed entry)
                                      t
                                    :false))
                       (hash . ,(or (magit-review-file-entry-hash entry) :null))
                       (viewed-hunks
                        . ,(vconcat (magit-review-file-entry-viewed-hunks entry))))
                     files))
             (magit-review-session-files session))
    (json-serialize
     `((version    . 1)
       (repo       . ,(magit-review-session-repo session))
       (spec       . ,(magit-review--spec-to-alist
                       (magit-review-session-spec session)))
       (range-oids . ,(or (magit-review-session-range-oids session) :null))
       (notes      . ,(or (magit-review-session-notes session) :null))
       (created-at . ,(magit-review-session-created-at session))
       (updated-at . ,(magit-review-session-updated-at session))
       (files      . ,(vconcat (nreverse files)))
       (comments   . ,(vconcat (mapcar #'magit-review--comment-to-alist
                                       (magit-review-session-comments session))))))))

(defun magit-review--session-from-json (key string)
  "Deserialize STRING into a session struct with KEY."
  (let* ((data (json-parse-string string
                                  :object-type 'alist
                                  :array-type 'list
                                  :null-object nil
                                  :false-object nil))
         (files (make-hash-table :test #'equal)))
    (dolist (entry (alist-get 'files data))
      (puthash (alist-get 'path entry)
               (magit-review-file-entry-create
                :viewed (alist-get 'viewed entry)
                :hash (alist-get 'hash entry)
                :viewed-hunks (alist-get 'viewed-hunks entry))
               files))
    (magit-review-session-create
     :key key
     :repo (alist-get 'repo data)
     :spec (magit-review--spec-from-alist (alist-get 'spec data))
     :range-oids (alist-get 'range-oids data)
     :notes (alist-get 'notes data)
     :files files
     :comments (mapcar #'magit-review--comment-from-alist
                       (alist-get 'comments data))
     :created-at (alist-get 'created-at data)
     :updated-at (alist-get 'updated-at data))))

(defun magit-review-session-load (key)
  "Return the session with KEY, from cache or disk, or nil."
  (or (gethash key magit-review--sessions)
      (let ((file (magit-review--session-file key)))
        (when (file-readable-p file)
          (let ((session (magit-review--session-from-json
                          key
                          (with-temp-buffer
                            (insert-file-contents file)
                            (buffer-string)))))
            (puthash key session magit-review--sessions)
            session)))))

(defun magit-review-session-save (session)
  "Write SESSION to its file atomically."
  (make-directory magit-review-store-directory t)
  (let* ((file (magit-review--session-file (magit-review-session-key session)))
         (temp (make-temp-file "magit-review" nil ".json"
                               (magit-review--session-to-json session))))
    (rename-file temp file t))
  (setf (magit-review-session-dirty-p session) nil))

(defun magit-review-session-exists-p (key)
  "Return non-nil when a session with KEY is cached or stored."
  (or (gethash key magit-review--sessions)
      (file-exists-p (magit-review--session-file key))))

(defun magit-review-session-get-or-create (toplevel spec &optional range-oids)
  "Return the session for TOPLEVEL and SPEC, creating it if needed.
RANGE-OIDS seeds the metadata slot of a newly created session."
  (let ((key (magit-review--session-key toplevel spec)))
    (or (magit-review-session-load key)
        (let ((now (magit-review--timestamp)))
          (puthash key
                   (magit-review-session-create
                    :key key
                    :repo (abbreviate-file-name toplevel)
                    :spec spec
                    :range-oids range-oids
                    :files (make-hash-table :test #'equal)
                    :comments nil
                    :created-at now
                    :updated-at now)
                   magit-review--sessions)))))

(defun magit-review-session-delete (session)
  "Delete SESSION from disk and from the cache."
  (let ((key (magit-review-session-key session)))
    (remhash key magit-review--sessions)
    (let ((file (magit-review--session-file key)))
      (when (file-exists-p file)
        (delete-file file)))))

(defun magit-review--all-sessions ()
  "Return all stored sessions, cached instances preferred."
  (when (file-directory-p magit-review-store-directory)
    (delq nil
          (mapcar (lambda (file)
                    (let ((key (file-name-base file)))
                      (condition-case nil
                          (magit-review-session-load key)
                        (error nil))))
                  (directory-files magit-review-store-directory t "\\.json\\'")))))

(defun magit-review--touch (session)
  "Mark SESSION as modified and schedule a save."
  (setf (magit-review-session-updated-at session) (magit-review--timestamp))
  (setf (magit-review-session-dirty-p session) t)
  (magit-review--schedule-save))

(defun magit-review--schedule-save ()
  "Schedule a coalesced save of all dirty sessions."
  (unless magit-review--save-timer
    (setq magit-review--save-timer
          (run-with-idle-timer 1 nil #'magit-review--flush-saves))))

(defun magit-review--flush-saves ()
  "Save all dirty sessions now."
  (when magit-review--save-timer
    (cancel-timer magit-review--save-timer)
    (setq magit-review--save-timer nil))
  (maphash (lambda (_key session)
             (when (magit-review-session-dirty-p session)
               (magit-review-session-save session)))
           magit-review--sessions))

(add-hook 'kill-emacs-hook #'magit-review--flush-saves)

;;; Session mutation

(defun magit-review-session-add-comment (session comment)
  "Add COMMENT to SESSION."
  (setf (magit-review-session-comments session)
        (nconc (magit-review-session-comments session) (list comment)))
  (magit-review--touch session))

(defun magit-review-session-remove-comment (session id)
  "Remove the comment with ID from SESSION."
  (setf (magit-review-session-comments session)
        (cl-delete id (magit-review-session-comments session)
                   :key #'magit-review-comment-id :test #'equal))
  (magit-review--touch session))

(defun magit-review-session-comment (session id)
  "Return the comment with ID in SESSION, or nil."
  (cl-find id (magit-review-session-comments session)
           :key #'magit-review-comment-id :test #'equal))

(defun magit-review-session-file-entry (session path &optional create)
  "Return the file entry for PATH in SESSION.
When CREATE is non-nil, create a missing entry."
  (or (gethash path (magit-review-session-files session))
      (and create
           (puthash path (magit-review-file-entry-create)
                    (magit-review-session-files session)))))

(defun magit-review-session-file-comments (session path)
  "Return SESSION's comments on PATH, in insertion order."
  (cl-remove-if-not (lambda (comment)
                      (equal (magit-review-comment-file comment) path))
                    (magit-review-session-comments session)))

(defun magit-review-session-viewed-count (session)
  "Return the number of files marked viewed in SESSION."
  (let ((count 0))
    (maphash (lambda (_path entry)
               (when (magit-review-file-entry-viewed entry)
                 (cl-incf count)))
             (magit-review-session-files session))
    count))

(provide 'magit-review-core)
;;; magit-review-core.el ends here
