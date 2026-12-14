;;; test-quiet-pull.el --- A pull without changes stays cheap -*- lexical-binding: t; -*-

;; Usage: emacs --batch -L . -l ert -l test-quiet-pull.el -f ert-run-tests-batch-and-exit
;;
;; Orgist pulls every 5 minutes, and most pulls bring no change.  Such
;; a pull used to scan every project file twice for the pull guard
;; and run git three times for history, under a garbage collection
;; limit lower than the user's: with 15 files and a 437 MB heap, Emacs
;; paused for about a second (measured 2026-11-25).  A pull with no
;; changes now runs neither, and a pull with changes keeps every check.

(add-to-list 'load-path
             (expand-file-name "~/.emacs.d/elpaca/builds/request"))
(dolist (dir '("~/.emacs.d/elpaca/builds/org-sync-confirm"
               "~/.emacs.d/elpaca/sources/org-sync-confirm"))
  (when (file-directory-p (expand-file-name dir))
    (add-to-list 'load-path (expand-file-name dir))))
(add-to-list 'load-path default-directory)
(require 'test-isolation)
(require 'ert)
(require 'cl-lib)
(require 'orgist)

(defconst orgist-quiet-test--proj
  ":PROPERTIES:
:ID:       PROJ1
:TODOIST-PROJECT:
:END:
#+TITLE: Proj
* TODO Keep
:PROPERTIES:
:ID:       T1
:TODOIST-ORDER: a0
:END:
")

(defmacro orgist-quiet-test--with-base (&rest body)
  "Run BODY with a throwaway base dir holding Proj.org and a sync token.
History is on.  Buffers visiting the files are killed afterwards."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "orgist-quiet-" t)))
          (orgist-base-dir dir)
          (orgist-snapshot-file (expand-file-name "snapshots.el" dir))
          (orgist-sync-token-filename (expand-file-name "sync_token" dir))
          (orgist-labels-file (expand-file-name "labels.el" dir))
          (orgist-log-file nil)
          (orgist-history t)
          (orgist-history-directory nil)
          (orgist--history-cache nil)
          (orgist-snapshots (make-hash-table :test 'equal))
          (orgist--snapshot-count-on-disk nil)
          (orgist-reminders nil)
          (orgist-labels nil)
          (orgist-sync-comments nil)
          (orgist-sync-attachments nil)
          (orgist-sync-completed-tasks t)
          (orgist-sync-project-filter nil)
          (orgist-enable-write-back t)
          (orgist-project-buffer-cache nil)
          (orgist-bearer-token "test-token")
          (orgist-sync-mutex nil)
          (orgist--pull-counts nil)
          (orgist--last-pull-time nil)
          (org-sync-safety-timestamp-resolution 0))
     (with-temp-file (expand-file-name "Proj.org" dir) (insert orgist-quiet-test--proj))
     (with-temp-file orgist-sync-token-filename (insert "token-1"))
     (unwind-protect
         (progn ,@body)
       (dolist (buf (buffer-list))
         (when (and (buffer-file-name buf)
                    (string-prefix-p (expand-file-name dir) (expand-file-name (buffer-file-name buf))))
           (with-current-buffer buf (set-buffer-modified-p nil))
           (kill-buffer buf)))
       (delete-directory dir t))))

(defun orgist-quiet-test--response (token &rest items)
  "A Sync API response with TOKEN and ITEMS, and no other change."
  `((sync_token . ,token) (full_sync . :json-false)
    (projects . []) (sections . []) (items . ,(vconcat items))
    (labels . []) (reminders . []) (collaborators . [])))

(defun orgist-quiet-test--task (id content)
  "A Todoist item alist for task ID with CONTENT in project PROJ1."
  `((id . ,id) (content . ,content) (description . "")
    (project_id . "PROJ1") (section_id . nil) (parent_id . nil)
    (checked . nil) (priority . 1) (labels . []) (child_order . 0) (order_key . "a0")
    (added_at . "2026-01-01T10:00:00Z")))

(defun orgist-quiet-test--cycle (response)
  "Run one auto-pull cycle, as the timer does, answered with RESPONSE.
Returns a plist of what it did: :inventories, the guard's scans of the
project files; :processes, the processes it started; :spawned, the
background pulls it chained."
  (let ((inventories 0)
        (processes 0)
        (spawned nil)
        (inventory (symbol-function 'orgist--inventory))
        (call (symbol-function 'call-process))
        (make (symbol-function 'make-process)))
    (cl-letf (((symbol-function 'orgist-remote)
               (cl-function
                (lambda (operation &key success &allow-other-keys)
                  (should (eq operation 'sync))
                  (funcall success :data response))))
              ((symbol-function 'orgist--inventory)
               (lambda () (cl-incf inventories) (funcall inventory)))
              ((symbol-function 'call-process)
               (lambda (&rest args) (cl-incf processes) (apply call args)))
              ((symbol-function 'make-process)
               (lambda (&rest args) (cl-incf processes) (apply make args)))
              ((symbol-function 'orgist--run-subprocess)
               (lambda (plist) (push (plist-get plist :name) spawned) nil))
              ((symbol-function 'orgist-completed-tasks-available-p) #'always)
              ((symbol-function 'orgist--start-auto-pull) #'ignore))
      ;; A pull chains the background pulls only in an interactive Emacs.
      (let ((noninteractive nil))
        (orgist--auto-pull)))
    (list :inventories inventories :processes processes :spawned spawned)))

(defun orgist-quiet-test--mtime (file)
  (file-attribute-modification-time (file-attributes file)))

(defun orgist-quiet-test--age (file)
  "Set FILE's modification time 100 seconds back."
  (set-file-times file (time-subtract nil 100)))

(defun orgist-quiet-test--subjects ()
  "Return the subjects of the history's records, newest first."
  (mapcar #'caddr (org-sync-safety-history-log (orgist--history))))

(ert-deftest orgist-quiet-pull/no-change-pull-runs-no-guard-and-no-git ()
  "A pull with no changes scans no file and starts no process."
  (skip-unless (executable-find org-sync-safety-git-program))
  (orgist-quiet-test--with-base
    ;; The first record of a session runs git and keeps the files' state.
    (should (orgist--history-checkpoint "First"))
    (orgist-quiet-test--age orgist-sync-token-filename)
    (let ((token-time (orgist-quiet-test--mtime orgist-sync-token-filename))
          (cycle (orgist-quiet-test--cycle (orgist-quiet-test--response "token-1"))))
      (should (= 0 (plist-get cycle :inventories)))
      (should (= 0 (plist-get cycle :processes)))
      ;; The completed-tasks pull still starts, without a record before it.
      (should (equal '("orgist-completed") (plist-get cycle :spawned)))
      (should (equal token-time (orgist-quiet-test--mtime orgist-sync-token-filename)))
      (should (equal '("First") (orgist-quiet-test--subjects)))
      (should orgist--last-pull-time)
      (should-not orgist-sync-mutex))))

(ert-deftest orgist-quiet-pull/cursor-moves-alone-start-no-process ()
  "A new sync token or completed-tasks cursor alone starts no process.
Todoist hands out a new token about once an hour with no change, and
the completed-tasks pull moves its cursor every time."
  (skip-unless (executable-find org-sync-safety-git-program))
  (orgist-quiet-test--with-base
    (orgist-save-completed-pull-timestamp)
    (should (orgist--history-checkpoint "First"))
    (with-temp-file (orgist--completed-pull-timestamp-file)
      (insert "2026-12-02T12:00:00Z"))
    (let ((cycle (orgist-quiet-test--cycle (orgist-quiet-test--response "token-2"))))
      (should (= 0 (plist-get cycle :processes)))
      (should (equal "token-2" (orgist--file-text orgist-sync-token-filename)))
      (should (equal '("First") (orgist-quiet-test--subjects))))))

(ert-deftest orgist-quiet-pull/pull-with-changes-keeps-the-guard-and-history ()
  "A pull with a change scans the files before and after, and records its result."
  (skip-unless (executable-find org-sync-safety-git-program))
  (orgist-quiet-test--with-base
    (should (orgist--history-checkpoint "First"))
    (let ((cycle (orgist-quiet-test--cycle
                  (orgist-quiet-test--response
                   "token-2" (orgist-quiet-test--task "T1" "Kept")))))
      (should (= 2 (plist-get cycle :inventories)))
      (should (> (plist-get cycle :processes) 0))
      (should (string-match-p "^\\* TODO Kept$"
                              (orgist--file-text (expand-file-name "Proj.org" orgist-base-dir))))
      (should (equal "token-2" (orgist--file-text orgist-sync-token-filename)))
      (should (equal "Pull: 0 projects, 0 sections, 1 items"
                     (car (orgist-quiet-test--subjects)))))))

(ert-deftest orgist-quiet-pull/pull-never-lowers-gc-limits ()
  "A pull raises the garbage collection limits it finds, and never lowers them."
  (orgist-quiet-test--with-base
    (let ((seen nil))
      (cl-letf (((symbol-function 'orgist--apply-pull)
                 (lambda (&rest _) (push (list gc-cons-threshold gc-cons-percentage) seen))))
        (let ((gc-cons-threshold (* 1024 1024 1024))
              (gc-cons-percentage 0.5))
          (orgist-quiet-test--cycle (orgist-quiet-test--response "token-1")))
        (let ((gc-cons-threshold 800000)
              (gc-cons-percentage 0.9))
          (orgist-quiet-test--cycle (orgist-quiet-test--response "token-1"))))
      (should (equal (nreverse seen)
                     `((,(* 1024 1024 1024) 0.6) (,(* 100 1024 1024) 0.9)))))))

(ert-deftest orgist-quiet-pull/same-sync-token-is-not-rewritten ()
  "Saving the token the file already holds leaves the file alone."
  (orgist-quiet-test--with-base
    (orgist-quiet-test--age orgist-sync-token-filename)
    (let ((before (orgist-quiet-test--mtime orgist-sync-token-filename)))
      (orgist-save-sync-token "token-1")
      (should (equal before (orgist-quiet-test--mtime orgist-sync-token-filename)))
      (orgist-save-sync-token "token-2")
      (should-not (equal before (orgist-quiet-test--mtime orgist-sync-token-filename)))
      (should (equal "token-2" (orgist--file-text orgist-sync-token-filename))))))

(ert-deftest orgist-quiet-pull/subprocess-leaves-unchanged-snapshots-alone ()
  "A subprocess whose snapshots did not change does not rewrite the file.
It still hands back an empty delta.  The completed-tasks pull saves its
snapshots on every run, and the file is 2 MB on real data."
  (let* ((dir (make-temp-file "orgist-quiet-snapshots-" t))
         (orgist-snapshot-file (expand-file-name "snapshots.el" dir))
         (delta-file (expand-file-name "delta.el" dir))
         (orgist-snapshots (make-hash-table :test 'equal))
         (orgist--snapshot-count-on-disk nil)
         (orgist--snapshot-delta-file nil)
         (orgist-log-file nil))
    (unwind-protect
        (progn
          (puthash "A" (list :content "a") orgist-snapshots)
          (orgist-save-snapshots)
          (orgist-quiet-test--age orgist-snapshot-file)
          (let ((before (orgist-quiet-test--mtime orgist-snapshot-file))
                (orgist--snapshot-base (orgist--copy-snapshots orgist-snapshots))
                (orgist--snapshot-delta-file delta-file))
            (orgist-save-snapshots)
            (should (equal before (orgist-quiet-test--mtime orgist-snapshot-file)))
            (should (file-exists-p delta-file))
            (should-not (orgist--read-snapshot-delta delta-file))
            (puthash "A" (list :content "b") orgist-snapshots)
            (orgist-save-snapshots)
            (should-not (equal before (orgist-quiet-test--mtime orgist-snapshot-file)))
            (should (equal (orgist--read-snapshot-delta delta-file) '(("A" :content "b"))))))
      (delete-directory dir t))))

(provide 'test-quiet-pull)
;;; test-quiet-pull.el ends here
