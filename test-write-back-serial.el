;;; test-write-back-serial.el --- One write-back at a time -*- lexical-binding: t; -*-

;; Usage: emacs --batch -L . -l ert -l test-write-back-serial.el -f ert-run-tests-batch-and-exit
;;
;; A write-back waits for Todoist's answer in `accept-process-output',
;; which runs timers and process filters.  Each save queues a
;; write-back on a timer, so a second write-back used to start inside
;; the first one's wait.  It compared the files with snapshots the first
;; had not advanced yet, and sent the same commands again.  On
;; 2026-12-15 three saves in a row sent one batch three times: a
;; repeating task was closed three times, and its note was added three
;; times.  Write-backs now run one at a time; a request made meanwhile
;; runs once the current write-back ends.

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
(require 'json)
(require 'orgist)

(defconst orgist-serial-test--proj
  ":PROPERTIES:
:ID:       PROJ1
:TODOIST-PROJECT:
:END:
#+TITLE: Proj
* TODO Alpha
:PROPERTIES:
:ID:       6a1
:TODOIST-ORDER: a1
:END:
* TODO Bravo
:PROPERTIES:
:ID:       6a2
:TODOIST-ORDER: a2
:END:
* TODO Charlie
:PROPERTIES:
:ID:       6a3
:TODOIST-ORDER: a3
:END:
* TODO Delta
:PROPERTIES:
:ID:       6a4
:TODOIST-ORDER: a4
:END:
")

(defvar orgist-serial-test--sent nil
  "Each command Todoist received, as (TYPE ID CONTENT), latest first.")

(defvar orgist-serial-test--during-wait nil
  "Function the simulated Todoist calls once while it waits, or nil.")

(defun orgist-serial-test--remote (operation &rest args)
  "Stand in for `orgist-remote': answer commands after a network wait.
The wait runs timers as `request' does while it waits for curl."
  (pcase operation
    ('commands
     (let ((commands (json-parse-string
                      (alist-get "commands" (plist-get args :data) nil nil #'equal)
                      :object-type 'alist :array-type 'list :null-object nil)))
       (dolist (command commands)
         (let ((command-args (alist-get 'args command)))
           (push (list (alist-get 'type command)
                       (alist-get 'id command-args)
                       (alist-get 'content command-args))
                 orgist-serial-test--sent)))
       (when-let* ((during orgist-serial-test--during-wait))
         (setq orgist-serial-test--during-wait nil)
         (funcall during))
       (dotimes (_ 5)
         (accept-process-output nil 0.02))
       (funcall (plist-get args :success)
                :data `((sync_status . ,(mapcar (lambda (c)
                                                  (cons (intern (alist-get 'uuid c)) "ok"))
                                                commands))
                        (temp_id_mapping . nil)))))
    (_ (error "The simulated Todoist does not answer %S" operation))))

(defun orgist-serial-test--rename (id title)
  "Rename the heading of task ID to TITLE and save, as an edit does."
  (goto-char (orgist-find-element-by-id id))
  (org-edit-headline title)
  (save-buffer))

(defun orgist-serial-test--settle ()
  "Run timers until no write-back is queued, as the command loop would."
  (let ((rounds 0))
    (while (and (< rounds 200)
                (cl-some (lambda (timer)
                           (eq (timer--function timer) #'orgist--deferred-write-back))
                         timer-list))
      (accept-process-output nil 0.01)
      (cl-incf rounds))))

(defmacro orgist-serial-test--with-project (&rest body)
  "Run BODY in an `orgist-mode' buffer of a throwaway project, on a simulated Todoist."
  (declare (indent 0))
  `(let* ((dir (file-name-as-directory (make-temp-file "orgist-serial-" t)))
          (file (expand-file-name "Proj.org" dir))
          (orgist-base-dir dir)
          (orgist-snapshot-file (expand-file-name "snapshots.el" dir))
          (orgist-log-file nil)
          (orgist-history nil)
          (orgist--history-cache nil)
          (orgist--write-back-stamps nil)
          (orgist--write-back-stamps-path nil)
          (orgist--pending-stamps nil)
          (orgist--snapshot-count-on-disk nil)
          (orgist-snapshots (make-hash-table :test 'equal))
          (orgist-reminders nil)
          (orgist-sync-comments nil)
          (orgist-sync-attachments nil)
          (orgist-sync-metadata nil)
          (orgist-enable-write-back t)
          (orgist-write-back-dry-run nil)
          (orgist-sync-on-save t)
          (orgist-auto-pull-interval nil)
          (orgist-bearer-token "test-token")
          (orgist-sync-mutex nil)
          (orgist-project-buffer-cache nil)
          (orgist--skip-initial-sync t)
          (orgist-serial-test--sent nil)
          (orgist-serial-test--during-wait nil))
     (with-temp-file file (insert orgist-serial-test--proj))
     (with-temp-file (orgist--order-keys-marker-file))
     (let ((buf (find-file-noselect file)))
       (unwind-protect
           (with-current-buffer buf
             (orgist-build-id-cache)
             (org-map-entries
              (lambda ()
                (when-let* ((id (orgist--element-id)))
                  (puthash id (orgist-element-local-state) orgist-snapshots))))
             (orgist-save-snapshots)
             (cl-letf (((symbol-function 'orgist-remote) #'orgist-serial-test--remote)
                       ((symbol-function 'orgist--show-error-buffer) #'ignore))
               (orgist-mode 1)
               (should orgist-mode)
               (should (memq #'orgist--after-save after-save-hook))
               ,@body))
         (dolist (timer timer-list)
           (when (eq (timer--function timer) #'orgist--deferred-write-back)
             (cancel-timer timer)))
         (with-current-buffer buf (set-buffer-modified-p nil))
         (kill-buffer buf)
         (delete-directory dir t)))))

(defun orgist-serial-test--times-sent (id content)
  "Return how many times an item_update renaming ID to CONTENT was sent."
  (cl-count-if (lambda (sent) (equal sent (list "item_update" id content)))
               orgist-serial-test--sent))

(ert-deftest orgist-serial/saves-in-a-row-send-each-change-once ()
  "Three saves in a row send each change once, not once per save.
Each save queues a write-back; the first one's network wait runs the
other two, as on 2026-12-15."
  (orgist-serial-test--with-project
    (orgist-serial-test--rename "6a1" "Alpha renamed")
    (orgist-serial-test--rename "6a2" "Bravo renamed")
    (orgist-serial-test--rename "6a3" "Charlie renamed")
    (orgist-serial-test--settle)
    (should (= (orgist-serial-test--times-sent "6a1" "Alpha renamed") 1))
    (should (= (orgist-serial-test--times-sent "6a2" "Bravo renamed") 1))
    (should (= (orgist-serial-test--times-sent "6a3" "Charlie renamed") 1))
    (should (length= orgist-serial-test--sent 3))
    (should-not (orgist-diff-all-elements))))

(ert-deftest orgist-serial/edit-saved-during-a-write-back-is-sent-after-it ()
  "An edit saved while a write-back waits on Todoist is sent once, after it.
It is neither sent twice with the batch in flight, nor left unsent."
  (orgist-serial-test--with-project
    (setq orgist-serial-test--during-wait
          (lambda ()
            (with-current-buffer (find-buffer-visiting file)
              (orgist-serial-test--rename "6a4" "Delta renamed"))))
    (orgist-serial-test--rename "6a1" "Alpha renamed")
    (orgist-serial-test--settle)
    (should (= (orgist-serial-test--times-sent "6a1" "Alpha renamed") 1))
    (should (= (orgist-serial-test--times-sent "6a4" "Delta renamed") 1))
    (should (length= orgist-serial-test--sent 2))
    (should-not (orgist-diff-all-elements))))

(ert-deftest orgist-serial/no-sync-starts-inside-a-write-back ()
  "Neither \\[orgist] nor an auto-pull starts while a write-back waits.
Either would diff against snapshots the write-back has not advanced:
\\[orgist] sent the batch again, then pulled over it."
  (orgist-serial-test--with-project
    (let ((pulls 0)
          (scans 0)
          (diff (symbol-function 'orgist-diff-all-elements)))
      (setq orgist-serial-test--during-wait
            (lambda ()
              (cl-letf (((symbol-function 'orgist-diff-all-elements)
                         (lambda () (cl-incf scans) (funcall diff))))
                (let ((orgist-auto-pull-interval 300))
                  (orgist--auto-pull))
                (orgist))))
      (cl-letf (((symbol-function 'orgist-pull) (lambda (&rest _) (cl-incf pulls))))
        (orgist-serial-test--rename "6a1" "Alpha renamed")
        (orgist-serial-test--settle))
      (should (= (orgist-serial-test--times-sent "6a1" "Alpha renamed") 1))
      (should (length= orgist-serial-test--sent 1))
      (should (= scans 0))
      (should (= pulls 0))
      (should-not orgist-sync-mutex)
      (should-not (orgist-diff-all-elements)))))

(provide 'test-write-back-serial)
;;; test-write-back-serial.el ends here
