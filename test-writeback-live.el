;;; test-writeback-live.el --- Live write-back checks on the Orgtest project -*- lexical-binding: t; -*-

;; Usage: ./test-run.sh live-writeback   (needs a token and pandoc)
;;
;; Runs against the real Todoist API, restricted to the Orgtest project,
;; in a throwaway `orgist-base-dir' — never the user's mirror directory.
;; Every task it creates is deleted at the end, also on failure.
;;
;; Identity: a task carrying an org-id before its first push keeps it;
;; the Todoist ID goes to TODOIST_ID and rename and delete go through it.
;; Description: sub-headings travel in the description, an org-id on a
;; sub-heading pushes nothing and survives an unrelated remote edit, and
;; a remote description edit rebuilds the body.
;; Order: tasks written, inserted and moved here take keys between their
;; neighbours' in Todoist, no other task changes, and a task moved in
;; Todoist moves here.  Sections moved, tasks moved across sections and
;; under other tasks, sorted, reversed in Todoist, moved on both sides
;; before one sync, or completed and reopened in Todoist keep the same
;; order on both sides.

(add-to-list 'load-path
             (expand-file-name "~/.emacs.d/elpaca/builds/request"))
(dolist (dir '("~/.emacs.d/elpaca/builds/org-sync-confirm"
               "~/.emacs.d/elpaca/sources/org-sync-confirm"))
  (when (file-directory-p (expand-file-name dir))
    (add-to-list 'load-path (expand-file-name dir))))
(add-to-list 'load-path default-directory)
(require 'test-isolation)
(require 'orgist)
(require 'cl-lib)
(require 'json)

(defvar orgist-live--failures 0)
(defvar orgist-live--created nil "Todoist IDs of tasks this run created.")

(defun orgist-live--check (ok msg)
  (message "%s %s" (if ok "[PASS]" "[FAIL]") msg)
  (unless ok (cl-incf orgist-live--failures)))

(unless (executable-find "pandoc")
  (error "pandoc not found: the description checks need it"))
(setq orgist-bearer-token (or (getenv "TODOIST_API_TOKEN")
                              (error "TODOIST_API_TOKEN not set")))
(let ((dir (file-name-as-directory (make-temp-file "orgist-live-writeback-" t))))
  (setq orgist-base-dir dir
        orgist-sync-token-filename (concat dir "sync_token")
        orgist-snapshot-file (concat dir "snapshots.el")
        orgist-labels-file (concat dir "labels.el")
        orgist-log-file (concat dir "orgist.log")
        orgist-sync-project-filter "Orgtest"
        orgist-enable-write-back t
        orgist-write-back-dry-run nil
        orgist-sync-comments nil
        orgist-sync-attachments nil
        orgist-sync-metadata nil
        orgist-sync-completed-tasks nil
        orgist-auto-pull-interval nil
        orgist-log-level 'info))

;;; Helpers

(defun orgist-live--pull ()
  (setq orgist-sync-mutex (current-time))
  (orgist-pull)
  (let ((waited 0))
    (while (and orgist-sync-mutex (< waited 240))
      (sleep-for 0.5)
      (cl-incf waited))
    (when orgist-sync-mutex (error "Pull timed out"))))

(defun orgist-live--api (method id &optional fields)
  "Call the REST task endpoint for ID with METHOD and optional FIELDS.
Returns the task alist, `deleted' when it is gone, t for an empty
success, or nil on error."
  (let (result)
    (request (format "https://api.todoist.com/api/v1/tasks/%s" id)
      :type method :sync t :parser 'json-read
      :headers `(("Authorization" . ,(format "Bearer %s" orgist-bearer-token))
                 ("Content-Type" . "application/json"))
      :data (when fields (encode-coding-string (json-encode fields) 'utf-8))
      :success (cl-function
                (lambda (&key data &allow-other-keys)
                  (setq result (cond ((eq (alist-get 'is_deleted data) t) 'deleted)
                                     (data data)
                                     (t t)))))
      :error (cl-function
              (lambda (&key response &allow-other-keys)
                (when (eql (request-response-status-code response) 404)
                  (setq result 'deleted)))))
    result))

(defun orgist-live--buffer ()
  (find-buffer-visiting (expand-file-name "Orgtest.org" orgist-base-dir)))

(defun orgist-live--goto (title)
  "Move to the task heading TITLE (with or without a priority cookie)."
  (goto-char (point-min))
  (when (re-search-forward
         (format "^\\*+ TODO \\(?:\\[#.\\] \\)?%s$" (regexp-quote title)) nil t)
    (org-back-to-heading t)
    (point)))

(defun orgist-live--count (title)
  (with-current-buffer (orgist-live--buffer)
    (save-excursion
      (goto-char (point-min))
      (let ((n 0))
        (while (re-search-forward
                (format "^\\*+ TODO \\(?:\\[#.\\] \\)?%s$" (regexp-quote title)) nil t)
          (cl-incf n))
        n))))

(defun orgist-live--subtree (title)
  (with-current-buffer (orgist-live--buffer)
    (save-excursion
      (when (orgist-live--goto title)
        (buffer-substring-no-properties (point) (orgist--subtree-end))))))

(defun orgist-live--append (text)
  (with-current-buffer (orgist-live--buffer)
    (goto-char (point-max))
    (unless (bolp) (insert "\n"))
    (insert text)
    (orgist-live--save)))

(defun orgist-live--save ()
  (let ((orgist--inhibit-after-save t))
    (save-buffer)))

(defun orgist-live--pending (id)
  (with-current-buffer (orgist-live--buffer)
    (alist-get id (orgist-diff-all-elements) nil nil #'equal)))

(defun orgist-live--id-of (title)
  (with-current-buffer (orgist-live--buffer)
    (save-excursion
      (when (orgist-live--goto title)
        (let ((id (orgist--element-id)))
          (when (and id (not (orgist--temp-id-p id)))
            (push id orgist-live--created))
          id)))))

;;; Scenarios

(defun orgist-live--identity (stamp)
  (let* ((title (format "orgist live identity %s" stamp))
         (renamed (concat title " renamed"))
         (org-id (org-id-uuid))
         id)
    (message "--- Identity ---")
    (orgist-live--append (concat "* TODO " title "\n:PROPERTIES:\n:ID:       " org-id "\n:END:\n"))
    (orgist-write-back)
    (setq id (orgist-live--id-of title))
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto title)
      (orgist-live--check (equal (org-entry-get (point) "ID") org-id)
                          "org-id unchanged after item_add")
      (orgist-live--check (equal (org-entry-get (point) "TODOIST_ID") id)
                          "Todoist ID in TODOIST_ID"))
    (orgist-live--check (and id (not (orgist--temp-id-p id))) "real Todoist ID assigned")
    (let ((task (and id (orgist-live--api "GET" id))))
      (orgist-live--check (and (consp task) (equal (alist-get 'content task) title))
                          "task exists in Todoist"))
    (orgist-live--pull)
    (orgist-live--check (= (orgist-live--count title) 1) "re-pull leaves one heading")
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto title)
      (orgist-live--check (equal (org-entry-get (point) "ID") org-id) "org-id survives re-pull")
      (org-edit-headline renamed)
      (orgist-live--save))
    (orgist-write-back)
    (let ((task (orgist-live--api "GET" id)))
      (orgist-live--check (and (consp task) (equal (alist-get 'content task) renamed))
                          "rename pushed through TODOIST_ID"))
    (with-current-buffer (orgist-live--buffer)
      (when (orgist-live--goto renamed)
        (orgist-delete-subtree))
      (orgist-live--save))
    (orgist-write-back)
    (orgist-live--check (eq (orgist-live--api "GET" id) 'deleted)
                        "local deletion pushed as item_delete")))

(defun orgist-live--description (stamp)
  (let* ((title (format "orgist live description %s" stamp))
         (org-id (org-id-uuid))
         id)
    (message "--- Description ---")
    (orgist-live--append (concat "* TODO " title "\n\nIntro line.\n\n** Notes\n\nInitial note.\n"))
    (orgist-write-back)
    (setq id (orgist-live--id-of title))
    (let ((desc (alist-get 'description (orgist-live--api "GET" id))))
      (orgist-live--check (and desc (string-match-p "^# Notes$" desc)
                               (string-match-p "Initial note" desc))
                          "item_add carries the sub-heading"))
    (with-current-buffer (orgist-live--buffer)
      (goto-char (point-min))
      (re-search-forward "^Initial note\\.$")
      (replace-match "Edited note.")
      (orgist-live--save))
    (orgist-write-back)
    (let ((desc (alist-get 'description (orgist-live--api "GET" id))))
      (orgist-live--check (and desc (string-match-p "Edited note" desc)
                               (string-match-p "Intro line" desc)
                               (string-match-p "^# Notes$" desc))
                          "edit below the sub-heading pushed, nothing truncated"))
    (orgist-live--check (null (orgist-live--pending id)) "nothing pending after the push")
    (with-current-buffer (orgist-live--buffer)
      (goto-char (point-min))
      (re-search-forward "^\\*\\* Notes$")
      (org-entry-put (point) "ID" org-id)
      (orgist-live--save))
    (orgist-live--check (null (orgist-live--pending id)) "org-id on a sub-heading pushes nothing")
    (orgist-write-back)
    (orgist-live--check (orgist-live--api "POST" id '((priority . 3))) "remote priority change sent")
    (orgist-live--pull)
    (let ((sub (orgist-live--subtree title)))
      (orgist-live--check (and sub (string-match-p (regexp-quote org-id) sub))
                          "unchanged description keeps the sub-heading's org-id")
      (orgist-live--check (and sub (string-match-p "\\[#" sub)) "priority change applied"))
    (let ((pending (orgist-live--pending id)))
      (orgist-live--check (null pending) (format "nothing pending after the pull %S" pending)))
    (orgist-live--check (orgist-live--api "POST" id
                                          '((description . "Intro line.\n\n# Notes\n\nRemote note.")))
                        "remote description change sent")
    (orgist-live--pull)
    (let ((sub (orgist-live--subtree title)))
      (orgist-live--check (and sub (string-match-p "Remote note\\." sub)
                               (not (string-match-p "Edited note" sub)))
                          "changed description replaces the body")
      (orgist-live--check (and sub (string-match-p "^\\*\\* Notes$" sub))
                          "sub-heading rebuilt from the Markdown heading"))
    (orgist-live--check (null (orgist-live--pending id)) "nothing pending after the replacement")
    (let ((journal (with-temp-buffer
                     (when (file-exists-p (orgist--journal-file))
                       (insert-file-contents (orgist--journal-file)))
                     (buffer-string))))
      (orgist-live--check (string-match-p (concat "Replaced description of " (regexp-quote title))
                                          journal)
                          "the replaced description is in the journal")
      (orgist-live--check (string-match-p "Edited note\\." journal)
                          "the journal holds the replaced text verbatim"))))

(defun orgist-live--sync-commands (commands)
  "Send COMMANDS to the Sync API; return non-nil when every one succeeds."
  (let (ok)
    (request "https://api.todoist.com/api/v1/sync"
      :type "POST" :sync t :parser 'json-read
      :headers `(("Authorization" . ,(format "Bearer %s" orgist-bearer-token)))
      :data `(("commands" . ,(json-encode commands)))
      :success (cl-function
                (lambda (&key data &allow-other-keys)
                  (setq ok (seq-every-p (lambda (status) (equal (cdr status) "ok"))
                                        (alist-get 'sync_status data))))))
    ok))

(defun orgist-live--key (id)
  "Return the order key Todoist holds for task ID."
  (alist-get 'order_key (orgist-live--api "GET" id)))

(defun orgist-live--local-key (title)
  "Return the TODOIST-ORDER of the task heading TITLE."
  (with-current-buffer (orgist-live--buffer)
    (save-excursion
      (when (orgist-live--goto title)
        (org-entry-get (point) "TODOIST-ORDER")))))

(defun orgist-live--order (stamp)
  (let* ((a (format "orgist live order %s A" stamp))
         (b (format "orgist live order %s B" stamp))
         (c (format "orgist live order %s C" stamp))
         (d (format "orgist live order %s D" stamp))
         ids keys)
    (message "--- Order ---")
    (orgist-live--append (concat "* TODO " a "\n* TODO " b "\n* TODO " c "\n"))
    (orgist-write-back)
    (setq ids (mapcar #'orgist-live--id-of (list a b c)))
    (orgist-live--check (cl-every #'identity ids) "three tasks created")
    (setq keys (mapcar #'orgist-live--key ids))
    (orgist-live--check (equal keys (mapcar #'orgist-live--local-key (list a b c)))
                        "Todoist holds the keys written here")
    (orgist-live--check (equal keys (sort keys :lessp #'string<)) "the keys ascend")
    ;; A task written between A and B.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto b)
      (insert "* TODO " d "\n")
      (orgist-live--save))
    (orgist-write-back)
    (let* ((d-id (orgist-live--id-of d))
           (d-key (orgist-live--key d-id)))
      (orgist-live--check (and d-key (equal d-key (orgist-live--local-key d)))
                          "the inserted task has its key in Todoist")
      (orgist-live--check (and d-key (string< (nth 0 keys) d-key) (string< d-key (nth 1 keys)))
                          "the inserted task sorts between its neighbours")
      (orgist-live--check (equal (mapcar #'orgist-live--key ids) keys)
                          "its neighbours kept their keys"))
    ;; C moved above A here: A D B C becomes C A D B.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto c)
      (dotimes (_ 3) (org-move-subtree-up))
      (orgist-live--save))
    (orgist-write-back)
    (orgist-live--check (string< (orgist-live--key (nth 2 ids)) (orgist-live--key (nth 0 ids)))
                        "the moved task sorts first in Todoist")
    (orgist-live--check (equal (list (orgist-live--key (nth 0 ids)) (orgist-live--key (nth 1 ids)))
                               (list (nth 0 keys) (nth 1 keys)))
                        "the tasks around it kept their keys")
    ;; B moved in Todoist above C.
    (orgist-live--check
     (orgist-live--sync-commands
      `(((type . "item_update") (uuid . ,(org-id-uuid))
         (args (id . ,(nth 1 ids))
               (order_key . ,(orgist-order-key-between nil (orgist-live--key (nth 2 ids))))))))
     "remote move sent")
    (orgist-live--pull)
    (let ((places (with-current-buffer (orgist-live--buffer)
                    (mapcar (lambda (title) (save-excursion (orgist-live--goto title)))
                            (list b c a d)))))
      (orgist-live--check (and (cl-every #'identity places) (equal places (sort places :lessp #'<)))
                          "the pull moved the task Todoist moved"))
    (orgist-live--check (null (with-current-buffer (orgist-live--buffer) (orgist-diff-all-elements)))
                        "nothing pending after the pull")))

;;; Order in complex cases

(defvar orgist-live--sections nil "Todoist IDs of sections this run created.")

(defun orgist-live--todoist-state ()
  "Return Todoist's open items and sections of the Orgtest project, as (ITEMS . SECTIONS)."
  (let ((project (with-current-buffer (orgist-live--buffer) (orgist--element-id (point-min))))
        state)
    (request "https://api.todoist.com/api/v1/sync"
      :type "POST" :sync t :parser 'json-read
      :headers `(("Authorization" . ,(format "Bearer %s" orgist-bearer-token)))
      :data '(("sync_token" . "*") ("resource_types" . "[\"items\", \"sections\"]"))
      :success (cl-function (lambda (&key data &allow-other-keys) (setq state data))))
    (cons (seq-filter (lambda (i) (and (equal (alist-get 'project_id i) project)
                                       (not (eq (alist-get 'checked i) t))))
                      (append (alist-get 'items state) nil))
          (seq-filter (lambda (s) (equal (alist-get 'project_id s) project))
                      (append (alist-get 'sections state) nil)))))

(defun orgist-live--todoist-groups ()
  "Return Todoist's sibling groups in Orgtest: an alist from (PARENT . TYPE) to IDs in order."
  (let* ((state (orgist-live--todoist-state))
         (project (with-current-buffer (orgist-live--buffer) (orgist--element-id (point-min))))
         (groups nil))
    (dolist (item (car state))
      (let ((group (cons (or (alist-get 'parent_id item) (alist-get 'section_id item) project)
                         'item)))
        (push item (alist-get group groups nil nil #'equal))))
    (dolist (section (cdr state))
      (push section (alist-get (cons project 'section) groups nil nil #'equal)))
    (mapcar (lambda (g)
              (cons (car g)
                    (mapcar (lambda (e) (alist-get 'id e))
                            (sort (cdr g) :lessp (lambda (x y) (string< (alist-get 'order_key x)
                                                                        (alist-get 'order_key y)))))))
            groups)))

(defun orgist-live--file-groups ()
  "Return the file's sibling groups: an alist from (PARENT . TYPE) to IDs in file order."
  (with-current-buffer (orgist-live--buffer)
    (let ((groups nil))
      (org-map-entries
       (lambda ()
         (when-let* ((id (orgist--order-member-id)))
           (let ((group (cons (orgist--parent-element-id)
                              (if (org-entry-get (point) "SECTION") 'section 'item))))
             (setf (alist-get group groups nil nil #'equal)
                   (append (alist-get group groups nil nil #'equal) (list id)))))))
      groups)))

(defun orgist-live--agree (what)
  "Check that every sibling group stands in the same order in the file and in Todoist."
  (let* ((todoist (orgist-live--todoist-groups))
         (file (orgist-live--file-groups))
         (differ (seq-filter (lambda (g) (not (equal (cdr g) (alist-get (car g) file nil nil #'equal))))
                             todoist)))
    (orgist-live--check (and (null differ) (length= file (length todoist)))
                        (format "%s: same order on both sides%s" what
                                (if differ (format " %S %S" differ file) "")))))

(defvar orgist-live--sent nil "The commands the last push sent.")

(defun orgist-live--push ()
  "Write back, keeping the commands sent in `orgist-live--sent'."
  (setq orgist-live--sent nil)
  (let ((record (lambda (commands &rest _) (setq orgist-live--sent commands))))
    (advice-add 'orgist-execute-write-back :before record)
    (unwind-protect (orgist-write-back)
      (advice-remove 'orgist-execute-write-back record))))

(defun orgist-live--sent-types ()
  (mapcar (lambda (c) (alist-get 'type c)) orgist-live--sent))

(defun orgist-live--goto-section (title)
  (goto-char (point-min))
  (when (re-search-forward (format "^\\* %s$" (regexp-quote title)) nil t)
    (org-back-to-heading t)
    (point)))

(defun orgist-live--order-complex (stamp)
  (let* ((s1 (format "orgist live S1 %s" stamp))
         (s2 (format "orgist live S2 %s" stamp))
         (t1 (format "orgist live t1 %s" stamp))
         (t2 (format "orgist live t2 %s" stamp))
         (t3 (format "orgist live t3 %s" stamp))
         (t4 (format "orgist live t4 %s" stamp))
         (t5 (format "orgist live t5 %s" stamp)))
    (message "--- Order: sections, moves across parents, both sides ---")
    ;; Two sections with their tasks, written here.
    (orgist-live--append (concat "* " s1 "\n** TODO " t1 "\n** TODO " t2 "\n** TODO " t3
                                 "\n* " s2 "\n** TODO " t4 "\n** TODO " t5 "\n"))
    (orgist-live--push)
    (mapc #'orgist-live--id-of (list t1 t2 t3 t4 t5))
    (with-current-buffer (orgist-live--buffer)
      (dolist (title (list s1 s2))
        (save-excursion
          (when (orgist-live--goto-section title)
            (push (orgist--element-id) orgist-live--sections)))))
    (orgist-live--check (length= orgist-live--sections 2) "two sections created")
    (orgist-live--agree "new sections and tasks")
    ;; S2 moved above S1 here.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto-section s2)
      (org-move-subtree-up)
      (orgist-live--save))
    (orgist-live--push)
    (orgist-live--check (equal (orgist-live--sent-types) '("section_update"))
                        (format "a section move sends one section_update %S" (orgist-live--sent-types)))
    (orgist-live--agree "section moved here")
    ;; t3 moved to the top of S1.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto t3)
      (dotimes (_ 2) (org-move-subtree-up))
      (orgist-live--save))
    (orgist-live--push)
    (orgist-live--check (equal (orgist-live--sent-types) '("item_update"))
                        (format "a task move sends one item_update %S" (orgist-live--sent-types)))
    (orgist-live--agree "task moved within its section")
    ;; t4 moved from S2 into S1, between t3 and t1.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto t4)
      (let* ((end (orgist--subtree-end))
             (text (buffer-substring (point) end)))
        (delete-region (point) end)
        (orgist-live--goto t1)
        (insert text))
      (orgist-live--save))
    (orgist-live--push)
    (orgist-live--check (equal (orgist-live--sent-types) '("item_move" "item_update"))
                        (format "a move to another section sends item_move, then the key %S"
                                (orgist-live--sent-types)))
    (orgist-live--agree "task moved to another section")
    ;; t2 made the first subtask of t1.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto t2)
      (org-demote-subtree)
      (orgist-live--save))
    (orgist-live--push)
    (orgist-live--agree "task made a subtask")
    ;; S1's tasks sorted here, in reverse.
    (with-current-buffer (orgist-live--buffer)
      (orgist-live--goto-section s1)
      (org-sort-entries nil ?A)
      (orgist-live--save))
    (orgist-live--push)
    (orgist-live--check (<= (length orgist-live--sent) 3)
                        (format "sorting three tasks sends at most three keys (%d)"
                                (length orgist-live--sent)))
    (orgist-live--agree "section sorted here")
    ;; S1's tasks reversed in Todoist.
    (let* ((s1-id (with-current-buffer (orgist-live--buffer)
                    (save-excursion (orgist-live--goto-section s1) (orgist--element-id))))
           (order (alist-get (cons s1-id 'item) (orgist-live--todoist-groups) nil nil #'equal))
           (keys (orgist-order-keys-between nil "Zz" (length order))))
      (orgist-live--check
       (orgist-live--sync-commands
        (cl-mapcar (lambda (id key) `((type . "item_update") (uuid . ,(org-id-uuid))
                                      (args (id . ,id) (order_key . ,key))))
                   (reverse order) keys))
       "Todoist reversed S1")
      (orgist-live--pull)
      (orgist-live--agree "section reversed in Todoist"))
    ;; t5 moved in Todoist to the top of S1; t1 moved here in S1 meanwhile.
    (let* ((s1-id (with-current-buffer (orgist-live--buffer)
                    (save-excursion (orgist-live--goto-section s1) (orgist--element-id))))
           (first (car (alist-get (cons s1-id 'item) (orgist-live--todoist-groups) nil nil #'equal)))
           (t5-id (orgist-live--id-of t5)))
      (orgist-live--check
       (orgist-live--sync-commands
        `(((type . "item_move") (uuid . ,(org-id-uuid)) (args (id . ,t5-id) (section_id . ,s1-id)))
          ((type . "item_update") (uuid . ,(org-id-uuid))
           (args (id . ,t5-id) (order_key . ,(orgist-order-key-between nil (orgist-live--key first)))))))
       "Todoist moved t5 to the top of S1")
      (with-current-buffer (orgist-live--buffer)
        (orgist-live--goto t1)
        (org-move-subtree-down)
        (orgist-live--save))
      (orgist-live--push)
      (orgist-live--pull)
      (orgist-live--agree "moves on both sides before one sync"))
    ;; t3 completed, then reopened, in Todoist.
    (let ((t3-id (orgist-live--id-of t3)))
      (orgist-live--check
       (orgist-live--sync-commands `(((type . "item_close") (uuid . ,(org-id-uuid)) (args (id . ,t3-id)))))
       "Todoist completed t3")
      (orgist-live--pull)
      (orgist-live--check
       (orgist-live--sync-commands `(((type . "item_uncomplete") (uuid . ,(org-id-uuid)) (args (id . ,t3-id)))))
       "Todoist reopened t3")
      (orgist-live--pull)
      (orgist-live--agree "task completed and reopened in Todoist"))
    (orgist-live--check (null (with-current-buffer (orgist-live--buffer) (orgist-diff-all-elements)))
                        "nothing pending at the end")))

(defun orgist-live--history ()
  (message "--- History ---")
  (let ((subjects (mapcar #'caddr (org-sync-safety-history-log (orgist--history)))))
    (orgist-live--check (member "Before pull: local state" subjects) "pulls record the state they start from")
    (orgist-live--check (seq-find (lambda (s) (string-prefix-p "Pull: " s)) subjects)
                        "pulls record their result")
    (orgist-live--check (member "Before write-back: local edits" subjects)
                        "write-backs record the local edits they push")
    (orgist-live--check (seq-find (lambda (s) (string-prefix-p "Write-back: " s)) subjects)
                        "write-backs record their result")))

;;; Run

(let ((stamp (format-time-string "%Y%m%d%H%M%S")))
  (unwind-protect
      (progn
        (orgist-live--pull)
        (orgist-live--check (orgist-live--buffer) "initial pull created Orgtest.org")
        (orgist-live--identity stamp)
        (orgist-live--description stamp)
        (orgist-live--order stamp)
        (orgist-live--order-complex stamp)
        (orgist-live--history))
    (dolist (id orgist-live--created)
      (when (consp (orgist-live--api "GET" id))
        (message "cleanup: deleting task %s" id)
        (orgist-live--api "DELETE" id)))
    (dolist (id orgist-live--sections)
      (message "cleanup: deleting section %s" id)
      (orgist-live--sync-commands `(((type . "section_delete") (uuid . ,(org-id-uuid))
                                     (args (id . ,id))))))
    (dolist (buf (buffer-list))
      (when-let* ((file (buffer-file-name buf)))
        (when (string-prefix-p (expand-file-name orgist-base-dir) (expand-file-name file))
          (with-current-buffer buf (set-buffer-modified-p nil))
          (kill-buffer buf))))
    (delete-directory orgist-base-dir t)))

(message "=== Live write-back: %d failure(s) ===" orgist-live--failures)
(kill-emacs (if (zerop orgist-live--failures) 0 1))
