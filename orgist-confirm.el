;;; orgist-confirm.el --- Write-back review via org-sync-confirm -*- lexical-binding: t; -*-

;; Copyright (C) 2023-2026 Valentin Leon

;; This file is part of orgist.

;;; Commentary:

;; Turns the local changes detected by `orgist-diff-all-elements' into
;; an `org-sync-confirm' tree (project > task > field), fetches the
;; live Todoist state of modified tasks so the old side of every diff
;; is what the write will overwrite, and executes the confirmed
;; subset through `orgist-execute-write-back'.
;;
;; When the user leaves some changes unticked, the commands are
;; regenerated for the ticked changes only and the verification stamps
;; are dropped, so the files stay due and the unticked changes are
;; offered again on the next save or sync.

;;; Code:

(require 'cl-lib)
(require 'json)
(require 'org-sync-confirm)

;; Forward declarations for orgist.el (avoids a circular require).
(declare-function orgist-execute-write-back "orgist" (commands))
(declare-function orgist--call-with-write-back-lock "orgist" (function))
(declare-function orgist-changes-to-commands "orgist" (changes))
(declare-function orgist-log "orgist" (level format-string &rest args))
(declare-function orgist-find-element-by-id "orgist" (element-id))
(declare-function orgist-extract-heading-and-tags "orgist" ())
(declare-function orgist-element-local-state "orgist" ())
(declare-function orgist-extract-logbook-notes "orgist" ())
(declare-function orgist-convert-content "orgist" (content))
(declare-function orgist-convert-description "orgist" (description level))
(declare-function orgist--description-as-extracted "orgist" (markdown))
(declare-function orgist-parse-todoist-date-with-duration "orgist" (date-info duration-info))
(declare-function orgist--label-to-tag "orgist" (label-name))
(declare-function orgist-remote "orgist" (operation &rest args))
(declare-function orgist--same-description-p "orgist" (a b))
(declare-function orgist--fetch-element "orgist" (id section-p))
(declare-function orgist-take-remote-element "orgist" (id element))
(declare-function orgist--order-position-labels "orgist" ())
(declare-function orgist--history-checkpoint "orgist" (subject &optional body))
(defvar orgist-snapshots)
(defvar orgist-sync-mutex)
(defvar orgist-base-dir)
(defvar orgist--pending-stamps)

(defvar orgist-confirm-prefer-remote nil
  "Initial state of each change's \"take Todoist's version\" box.
Bound to t by commands that undo a sync, where Todoist's version is the
likely choice.")

(defcustom orgist-confirm-remote-fetch-limit 20
  "Fetch the live Todoist state of at most this many modified elements.
The review buffer then shows the remote value as the old side of
each diff and warns when it no longer matches the last sync.  Above
the limit, or when a fetch fails, the snapshot from the last sync is
used instead.  Set to 0 to never fetch."
  :group 'orgist
  :type 'integer)

;;; Element lookup

(defun orgist-confirm--project-buffers ()
  "Return an alist of (PROJECT-NAME . BUFFER) for the open project files."
  (let ((out nil))
    (dolist (file (directory-files orgist-base-dir t "\\`[^.].*\\.org\\'"))
      (when-let* ((buf (find-buffer-visiting file)))
        (push (cons (file-name-base file) buf) out)))
    (nreverse out)))

(defun orgist-confirm--locate (id buffers)
  "Return (PROJECT-NAME BUFFER . POS) for element ID among BUFFERS, or nil."
  (catch 'found
    (dolist (entry buffers)
      (with-current-buffer (cdr entry)
        (when-let* ((pos (orgist-find-element-by-id id)))
          (throw 'found (cons (car entry) (cons (cdr entry) pos))))))
    nil))

(defun orgist-confirm--project-of-deleted (snapshot buffers)
  "Return the project name of a deleted element from its SNAPSHOT.
Walks :parent-id up to a file-level ID among BUFFERS."
  (let ((parent (plist-get snapshot :parent-id))
        (seen nil)
        (name nil))
    (while (and parent (not name) (not (member parent seen)))
      (push parent seen)
      (let ((loc (orgist-confirm--locate parent buffers)))
        (cond
         ((null loc) (setq parent nil))
         ((= (cddr loc) (with-current-buffer (cadr loc) (point-min)))
          (setq name (car loc)))
         (t (setq parent (plist-get (gethash parent orgist-snapshots) :parent-id))))))
    name))

;;; Value formatting

(defun orgist-confirm--format-value (field value)
  "Format VALUE of FIELD for display."
  (pcase field
    (:checked (if value "☑" "☐"))
    (:priority (format "p%s" (or value "?")))
    (:labels
     (if value
         (concat "{" (string-join (if (listp value) value (append value nil)) ", ") "}")
       "(none)"))
    ((or :due :deadline)
     (or value "(none)"))
    (:description
     (if (and value (not (string-empty-p (string-trim value))))
         (string-trim value)
       "(none)"))
    (:parent-id
     (if value
         (or (plist-get (gethash value orgist-snapshots) :content) value)
       "(root)"))
    (:attachment-files
     (if value
         (concat "[" (string-join value ", ") "]")
       "(none)"))
    (_
     (if value (format "%S" value) "(none)"))))

(defun orgist-confirm--field-value (field value)
  "Return the display string for VALUE of FIELD, or nil when absent."
  (cond
   ((eq field :checked) (orgist-confirm--format-value field value))
   ((null value) nil)
   ((and (eq field :description) (string-empty-p (string-trim value))) nil)
   (t (orgist-confirm--format-value field value))))

(defun orgist-confirm--field-name (field)
  "Return the display name of FIELD."
  (if (eq field :content) "title" (substring (symbol-name field) 1)))

;;; Live remote state

(defun orgist-confirm--fetch-remote (id section-p)
  "Return the current Todoist state of element ID as an alist, or nil."
  (let ((result nil))
    (orgist-remote
     (if section-p 'get-section 'get-task)
     :path (list id)
     :retry t
     :parser 'json-read
     :sync t
     :error (cl-function
             (lambda (&key error-thrown &allow-other-keys)
               (orgist-log 'warn "Confirm: could not fetch %s: %S" id error-thrown)))
     :success (cl-function
               (lambda (&key data &allow-other-keys)
                 (setq result data))))
    result))

(defun orgist-confirm--remote-state (remote section-p)
  "Convert the REMOTE alist into the plist shape of a snapshot.
SECTION-P selects the section field names.  The description is read
back in the canonical form of `orgist-extract-body-text', with
sub-heading levels relative to the task."
  (let ((description (alist-get 'description remote)))
    (list :content (orgist-convert-content (alist-get (if section-p 'name 'content) remote))
          :checked (eq (alist-get 'checked remote) t)
          :priority (alist-get 'priority remote)
          :labels (mapcar #'orgist--label-to-tag (append (alist-get 'labels remote) nil))
          :due (orgist-parse-todoist-date-with-duration
                (alist-get 'due remote) (alist-get 'duration remote))
          :deadline (orgist-parse-todoist-date-with-duration (alist-get 'deadline remote) nil)
          :description (when (and description (not (string-empty-p description)))
                         (orgist--description-as-extracted description))
          ;; As Todoist holds it, to compare with what the last sync recorded.
          :remote-description description)))

(defun orgist-confirm--remote-changed-p (field remote snapshot)
  "Return non-nil if FIELD changed in Todoist since the last sync.
REMOTE is the live state from `orgist-confirm--remote-state',
SNAPSHOT the last-sync state.  A description is compared as Todoist
holds it with the text the last sync recorded, when it recorded one:
the snapshot's own description follows the file, and can differ from
Todoist without Todoist having changed."
  (if (and (eq field :description) (plist-member snapshot :remote-description))
      (not (orgist--same-description-p (plist-get remote :remote-description)
                                       (plist-get snapshot :remote-description)))
    (not (orgist-confirm--same-value-p (plist-get remote field)
                                       (plist-get snapshot field)))))

(defconst orgist-confirm--remote-fields
  '(:content :checked :priority :labels :due :deadline :description)
  "Snapshot fields that the live remote state can replace.")

(defun orgist-confirm--same-value-p (a b)
  "Return non-nil when A and B are equal after whitespace normalisation."
  (cl-flet ((norm (v)
              (if (stringp v)
                  (string-trim (replace-regexp-in-string "[ \t\n\r]+" " " v))
                v)))
    (equal (norm a) (norm b))))

;;; Items

(defun orgist-confirm--command-element-id (cmd)
  "Return the element ID that command CMD acts on, or nil."
  (let ((args (alist-get 'args cmd)))
    (or (alist-get 'id args)
        (alist-get 'item_id args)
        (when (member (alist-get 'type cmd) '("item_add" "section_add"))
          (alist-get 'temp_id cmd)))))

(defun orgist-confirm--unattached-commands (commands)
  "Return the COMMANDS that act on no element, such as `label_add'."
  (cl-remove-if #'orgist-confirm--command-element-id commands))

(defun orgist-confirm--new-fields (local)
  "Return the fields describing a new element from its LOCAL state."
  (let ((fields nil))
    (cl-flet ((add (name value)
                (when value (push (list :name name :new value) fields))))
      (add "title" (plist-get local :content))
      (when (and (plist-get local :priority) (> (plist-get local :priority) 1))
        (add "priority" (orgist-confirm--format-value :priority (plist-get local :priority))))
      (when (plist-get local :labels)
        (add "labels" (orgist-confirm--format-value :labels (plist-get local :labels))))
      (add "due" (plist-get local :due))
      (add "deadline" (plist-get local :deadline))
      (add "duration" (when-let* ((d (plist-get local :duration))) (format "%S" d)))
      (add "description" (orgist-confirm--field-value :description (plist-get local :description)))
      (when (plist-get local :attachment-files)
        (add "attachment-files" (orgist-confirm--format-value
                                 :attachment-files (plist-get local :attachment-files)))))
    (nreverse fields)))

(defun orgist-confirm--new-notes (buffer pos known-count)
  "Return the note texts at POS in BUFFER beyond the first KNOWN-COUNT ones."
  (with-current-buffer buffer
    (save-excursion
      (goto-char pos)
      (mapcar #'cdr (nthcdr known-count (seq-uniq (orgist-extract-logbook-notes) #'equal))))))

(defun orgist-confirm--modified-fields (diff snapshot remote loc)
  "Return (FIELDS . REMOTE-CHANGED) for a modified element.
DIFF is the alist from `orgist-diff-element', SNAPSHOT its last-sync
state, REMOTE its live state or nil, LOC its (PROJECT BUFFER . POS)."
  (let ((fields nil)
        (remote-changed nil))
    (dolist (change diff)
      (let* ((field (car change))
             (old (cadr change))
             (new (cddr change)))
        (cond
         ((eq field :notes)
          (dolist (note (if loc (orgist-confirm--new-notes (cadr loc) (cddr loc) old) nil))
            (push (list :name "note" :new note) fields)))
         ;; Keys mean nothing to a reader: show the neighbours instead.
         ((eq field :order)
          (let ((labels (when loc
                          (with-current-buffer (cadr loc)
                            (save-excursion
                              (goto-char (cddr loc))
                              (orgist--order-position-labels))))))
            (push (list :name "position" :old (car labels) :new (cdr labels))
                  fields)))
         (t
          (when (and remote (memq field orgist-confirm--remote-fields))
            (when (orgist-confirm--remote-changed-p field remote snapshot)
              (push (orgist-confirm--field-name field) remote-changed))
            (setq old (plist-get remote field)))
          (push (list :name (orgist-confirm--field-name field)
                      :old (orgist-confirm--field-value field old)
                      :new (orgist-confirm--field-value field new))
                fields)))))
    (cons (nreverse fields) (nreverse remote-changed))))

(defun orgist-confirm--item (change buffers remotes)
  "Return (PROJECT . ITEM) for CHANGE.
BUFFERS is the project buffer alist, REMOTES the live-state table."
  (let* ((id (car change))
         (diff (cdr change))
         (snapshot (gethash id orgist-snapshots))
         (loc (orgist-confirm--locate id buffers))
         (heading (when loc
                    (with-current-buffer (cadr loc)
                      (save-excursion
                        (goto-char (cddr loc))
                        (car (orgist-extract-heading-and-tags))))))
         (label (or heading (plist-get snapshot :content) "?"))
         (project (or (car loc)
                      (and snapshot (orgist-confirm--project-of-deleted snapshot buffers))
                      "?"))
         (take-remote (list :key 'take-remote :label "take Todoist's version instead"
                            :cell (list orgist-confirm-prefer-remote)))
         (item
          (pcase diff
            ('deleted
             (list :label label :kind 'deleted :warning "permanent"
                   :toggles (list take-remote)
                   :fields (delq nil
                                 (list (when-let* ((d (orgist-confirm--field-value
                                                       :description
                                                       (plist-get snapshot :description))))
                                         (list :name "description" :old d))))))
            ((or 'new 'new-section)
             (let ((local (when loc
                            (with-current-buffer (cadr loc)
                              (save-excursion
                                (goto-char (cddr loc))
                                (orgist-element-local-state))))))
               (list :label label :kind 'new
                     :summary (if (eq diff 'new-section) "new section" "new")
                     :fields (when local (orgist-confirm--new-fields local)))))
            (_
             (let ((parts (orgist-confirm--modified-fields
                           diff snapshot (gethash id remotes) loc)))
               (list :label label :kind 'modified
                     :toggles (list take-remote)
                     :fields (car parts)
                     :warning (when (cdr parts)
                                (format "changed in Todoist since last sync: %s"
                                        (string-join (cdr parts) ", ")))))))))
    (cons project (append item (list :data change)))))

(defun orgist-confirm--fetch-remotes (changes)
  "Return a table ID → live state for the modified elements of CHANGES."
  (let ((table (make-hash-table :test 'equal))
        (modified (seq-filter (lambda (c) (consp (cdr c))) changes)))
    (if (> (length modified) orgist-confirm-remote-fetch-limit)
        (orgist-log 'info "Confirm: %d modified elements exceed the remote fetch limit (%d), using snapshots"
                    (length modified) orgist-confirm-remote-fetch-limit)
      (dolist (change modified)
        (let* ((id (car change))
               (snapshot (gethash id orgist-snapshots))
               (section-p (plist-get snapshot :section-p))
               (remote (orgist-confirm--fetch-remote id section-p)))
          (when remote
            (puthash id (orgist-confirm--remote-state remote section-p) table)))))
    table))

(defun orgist-confirm--items (changes commands)
  "Build the `org-sync-confirm' tree for CHANGES and their COMMANDS."
  (let* ((buffers (orgist-confirm--project-buffers))
         (remotes (orgist-confirm--fetch-remotes changes))
         (unattached (orgist-confirm--unattached-commands commands))
         (projects nil))
    (dolist (change changes)
      (let* ((entry (orgist-confirm--item change buffers remotes))
             (cell (or (assoc (car entry) projects)
                       (let ((c (list (car entry))))
                         (push c projects)
                         c))))
        (setcdr cell (append (cdr cell) (list (cdr entry))))))
    (setq projects (sort projects (lambda (a b) (string< (car a) (car b)))))
    (append
     (mapcar (lambda (p) (list :label (car p) :children (cdr p))) projects)
     (when unattached
       (list (list :label "Batch"
                   :children
                   (mapcar (lambda (cmd)
                             (list :label (format "%s %s"
                                                  (alist-get 'type cmd)
                                                  (or (alist-get 'name (alist-get 'args cmd)) ""))
                                   :kind 'new :fixed t
                                   :summary "sent with the batch"))
                           unattached)))))))

;;; Execution

(defun orgist-confirm--takes-remote-p (item)
  "Return non-nil if ITEM's \"take Todoist's version\" box is ticked."
  (let ((toggle (seq-find (lambda (tg) (eq (plist-get tg :key) 'take-remote))
                          (plist-get item :toggles))))
    (and toggle (car (plist-get toggle :cell)))))

(defun orgist-confirm--take-remote (items)
  "Make the elements of ITEMS Todoist's current version in the files.
Each element is fetched now, so the newest state wins.  Returns the
labels of those that failed."
  (let ((failed nil))
    (orgist--history-checkpoint "Before taking Todoist's version: local state")
    (dolist (item items)
      (let* ((id (car (plist-get item :data)))
             (snapshot (gethash id orgist-snapshots))
             (element (orgist--fetch-element id (plist-get snapshot :section-p))))
        (condition-case err
            (if (not element)
                (error "Todoist no longer has it")
              (orgist-take-remote-element id element))
          (error
           (push (format "%s: %s" (plist-get item :label) (error-message-string err))
                 failed)))))
    (orgist--history-checkpoint
     (format "Took Todoist's version of %d element(s)" (- (length items) (length failed))))
    (when failed
      (orgist-log 'error "Could not take Todoist's version of %s" (string-join (nreverse failed) "; ")))
    failed))

(defun orgist-confirm--execute (items total commands)
  "Send the changes carried by ITEMS, or take Todoist's version of them.
TOTAL is the number of changes offered; COMMANDS the batch built for
all of them.  Items whose \"take Todoist's version\" box is ticked are
not sent: their elements become Todoist's version in the files (see
`orgist-confirm--take-remote').  A strict subset is regenerated for
the changes still to send, and the verification stamps are dropped so
the rest re-detects.
While another write-back runs, nothing is sent and the sync cycle
ends: the review opens again, with fresh changes, once it is done."
  (when (eq 'deferred
            (orgist--call-with-write-back-lock
             (lambda () (orgist-confirm--execute-1 items total commands))))
    (setq orgist-sync-mutex nil)
    (user-error "Orgist: a write-back is running; the review opens again when it ends")))

(defun orgist-confirm--execute-1 (items total commands)
  "Do the work of `orgist-confirm--execute' with ITEMS, TOTAL and COMMANDS."
  (let* ((taken (seq-filter #'orgist-confirm--takes-remote-p items))
         (to-send (seq-remove #'orgist-confirm--takes-remote-p items))
         (changes (delq nil (mapcar (lambda (i) (plist-get i :data)) to-send))))
    (when taken
      (orgist-confirm--take-remote taken))
    (cond
     ((and (null taken) (= (length changes) total))
      (orgist-execute-write-back commands))
     (changes
      (orgist-log 'info "Write-back: %d of %d change(s) to send, the rest stays pending"
                  (length changes) total)
      (setq orgist--pending-stamps nil)
      (orgist-execute-write-back (orgist-changes-to-commands changes)))
     (t
      (setq orgist--pending-stamps nil)))))

(defun orgist-confirm--cancel ()
  "Abort the sync cycle so local changes are offered again later."
  (orgist-log 'info "Write-back cancelled by user")
  (setq orgist-sync-mutex nil))

;;; Entry point

(defun orgist-confirm-show (changes commands &optional continuation)
  "Display the review buffer for write-back CHANGES and their COMMANDS.
CHANGES is the list of (ID . DIFF) pairs from `orgist-diff-all-elements'.
CONTINUATION, if non-nil, is called after a confirmed write-back to
continue the sync flow.  It is NOT called on cancel."
  (let ((total (length changes)))
    (org-sync-confirm-show
     (list :title "Orgist Write-Back"
           :buffer "*orgist-confirm*"
           :confirm-label "Confirm"
           :items (orgist-confirm--items changes commands)
           :toggles '((:key take-remote :label "take Todoist's version of every change"))
           :execute (lambda (items) (orgist-confirm--execute items total commands))
           :on-success (lambda (_items) (when continuation (funcall continuation)))
           :on-cancel #'orgist-confirm--cancel))))

(provide 'orgist-confirm)

;;; orgist-confirm.el ends here
