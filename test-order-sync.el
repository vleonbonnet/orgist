;;; test-order-sync.el --- Sibling order through random edits on both sides -*- lexical-binding: t; -*-

;; Usage: emacs --batch -L . -l ert -l test-order-sync.el -f ert-run-tests-batch-and-exit
;;
;; Tasks and sections are reordered here and in Todoist, at random: moved
;; within their parent and across parents, written new, sorted, done and
;; reopened.  Each round, write-back sends the local edits to a simulated
;; Todoist through the real command path, Todoist makes its own edits,
;; and a pull brings every element Todoist changed.  After each round the
;; open tasks and sections of every parent must stand in the same order
;; in the file and in Todoist, nothing may be left to push, and the save
;; may have sent no more placements than the edits it made.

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

;;; Random numbers

(defvar orgist-sim--seed 1 "State of the simulation's random numbers.")

(defun orgist-sim--random (n)
  "Return a random integer in [0, N)."
  (setq orgist-sim--seed (mod (+ (* orgist-sim--seed 1103515245) 12345) 2147483648))
  (if (> n 0) (mod (/ orgist-sim--seed 65536) n) 0))

(defun orgist-sim--pick (list)
  "Return a random element of LIST, or nil when it is empty."
  (when list (nth (orgist-sim--random (length list)) list)))

;;; Simulated Todoist

(defvar orgist-sim--todoist nil
  "Table from element ID to its plist in the simulated Todoist:
:type `item' or `section', :content, :section, :parent, :key, :checked.")

(defvar orgist-sim--changed nil
  "Table of the IDs Todoist changed since the last pull.")

(defvar orgist-sim--next-id 0 "Counter for the IDs Todoist assigns.")

(defvar orgist-sim--verbose nil "When non-nil, log each round's edits and file.")

(defvar orgist-sim--refused nil
  "UUIDs of the commands the simulated Todoist refused, as it refuses a cycle.")

(defun orgist-sim--get (id prop)
  (plist-get (gethash id orgist-sim--todoist) prop))

(defun orgist-sim--set (id &rest props)
  (let ((element (gethash id orgist-sim--todoist)))
    (cl-loop for (key value) on props by #'cddr
             do (setq element (plist-put element key value)))
    (puthash id element orgist-sim--todoist)
    (puthash id t orgist-sim--changed)))

(defun orgist-sim--group (id)
  "Return the group of element ID: the parent Todoist orders it under."
  (if (eq (orgist-sim--get id :type) 'section)
      '("PROJ1" . section)
    (cons (or (orgist-sim--get id :parent) (orgist-sim--get id :section) "PROJ1")
          'item)))

(defun orgist-sim--members (group &optional except)
  "Return the IDs of the open elements of GROUP in Todoist's order, but EXCEPT."
  (let ((ids nil))
    (maphash (lambda (id _)
               (when (and (equal (orgist-sim--group id) group)
                          (not (orgist-sim--get id :checked))
                          (not (equal id except)))
                 (push id ids)))
             orgist-sim--todoist)
    (sort ids :lessp (lambda (a b) (string< (orgist-sim--get a :key)
                                            (orgist-sim--get b :key))))))

(defun orgist-sim--key-at (group index &optional except)
  "Return a key that places an element at INDEX among GROUP's members, but EXCEPT."
  (let ((members (orgist-sim--members group except)))
    (orgist-order-key-between
     (and (> index 0) (orgist-sim--get (nth (1- index) members) :key))
     (and (length> members index) (orgist-sim--get (nth index members) :key)))))

(defun orgist-sim--last-key (group &optional except)
  "Return a key after every member of GROUP, but EXCEPT."
  (orgist-sim--key-at group (length (orgist-sim--members group except)) except))

(defun orgist-sim--stored-key (group key self)
  "Return the key Todoist stores when SELF asks for KEY in GROUP.
A key a sibling already holds becomes one just after it."
  (let* ((members (orgist-sim--members group self))
         (taken (cl-position key members
                             :key (lambda (id) (orgist-sim--get id :key)) :test #'equal)))
    (if (not taken)
        key
      (orgist-order-key-between key (and (length> members (1+ taken))
                                         (orgist-sim--get (nth (1+ taken) members) :key))))))

(defun orgist-sim--apply (command mapping)
  "Apply write-back COMMAND to the simulated Todoist; MAPPING maps temp IDs."
  (let* ((args (alist-get 'args command))
         (resolve (lambda (id) (or (alist-get id mapping nil nil #'equal) id)))
         (id (funcall resolve (alist-get 'id args))))
    (pcase (alist-get 'type command)
      ((or "item_add" "section_add")
       (let* ((new (format "R%d" (cl-incf orgist-sim--next-id)))
              (section-p (equal (alist-get 'type command) "section_add"))
              (parent (funcall resolve (alist-get 'parent_id args)))
              (section (funcall resolve (alist-get 'section_id args))))
         (puthash new (list :type (if section-p 'section 'item)
                            :content (or (alist-get 'content args) (alist-get 'name args))
                            :section (if parent (orgist-sim--get parent :section) section)
                            :parent parent :checked nil)
                  orgist-sim--todoist)
         (let ((group (orgist-sim--group new))
               (key (alist-get 'order_key args)))
           (orgist-sim--set new :key (if key
                                         (orgist-sim--stored-key group key new)
                                       (orgist-sim--last-key group new))))
         (push (cons (alist-get 'temp_id command) new) mapping)))
      ((or "item_update" "section_update")
       (when-let* ((content (or (alist-get 'content args) (alist-get 'name args))))
         (orgist-sim--set id :content content))
       (when-let* ((key (alist-get 'order_key args)))
         (orgist-sim--set id :key (orgist-sim--stored-key (orgist-sim--group id) key id))))
      ("item_move"
       (let ((parent (funcall resolve (alist-get 'parent_id args)))
             (section (funcall resolve (alist-get 'section_id args))))
         (if (and parent (orgist-sim--descends-p parent id))
             (push (alist-get 'uuid command) orgist-sim--refused)
           (orgist-sim--set id :parent parent
                            :section (if parent (orgist-sim--get parent :section) section))
           ;; A moved task goes last; its subtasks follow it.
           (orgist-sim--set id :key (orgist-sim--last-key (orgist-sim--group id) id))
           (orgist-sim--set-subtree-section id))))
      ((or "item_complete" "item_close")
       (orgist-sim--set id :checked t))
      ("item_uncomplete"
       (orgist-sim--set id :checked nil)
       (orgist-sim--set id :key (orgist-sim--last-key (orgist-sim--group id) id))))
    mapping))

(defun orgist-sim--set-subtree-section (id)
  "Give the subtasks of ID the section of ID, as Todoist does on a move."
  (maphash (lambda (child _)
             (when (equal (orgist-sim--get child :parent) id)
               (orgist-sim--set child :section (orgist-sim--get id :section))
               (orgist-sim--set-subtree-section child)))
           orgist-sim--todoist))

(defun orgist-sim--remote (operation &rest args)
  "Stand in for `orgist-remote': the simulated Todoist answers commands."
  (pcase operation
    ('commands
     (let* ((commands (json-parse-string
                       (alist-get "commands" (plist-get args :data) nil nil #'equal)
                       :object-type 'alist :array-type 'list :null-object nil))
            (mapping nil))
       (dolist (command commands)
         (setq mapping (orgist-sim--apply command mapping)))
       (funcall (plist-get args :success)
                :data `((sync_status . ,(mapcar (lambda (c)
                                                  (cons (intern (alist-get 'uuid c))
                                                        (if (member (alist-get 'uuid c) orgist-sim--refused)
                                                            '((error . "Invalid parent") (error_code . 20))
                                                          "ok")))
                                                commands))
                        (temp_id_mapping . ,(mapcar (lambda (m) (cons (intern (car m)) (cdr m)))
                                                    mapping))))))
    (_ (error "The simulation does not answer %S" operation))))

;;; Todoist's own edits

(defun orgist-sim--tasks (&optional open)
  "Return the IDs of Todoist's tasks, only the open ones with OPEN."
  (let ((ids nil))
    (maphash (lambda (id _)
               (when (and (eq (orgist-sim--get id :type) 'item)
                          (not (and open (orgist-sim--get id :checked))))
                 (push id ids)))
             orgist-sim--todoist)
    (sort ids :lessp #'string<)))

(defun orgist-sim--descends-p (id ancestor)
  "Return non-nil if task ID is ANCESTOR or lies under it."
  (let ((found nil))
    (while (and id (not found))
      (setq found (equal id ancestor)
            id (orgist-sim--get id :parent)))
    found))

(defun orgist-sim--depth (id)
  "Return how many tasks lie above task ID."
  (let ((depth 0))
    (while (setq id (orgist-sim--get id :parent))
      (cl-incf depth))
    depth))

(defun orgist-sim--under-here-p (id ancestor)
  "Return non-nil if the heading of ID lies in the subtree of ANCESTOR here.
Moves that would make a cycle across the two sides are left out: the
side that comes second refuses them, and resolving them is not order."
  (save-excursion
    (orgist-build-id-cache)
    (when-let* ((start (orgist-find-element-by-id ancestor))
                (pos (orgist-find-element-by-id id)))
      (goto-char start)
      (and (>= pos start) (< pos (orgist--subtree-end))))))

(defun orgist-sim--remote-parents (id)
  "Return the places task ID may move to in Todoist, as (PARENT . SECTION)."
  (append '((nil . nil))
          (mapcar (lambda (s) (cons nil s))
                  (seq-filter (lambda (s) (eq (orgist-sim--get s :type) 'section))
                              (hash-table-keys orgist-sim--todoist)))
          (mapcar (lambda (p) (cons p (orgist-sim--get p :section)))
                  (seq-filter (lambda (p) (and (not (orgist-sim--descends-p p id))
                                               (not (orgist-sim--under-here-p p id))
                                               (< (orgist-sim--depth p) 2)))
                              (orgist-sim--tasks t)))))

(defun orgist-sim--remote-edit ()
  "Make one random edit in Todoist; return its description."
  (pcase (orgist-sim--random 6)
    (0 (when-let* ((id (orgist-sim--pick (orgist-sim--tasks t))))
         (let ((group (orgist-sim--group id)))
           (orgist-sim--set id :key (orgist-sim--key-at
                                     group (orgist-sim--random (1+ (length (orgist-sim--members group id))))
                                     id))
           (format "Todoist moved %s within its parent" id))))
    (1 (when-let* ((id (orgist-sim--pick (orgist-sim--tasks t)))
                   (place (orgist-sim--pick (orgist-sim--remote-parents id))))
         (orgist-sim--set id :parent (car place) :section (cdr place))
         (orgist-sim--set-subtree-section id)
         (let ((group (orgist-sim--group id)))
           (orgist-sim--set id :key (orgist-sim--key-at
                                     group (orgist-sim--random (1+ (length (orgist-sim--members group id))))
                                     id)))
         (format "Todoist moved %s under %S" id place)))
    (2 (let* ((id (format "R%d" (cl-incf orgist-sim--next-id)))
              (place (orgist-sim--pick (orgist-sim--remote-parents id))))
         (puthash id (list :type 'item :content (format "Remote %s" id)
                           :parent (car place) :section (cdr place) :checked nil)
                  orgist-sim--todoist)
         (let ((group (orgist-sim--group id)))
           (orgist-sim--set id :key (orgist-sim--key-at
                                     group (orgist-sim--random (1+ (length (orgist-sim--members group id))))
                                     id)))
         (format "Todoist added %s under %S" id place)))
    (3 (when-let* ((id (orgist-sim--pick (seq-filter (lambda (s) (eq (orgist-sim--get s :type) 'section))
                                                     (hash-table-keys orgist-sim--todoist)))))
         (orgist-sim--set id :key (orgist-sim--key-at
                                   '("PROJ1" . section)
                                   (orgist-sim--random (length (orgist-sim--members '("PROJ1" . section))))
                                   id))
         (format "Todoist moved section %s" id)))
    (4 (when-let* ((id (orgist-sim--pick
                        (seq-filter (lambda (id) (not (seq-find (lambda (c) (equal (orgist-sim--get c :parent) id))
                                                                (orgist-sim--tasks t))))
                                    (orgist-sim--tasks t)))))
         (orgist-sim--set id :checked t)
         (format "Todoist completed %s" id)))
    (5 (when-let* ((id (orgist-sim--pick (seq-filter (lambda (id) (orgist-sim--get id :checked))
                                                     (orgist-sim--tasks)))))
         (orgist-sim--set id :checked nil)
         (orgist-sim--set id :key (orgist-sim--last-key (orgist-sim--group id) id))
         (format "Todoist reopened %s" id)))))

(defun orgist-sim--pull ()
  "Pull every element Todoist changed since the last pull."
  (let ((sections nil) (items nil))
    (maphash
     (lambda (id _)
       (if (eq (orgist-sim--get id :type) 'section)
           (push `((id . ,id) (name . ,(orgist-sim--get id :content)) (project_id . "PROJ1")
                   (section_order . 0) (order_key . ,(orgist-sim--get id :key))
                   (is_archived . :json-false) (is_deleted . :json-false))
                 sections)
         (push `((id . ,id) (content . ,(orgist-sim--get id :content)) (description . "")
                 (project_id . "PROJ1") (section_id . ,(orgist-sim--get id :section))
                 (parent_id . ,(orgist-sim--get id :parent))
                 (checked . ,(if (orgist-sim--get id :checked) t :json-false))
                 (priority . 1) (labels . []) (child_order . 0)
                 (order_key . ,(orgist-sim--get id :key))
                 (added_at . "2026-01-01T10:00:00Z") (is_deleted . :json-false))
               items)))
     orgist-sim--changed)
    (clrhash orgist-sim--changed)
    (let ((orgist--batch-save-pending (make-hash-table :test 'eq)))
      (orgist--apply-pull nil sections items)
      (orgist--flush-pending-saves))))

;;; Edits here

(defun orgist-sim--headings (predicate)
  "Return the IDs of the element headings for which PREDICATE holds at point."
  (let ((ids nil))
    (org-map-entries (lambda ()
                       (when-let* ((id (orgist--element-id))
                                   ((funcall predicate)))
                         (push id ids))))
    (nreverse ids)))

(defun orgist-sim--open-task-p ()
  (let ((state (org-get-todo-state)))
    (and state (not (member state org-done-keywords)))))

(defun orgist-sim--goto (id)
  (orgist-build-id-cache)
  (goto-char (or (orgist-find-element-by-id id) (error "No heading for %s" id))))

(defun orgist-sim--child-starts (parent-id)
  "Return the starts of the child headings of PARENT-ID, or of the file's top level."
  (save-excursion
    (if parent-id
        (progn (orgist-sim--goto parent-id)
               (let ((level (org-current-level)) (end (orgist--subtree-end)) (starts nil))
                 (forward-line 1)
                 (while (re-search-forward org-outline-regexp-bol end t)
                   (when (= (org-current-level) (1+ level))
                     (push (line-beginning-position) starts)))
                 (nreverse starts)))
      (goto-char (point-min))
      (let ((starts nil))
        (while (re-search-forward "^\\* " nil t)
          (push (line-beginning-position) starts))
        (nreverse starts)))))

(defun orgist-sim--paste (text parent-id)
  "Paste subtree TEXT among the children of PARENT-ID, or at the top level, at random."
  (let* ((starts (orgist-sim--child-starts parent-id))
         (k (orgist-sim--random (1+ (length starts))))
         (level (if parent-id
                    (save-excursion (orgist-sim--goto parent-id) (1+ (org-current-level)))
                  1)))
    (if (length> starts k)
        (goto-char (nth k starts))
      (if parent-id
          (progn (orgist-sim--goto parent-id) (goto-char (orgist--subtree-end)))
        (goto-char (point-max)))
      (unless (bolp) (insert "\n")))
    (org-paste-subtree level text)))

(defun orgist-sim--local-parents (id)
  "Return the headings task ID may move under here: nil for the top level."
  (cons nil
        (orgist-sim--headings
         (lambda ()
           (and (not (equal (orgist--element-id) id))
                (or (org-entry-get (point) "SECTION")
                    (and (orgist-sim--open-task-p) (< (org-current-level) 3)
                         (not (orgist-sim--descends-p (orgist--element-id) id)))))))))

(defun orgist-sim--local-edit ()
  "Make one random edit here; return (DESCRIPTION . PLACEMENTS).
PLACEMENTS is how many keys the edit may need sent."
  (pcase (orgist-sim--random 6)
    (0 (when-let* ((id (orgist-sim--pick (orgist-sim--headings #'orgist-sim--open-task-p))))
         (orgist-sim--goto id)
         (let ((steps (1+ (orgist-sim--random 3)))
               (up (= 0 (orgist-sim--random 2))))
           (dotimes (_ steps)
             (ignore-errors (if up (org-move-subtree-up) (org-move-subtree-down))))
           (cons (format "moved %s %s" id (if up "up" "down")) 1))))
    (1 (when-let* ((id (orgist-sim--pick (orgist-sim--headings #'orgist-sim--open-task-p))))
         (orgist-sim--goto id)
         (let* ((end (orgist--subtree-end))
                (text (buffer-substring (point) end)))
           (delete-region (point) end)
           (let ((parent (orgist-sim--pick (orgist-sim--local-parents id))))
             (orgist-sim--paste text parent)
             (cons (format "moved %s under %s" id parent) 1)))))
    (2 (let* ((title (format "Local %d" (orgist-sim--random 100000)))
              (parent (orgist-sim--pick (orgist-sim--local-parents nil))))
         (orgist-sim--paste (concat "* TODO " title "\n") parent)
         (cons (format "wrote %s under %s" title parent) 0)))
    (3 (let* ((parent (orgist-sim--pick (orgist-sim--local-parents nil)))
              (children (length (orgist-sim--child-starts parent))))
         (when (> children 1)
           (if parent (orgist-sim--goto parent) (goto-char (point-min)))
           (org-sort-entries nil ?a)
           (cons (format "sorted under %s" parent) children))))
    (4 (when-let* ((id (orgist-sim--pick
                        (orgist-sim--headings
                         (lambda () (and (orgist-sim--open-task-p)
                                         (not (save-excursion
                                                (let ((end (orgist--subtree-end)) (found nil))
                                                  (forward-line 1)
                                                  (while (and (not found)
                                                              (re-search-forward org-outline-regexp-bol end t))
                                                    (setq found (orgist-sim--open-task-p)))
                                                  found)))))))))
         (orgist-sim--goto id)
         (org-todo "DONE")
         (cons (format "completed %s" id) 0)))
    (5 (when-let* ((id (orgist-sim--pick
                        (orgist-sim--headings
                         (lambda () (and (member (org-get-todo-state) org-done-keywords)
                                         (save-excursion
                                           (or (not (org-up-heading-safe))
                                               (org-entry-get (point) "SECTION")
                                               (orgist-sim--open-task-p)))))))))
         (orgist-sim--goto id)
         (org-todo "TODO")
         (cons (format "reopened %s" id) 1)))))

;;; Checks

(defun orgist-sim--file-groups ()
  "Return an alist from group to the open element IDs in file order."
  (let ((groups nil))
    (org-map-entries
     (lambda ()
       (when-let* ((id (orgist--order-member-id)))
         (let* ((section-p (and (org-entry-get (point) "SECTION") t))
                (group (cons (orgist--parent-element-id) (if section-p 'section 'item)))
                (cell (assoc group groups)))
           (if cell
               (setcdr cell (append (cdr cell) (list id)))
             (push (list group id) groups))))))
    groups))

(defun orgist-sim--check (round log)
  "Check that the file and Todoist agree after ROUND; LOG describes the edits."
  (let ((file (orgist-sim--file-groups))
        (todoist nil))
    (maphash (lambda (id _)
               (unless (orgist-sim--get id :checked)
                 (let ((group (orgist-sim--group id)))
                   (unless (assoc group todoist)
                     (push (cons group (orgist-sim--members group)) todoist)))))
             orgist-sim--todoist)
    (dolist (entry todoist)
      (unless (equal (cdr entry) (alist-get (car entry) file nil nil #'equal))
        (ert-fail (list :round round :group (car entry)
                        :todoist (mapcar (lambda (id) (cons id (orgist-sim--get id :key)))
                                         (cdr entry))
                        :file (mapcar (lambda (id)
                                        (cons id (save-excursion
                                                   (orgist-sim--goto id)
                                                   (org-entry-get (point) "TODOIST-ORDER"))))
                                      (alist-get (car entry) file nil nil #'equal))
                        :edits log))))
    (dolist (entry file)
      (unless (assoc (car entry) todoist)
        (ert-fail (list :round round :only-in-file entry :edits log))))))

;;; The simulation

(defconst orgist-sim--fixture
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
** TODO Bravo one
:PROPERTIES:
:ID:       6b1
:TODOIST-ORDER: a1
:END:
** TODO Bravo two
:PROPERTIES:
:ID:       6b2
:TODOIST-ORDER: a2
:END:
* TODO Charlie
:PROPERTIES:
:ID:       6a3
:TODOIST-ORDER: a3
:END:
* Section One
:PROPERTIES:
:ID:       6s1
:SECTION:  t
:TODOIST-ORDER: a1
:END:
** TODO Echo
:PROPERTIES:
:ID:       6e1
:TODOIST-ORDER: a1
:END:
** TODO Foxtrot
:PROPERTIES:
:ID:       6e2
:TODOIST-ORDER: a2
:END:
* Section Two
:PROPERTIES:
:ID:       6s2
:SECTION:  t
:TODOIST-ORDER: a2
:END:
** TODO Hotel
:PROPERTIES:
:ID:       6h1
:TODOIST-ORDER: a1
:END:
** DONE India
:PROPERTIES:
:ID:       6h2
:TODOIST-ORDER: a2
:END:
** TODO Juliet
:PROPERTIES:
:ID:       6h3
:TODOIST-ORDER: a3
:END:
")

(defun orgist-sim--load-todoist ()
  "Fill the simulated Todoist from the fixture."
  (setq orgist-sim--todoist (make-hash-table :test 'equal)
        orgist-sim--changed (make-hash-table :test 'equal)
        orgist-sim--next-id 0)
  (dolist (e '(("6a1" item "Alpha" nil nil "a1") ("6a2" item "Bravo" nil nil "a2")
               ("6b1" item "Bravo one" nil "6a2" "a1") ("6b2" item "Bravo two" nil "6a2" "a2")
               ("6a3" item "Charlie" nil nil "a3")
               ("6s1" section "Section One" nil nil "a1") ("6s2" section "Section Two" nil nil "a2")
               ("6e1" item "Echo" "6s1" nil "a1") ("6e2" item "Foxtrot" "6s1" nil "a2")
               ("6h1" item "Hotel" "6s2" nil "a1") ("6h2" item "India" "6s2" nil "a2" t)
               ("6h3" item "Juliet" "6s2" nil "a3")))
    (puthash (nth 0 e) (list :type (nth 1 e) :content (nth 2 e) :section (nth 3 e)
                             :parent (nth 4 e) :key (nth 5 e) :checked (nth 6 e))
             orgist-sim--todoist)))

(defun orgist-sim--run (seed rounds)
  "Run ROUNDS rounds of the simulation from SEED."
  (let* ((dir (file-name-as-directory (make-temp-file "orgist-sim-" t)))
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
         (orgist-project-buffer-cache nil)
         (orgist-sim--seed seed))
    (orgist-sim--load-todoist)
    (with-temp-file file (insert orgist-sim--fixture))
    (with-temp-file (orgist--order-keys-marker-file))
    (let ((buf (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buf
            (orgist-build-id-cache)
            (org-map-entries
             (lambda ()
               (when-let* ((id (orgist--element-id)))
                 (puthash id (orgist-element-local-state) orgist-snapshots))))
            (cl-letf (((symbol-function 'orgist-remote) #'orgist-sim--remote)
                      ((symbol-function 'orgist--show-error-buffer) #'ignore))
              (dotimes (round rounds)
                (let ((log nil) (placements 0))
                  ;; Todoist edits made before the sync, then edits here.
                  (dotimes (_ (orgist-sim--random 3))
                    (push (orgist-sim--remote-edit) log)
                    (when orgist-sim--verbose (message "SIMEDIT %S" (car log))))
                  ;; Edits here act on what is visible, as a user's do.
                  (org-fold-show-all)
                  (dotimes (_ (orgist-sim--random 4))
                    (when-let* ((edit (orgist-sim--local-edit)))
                      (push (car edit) log)
                      (when orgist-sim--verbose (message "SIMEDIT %S" (car log)))
                      (cl-incf placements (cdr edit))))
                  ;; Fold the buffer as a session shows it: moves must
                  ;; not depend on what is visible.
                  (pcase (orgist-sim--random 3)
                    (0 (org-overview))
                    (1 (org-content 2))
                    (_ (org-fold-show-all)))
                  (save-buffer)
                  (let* ((commands (orgist-changes-to-commands (orgist-diff-all-elements)))
                         (keys-sent (seq-count
                                     (lambda (c) (and (member (alist-get 'type c)
                                                              '("item_update" "section_update"))
                                                      (alist-get 'order_key (alist-get 'args c))))
                                     commands)))
                    (when (> keys-sent placements)
                      (ert-fail (list :round round :keys-sent keys-sent :placements placements
                                      :commands (mapcar (lambda (c) (cons (alist-get 'type c)
                                                                          (alist-get 'args c)))
                                                        commands)
                                      :file (orgist-sim--file-groups)
                                      :edits (reverse log))))
                    (when orgist-sim--verbose
                      (message "SIMCOMMANDS %S\nSIMBEFOREPUSH\n%s" commands (buffer-string)))
                    (when commands
                      (orgist-execute-write-back commands)))
                  ;; Todoist edits made after the push, then the pull.
                  (dotimes (_ (orgist-sim--random 3))
                    (push (orgist-sim--remote-edit) log)
                    (when orgist-sim--verbose (message "SIMEDIT %S" (car log))))
                  (when orgist-sim--verbose
                    (message "SIMBEFOREPULL\n%s" (buffer-string)))
                  (orgist-sim--pull)
                  (save-buffer)
                  (setq log (reverse (delq nil log)))
                  (when orgist-sim--verbose
                    (message "SIMROUND %d %S" round log)
                    (message "SIMFILE %d\n%s" round (buffer-string)))
                  (orgist-sim--check round log)
                  (let ((pending (orgist-diff-all-elements)))
                    (when pending
                      (ert-fail (list :round round :pending pending :edits log))))))))
        (with-current-buffer buf (set-buffer-modified-p nil))
        (kill-buffer buf)
        (delete-directory dir t)))))

(ert-deftest orgist-order-sync/random-edits-on-both-sides ()
  "Both sides hold the same order after rounds of random edits on both."
  (dolist (seed '(1 2 3 4 5 6 7 8))
    (orgist-sim--run seed 30)))

(provide 'test-order-sync)
;;; test-order-sync.el ends here
