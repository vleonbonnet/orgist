;;; test-order-keys.el --- Regression tests for sibling order -*- lexical-binding: t; -*-

;; Usage: emacs --batch -L . -l ert -l test-order-keys.el -f ert-run-tests-batch-and-exit
;;
;; Orgist used to number siblings 0..n by position whenever a task was
;; added, moved, refiled or sorted.  Todoist's stored `child_order'
;; values are rarely 0..n (completed and deleted tasks leave gaps), so
;; one new task renumbered most of its siblings: adding a task to a
;; 53-task section sent 31 `item_reorder' commands (seen 2026-12-10).
;; Orgist now keeps Todoist's `order_key', a fractional index, in
;; TODOIST-ORDER: a new or moved heading gets a key between its
;; neighbours' keys, and no other heading changes.

(add-to-list 'load-path
             (expand-file-name "~/.emacs.d/elpaca/builds/request"))
;; org-sync-confirm is required by orgist-confirm; prefer the elpaca build,
;; fall back to the source checkout on a fresh clone.
(dolist (dir '("~/.emacs.d/elpaca/builds/org-sync-confirm"
               "~/.emacs.d/elpaca/sources/org-sync-confirm"))
  (when (file-directory-p (expand-file-name dir))
    (add-to-list 'load-path (expand-file-name dir))))
(add-to-list 'load-path default-directory)
(require 'test-isolation)
(require 'ert)
(require 'cl-lib)
(require 'orgist)
(require 'orgist-confirm)

;;; Keys

(ert-deftest orgist-order-keys/between-matches-fractional-indexing ()
  "Keys match the test cases of rocicorp's fractional-indexing library."
  (dolist (case '((nil nil "a0") (nil "a0" "Zz") (nil "Zz" "Zy")
                  ("a0" nil "a1") ("a1" nil "a2") ("a0" "a1" "a0V")
                  ("a1" "a2" "a1V") ("a0V" "a1" "a0l") ("Zz" "a0" "ZzV")
                  ("Zz" "a1" "a0") (nil "Y00" "Xzzz") ("bzz" nil "c000")
                  ("a0" "a0V" "a0G") ("a0" "a0G" "a08") ("b125" "b129" "b127")
                  ("a0" "a1V" "a1") ("Zz" "a01" "a0") (nil "a0V" "a0")
                  (nil "b999" "b99")
                  (nil "A000000000000000000000000001" "A000000000000000000000000000V")
                  ("zzzzzzzzzzzzzzzzzzzzzzzzzzy" nil "zzzzzzzzzzzzzzzzzzzzzzzzzzz")
                  ("zzzzzzzzzzzzzzzzzzzzzzzzzzz" nil "zzzzzzzzzzzzzzzzzzzzzzzzzzzV")
                  ;; Between two of Todoist's own keys.
                  ("am" "an" "amV") ("a2o2vxh" "a38ftxn" "a3")))
    (should (equal (orgist-order-key-between (nth 0 case) (nth 1 case))
                   (nth 2 case)))))

(ert-deftest orgist-order-keys/between-rejects-invalid-bounds ()
  "Invalid keys and bounds out of order signal an error."
  (dolist (case '((nil "A00000000000000000000000000") ("a00" nil) ("a00" "a1")
                  ("0" "1") ("a1" "a0") ("a1" "a1") ("a" nil)))
    (should-error (orgist-order-key-between (nth 0 case) (nth 1 case)))))

(ert-deftest orgist-order-keys/validity ()
  "Valid keys have a full integer part and no trailing zero in the fraction."
  (dolist (key '("a0" "Zz" "a6VMYhgf" "b13Ve4fpz" "ZzgNu" "amVT4HPE"
                 "A000000000000000000000000000V"))
    (should (orgist-order-key-valid-p key)))
  (dolist (key '(nil "" "a" "a30" "a00" "0" "38" "-1" "a-1" "b1"
                     "A00000000000000000000000000"))
    (should-not (orgist-order-key-valid-p key))))

(ert-deftest orgist-order-keys/n-keys-between ()
  "N keys ascend between their bounds, as the library generates them."
  (dolist (case '((nil nil 5 ("a0" "a1" "a2" "a3" "a4"))
                  ("a4" nil 3 ("a5" "a6" "a7"))
                  (nil "a0" 3 ("Zx" "Zy" "Zz"))
                  ("a0" "a1" 5 ("a08" "a0G" "a0V" "a0d" "a0l"))
                  ("am" "an" 3 ("amG" "amV" "aml"))
                  ("az" nil 2 ("b00" "b01"))
                  ("a0" "a1" 0 nil)))
    (should (equal (orgist-order-keys-between (nth 0 case) (nth 1 case) (nth 2 case))
                   (nth 3 case)))))

(ert-deftest orgist-order-keys/random-insertions-stay-sorted ()
  "Keys inserted at random places keep the list in string order."
  (let ((keys nil)
        (state 7))
    (dotimes (_ 500)
      (setq state (mod (+ (* state 1103515245) 12345) 2147483648))
      (let* ((pos (mod state (1+ (length keys))))
             (key (orgist-order-key-between (and (> pos 0) (nth (1- pos) keys))
                                            (nth pos keys))))
        (should (orgist-order-key-valid-p key))
        (setq keys (append (seq-take keys pos) (list key) (nthcdr pos keys)))))
    (should (equal keys (sort keys :lessp #'string<)))
    (should (equal keys (seq-uniq keys)))))

(ert-deftest orgist-order-keys/kept-keys ()
  "The longest ascending series keeps its keys; the moved heading changes."
  (dolist (case '((("a0" "a1" "a2") (t t t))
                  ;; A2 moved up one: it changes, not its neighbour.
                  (("a0" "a2" "a1" "a3") (t nil t t))
                  ;; Last moved to the top, first moved to the bottom.
                  (("a3" "a0" "a1" "a2") (nil t t t))
                  (("a1" "a2" "a3" "a0") (t t t nil))
                  ;; New headings, integers from before keys, and ties.
                  (("a0" nil "a1") (t nil t))
                  (("a0" "12" "a1") (t nil t))
                  (("a0" "a0" "a0") (nil nil t))
                  (nil nil)))
    (should (equal (orgist--order-keys-kept (car case)) (cadr case)))))

;;; Fixtures

(defun orgist-test--heading (stars state title id key &optional extra)
  "Return the Org text of a heading with STARS, STATE, TITLE, ID and order KEY.
EXTRA is more property drawer text."
  (concat stars " " (if state (concat state " ") "") title "\n"
          ":PROPERTIES:\n:ID:       " id "\n"
          (if key (concat ":TODOIST-ORDER: " key "\n") "")
          (or extra "")
          ":END:\n\n"))

(defconst orgist-test--file-header
  ":PROPERTIES:\n:ID:       PROJ1\n:TODOIST-PROJECT:\n:END:\n#+TITLE: Proj\n")

(defmacro orgist-test--with-project (text &rest body)
  "Run BODY in a throwaway project file holding TEXT after the file drawer.
Every element heading gets a snapshot matching its local state, and
the base directory counts as holding order keys.  BODY runs in the
buffer visiting the file."
  (declare (indent 1))
  `(let* ((dir (file-name-as-directory (make-temp-file "orgist-test-" t)))
          (file (expand-file-name "Proj.org" dir))
          (orgist-base-dir dir)
          (orgist-snapshot-file (expand-file-name "snapshots.el" dir))
          (orgist-log-file nil)
          (orgist-history-directory nil)
          (orgist--history-cache nil)
          (orgist--write-back-stamps nil)
          (orgist--write-back-stamps-path nil)
          (orgist--pending-stamps nil)
          (orgist--snapshot-count-on-disk nil)
          (orgist-snapshots (make-hash-table :test 'equal))
          (orgist-sync-comments nil)
          (orgist-sync-attachments nil)
          (orgist-enable-write-back t)
          (orgist-project-buffer-cache nil))
     (with-temp-file file (insert orgist-test--file-header ,text))
     (let ((buf (find-file-noselect file)))
       (unwind-protect
           (with-current-buffer buf
             (orgist-build-id-cache)
             (org-map-entries
              (lambda ()
                (when-let* ((id (orgist--element-id)))
                  (puthash id (orgist-element-local-state) orgist-snapshots))))
             (with-temp-file (orgist--order-keys-marker-file))
             ,@body)
         (with-current-buffer buf
           (set-buffer-modified-p nil))
         (kill-buffer buf)
         (delete-directory dir t)))))

(defun orgist-test--goto (title)
  "Move point to the heading whose title is TITLE."
  (goto-char (point-min))
  (re-search-forward (format "^\\*+ \\(?:[A-Z]+ \\)?%s$" (regexp-quote title)))
  (org-back-to-heading t))

(defun orgist-test--key (title)
  "Return the TODOIST-ORDER of the heading whose title is TITLE."
  (save-excursion
    (orgist-test--goto title)
    (org-entry-get (point) "TODOIST-ORDER")))

(defun orgist-test--titles ()
  "Return the titles of the buffer's headings, in buffer order."
  (org-map-entries (lambda () (org-get-heading t t t t))))

(defun orgist-test--commands ()
  "Return the write-back commands for the current buffer's changes."
  (save-buffer)
  (orgist-changes-to-commands (orgist-diff-all-elements)))

(defun orgist-test--of-type (type commands)
  "Return the COMMANDS of TYPE."
  (seq-filter (lambda (c) (equal (alist-get 'type c) type)) commands))

(defconst orgist-test--recurring
  ;; Todoist's keys around the gap at Malee's birthday (2026-12-10).
  (concat (orgist-test--heading "*" "TODO" "Coralie" "6aaa" "am")
          (orgist-test--heading "*" "TODO" "Jeremy-Ann" "6bbb" "an")
          (orgist-test--heading "*" "TODO" "Holidays" "6ccc" "aq")))

;;; Placing headings

(ert-deftest orgist-order-keys/new-heading-takes-a-key-between-its-neighbours ()
  "A task written between two siblings is created there; no sibling changes."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Jeremy-Ann")
    (insert "* TODO Malee\n\n")
    (let* ((commands (orgist-test--commands))
           (add (car (orgist-test--of-type "item_add" commands))))
      (should (equal (orgist-test--key "Malee") "amV"))
      (should (equal (alist-get 'order_key (alist-get 'args add)) "amV"))
      (should (length= commands 1))
      (should (equal (orgist-test--key "Coralie") "am"))
      (should (equal (orgist-test--key "Jeremy-Ann") "an")))))

(ert-deftest orgist-order-keys/adjacent-new-headings-share-the-gap ()
  "Two tasks written together between siblings take ascending keys in the gap."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Jeremy-Ann")
    (insert "* TODO Malee\n\n* TODO Dallas\n\n")
    (let ((commands (orgist-test--commands)))
      (should (equal (mapcar #'orgist-test--key '("Malee" "Dallas")) '("amG" "amV")))
      (should (length= commands 2)))))

(ert-deftest orgist-order-keys/new-headings-at-the-ends ()
  "Tasks written first and last take keys outside their siblings'."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Coralie")
    (insert "* TODO First\n\n")
    (goto-char (point-max))
    (insert "* TODO Last\n\n")
    (let ((commands (orgist-test--commands)))
      (should (equal (orgist-test--key "First") "al"))
      (should (equal (orgist-test--key "Last") "ar"))
      (should (length= (orgist-test--of-type "item_add" commands) 2))
      (should (length= commands 2)))))

(ert-deftest orgist-order-keys/move-sends-one-update ()
  "Moving a task with org-move-subtree-up changes that task's key alone."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Holidays")
    (org-move-subtree-up)
    (let* ((commands (orgist-test--commands))
           (update (car commands)))
      (should (equal (orgist-test--titles) '("Coralie" "Holidays" "Jeremy-Ann")))
      (should (length= commands 1))
      (should (equal (alist-get 'type update) "item_update"))
      (should (equal (alist-get 'id (alist-get 'args update)) "6ccc"))
      (should (equal (alist-get 'order_key (alist-get 'args update)) "amV"))
      ;; The snapshot follows the command once Todoist accepts it.
      (should (equal (orgist--command-snapshot-keys "item_update" (alist-get 'args update))
                     '(:order))))))

(ert-deftest orgist-order-keys/pasted-heading-is-placed ()
  "A heading killed and yanked elsewhere, which no hook sees, is placed too."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Coralie")
    (let ((text (buffer-substring (point) (orgist--subtree-end))))
      (delete-region (point) (orgist--subtree-end))
      (goto-char (point-max))
      (insert text))
    (let ((commands (orgist-test--commands)))
      (should (equal (orgist-test--titles) '("Jeremy-Ann" "Holidays" "Coralie")))
      (should (length= commands 1))
      (should (equal (alist-get 'order_key (alist-get 'args (car commands))) "ar")))))

(ert-deftest orgist-order-keys/sort-changes-the-fewest-keys ()
  "Sorting keeps the keys of the longest series already in order."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "Delta" "6d" "a0")
              (orgist-test--heading "*" "TODO" "Alpha" "6a" "a1")
              (orgist-test--heading "*" "TODO" "Bravo" "6b" "a2")
              (orgist-test--heading "*" "TODO" "Charlie" "6c" "a3"))
    (goto-char (point-min))
    (org-sort-entries nil ?a)
    (let ((commands (orgist-test--commands)))
      (should (equal (orgist-test--titles) '("Alpha" "Bravo" "Charlie" "Delta")))
      (should (length= commands 1))
      (should (equal (alist-get 'id (alist-get 'args (car commands))) "6d"))
      (should (equal (orgist-test--key "Delta") "a4")))))

(ert-deftest orgist-order-keys/done-tasks-and-notes-stay-out ()
  "Done tasks and other headings neither take keys nor block placement."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "One" "6a" "a1")
              (orgist-test--heading "*" "DONE" "Finished" "6f" "12")
              (orgist-test--heading "*" "TODO" "Two" "6b" "a2")
              "** Notes heading\n\n")
    (orgist-test--goto "Finished")
    (insert "* TODO Between\n\n")
    (let ((commands (orgist-test--commands)))
      (should (equal (orgist-test--key "Finished") "12"))
      (should (equal (orgist-test--key "Between") "a1V"))
      (should (length= commands 1)))))

(ert-deftest orgist-order-keys/reopened-task-keeps-its-place ()
  "A task reopened here, which Todoist would put last, is sent its key after."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "One" "6a" "a1")
              (orgist-test--heading "*" "DONE" "Again" "6r" "12")
              (orgist-test--heading "*" "TODO" "Two" "6b" "a2"))
    (orgist-test--goto "Again")
    (org-todo "TODO")
    (let* ((commands (orgist-test--commands))
           (types (mapcar (lambda (c) (alist-get 'type c)) commands)))
      (should (equal types '("item_uncomplete" "item_update")))
      (should (equal (alist-get 'order_key (alist-get 'args (cadr commands))) "a1V")))))

(ert-deftest orgist-order-keys/moved-under-another-parent ()
  "A task moved under another task is sent its key after the move."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "Parent" "6p" "a1")
              (orgist-test--heading "**" "TODO" "Child" "6c" "a0")
              (orgist-test--heading "*" "TODO" "Mover" "6m" "a2"))
    (orgist-test--goto "Mover")
    (org-demote-subtree)
    (let* ((commands (orgist-test--commands))
           (types (mapcar (lambda (c) (alist-get 'type c)) commands)))
      (should (equal types '("item_move" "item_update")))
      ;; Todoist puts a moved task last, so its key goes out after the
      ;; move: a fresh one after Child's, its old one counting for nothing.
      (should (equal (orgist-test--key "Mover") "a1"))
      (should (equal (orgist-test--key "Child") "a0"))
      (should (equal (alist-get 'order_key (alist-get 'args (cadr commands))) "a1")))))

(ert-deftest orgist-order-keys/edit-and-move-share-one-update ()
  "A task renamed and moved goes out as one update."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Holidays")
    (org-edit-headline "Holidays renamed")
    (org-move-subtree-up)
    (let* ((commands (orgist-test--commands))
           (args (alist-get 'args (car commands))))
      (should (length= commands 1))
      (should (equal (alist-get 'content args) "Holidays renamed"))
      (should (equal (alist-get 'order_key args) "amV")))))

(ert-deftest orgist-order-keys/sections-are-ordered-apart ()
  "A new section takes a key among sections; tasks keep theirs."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "Task" "6t" "a0")
              (orgist-test--heading "*" nil "Section A" "6sa" "a1" ":SECTION:  t\n")
              (orgist-test--heading "*" nil "Section B" "6sb" "a2" ":SECTION:  t\n"))
    (orgist-test--goto "Section B")
    (insert "* New section\n\n")
    (let* ((commands (orgist-test--commands))
           (add (car (orgist-test--of-type "section_add" commands))))
      (should (length= commands 1))
      (should (equal (alist-get 'order_key (alist-get 'args add)) "a1V"))
      (should (equal (orgist-test--key "Task") "a0")))))

(ert-deftest orgist-order-keys/tied-keys-are-parted ()
  "Siblings sharing one key are given distinct keys, the last one keeping it."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "S1" "6s1" "a0")
              (orgist-test--heading "*" "TODO" "S2" "6s2" "a0")
              (orgist-test--heading "*" "TODO" "S3" "6s3" "a0"))
    (let ((commands (orgist-test--commands)))
      (should (length= commands 2))
      (should (equal (mapcar #'orgist-test--key '("S1" "S2" "S3")) '("Zy" "Zz" "a0"))))))

;;; Pulls

(ert-deftest orgist-order-keys/position-in-a-folded-buffer ()
  "Moves are right with subtrees folded, and a folded subtree stays folded.
`org-move-subtree-down' reads the visible outline; with the tasks of a
parent shown and their drawers and bodies folded, it moved the wrong
text (seen 2026-12-13)."
  (dolist (style '(overlays text-properties))
    (let ((org-fold-core-style style)
          (body (concat ":LOGBOOK:\n- [2026-01-01 Thu 10:00] Created\n:END:\n\n"
                        "Some body text.\n\n")))
      (orgist-test--with-project
          (concat "* Cars\n:PROPERTIES:\n:ID:       6p\n:END:\n\n"
                  (orgist-test--heading "**" "TODO" "Brake" "6a" "a1") body
                  (orgist-test--heading "**" "TODO" "Coolant" "6b" "a2") body
                  (orgist-test--heading "***" "TODO" "Coolant check" "6b1" "a1") body
                  (orgist-test--heading "***" "TODO" "Coolant level" "6b2" "a2") body
                  (orgist-test--heading "***" "TODO" "Coolant color" "6b3" "a3") body
                  (orgist-test--heading "**" "DONE" "Old" "6o" "12") body
                  (orgist-test--heading "**" "TODO" "Transmission" "6c" "a3") body
                  (orgist-test--heading "**" "TODO" "Wipers" "6d" "a4") body
                  (orgist-test--heading "*" "TODO" "After" "6z" "a1"))
        (let ((org-startup-folded 'show2levels))
          (org-cycle-set-startup-visibility))
        ;; Level-3 headings are hidden: a move of one used to move the
        ;; visible task above it instead.
        (dolist (move '(("Coolant color" . "a0") ("Coolant check" . "a4")
                        ("Transmission" . "a0") ("Brake" . "a5") ("Coolant" . "a6")))
          (orgist-test--goto (car move))
          (org-entry-put (point) "TODOIST-ORDER" (cdr move))
          (should (orgist-position-element-by-order (cdr move) 'item))
          (should (equal (org-get-heading t t t t) (car move))))
        (should (equal (orgist-test--titles)
                       '("Cars" "Transmission" "Old" "Wipers" "Brake" "Coolant"
                         "Coolant color" "Coolant level" "Coolant check" "After")))
        (should (= 8 (how-many "^Some body text\\.$" (point-min) (point-max))))))))

(ert-deftest orgist-order-keys/position-moves-only-when-out-of-place ()
  "A heading moves only when its key sorts it elsewhere among open siblings."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "One" "6a" "a1")
              (orgist-test--heading "*" "DONE" "Finished" "6f" "Zz")
              (orgist-test--heading "*" "TODO" "Two" "6b" "a3")
              (orgist-test--heading "*" "TODO" "Three" "6c" "a5")
              (orgist-test--heading "*" nil "Section" "6s" "a0" ":SECTION:  t\n"))
    (orgist-test--goto "Two")
    (should-not (orgist-position-element-by-order "a2" 'item))
    (should (orgist-position-element-by-order "a6" 'item))
    (should (equal (orgist-test--titles) '("One" "Finished" "Three" "Two" "Section")))
    (orgist-test--goto "Two")
    (should (orgist-position-element-by-order "a0" 'item))
    (should (equal (orgist-test--titles) '("Two" "One" "Finished" "Three" "Section")))
    ;; No key: last among the tasks, still before the sections.
    (orgist-test--goto "Two")
    (should (orgist-position-element-by-order nil 'item))
    (should (equal (orgist-test--titles) '("One" "Finished" "Three" "Two" "Section")))))

(ert-deftest orgist-order-keys/pull-adds-a-task-under-a-folded-parent ()
  "A task Todoist adds under a heading hidden by folding lands under it.
`org-insert-heading' reads the visible outline: under a hidden parent
it failed or put the task under another heading."
  (dolist (style '(overlays text-properties))
    (let ((org-fold-core-style style))
      (orgist-test--with-project
          (concat (orgist-test--heading "*" "TODO" "One" "6a" "a1")
                  (orgist-test--heading "**" "TODO" "One child" "6a1" "a1")
                  (orgist-test--heading "***" "TODO" "Grandchild" "6a2" "a1")
                  (orgist-test--heading "**" "TODO" "Second child" "6a3" "a2")
                  (orgist-test--heading "*" "TODO" "Two" "6b" "a2"))
        (org-overview)
        (let ((orgist--batch-save-pending (make-hash-table :test 'eq)))
          (orgist--apply-pull
           nil nil
           (list `((id . "6new") (content . "Added in Todoist") (description . "")
                   (project_id . "PROJ1") (section_id . nil) (parent_id . "6a1")
                   (checked . :json-false) (priority . 1) (labels . [])
                   (child_order . 0) (order_key . "a2")
                   (added_at . "2026-01-01T10:00:00Z")))))
        (should (equal (orgist-test--titles)
                       '("One" "One child" "Grandchild" "Added in Todoist" "Second child" "Two")))
        (orgist-test--goto "Added in Todoist")
        (should (= (org-current-level) 3))))))

(ert-deftest orgist-order-keys/pull-leaves-shifted-siblings-alone ()
  "A pulled sibling whose child_order shifted but whose key did not stays put."
  (orgist-test--with-project orgist-test--recurring
    (let ((orgist--batch-save-pending (make-hash-table :test 'eq))
          (moves 0))
      (cl-letf* ((move (symbol-function 'orgist--move-subtree-to))
                 ((symbol-function 'orgist--move-subtree-to)
                  (lambda (&rest args)
                    (cl-incf moves)
                    (apply move args))))
        (orgist--apply-pull
         nil nil
         (list `((id . "6bbb") (content . "Jeremy-Ann") (description . "")
                 (project_id . "PROJ1") (section_id . nil) (parent_id . nil)
                 (checked . nil) (priority . 1) (labels . [])
                 (child_order . 40) (order_key . "an")
                 (added_at . "2026-01-01T10:00:00Z")))))
      (should (= moves 0))
      (should (equal (orgist-test--titles) '("Coralie" "Jeremy-Ann" "Holidays")))
      (should (equal (orgist-test--key "Jeremy-Ann") "an")))))

(ert-deftest orgist-order-keys/pull-places-a-moved-task ()
  "A task moved in Todoist moves here to where its new key sorts."
  (orgist-test--with-project orgist-test--recurring
    (let ((orgist--batch-save-pending (make-hash-table :test 'eq)))
      (orgist--apply-pull
       nil nil
       (list `((id . "6ccc") (content . "Holidays") (description . "")
               (project_id . "PROJ1") (section_id . nil) (parent_id . nil)
               (checked . nil) (priority . 1) (labels . [])
               (child_order . 0) (order_key . "Zz")
               (added_at . "2026-01-01T10:00:00Z"))))
      (should (equal (orgist-test--titles) '("Holidays" "Coralie" "Jeremy-Ann")))
      (should (equal (orgist-test--key "Holidays") "Zz"))
      (should-not (orgist-diff-all-elements)))))

(ert-deftest orgist-order-keys/pull-places-a-task-reopened-in-todoist ()
  "A done task reopened in Todoist goes where its key sorts, though the key is unchanged.
Done tasks keep no order here, so the heading may sit anywhere."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "DONE" "Reopened" "6r" "a2")
              (orgist-test--heading "*" "TODO" "One" "6a" "a1")
              (orgist-test--heading "*" "TODO" "Three" "6c" "a3"))
    (let ((orgist--batch-save-pending (make-hash-table :test 'eq)))
      (orgist--apply-pull
       nil nil
       (list `((id . "6r") (content . "Reopened") (description . "")
               (project_id . "PROJ1") (section_id . nil) (parent_id . nil)
               (checked . :json-false) (priority . 1) (labels . [])
               (child_order . 1) (order_key . "a2")
               (added_at . "2026-01-01T10:00:00Z"))))
      (should (equal (orgist-test--titles) '("One" "Reopened" "Three"))))))

(ert-deftest orgist-order-keys/pull-moves-a-section-past-tasks-written-after-it ()
  "A task written below the sections does not hold a section in place."
  (orgist-test--with-project
      (concat (orgist-test--heading "*" nil "Section A" "6sa" "a1" ":SECTION:  t\n")
              (orgist-test--heading "*" "TODO" "Written last" "6t" "a0")
              (orgist-test--heading "*" nil "Section B" "6sb" "a2" ":SECTION:  t\n"))
    (let ((orgist--batch-save-pending (make-hash-table :test 'eq)))
      (orgist--apply-pull
       nil
       (list '((id . "6sb") (name . "Section B") (project_id . "PROJ1")
               (section_order . 0) (order_key . "a0")
               (is_archived . :json-false) (is_deleted . :json-false)))
       nil)
      (should (equal (orgist-test--titles) '("Section B" "Section A" "Written last"))))))

(ert-deftest orgist-order-keys/reopened-task-takes-the-new-key ()
  "A reopened task out of place is the one rekeyed: its key goes out anyway."
  ;; Either Two or Again must change; keeping Again's key would send
  ;; Two's new key on top of Again's.
  (orgist-test--with-project
      (concat (orgist-test--heading "*" "TODO" "Two" "6b" "a3")
              (orgist-test--heading "*" "DONE" "Again" "6r" "a2")
              (orgist-test--heading "*" "TODO" "Four" "6d" "a4"))
    (orgist-test--goto "Again")
    (org-todo "TODO")
    (let* ((commands (orgist-test--commands))
           (types (mapcar (lambda (c) (alist-get 'type c)) commands)))
      (should (equal types '("item_uncomplete" "item_update")))
      (should (equal (orgist-test--key "Two") "a3"))
      (should (equal (alist-get 'order_key (alist-get 'args (cadr commands))) "a3V")))))

;;; Review

(ert-deftest orgist-order-keys/review-shows-neighbours ()
  "The review names the neighbours a task follows, in Todoist and here."
  (orgist-test--with-project orgist-test--recurring
    (orgist-test--goto "Holidays")
    (org-move-subtree-up)
    (save-buffer)
    (let* ((changes (orgist-diff-all-elements))
           (loc (cons "Proj" (cons (current-buffer) (orgist-find-element-by-id "6ccc"))))
           (fields (car (orgist-confirm--modified-fields
                         (alist-get "6ccc" changes nil nil #'equal) (gethash "6ccc" orgist-snapshots)
                         nil loc))))
      (should (equal (car fields)
                     '(:name "position" :old "after Jeremy-Ann" :new "after Coralie"))))))

;;; Migration from integer orders

(defvar orgist-test--remote nil
  "Alist of (ID . ORDER-KEY) that the mocked Todoist holds.")

(defvar orgist-test--remote-fails nil
  "When non-nil, the mocked Todoist fails every request.")

(defun orgist-test--mock-remote (operation &rest args)
  "Answer OPERATION with ARGS from `orgist-test--remote'."
  (if orgist-test--remote-fails
      (funcall (plist-get args :error) :error-thrown '(error . "http 503"))
    (pcase operation
      ('sync
       (funcall (plist-get args :success)
                :data `((items . ,(vconcat (mapcar (lambda (e) `((id . ,(car e)) (order_key . ,(cdr e))))
                                                   orgist-test--remote)))
                        (sections . []))))
      ((or 'get-task 'get-section)
       (when-let* ((key (alist-get (car (plist-get args :path)) orgist-test--remote
                                   nil nil #'equal)))
         (funcall (plist-get args :success)
                  :data `((id . ,(car (plist-get args :path))) (order_key . ,key))))))))

(defmacro orgist-test--with-legacy-project (text snapshot-orders &rest body)
  "Run BODY in a project holding TEXT, from before order keys.
SNAPSHOT-ORDERS is an alist of (ID . INTEGER) for the snapshots.
`orgist-remote' answers from `orgist-test--remote'."
  (declare (indent 2))
  `(orgist-test--with-project ,text
     (delete-file (orgist--order-keys-marker-file))
     (pcase-dolist (`(,id . ,order) ,snapshot-orders)
       (puthash id (plist-put (gethash id orgist-snapshots) :order order) orgist-snapshots))
     (save-buffer)
     (cl-letf (((symbol-function 'orgist-remote) #'orgist-test--mock-remote))
       ,@body)))

(defconst orgist-test--legacy-text
  (concat (orgist-test--heading "*" "TODO" "Coralie" "6aaa" "37")
          (orgist-test--heading "*" "DONE" "Old" "6old" "38")
          (orgist-test--heading "*" "TODO" "Jeremy-Ann" "6bbb" "39")
          (orgist-test--heading "*" "TODO" "Holidays" "6ccc" "40")))

(ert-deftest orgist-order-keys/migration-converts-without-moving ()
  "Integer orders become Todoist's keys; nothing moves and nothing is pending."
  (let ((orgist-test--remote '(("6aaa" . "am") ("6bbb" . "an") ("6ccc" . "aq")))
        (orgist-test--remote-fails nil))
    (orgist-test--with-legacy-project orgist-test--legacy-text
        '(("6aaa" . 37) ("6old" . 38) ("6bbb" . 39) ("6ccc" . 40))
      (should (orgist--ensure-order-keys))
      (should (file-exists-p (orgist--order-keys-marker-file)))
      (should (equal (mapcar #'orgist-test--key '("Coralie" "Old" "Jeremy-Ann" "Holidays"))
                     '("am" "38" "an" "aq")))
      (should (equal (plist-get (gethash "6bbb" orgist-snapshots) :order) "an"))
      ;; The done task keeps its integer, now a string on both sides.
      (should (equal (plist-get (gethash "6old" orgist-snapshots) :order) "38"))
      (should (equal (orgist-test--titles) '("Coralie" "Old" "Jeremy-Ann" "Holidays")))
      (should-not (orgist-diff-all-elements)))))

(ert-deftest orgist-order-keys/migration-follows-todoist-moves ()
  "A task moved in Todoist but not pulled yet moves to its place."
  (let ((orgist-test--remote '(("6aaa" . "am") ("6bbb" . "an") ("6ccc" . "Zz")))
        (orgist-test--remote-fails nil))
    (orgist-test--with-legacy-project orgist-test--legacy-text
        '(("6aaa" . 37) ("6old" . 38) ("6bbb" . 39) ("6ccc" . 40))
      (should (orgist--ensure-order-keys))
      (should (equal (orgist-test--titles) '("Holidays" "Coralie" "Old" "Jeremy-Ann")))
      (should-not (orgist-diff-all-elements)))))

(ert-deftest orgist-order-keys/migration-keeps-a-local-move ()
  "A task moved here before the upgrade keeps its place and is sent its key."
  (let ((orgist-test--remote '(("6aaa" . "am") ("6bbb" . "an") ("6ccc" . "aq")))
        (orgist-test--remote-fails nil))
    ;; Holidays was moved to the top here: the old renumbering gave it
    ;; 37 and its siblings 38..40, against snapshots of 37, 39 and 40.
    (orgist-test--with-legacy-project
        (concat (orgist-test--heading "*" "TODO" "Holidays" "6ccc" "37")
                (orgist-test--heading "*" "TODO" "Coralie" "6aaa" "38")
                (orgist-test--heading "*" "TODO" "Jeremy-Ann" "6bbb" "39"))
        '(("6aaa" . 37) ("6bbb" . 39) ("6ccc" . 40))
      (should (orgist--ensure-order-keys))
      (should (equal (orgist-test--titles) '("Holidays" "Coralie" "Jeremy-Ann")))
      (let ((changes (orgist-diff-all-elements)))
        (should (equal (mapcar #'car changes) '("6ccc")))
        (should (equal (orgist-test--key "Holidays") "al"))))))

(ert-deftest orgist-order-keys/migration-fetches-tasks-completed-in-todoist ()
  "A task open here but completed in Todoist gets its key fetched on its own."
  (let ((orgist-test--remote '(("6aaa" . "am") ("6bbb" . "an")))
        (orgist-test--remote-fails nil))
    (cl-letf (((symbol-function 'orgist--fetch-element)
               (lambda (id _section-p)
                 (when (equal id "6ccc") '((id . "6ccc") (order_key . "aq"))))))
      (orgist-test--with-legacy-project orgist-test--legacy-text
          '(("6aaa" . 37) ("6old" . 38) ("6bbb" . 39) ("6ccc" . 40))
        (should (orgist--ensure-order-keys))
        (should (equal (orgist-test--key "Holidays") "aq"))))))

(ert-deftest orgist-order-keys/failed-migration-changes-nothing ()
  "When Todoist cannot be reached, files, snapshots and the marker stay as they were."
  (let ((orgist-test--remote nil)
        (orgist-test--remote-fails t))
    (orgist-test--with-legacy-project orgist-test--legacy-text
        '(("6aaa" . 37) ("6old" . 38) ("6bbb" . 39) ("6ccc" . 40))
      (let ((before (buffer-string)))
        (should-not (orgist--ensure-order-keys))
        (should-not (orgist-diff-all-elements))
        (should (equal (buffer-string) before))
        (should-not (file-exists-p (orgist--order-keys-marker-file)))
        (should (equal (plist-get (gethash "6aaa" orgist-snapshots) :order) 37))))))

(ert-deftest orgist-order-keys/conversion-does-not-run-inside-itself ()
  "A sync a timer starts while the conversion waits for Todoist does not convert again."
  (let ((orgist-test--remote '(("6aaa" . "am") ("6bbb" . "an") ("6ccc" . "aq")))
        (orgist-test--remote-fails nil)
        (inner nil))
    (orgist-test--with-legacy-project orgist-test--legacy-text
        '(("6aaa" . 37) ("6old" . 38) ("6bbb" . 39) ("6ccc" . 40))
      (cl-letf* ((fetch (symbol-function 'orgist--fetch-order-keys))
                 ((symbol-function 'orgist--fetch-order-keys)
                  (lambda ()
                    (setq inner (list (orgist--ensure-order-keys) (orgist-diff-all-elements)))
                    (funcall fetch))))
        (should (orgist--ensure-order-keys)))
      (should (equal inner '(nil nil)))
      (should (equal (mapcar #'orgist-test--key '("Coralie" "Jeremy-Ann" "Holidays"))
                     '("am" "an" "aq"))))))

(ert-deftest orgist-order-keys/new-base-dir-needs-no-migration ()
  "Files that already hold keys only get the marker; Todoist is not asked."
  (orgist-test--with-project orgist-test--recurring
    (delete-file (orgist--order-keys-marker-file))
    (cl-letf (((symbol-function 'orgist-remote)
               (lambda (&rest _) (error "Todoist must not be asked"))))
      (should (orgist--ensure-order-keys))
      (should (file-exists-p (orgist--order-keys-marker-file))))))

(provide 'test-order-keys)
;;; test-order-keys.el ends here
