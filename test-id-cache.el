;;; test-id-cache.el --- Regression tests for the element ID cache -*- lexical-binding: t; -*-

;; Usage: emacs --batch -L . -l ert -l test-id-cache.el -f ert-run-tests-batch-and-exit
;;
;; Locks in the repair path of `orgist-find-element-by-id' added after
;; the 2026-09-12 duplicate-heading incident: cache markers use
;; insertion-type t, so cutting a subtree and re-inserting it elsewhere
;; collapses its marker onto the following heading.  The lookup used to
;; report the element as absent, and the pull path then created a
;; second heading with the same :ID:.  A stale marker must now be
;; repaired by rescanning; an ID that was never cached must still be
;; answered without a scan (the presence check asks about every
;; snapshot ID in every file).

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

(defconst orgist-test--three-tasks
  "* TODO A
:PROPERTIES:
:ID:       IDA
:END:

* TODO B
:PROPERTIES:
:ID:       IDB
:END:

* TODO C
:PROPERTIES:
:ID:       IDC
:END:

")

(defmacro orgist-test--with-cached-buffer (&rest body)
  "Run BODY in a temp org buffer holding three tasks with a built ID cache."
  (declare (indent 0))
  `(with-temp-buffer
     (insert orgist-test--three-tasks)
     (org-mode)
     (orgist-build-id-cache)
     (unwind-protect
         (progn ,@body)
       (set-buffer-modified-p nil))))

(defun orgist-test--move-b-after-c ()
  "Cut task B out and re-insert it after C with raw buffer surgery.
The deletion collapses B's marker onto C's heading; the insertion
happens elsewhere, so the marker stays on C — stale."
  (let* ((b-beg (progn (goto-char (point-min))
                       (re-search-forward "^\\* TODO B$")
                       (line-beginning-position)))
         (b-end (progn (re-search-forward "^\\* TODO C$")
                       (line-beginning-position)))
         (txt (buffer-substring b-beg b-end)))
    (delete-region b-beg b-end)
    (goto-char (point-max))
    (insert txt)))

(ert-deftest orgist-id-cache/stale-marker-repaired-by-rescan ()
  "A marker left on the wrong heading is repaired, not reported as absent."
  (orgist-test--with-cached-buffer
    (orgist-test--move-b-after-c)
    ;; Precondition: the cached marker really is stale.
    (should (equal (save-excursion
                     (goto-char (gethash "IDB" orgist-id-cache))
                     (org-entry-get (point) "ID"))
                   "IDC"))
    (let ((pos (orgist-find-element-by-id "IDB")))
      (should pos)
      (goto-char pos)
      (should (org-at-heading-p))
      (should (equal (org-entry-get (point) "ID") "IDB"))
      ;; The repaired marker serves the next lookup directly.
      (should (= (marker-position (gethash "IDB" orgist-id-cache)) pos))
      (should (= (orgist-find-element-by-id "IDB") pos)))
    ;; The neighbours were never disturbed.
    (should (orgist-find-element-by-id "IDA"))
    (should (orgist-find-element-by-id "IDC"))))

(ert-deftest orgist-id-cache/removed-heading-is-absent ()
  "A cached ID whose heading was deleted is reported absent and dropped."
  (orgist-test--with-cached-buffer
    (let* ((b-beg (progn (goto-char (point-min))
                         (re-search-forward "^\\* TODO B$")
                         (line-beginning-position)))
           (b-end (progn (re-search-forward "^\\* TODO C$")
                         (line-beginning-position))))
      (delete-region b-beg b-end))
    (should-not (orgist-find-element-by-id "IDB"))
    (should-not (gethash "IDB" orgist-id-cache))
    (should (orgist-find-element-by-id "IDC"))))

(ert-deftest orgist-id-cache/unknown-id-does-not-scan ()
  "An ID never cached for this buffer is answered without a buffer scan."
  (orgist-test--with-cached-buffer
    (let ((scans 0))
      (cl-letf (((symbol-function 'orgist--scan-for-element-id)
                 (lambda (_id) (cl-incf scans) nil)))
        (should-not (orgist-find-element-by-id "IDZ"))
        (should (= scans 0))))))

(ert-deftest orgist-id-cache/pull-finds-a-heading-yanked-back ()
  "A heading cut while the cache was built, then yanked back, is updated, not duplicated.
The cache then lacks it, and the file is as it was, so no scan sees
the change; the pull used to insert the task a second time (found
2026-12-13 by test-order-sync.el)."
  (let* ((dir (file-name-as-directory (make-temp-file "orgist-cache-" t)))
         (file (expand-file-name "Proj.org" dir))
         (orgist-base-dir dir)
         (orgist-snapshot-file (expand-file-name "snapshots.el" dir))
         (orgist-log-file nil)
         (orgist-history nil)
         (orgist-snapshots (make-hash-table :test 'equal))
         (orgist-reminders nil)
         (orgist-sync-comments nil)
         (orgist-sync-attachments nil)
         (orgist-enable-write-back t)
         (orgist-project-buffer-cache nil))
    (with-temp-file file
      (insert ":PROPERTIES:\n:ID:       PROJ1\n:TODOIST-PROJECT:\n:END:\n#+TITLE: Proj\n"
              orgist-test--three-tasks))
    (let ((buffer (find-file-noselect file)))
      (unwind-protect
          (with-current-buffer buffer
            (goto-char (point-min))
            (let* ((beg (progn (re-search-forward "^\\* TODO B$") (line-beginning-position)))
                   (end (progn (re-search-forward "^\\* TODO C$") (line-beginning-position)))
                   (text (buffer-substring beg end)))
              (delete-region beg end)
              (orgist-build-id-cache)
              (goto-char beg)
              (insert text))
            (should-not (gethash "IDB" orgist-id-cache))
            (let ((orgist--batch-save-pending (make-hash-table :test 'eq)))
              (orgist--apply-pull
               nil nil
               (list '((id . "IDB") (content . "B renamed") (description . "")
                       (project_id . "PROJ1") (section_id . nil) (parent_id . nil)
                       (checked . :json-false) (priority . 1) (labels . [])
                       (child_order . 1) (order_key . "a1")
                       (added_at . "2026-01-01T10:00:00Z")))))
            (should (= 1 (how-many "^:ID: +IDB$" (point-min) (point-max))))
            (should (string-match-p "^\\* TODO B renamed$" (buffer-string))))
        (with-current-buffer buffer (set-buffer-modified-p nil))
        (kill-buffer buffer)
        (delete-directory dir t)))))

(provide 'test-id-cache)
;;; test-id-cache.el ends here
