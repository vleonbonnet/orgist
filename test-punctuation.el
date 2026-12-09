;;; test-punctuation.el --- Punctuation passes unchanged through Markdown conversion -*- lexical-binding: t; -*-
;; Pandoc's Markdown reader turned straight quotes, -- and ... into curly
;; quotes, dashes and dots on pull, and its Org reader turned -- and ...
;; into dashes and dots on push.  Text typed in Org then never equalled
;; Todoist's text as a pull renders it, so the review showed the same
;; lines as changed on every push.
(add-to-list 'load-path (expand-file-name "~/.emacs.d/elpaca/builds/request"))
;; org-sync-confirm is required by orgist-confirm; prefer the elpaca build,
;; fall back to the source checkout on a fresh clone.
(dolist (dir '("~/.emacs.d/elpaca/builds/org-sync-confirm"
               "~/.emacs.d/elpaca/sources/org-sync-confirm"))
  (when (file-directory-p (expand-file-name dir))
    (add-to-list 'load-path (expand-file-name dir))))
(add-to-list 'load-path (file-name-directory (or load-file-name buffer-file-name)))
(require 'test-isolation)
(require 'ert)
(require 'orgist)
(setopt orgist-log-file nil)

(defconst orgist-test--ascii-punctuation "it's \"quoted\" 'single' a -- b --- c ... d"
  "ASCII punctuation that typographic conversion would rewrite.")

(defconst orgist-test--unicode-punctuation "it’s “quoted” ‘single’ a – b — c … d"
  "The Unicode punctuation the ASCII forms would become.")

(defun orgist-test--extracted (description)
  "Return DESCRIPTION as `orgist-extract-body-text' reads it under a task."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert "* TODO Task\n" description "\n")
    (goto-char (point-min))
    (orgist-extract-body-text)))

(ert-deftest orgist-punctuation/pull-keeps-punctuation ()
  (skip-unless (executable-find "pandoc"))
  (dolist (text (list orgist-test--ascii-punctuation orgist-test--unicode-punctuation))
    (should (equal (orgist-convert-description (concat "- " text " [l](https://x.y)") 1)
                   (concat "- " text " [[https://x.y][l]]")))
    (should (equal (orgist-convert-content (concat "**b** " text))
                   (concat "*b* " text)))))

(ert-deftest orgist-punctuation/push-keeps-punctuation ()
  (skip-unless (executable-find "pandoc"))
  (dolist (text (list orgist-test--ascii-punctuation orgist-test--unicode-punctuation))
    (should (equal (orgist-convert-description-to-markdown
                    (concat "- " text " [[https://x.y][l]]"))
                   (concat "- " text " [l](https://x.y)")))
    (should (equal (orgist-convert-content-to-markdown (concat "*b* " text))
                   (concat "**b** " text)))))

(ert-deftest orgist-punctuation/round-trip-is-identity ()
  (skip-unless (executable-find "pandoc"))
  (dolist (text (list orgist-test--ascii-punctuation orgist-test--unicode-punctuation
                      (concat orgist-test--ascii-punctuation " / " orgist-test--unicode-punctuation)))
    (let ((description (concat "Intro: " text " /em/.\n\n- " text " [[https://x.y][l]]"))
          (content (concat "*b* " text)))
      (dotimes (_ 3)
        (setq description (orgist-convert-description
                           (orgist-convert-description-to-markdown description) 1)
              content (orgist-convert-content (orgist-convert-content-to-markdown content))))
      (should (equal description
                     (concat "Intro: " text " /em/.\n\n- " text " [[https://x.y][l]]")))
      (should (equal content (concat "*b* " text))))))

(ert-deftest orgist-punctuation/pushed-text-reads-back-unchanged ()
  "The review compares Todoist's text as a pull renders it with the file.
A description typed in Org and pushed reads back equal, so its
lines never show as changed."
  (skip-unless (executable-find "pandoc"))
  (dolist (text (list orgist-test--ascii-punctuation orgist-test--unicode-punctuation))
    (let* ((description (concat "- " text " [[https://x.y][l]]\n- second " text
                                "\n\n** Sub " text "\n\nUnder " text))
           (local (orgist-test--extracted description)))
      (should (string-search (concat "Sub " text) local))
      (should (equal (orgist--description-as-extracted
                      (orgist-convert-description-to-markdown local))
                     local)))))

;;; test-punctuation.el ends here
