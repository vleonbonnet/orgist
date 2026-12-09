;;; test-markup-roundtrip.el --- Org text survives push and pull unchanged -*- lexical-binding: t; -*-
;; Push read a_b as a subscript: ESPP_Prospectus_8262026 reached Todoist
;; as ESPP<sub>Prospectus</sub>\_8262026 and came back without its
;; underscores.  Pull read pandoc's own Markdown, where a list cannot
;; follow a paragraph line directly: a checklist under "repair it:"
;; came back as one paragraph line.  Pull now reads GitHub Markdown, the
;; push's output, without the extensions that rewrite literal text.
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

(defun orgist-test--roundtrip (description)
  "Return DESCRIPTION after a push to Markdown and a pull back to Org."
  (orgist-convert-description (orgist-convert-description-to-markdown description) 1))

(defun orgist-test--extracted (description)
  "Return DESCRIPTION as `orgist-extract-body-text' reads it under a task."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (insert "* TODO Task\n" description "\n")
    (goto-char (point-min))
    (orgist-extract-body-text)))

(ert-deftest orgist-markup-roundtrip/push-keeps-underscores-and-carets ()
  (skip-unless (executable-find "pandoc"))
  (let ((description "See ESPP_Prospectus_8262026 and x^2 in [[https://x.y][the plan]]."))
    (should-not (string-match-p "<su[bp]>" (orgist-convert-description-to-markdown description)))
    (should (equal (orgist-test--roundtrip description) description)))
  (let ((title "*Read* ESPP_Prospectus_8262026"))
    (should-not (string-match-p "<su[bp]>" (orgist-convert-content-to-markdown title)))
    (should (equal (orgist-convert-content (orgist-convert-content-to-markdown title)) title))))

(ert-deftest orgist-markup-roundtrip/pull-reads-a-list-after-a-paragraph-line ()
  (skip-unless (executable-find "pandoc"))
  (let ((org (orgist-convert-description
              "So repair it:\n- [x] Measure ohms\n- [ ] Find the short" 1)))
    (should (string-match-p "^So repair it:$" org))
    (should (string-match-p "^- \\[X\\] Measure ohms$" org))
    (should (string-match-p "^- \\[ \\] Find the short$" org))))

(ert-deftest orgist-markup-roundtrip/pull-keeps-text-todoist-shows-as-typed ()
  "Bare URLs, emoji shortcodes, dollar amounts and alert markers stay text."
  (skip-unless (executable-find "pandoc"))
  (dolist (text '("See https://example.com/a_b for details"
                  "Done :tada: today"
                  "Paid $5.60 on Monday and $45 on Tuesday"
                  "Cost $x$ in the formula"))
    (should (equal (orgist-convert-description text 1) text)))
  (should (string-search "[!NOTE]" (orgist-convert-description "> [!NOTE]\n> Call first" 1))))

(ert-deftest orgist-markup-roundtrip/pull-flattens-a-link-in-link-text ()
  "Org has no nested links: the inner link keeps only its text."
  (skip-unless (executable-find "pandoc"))
  (should (equal (orgist-convert-description "[<https://b.c/x>](https://a.b/y)" 1)
                 "[[https://a.b/y][https://b.c/x]]")))

(ert-deftest orgist-markup-roundtrip/pull-keeps-numbers-in-parentheses ()
  "Pandoc's own Markdown read (858) 759-6490 as an ordered list item."
  (skip-unless (executable-find "pandoc"))
  (dolist (text '("(858) 759-6490" "Call\n\n(619) 944-5439 after 9"))
    (should (equal (orgist-convert-description text 1) text))))

(ert-deftest orgist-markup-roundtrip/round-trip-is-identity ()
  "A pushed description reads back as the review reads it: unchanged."
  (skip-unless (executable-find "pandoc"))
  (dolist (description
           '("Paid $5.60 on [2026-08-25 Tue], $45 owed; see [[https://example.com/a_b][the bill]]."
             "So repair it:\n\n- [X] Measure ohms\n- [ ] Find the short"
             "File ESPP_Prospectus_8262026 under /tmp/a_b with =code_x= and *bold*."
             "Intro [[https://x.y][link]].\n\n** Sub_heading with x^2\n\nBody"))
    (let ((local (orgist-test--extracted description)))
      (should (equal (orgist--description-as-extracted
                      (orgist-convert-description-to-markdown local))
                     local)))))

;;; test-markup-roundtrip.el ends here
