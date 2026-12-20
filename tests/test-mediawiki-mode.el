;;; test-mediawiki-mode.el --- Unit tests for mediawiki-mode.el -*- lexical-binding: t; -*-

;; Copyright (C) 2025 MediaWiki.el contributors

;; This file is part of mediawiki.el.

;; This program is free software: you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Unit tests for mediawiki-mode.el module.

;;; Code:

(require 'ert)
(require 'mediawiki-mode)

;;; Test Mode Variables

(ert-deftest test-mediawiki-mode-variables ()
  "Test that mode variables are properly defined."
  (should (boundp 'mediawiki-enumerate-with-terminate-paragraph))
  (should (boundp 'mediawiki-english-or-german))
  (should (boundp 'mediawiki-user-simplify-signature))
  (should (boundp 'mediawiki-reply-with-hline))
  (should (boundp 'mediawiki-reply-with-quote))
  (should (boundp 'mediawiki-imenu-generic-expression))

  ;; Test types
  (should (listp mediawiki-imenu-generic-expression)))

;;; Test Keymap

(ert-deftest test-mediawiki-mode-keymap ()
  "Test that mediawiki-mode keymap is properly defined."
  (should (boundp 'mediawiki-mode-map))
  (should (keymapp mediawiki-mode-map))

  ;; Test some key bindings exist
  (should (lookup-key mediawiki-mode-map "\M-n"))
  (should (lookup-key mediawiki-mode-map "\M-p"))
  (should (lookup-key mediawiki-mode-map "\C-c\C-f\C-b"))
  (should (lookup-key mediawiki-mode-map "\C-c\C-f\C-i")))

;;; Test Interactive Commands

(ert-deftest test-mediawiki-next-header ()
  "Test mediawiki-next-header function."
  (should (functionp 'mediawiki-next-header))
  (should (commandp 'mediawiki-next-header))

  (with-temp-buffer
    (insert "Some text\n== Header 1 ==\nContent\n== Header 2 ==\nMore content")
    (goto-char (point-min))
    (mediawiki-next-header)
    (should (looking-at "== Header 1 =="))))

(ert-deftest test-mediawiki-prev-header ()
  "Test mediawiki-prev-header function."
  (should (functionp 'mediawiki-prev-header))
  (should (commandp 'mediawiki-prev-header))

  (with-temp-buffer
    (insert "== Header 1 ==\nContent\n== Header 2 ==\nMore content")
    (goto-char (point-max))
    (mediawiki-prev-header)
    (should (looking-at "== Header 2 =="))))

(ert-deftest test-mediawiki-terminate-paragraph ()
  "Test mediawiki-terminate-paragraph function."
  (should (functionp 'mediawiki-terminate-paragraph))
  (should (commandp 'mediawiki-terminate-paragraph))

  (with-temp-buffer
    (insert "Some text")
    (mediawiki-terminate-paragraph)
    (should (string-match-p "\n\n$" (buffer-string)))))

;;; Test Text Formatting Functions

(ert-deftest test-mediawiki-insert-bold ()
  "Test mediawiki-insert-bold function."
  (should (functionp 'mediawiki-insert-bold))
  (should (commandp 'mediawiki-insert-bold))

  (with-temp-buffer
    (mediawiki-insert-bold)
    (should (string= "''' '''" (buffer-string)))
    (should (= 4 (point)))))

(ert-deftest test-mediawiki-insert-italics ()
  "Test mediawiki-insert-italics function."
  (should (functionp 'mediawiki-insert-italics))
  (should (commandp 'mediawiki-insert-italics))

  (with-temp-buffer
    (mediawiki-insert-italics)
    (should (string= "'' ''" (buffer-string)))
    (should (= 3 (point)))))

(ert-deftest test-mediawiki-insert-strong-emphasis ()
  "Test mediawiki-insert-strong-emphasis function."
  (should (functionp 'mediawiki-insert-strong-emphasis))
  (should (commandp 'mediawiki-insert-strong-emphasis))

  (with-temp-buffer
    (mediawiki-insert-strong-emphasis)
    (should (string= "'''' ''''" (buffer-string)))
    (should (= 5 (point)))))

(ert-deftest test-mediawiki-insert-header ()
  "Test mediawiki-insert-header function."
  (should (functionp 'mediawiki-insert-header))
  (should (commandp 'mediawiki-insert-header))

  (with-temp-buffer
    (mediawiki-insert-header)
    (should (string= "== ==" (buffer-string)))
    (should (= 3 (point)))))

(ert-deftest test-mediawiki-insert-link ()
  "Test mediawiki-insert-link function."
  (should (functionp 'mediawiki-insert-link))
  (should (commandp 'mediawiki-insert-link))

  (with-temp-buffer
    (cl-letf (((symbol-function 'mediawiki-read-link-target)
               (lambda (&optional _default) "Emacs"))
              ((symbol-function 'read-string)
               (lambda (_prompt default &rest _) default)))
      (mediawiki-insert-link)
      (should (string= "[[Emacs]]" (buffer-string)))
      (should (= (point-max) (point))))))

;;; Test Text Formatting with Regions

(ert-deftest test-mediawiki-insert-bold-with-region ()
  "Test mediawiki-insert-bold with active region."
  (with-temp-buffer
    (insert "selected text")
    (mark-whole-buffer)
    (mediawiki-insert-bold)
    (should (string= "'''selected text'''" (buffer-string)))))

(ert-deftest test-mediawiki-insert-italics-with-region ()
  "Test mediawiki-insert-italics with active region."
  (with-temp-buffer
    (insert "selected text")
    (mark-whole-buffer)
    (mediawiki-insert-italics)
    (should (string= "''selected text''" (buffer-string)))))

;;; Test List Functions

(ert-deftest test-mediawiki-insert-enumerate ()
  "Test mediawiki-insert-enumerate function."
  (should (functionp 'mediawiki-insert-enumerate))
  (should (commandp 'mediawiki-insert-enumerate))

  (with-temp-buffer
    (let ((mediawiki-enumerate-with-terminate-paragraph nil))
      (mediawiki-insert-enumerate)
      (should (string-match-p ":#$" (buffer-string))))))

(ert-deftest test-mediawiki-insert-itemize ()
  "Test mediawiki-insert-itemize function."
  (should (functionp 'mediawiki-insert-itemize))
  (should (commandp 'mediawiki-insert-itemize))

  (with-temp-buffer
    (let ((mediawiki-enumerate-with-terminate-paragraph nil))
      (mediawiki-insert-itemize)
      (should (string-match-p ":\\*$" (buffer-string))))))

;;; Test Other Insert Functions

(ert-deftest test-mediawiki-insert-signature ()
  "Test mediawiki-insert-signature function."
  (should (functionp 'mediawiki-insert-signature))
  (should (commandp 'mediawiki-insert-signature))

  (with-temp-buffer
    (mediawiki-insert-signature)
    (should (string= "~~~~: " (buffer-string)))))

(ert-deftest test-mediawiki-insert-hline ()
  "Test mediawiki-insert-hline function."
  (should (functionp 'mediawiki-insert-hline))

  (should (commandp 'mediawiki-insert-hline))

  (with-temp-buffer
    (mediawiki-insert-hline)
    (should (string= "\n----\n" (buffer-string)))))

;;; Test Fill Functions

(ert-deftest test-mediawiki-fill-article ()
  "Test mediawiki-fill-article function."
  (should (functionp 'mediawiki-fill-article))
  (should (commandp 'mediawiki-fill-article)))

(ert-deftest test-mediawiki-unfill-article ()
  "Test mediawiki-unfill-article function."
  (should (functionp 'mediawiki-unfill-article))
  (should (commandp 'mediawiki-unfill-article))

  (with-temp-buffer
    (insert "Line one\nLine two\n\nParagraph break")
    (mediawiki-unfill-article)
    ;; Should join lines that aren't paragraph breaks
    (should (string-match-p "Line one Line two\n\nParagraph break" (buffer-string)))))

;;; Test Link Navigation

(ert-deftest test-mediawiki-goto-next-link ()
  "Test mediawiki-goto-next-link function."
  (should (functionp 'mediawiki-goto-next-link))
  (should (commandp 'mediawiki-goto-next-link))

  (with-temp-buffer
    (insert "Text before [[First Link]] and [[Second Link]] after")
    (goto-char (point-min))
    (mediawiki-goto-next-link)
    (should (= (point) 15)))) ; Should be at "First Link"

(ert-deftest test-mediawiki-goto-prev-link ()
  "Test mediawiki-goto-prev-link function."
  (should (functionp 'mediawiki-goto-prev-link))
  (should (commandp 'mediawiki-goto-prev-link))

  (with-temp-buffer
    (insert "Text before [[First Link]] and [[Second Link]] after")
    (goto-char (point-max))
    (mediawiki-goto-prev-link)
    (should (= (point) 34)))) ; Should be at "Second Link"

;;; Test Major Mode

(ert-deftest test-mediawiki-mode ()
  "Test mediawiki-mode major mode."
  (should (functionp 'mediawiki-mode))

  (with-temp-buffer
    (mediawiki-mode)

    ;; Test that mode is set correctly
    (should (eq major-mode 'mediawiki-mode))
    (should (string= mode-name "MW"))

    ;; Test that it's derived from text-mode
    (should (eq (get 'mediawiki-mode 'derived-mode-parent) 'text-mode))

    ;; Test that local variables are set
    (should (local-variable-p 'mediawiki-site))
    (should (local-variable-p 'mediawiki-page-title))
    (should (local-variable-p 'mediawiki-edittoken))

    ;; Test font-lock setup
    (should (local-variable-p 'font-lock-defaults))
    (should font-lock-defaults)

    ;; Test outline support
    (should (local-variable-p 'outline-regexp))
    (should (string= outline-regexp "==+"))))

;;; Test Mode Hooks

(ert-deftest test-mediawiki-mode-hooks ()
  "Test that mode hooks are properly configured.
As of fix #36, outline keys are no longer in mediawiki-mode-map
to avoid overriding standard Emacs navigation keys."
  (require 'outline)
  ;; The global hook must NOT contain mediawiki's function (fix #36)
  (should-not (member 'mediawiki-outline-magic-keys outline-minor-mode-hook))
  ;; Outline navigation keys must NOT be bound in the mode map (fix #36)
  (should-not (lookup-key mediawiki-mode-map [(meta left)]))
  (should-not (lookup-key mediawiki-mode-map [(meta right)]))
  (should-not (lookup-key mediawiki-mode-map [(control left)]))
  (should-not (lookup-key mediawiki-mode-map [(control right)])))

;;; Test Utility Functions

(ert-deftest test-mediawiki-link-fill-nobreak-p ()
  "Test mediawiki-link-fill-nobreak-p function."
  (should (functionp 'mediawiki-link-fill-nobreak-p))

  (with-temp-buffer
    (mediawiki-mode)

    ;; Test with preformatted text (starts with space)
    (insert " preformatted text")
    (goto-char (point-min))
    (forward-char)
    (should (mediawiki-link-fill-nobreak-p))

    ;; Test with regular text
    (erase-buffer)
    (insert "regular text")
    (goto-char (point-min))
    (should-not (mediawiki-link-fill-nobreak-p))))

;;; Test Page Ring Functions

(ert-deftest test-mediawiki-page-ring-functions ()
  "Test page ring navigation functions."
  (should (functionp 'mediawiki-goto-previous-page))
  (should (commandp 'mediawiki-goto-previous-page))

  (should (functionp 'mediawiki-goto-next-page))
  (should (commandp 'mediawiki-goto-next-page)))

;;; Test Outline Functions

(ert-deftest test-mediawiki-outline-functions ()
  "Test outline-related functions."
  (should (functionp 'mediawiki-simple-outline-promote))
  (should (commandp 'mediawiki-simple-outline-promote))

  (should (functionp 'mediawiki-simple-outline-demote))
  (should (commandp 'mediawiki-simple-outline-demote))

  (with-temp-buffer
    (insert "== Header ==")
    (goto-char (point-min))
    (mediawiki-simple-outline-demote)
    (should (string= "=== Header ===" (buffer-string)))))

;;; Test Reply Function

(ert-deftest test-mediawiki-reply-at-point-simple ()
  "Test mediawiki-reply-at-point-simple function."
  (should (functionp 'mediawiki-reply-at-point-simple))
  (should (commandp 'mediawiki-reply-at-point-simple)))

;;; Test for Issue #25 — Modified buffers must offer to save on close

(ert-deftest test-mediawiki-buffer-offer-save ()
  "Modified mediawiki buffers must offer to save on close (issue #25).
buffer-offer-save=t makes Emacs prompt before killing a modified buffer."
  (with-temp-buffer
    (mediawiki-mode)
    (should (local-variable-p 'buffer-offer-save))
    (should (buffer-local-value 'buffer-offer-save (current-buffer)))))

;;; Link insertion tests

(ert-deftest test-mediawiki-link-external-p ()
  "Schemes and //host count as external; page names do not."
  (should (mediawiki-link-external-p "https://example.org/x"))
  (should (mediawiki-link-external-p "http://example.org"))
  (should (mediawiki-link-external-p "mailto:someone@example.org"))
  (should (mediawiki-link-external-p "//example.org/x"))
  (should-not (mediawiki-link-external-p "Project:Support desk"))
  (should-not (mediawiki-link-external-p "w:Help:Links"))
  (should-not (mediawiki-link-external-p "Page#Section")))

(ert-deftest test-mediawiki-link-syntax-internal ()
  "Internal links use [[Page]] or [[Page|text]]."
  (should (equal (mediawiki-link-syntax "Emacs") "[[Emacs]]"))
  (should (equal (mediawiki-link-syntax "Emacs" "the editor")
                 "[[Emacs|the editor]]"))
  (should (equal (mediawiki-link-syntax "Emacs" "Emacs") "[[Emacs]]"))
  (should (equal (mediawiki-link-syntax "Emacs" "") "[[Emacs]]"))
  (should (equal (mediawiki-link-syntax "  Emacs  " "  ") "[[Emacs]]")))

(ert-deftest test-mediawiki-link-syntax-external ()
  "External links use [url text], or the bare URL with no text."
  (should (equal (mediawiki-link-syntax "https://example.org")
                 "https://example.org"))
  (should (equal (mediawiki-link-syntax "https://example.org" "Example")
                 "[https://example.org Example]"))
  (should (equal (mediawiki-link-syntax "mailto:a@example.org" "Mail me")
                 "[mailto:a@example.org Mail me]"))
  (should (equal (mediawiki-link-syntax "https://example.org"
                                        "https://example.org")
                 "https://example.org")))

(ert-deftest test-mediawiki-link-syntax-rejects-brackets ()
  "A page name cannot contain link delimiters."
  (should-error (mediawiki-link-syntax "Bad|Name") :type 'user-error)
  (should-error (mediawiki-link-syntax "Bad]]Name") :type 'user-error)
  (should-error (mediawiki-link-syntax "   ") :type 'user-error))

(ert-deftest test-mediawiki-insert-link-prompts-in-order ()
  "The target is asked for first, then the text to show."
  (let ((prompts nil)
        (inserted nil))
    (cl-letf (((symbol-function 'mediawiki-read-link-target)
               (lambda (&optional _default) (push "Link: " prompts) "Emacs"))
              ((symbol-function 'read-string)
               (lambda (prompt &rest _) (push prompt prompts) "GNU Emacs")))
      (with-temp-buffer
        (mediawiki-insert-link)
        (setq inserted (buffer-string))))
    (should (equal (nreverse prompts) '("Link: " "Description: ")))
    (should (equal inserted "[[Emacs|GNU Emacs]]"))))

(ert-deftest test-mediawiki-insert-link-uses-target-as-text-by-default ()
  "Accepting the default description gives the short internal form."
  (cl-letf (((symbol-function 'mediawiki-read-link-target)
             (lambda (&optional _default) "Emacs"))
            ((symbol-function 'read-string)
             (lambda (_prompt default &rest _) default)))
    (with-temp-buffer
      (mediawiki-insert-link)
      (should (equal (buffer-string) "[[Emacs]]")))))

(ert-deftest test-mediawiki-minibuffer-completion-keys ()
  "M-TAB completes in the prompt without changing the shared keymap."
  (with-temp-buffer
    (use-local-map (make-sparse-keymap))
    (define-key (current-local-map) (kbd "TAB") #'ignore)
    (let ((shared (current-local-map)))
      (mediawiki-minibuffer-completion-keys)
      (should (eq (key-binding (kbd "M-TAB")) #'minibuffer-complete))
      (should (eq (key-binding (kbd "<M-tab>")) #'minibuffer-complete))
      (should-not (eq shared (current-local-map)))
      (should-not (lookup-key shared (kbd "M-TAB"))))))

(ert-deftest test-mediawiki-link-target-prompt-binds-mtab ()
  "The link prompt installs the M-TAB fix in its minibuffer."
  (let ((seen nil))
    (cl-letf (((symbol-function 'completing-read)
               (lambda (&rest _)
                 ;; Run the setup hook the prompt installed, in a buffer
                 ;; with its own local map, as the minibuffer would.
                 (with-temp-buffer
                   (use-local-map (make-sparse-keymap))
                   (run-hooks 'minibuffer-setup-hook)
                   (setq seen (key-binding (kbd "M-TAB"))))
                 "Emacs")))
      (should (equal (mediawiki-read-link-target) "Emacs")))
    (should (eq seen #'minibuffer-complete))))

(ert-deftest test-mediawiki-link-in-string ()
  "A string is parsed as a link only when it is exactly one."
  (should (equal (mediawiki-link-in-string "[[Emacs|the editor]]")
                 '(:target "Emacs" :description "the editor")))
  (should (equal (mediawiki-link-in-string "[[Emacs]]")
                 '(:target "Emacs" :description nil)))
  (should (equal (mediawiki-link-in-string "[https://example.org Example]")
                 '(:target "https://example.org" :description "Example")))
  (should (equal (mediawiki-link-in-string "https://example.org")
                 '(:target "https://example.org"
                   :description "https://example.org")))
  (should-not (mediawiki-link-in-string "plain words"))
  (should-not (mediawiki-link-in-string "Project:Support desk"))
  (should-not (mediawiki-link-in-string "  ")))

(ert-deftest test-mediawiki-insert-link-wraps-region ()
  "Selected text becomes the text of the new link."
  (with-temp-buffer
    (let ((transient-mark-mode t))
      (insert "see the manual")
      (goto-char (point-min))
      (search-forward "the manual")
      (set-mark (point))
      (search-backward "the manual")
      (activate-mark)
      (cl-letf (((symbol-function 'mediawiki-read-link-target)
                 (lambda (&optional _default) "Emacs"))
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional default &rest _) default)))
        (call-interactively #'mediawiki-insert-link)))
    (should (equal (buffer-string) "see [[Emacs|the manual]]"))))

(ert-deftest test-mediawiki-insert-link-edits-selected-link ()
  "A selection that is a link is edited rather than wrapped again."
  (with-temp-buffer
    (let ((transient-mark-mode t)
          (seen-default nil))
      (insert "see [[Old|old text]] here")
      (goto-char (point-min))
      (search-forward "[[Old|old text]]")
      (set-mark (point))
      (search-backward "[[Old|old text]]")
      (activate-mark)
      (cl-letf (((symbol-function 'mediawiki-read-link-target)
                 (lambda (&optional default)
                   (setq seen-default default)
                   "New"))
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional default &rest _) default)))
        (call-interactively #'mediawiki-insert-link))
      (should (equal seen-default "Old")))
    (should (equal (buffer-string) "see [[New|old text]] here"))))

(ert-deftest test-mediawiki-link-at-point-internal ()
  "An internal link is found with its target, text and bounds."
  (with-temp-buffer
    (insert "See [[Emacs|the editor]] here.")
    (goto-char (point-min))
    (search-forward "Emacs")
    (let ((link (mediawiki-link-at-point)))
      (should (equal (plist-get link :target) "Emacs"))
      (should (equal (plist-get link :description) "the editor"))
      (should (equal (buffer-substring-no-properties
                      (plist-get link :start) (plist-get link :end))
                     "[[Emacs|the editor]]"))))
  (with-temp-buffer
    (insert "See [[Emacs]] here.")
    (goto-char (point-min))
    (search-forward "Emacs")
    (let ((link (mediawiki-link-at-point)))
      (should (equal (plist-get link :target) "Emacs"))
      (should-not (plist-get link :description)))))

(ert-deftest test-mediawiki-link-at-point-external ()
  "Bracketed and bare external links are found."
  (with-temp-buffer
    (insert "Visit [https://example.org Example] today.")
    (goto-char (point-min))
    (search-forward "Example]")
    (backward-char)
    (let ((link (mediawiki-link-at-point)))
      (should (equal (plist-get link :target) "https://example.org"))
      (should (equal (plist-get link :description) "Example"))))
  (with-temp-buffer
    (insert "Go to https://example.org now.")
    (goto-char (point-min))
    (search-forward "https://exam")
    (let ((link (mediawiki-link-at-point)))
      (should (equal (plist-get link :target) "https://example.org"))))
  (with-temp-buffer
    (insert "Nothing to see here.")
    (goto-char (point-min))
    (should-not (mediawiki-link-at-point))))

(ert-deftest test-mediawiki-insert-link-edits-existing-link ()
  "C-c C-l on a link replaces it, offering the old values as defaults."
  (with-temp-buffer
    (insert "See [[Old|old text]] here.")
    (goto-char (point-min))
    (search-forward "Old")
    (let ((seen-default nil))
      (cl-letf (((symbol-function 'mediawiki-read-link-target)
                 (lambda (&optional default)
                   (setq seen-default default)
                   default))
                ((symbol-function 'read-string)
                 (lambda (_prompt &optional default &rest _)
                   (if (equal default "old text") "new text" default))))
        (call-interactively #'mediawiki-insert-link))
      (should (equal seen-default "Old")))
    (should (equal (buffer-string) "See [[Old|new text]] here."))))

(ert-deftest test-mediawiki-insert-link-key-bindings ()
  "C-c C-l inserts a link, as in org-mode; the hline moved."
  (should (eq (lookup-key mediawiki-mode-map (kbd "C-c C-l"))
              #'mediawiki-insert-link))
  (should (eq (lookup-key mediawiki-mode-map (kbd "C-c C-f C-l"))
              #'mediawiki-insert-link))
  (should (eq (lookup-key mediawiki-mode-map (kbd "C-c C-f C-h"))
              #'mediawiki-insert-hline)))

(ert-deftest test-mediawiki-mode-page-state-survives-mode-switch ()
  "Page identity survives switching to another major mode (issue #70).
For example, enabling lua-mode to edit a Module: page must not wipe the
widget site and title needed to save it later."
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-site "Wikipedia"
          mediawiki-page-title "Module:Example"
          mediawiki-edittoken "token"
          mediawiki-basetimestamp "2026-01-01T00:00:00Z"
          mediawiki-starttimestamp "2026-01-01T00:00:01Z")
    (fundamental-mode)
    (should (equal mediawiki-site "Wikipedia"))
    (should (equal mediawiki-page-title "Module:Example"))
    (should (equal mediawiki-edittoken "token"))
    (should (equal mediawiki-basetimestamp "2026-01-01T00:00:00Z"))
    (should (equal mediawiki-starttimestamp "2026-01-01T00:00:01Z"))
    (mediawiki-mode)
    (should (equal mediawiki-site "Wikipedia"))
    (should (equal mediawiki-page-title "Module:Example"))
    (should (local-variable-p 'mediawiki-page-title))))

(provide 'test-mediawiki-mode)

;;; test-mediawiki-mode.el ends here
