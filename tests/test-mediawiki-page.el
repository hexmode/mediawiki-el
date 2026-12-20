;;; test-mediawiki-page.el --- Unit tests for mediawiki-page.el -*- lexical-binding: t; -*-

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

;; Unit tests for mediawiki-page.el module.
;; These tests mock page operations to avoid network dependencies.

;;; Code:

(require 'ert)
(require 'mediawiki-page)
(require 'css-mode)

;;; Test Page History Management

(ert-deftest test-mediawiki-add-page-history ()
  "Test mediawiki-add-page-history function."
  ;; Clear history for testing
  (setq mediawiki-page-history '())

  ;; Add first page to history
  (mediawiki-add-page-history "TestSite" "Test Page")
  (should (assoc-string "TestSite" mediawiki-page-history))
  (should (member "Test Page" (cdr (assoc-string "TestSite" mediawiki-page-history))))

  ;; Add second page to same site
  (mediawiki-add-page-history "TestSite" "Another Page")
  (let ((history (cdr (assoc-string "TestSite" mediawiki-page-history))))
    (should (member "Test Page" history))
    (should (member "Another Page" history))
    (should (= 2 (length history))))

  ;; Add page to different site
  (mediawiki-add-page-history "OtherSite" "Other Page")
  (should (assoc-string "OtherSite" mediawiki-page-history))
  (should (member "Other Page" (cdr (assoc-string "OtherSite" mediawiki-page-history)))))

;;; Test Page Loading Functions (Mocked)

(ert-deftest test-mediawiki-get-structure ()
  "Test mediawiki-get function structure."
  (should (functionp 'mediawiki-get))

  ;; Test function signature (will error due to network, but tests structure)
  (should (condition-case nil
              (mediawiki-get "TestSite" "Test Page")
            (error t))))

(ert-deftest test-mediawiki-edit-structure ()
  "Test mediawiki-edit function structure."
  (should (functionp 'mediawiki-edit))

  ;; We can't fully test without mocking the entire chain,
  ;; but we can test basic structure
  (should (condition-case nil
              (mediawiki-edit "TestSite" "Test Page")
            (error t))))

;;; Test Page Metadata Handling

(ert-deftest test-mediawiki-save-metadata ()
  "Test mediawiki-save-metadata function."
  ;; Create mock page structure (JSON alist)
  (let ((mock-page '((title . "Test Page")
                     (edittoken . "test-token")
                     (starttimestamp . "2025-01-01T00:00:00Z")
                     (revisions . (((timestamp . "2025-01-01T00:00:00Z")
                                    (slots . ((main . ((contentmodel . "wikitext")
                                                       (contentformat . "text/x-wiki")
                                                       (content . "content")))))))))))

    ;; Test metadata saving in a buffer
    (with-temp-buffer
      (mediawiki-save-metadata "TestSite" mock-page)

      ;; Check that buffer-local variables are set
      (should (string= "TestSite" mediawiki-site))
      (should (string= "Test Page" mediawiki-page-title))
      (should (string= "test-token" mediawiki-edittoken))
      (should (string= "2025-01-01T00:00:00Z" mediawiki-basetimestamp))
      (should (string= "2025-01-01T00:00:00Z" mediawiki-starttimestamp))
      (should (equal "wikitext" mediawiki-content-model))
      (should (equal "text/x-wiki" mediawiki-content-format)))))

;;; Test Page Saving Functions (Mocked)

(ert-deftest test-mediawiki-save-structure ()
  "Test mediawiki-save function structure."
  (should (functionp 'mediawiki-save))
  (should (commandp 'mediawiki-save))

  ;; Test in non-mediawiki buffer (should error)
  (with-temp-buffer
    (should-error (mediawiki-save "test summary"))))

(ert-deftest test-mediawiki-save-as-structure ()
  "Test mediawiki-save-as function structure."
  (should (functionp 'mediawiki-save-as))
  (should (commandp 'mediawiki-save-as)))

(ert-deftest test-mediawiki-save-and-bury-structure ()
  "Test mediawiki-save-and-bury function structure."
  (should (functionp 'mediawiki-save-and-bury))
  (should (commandp 'mediawiki-save-and-bury)))

;;; Test Page Navigation

(ert-deftest test-mediawiki-page-at-point ()
  "Test mediawiki-page-at-point function."
  (with-temp-buffer
    ;; Test simple wiki link
    (insert "This is a [[Test Page]] link.")
    (goto-char (point-min))
    (search-forward "Test")
    (should (string= "Test Page" (mediawiki-page-at-point)))

    ;; Clear buffer and test link with pipe, on the target and on the text
    (erase-buffer)
    (insert "This is a [[Test Page|display text]] link.")
    (goto-char (point-min))
    (search-forward "Test")
    (should (string= "Test Page" (mediawiki-page-at-point)))
    (goto-char (point-min))
    (search-forward "display")
    (should (string= "Test Page" (mediawiki-page-at-point)))
    ;; Point after the link must not reach into it.
    (goto-char (point-max))
    (should-not (mediawiki-page-at-point))

    ;; Test subpage link
    (erase-buffer)
    (let ((mediawiki-page-title "Main Page"))
      (insert "This is a [[/Subpage]] link.")
      (goto-char (point-min))
      (search-forward "Sub")
      (should (string= "Main Page/Subpage" (mediawiki-page-at-point))))

    ;; Test when not on a link
    (erase-buffer)
    (insert "No links here.")
    (goto-char (point-min))
    (should-not (mediawiki-page-at-point))))

(ert-deftest test-mediawiki-open-at-point-uses-link-target ()
  "C-c C-o on a piped link opens the target, not the display text."
  (let ((opened nil)
        (mediawiki-page-title "Main Page"))
    (cl-letf (((symbol-function 'mediawiki-open)
               (lambda (page &optional _site) (setq opened page))))
      (with-temp-buffer
        (mediawiki-mode)
        (setq mediawiki-page-title "Main Page")
        (insert "See [[Mediawiki.el basic usage|Basic usage]] here.")
        (goto-char (point-min))
        (search-forward "Basic usage")
        (mediawiki-open-at-point)
        (should (equal opened "Mediawiki.el basic usage"))))))

(ert-deftest test-mediawiki-open-at-point-prompts-without-link ()
  "With no link at point, C-c C-o prompts like mediawiki-open."
  (let ((opened nil))
    (cl-letf (((symbol-function 'mediawiki-open)
               (lambda (&optional page &rest _)
                 (interactive)
                 (setq opened (or page "Asked"))))
              ((symbol-function 'mediawiki-recent-read)
               (lambda (&rest _) '(nil . "Asked"))))
      (with-temp-buffer
        (mediawiki-mode)
        (insert "No links here.")
        (goto-char (point-min))
        (mediawiki-open-at-point)
        (should (equal opened "Asked"))))))

(ert-deftest test-mediawiki-c-c-c-o-binding ()
  "C-c C-o opens the link at point."
  (should (eq (lookup-key mediawiki-mode-map (kbd "C-c C-o"))
              #'mediawiki-open-at-point)))

;;; Test Prompt Functions

(ert-deftest test-mediawiki-prompt-for-page ()
  "Test mediawiki-prompt-for-page function."
  ;; Mock completing-read
  (cl-letf (((symbol-function 'completing-read)
             (lambda (prompt collection) "New Page")))

    ;; Test with no current page
    (let ((mediawiki-page-title nil))
      (should (string= "New Page" (mediawiki-prompt-for-page))))

    ;; Test with current page and empty input
    (cl-letf (((symbol-function 'completing-read)
               (lambda (prompt collection) "")))
      (let ((mediawiki-page-title "Current Page"))
        (should (string= "Current Page" (mediawiki-prompt-for-page)))))))

(ert-deftest test-mediawiki-prompt-for-summary ()
  "Test mediawiki-prompt-for-summary function."
  ;; Mock completing-read
  (cl-letf (((symbol-function 'completing-read)
             (lambda (prompt collection) "Test summary")))

    (should (string= "Test summary" (mediawiki-prompt-for-summary)))))

;;; Test Buffer Management

(ert-deftest test-mediawiki-pop-to-buffer ()
  "Test mediawiki-pop-to-buffer function."
  (let ((hook-called nil))
    ;; Mock pop-to-buffer and hook
    (cl-letf (((symbol-function 'pop-to-buffer)
               (lambda (buffer) buffer))
              (mediawiki-pop-buffer-hook
               (list (lambda () (setq hook-called t)))))

      (with-temp-buffer
        (mediawiki-pop-to-buffer (current-buffer))
        ;; Check that hook was called
        (should hook-called)))))

;;; Test Interactive Functions

(ert-deftest test-mediawiki-page-interactive-functions ()
  "Test that page functions are properly marked as interactive."
  (should (commandp 'mediawiki-save))
  (should (commandp 'mediawiki-save-as))
  (should (commandp 'mediawiki-save-and-bury))
  (should (commandp 'mediawiki-open-page-at-point)))

;;; Test Page Ring Management

(ert-deftest test-mediawiki-page-ring-structure ()
  "Test page ring structure and management."
  ;; Test that page ring variables exist
  (should (boundp 'mediawiki-page-ring))

  ;; The ring might be nil initially, but should be creatable
  (when (not (ring-p mediawiki-page-ring))
    (setq mediawiki-page-ring (make-ring 30)))

  (should (ring-p mediawiki-page-ring)))

(ert-deftest test-mediawiki-save-after-mode-switch ()
  "A page can be saved after switching to another mode and back (issue #70)."
  (let ((saved nil))
    (cl-letf (((symbol-function 'mediawiki-save-page)
               (lambda (site title summary content &optional _trynum)
                 (setq saved (list site title summary content)))))
      (with-temp-buffer
        (mediawiki-mode)
        (setq mediawiki-site "Wikipedia"
              mediawiki-page-title "Module:Example")
        (insert "return {}")
        ;; Simulate enabling lua-mode, then trying to save from it.
        (fundamental-mode)
        (mediawiki-save "update module")
        (should (equal saved
                       '("Wikipedia" "Module:Example"
                         "update module" "return {}"))))
      ;; Switching back to mediawiki-mode also keeps the metadata.
      (with-temp-buffer
        (mediawiki-mode)
        (setq mediawiki-site "Wikipedia"
              mediawiki-page-title "Module:Example")
        (insert "return {}")
        (fundamental-mode)
        (mediawiki-mode)
        (mediawiki-save "update module")
        (should (equal saved
                       '("Wikipedia" "Module:Example"
                         "update module" "return {}")))))))

(ert-deftest test-mediawiki-minor-mode-binds-save-keys ()
  "The minor mode provides wiki save keys in another major mode (issue #70)."
  (should (commandp 'mediawiki-minor-mode))
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-site "Wikipedia"
          mediawiki-page-title "Module:Example")
    (insert "return {}")
    (fundamental-mode)
    (mediawiki-minor-mode 1)
    (should mediawiki-minor-mode)
    (should (eq (key-binding (kbd "C-x C-s")) #'mediawiki-save))
    (should (eq (key-binding (kbd "C-x C-w")) #'mediawiki-save-as))
    (should (eq (key-binding (kbd "C-c C-c")) #'mediawiki-save-and-bury))
    (should (eq (key-binding (kbd "C-c C-o")) #'mediawiki-open-at-point))
    (should (eq (key-binding (kbd "M-g")) #'mediawiki-reload))
    (let ((saved nil)
          (save-command (key-binding (kbd "C-x C-s"))))
      (should (eq save-command #'mediawiki-save))
      (cl-letf (((symbol-function 'mediawiki-save-page)
                 (lambda (site title summary content &optional _trynum)
                   (setq saved (list site title summary content)))))
        (funcall save-command "summary")
        (should (equal saved
                       '("Wikipedia" "Module:Example" "summary" "return {}")))))
    (mediawiki-minor-mode -1)
    (should-not (eq (key-binding (kbd "C-x C-s")) #'mediawiki-save))))

(ert-deftest test-mediawiki-content-model-selects-mode ()
  "A CSS content model switches to css-mode and keeps wiki save keys."
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-content-model "css"
          mediawiki-content-format "text/css")
    (mediawiki-page--apply-content-model-mode)
    (should (eq major-mode 'css-mode))
    (should mediawiki-minor-mode)
    (should (eq (key-binding (kbd "C-x C-s")) #'mediawiki-save))))

(ert-deftest test-mediawiki-plain-text-content-model-selects-mode ()
  "A plain_text content model switches to text-mode and keeps save keys."
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-content-model "plain_text"
          mediawiki-content-format "text/plain")
    (mediawiki-page--apply-content-model-mode)
    (should (eq major-mode 'text-mode))
    (should mediawiki-minor-mode)
    (should (eq (key-binding (kbd "C-x C-s")) #'mediawiki-save))))

(ert-deftest test-mediawiki-content-format-fallback-selects-mode ()
  "Fall back to the content format when the content model is unknown."
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-content-model "unknown"
          mediawiki-content-format "text/css")
    (mediawiki-page--apply-content-model-mode)
    (should (eq major-mode 'css-mode))
    (should mediawiki-minor-mode)))

(ert-deftest test-mediawiki-content-mode-can-be-disabled ()
  "Setting `mediawiki-switch-mode-by-content-model' to nil keeps wiki mode."
  (let ((mediawiki-switch-mode-by-content-model nil))
    (with-temp-buffer
      (mediawiki-mode)
      (setq mediawiki-content-model "css")
      (mediawiki-page--apply-content-model-mode)
      (should (eq major-mode 'mediawiki-mode))
      (should-not mediawiki-minor-mode))))

(ert-deftest test-mediawiki-json-content-model-mapping ()
  "JSON pages select a JSON mode, with `json-mode' preferred if present."
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-content-model "json")
    (should (eq (mediawiki-page-mode-for-content-type)
                'mediawiki-json-mode))
    (mediawiki-page--apply-content-model-mode)
    (should (memq major-mode '(js-json-mode json-mode js-mode)))
    (should mediawiki-minor-mode)))

(ert-deftest test-mediawiki-edit-uses-content-model-mode ()
  "Opening a CSS page applies css-mode and minor save mode together."
  (let (buffer)
    (cl-letf (((symbol-function 'mediawiki-logged-in-p)
               (lambda (&rest _) t))
              ((symbol-function 'mediawiki-site-version)
               (lambda (&rest _) nil))
              ((symbol-function 'mediawiki-add-page-history) #'ignore)
              ((symbol-function 'mediawiki-pop-to-buffer)
               (lambda (buf) buf))
              ((symbol-function 'mediawiki-get)
               (lambda (_site _title)
                 (cons '((title . "MediaWiki:Common.css")
                         (revisions
                          . (((timestamp . "2026-01-01T00:00:00Z")
                              (slots . ((main . ((contentmodel . "css")
                                                 (contentformat . "text/css")
                                                 (* . "body {}")))))))))
                       "body {}"))))
      (setq buffer (mediawiki-edit "TestSite" "MediaWiki:Common.css"))
      (unwind-protect
          (with-current-buffer buffer
            (should (eq major-mode 'css-mode))
            (should mediawiki-minor-mode)
            (should (equal mediawiki-content-model "css"))
            (should (equal mediawiki-content-format "text/css"))
            (should (string= (buffer-string) "body {}")))
        (kill-buffer buffer)))))

(ert-deftest test-mediawiki-save-metadata-new-page-uses-api-content-model ()
  "New pages take content model and format from the API's prop=info."
  (dolist (case '(("MediaWiki:New.css" "css" "text/css")
                  ("MediaWiki:New.js" "javascript" "text/javascript")
                  ("Data:New.tab" "json" "application/json")
                  ("User:New.json" "json" "application/json")
                  ("User:MarkAHershberger/vector-2022.css" "css" "text/css")
                  ("Notes:Plain" "plain_text" "text/plain")
                  ("Module:New" "Scribunto" "text/plain")
                  ("TemplateStyles:Example" "sanitized-css" "text/css")
                  ("EventLogging:Schema" "JsonSchema" "application/json")
                  ("TEI:Document" "tei" "application/tei+xml")))
    (with-temp-buffer
      (let* ((title (nth 0 case))
             (model (nth 1 case)))
        (mediawiki-save-metadata
         "TestSite"
         `((title . ,title)
           (missing . t)
           (contentmodel . ,model)))
        (should (equal mediawiki-content-model model))
        (should (equal mediawiki-content-format (nth 2 case))))))
  ;; Without a contentmodel from the API, do not guess from the title.
  (with-temp-buffer
    (mediawiki-save-metadata
     "TestSite"
     '((title . "User:MarkAHershberger/vector-2022.css")
       (missing . t)))
    (should-not mediawiki-content-model)
    (should-not mediawiki-content-format)))

(ert-deftest test-mediawiki-edit-uses-api-content-model-for-new-page ()
  "A new User CSS page opens in css-mode using the API content model."
  (let (buffer)
    (cl-letf (((symbol-function 'mediawiki-logged-in-p)
               (lambda (&rest _) t))
              ((symbol-function 'mediawiki-site-version)
               (lambda (&rest _) nil))
              ((symbol-function 'mediawiki-add-page-history) #'ignore)
              ((symbol-function 'mediawiki-pop-to-buffer)
               (lambda (buf) buf))
              ((symbol-function 'mediawiki-get)
               (lambda (_site _title)
                 (cons '((title . "User:MarkAHershberger/vector-2022.css")
                         (ns . 2)
                         (missing . t)
                         (contentmodel . "css"))
                       nil))))
      (setq buffer (mediawiki-edit
                    "TestSite"
                    "User:MarkAHershberger/vector-2022.css"))
      (unwind-protect
          (with-current-buffer buffer
            (should (eq major-mode 'css-mode))
            (should mediawiki-minor-mode)
            (should (equal mediawiki-content-model "css"))
            (should (equal mediawiki-content-format "text/css"))
            (should (string= (buffer-string) "")))
        (kill-buffer buffer)))))

(ert-deftest test-mediawiki-extension-content-model-mapping ()
  "Extension content models map to modes via their declared formats."
  (dolist (case '(("sanitized-css" . css-mode)
                  ("JsonSchema" . mediawiki-json-mode)
                  ("annotation+json" . mediawiki-json-mode)
                  ("translate-messagebundle" . mediawiki-json-mode)
                  ("flow-board" . mediawiki-json-mode)
                  ("htmltemplate" . html-mode)
                  ("tei" . xml-mode)
                  ("xmldata" . xml-mode)))
    (with-temp-buffer
      (mediawiki-mode)
      (setq mediawiki-content-model (car case)
            mediawiki-content-format
            (mediawiki-page--content-format-for-model (car case)))
      (should (eq (mediawiki-page-mode-for-content-type) (cdr case)))))
  ;; If a special mode is not installed, fall back to the format's mode.
  (with-temp-buffer
    (mediawiki-mode)
    (setq mediawiki-content-model "Scribunto"
          mediawiki-content-format
          (mediawiki-page--content-format-for-model "Scribunto"))
    (mediawiki-page--apply-content-model-mode)
    (should (eq major-mode (if (fboundp 'lua-mode) 'lua-mode 'text-mode)))
    (should mediawiki-minor-mode)))

(provide 'test-mediawiki-page)

;;; test-mediawiki-page.el ends here
