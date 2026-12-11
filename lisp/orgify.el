;;; orgify.el --- Turn loosely typed notes into proper Org -*- lexical-binding: t -*-

;; Copyright 2026 Jonathan Chu

;; Author: Jonathan Chu <me@jonathanchu.is>
;; URL: https://github.com/jonathanchu/orgify
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: outlines text convenience

;; This file is not part of GNU Emacs.

;; This file is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation; either version 3, or (at your option)
;; any later version.

;; This file is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <http://www.gnu.org/licenses/>.

;;; Commentary:

;; Orgify cleans up notes that were typed quickly and not quite in Org
;; syntax -- Markdown habits, mostly -- and rewrites them as proper Org.
;;
;; Run `orgify' in an Org buffer.  With an active region it converts the
;; region, otherwise the whole buffer.  The conversion is a single undo
;; step.
;;
;; Each conversion is a rule: a function in `orgify-rules', called with
;; the buffer narrowed to the text being converted.  Rules leave source,
;; example, and export blocks alone.
;;
;; Rules only fix syntax.  For notes that need structure inferred --
;; which lines are headings, which belong in a list -- `orgify-llm'
;; asks a language model through gptel, if it is installed, and shows
;; the result for review before changing anything.

;;; Code:

(require 'org)
(require 'org-element)
(require 'diff)

(defgroup orgify nil
  "Turn loosely typed notes into proper Org."
  :group 'org
  :prefix "orgify-")

(defcustom orgify-rules
  '(orgify-fenced-code
    orgify-headings
    orgify-inline-code
    orgify-bold
    orgify-links)
  "Functions that convert text to Org, run in order.
Each is called with no arguments, point at the beginning of the
buffer, and the buffer narrowed to the text being converted."
  :type '(repeat function))

(defun orgify--protected-p ()
  "Return non-nil if point is inside text that is literal.
That is a source, example, or export block, or inline code."
  (or (memq (org-element-type (org-element-at-point))
            '(src-block example-block export-block fixed-width))
      (memq (org-element-type (org-element-context))
            '(code verbatim inline-src-block))))

(defun orgify--replace-all (regexp replacement)
  "Replace each unprotected match of REGEXP with REPLACEMENT.
REPLACEMENT is a string for `replace-match' or a function of no
arguments returning one, called with the match data set."
  (goto-char (point-min))
  (while (re-search-forward regexp nil t)
    (unless (save-match-data
              (save-excursion
                (goto-char (match-beginning 0))
                (orgify--protected-p)))
      (replace-match (if (functionp replacement)
                         (funcall replacement)
                       replacement)
                     t))))

;;;; Rules

(defun orgify-fenced-code ()
  "Convert Markdown fenced code to Org blocks.
A fence with a language becomes a source block; one without becomes
an example block."
  (orgify--replace-all
   "^```[ \t]*\\([^`\n]*?\\)[ \t]*\n\\(\\(?:.*\n\\)*?\\)```[ \t]*$"
   (lambda ()
     (let ((lang (match-string 1))
           (body (org-escape-code-in-string (match-string 2))))
       (if (string-empty-p lang)
           (concat "#+begin_example\n" body "#+end_example")
         (concat "#+begin_src " lang "\n" body "#+end_src"))))))

(defun orgify-headings ()
  "Convert Markdown ATX headings to Org headings.
\"## Title\" becomes \"** Title\".  The space after the hashes is
required, so #tags and #+keywords are left alone.  Note that a single
\"# \" line is an Org comment; this rule treats it as a heading."
  (orgify--replace-all
   "^\\(#\\{1,6\\}\\)[ \t]+\\(.*?\\)[ \t]*#*[ \t]*$"
   (lambda ()
     (concat (make-string (length (match-string 1)) ?*)
             " " (match-string 2)))))

(defun orgify-inline-code ()
  "Convert Markdown inline code to Org code.
\"`x`\" becomes \"~x~\", or \"=x=\" when the code contains a tilde."
  (orgify--replace-all
   "`\\([^`\n]+\\)`"
   (lambda ()
     (let* ((code (match-string 1))
            (marker (if (string-search "~" code) "=" "~")))
       (concat marker code marker)))))

(defun orgify-bold ()
  "Convert Markdown bold to Org bold.
\"**x**\" becomes \"*x*\".  Single-asterisk Markdown italics are left
alone, since they are already valid Org bold."
  (orgify--replace-all
   "\\*\\*\\([^*[:space:]]\\(?:[^*\n]*[^*[:space:]]\\)?\\)\\*\\*"
   "*\\1*"))

(defun orgify-links ()
  "Convert Markdown links and images to Org links.
\"[text](url)\" becomes \"[[url][text]]\" and \"![alt](url)\" becomes
\"[[url]]\", so Org displays the image inline."
  (orgify--replace-all
   "\\(!\\)?\\[\\([^]\n]*\\)\\](\\([^)[:space:]]+\\))"
   (lambda ()
     (let ((text (match-string 2))
           (url (match-string 3)))
       (if (or (match-string 1) (string-empty-p text))
           (format "[[%s]]" url)
         (format "[[%s][%s]]" url text))))))

;;;; LLM restructuring

;; `orgify-llm' asks a language model, through gptel, to add structure
;; that rules can't infer.  gptel is optional: it is loaded only when
;; this command runs.

(declare-function gptel-request "ext:gptel")
(defvar gptel-model)

(defcustom orgify-llm-system-prompt
  "You turn loosely typed notes into well-structured Org mode.

Add structure where the text implies it: headings for topics, plain
lists for runs of related short lines, checkbox items (- [ ]) for
tasks.  Convert any Markdown syntax to Org.

Keep every piece of the original content and its wording.  Do not add,
summarize, or remove information, and do not fix spelling.  Leave
#+keywords, [[links]], #hashtags, and existing Org syntax as they are.

Reply with only the Org text: no explanation and no code fences."
  "System prompt `orgify-llm' sends with the text to restructure."
  :type 'string)

(defvar-local orgify-llm--source nil
  "In a preview buffer, a list (BUFFER BEG END ORIGINAL).
BEG and END are markers in BUFFER around the text that was sent, and
ORIGINAL is that text as it was sent.")

(defvar-keymap orgify-llm-preview-mode-map
  "C-c C-c" #'orgify-llm-accept
  "C-c C-k" #'orgify-llm-discard
  "C-c C-d" #'orgify-llm-diff)

(define-minor-mode orgify-llm-preview-mode
  "Minor mode for reviewing text restructured by `orgify-llm'."
  :lighter " Orgify-Preview"
  (setq-local header-line-format
              (substitute-command-keys
               "Orgify: \\[orgify-llm-accept] apply, \\[orgify-llm-discard] discard, \\[orgify-llm-diff] diff")))

(defun orgify-llm--strip-fences (text)
  "Return TEXT without a code fence wrapped around all of it.
Models sometimes fence their reply despite being told not to."
  (if (string-match "\\`[ \t\n]*```[^\n]*\n\\(\\(?:.\\|\n\\)*?\\)\n?```[ \t\n]*\\'" text)
      (concat (match-string 1 text) "\n")
    text))

(defun orgify-llm--show (source response)
  "Show RESPONSE in a preview buffer for SOURCE, a `orgify-llm--source'."
  (let ((text (orgify-llm--strip-fences response)))
    (if (string= text (nth 3 source))
        (message "Orgify: no changes")
      (with-current-buffer (get-buffer-create "*orgify-llm*")
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert text))
        (org-mode)
        (setq orgify-llm--source source)
        (orgify-llm-preview-mode 1)
        (goto-char (point-min))
        (pop-to-buffer (current-buffer))))))

(defun orgify-llm--source-unchanged-p (source)
  "Return non-nil if the text SOURCE describes is as it was sent."
  (pcase-let ((`(,buffer ,beg ,end ,original) source))
    (and (buffer-live-p buffer)
         (with-current-buffer buffer
           (string= original (buffer-substring-no-properties beg end))))))

;;;###autoload
(defun orgify-llm (beg end)
  "Ask a language model to restructure the text between BEG and END.
Interactively, use the active region or else the whole buffer.

The text is sent to the current gptel backend and model, so this
needs gptel installed and configured.  The reply opens in a preview
buffer, where you can apply it, discard it, or diff it against the
original."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (unless (derived-mode-p 'org-mode)
    (user-error "Orgify only works in Org buffers"))
  (unless (require 'gptel nil t)
    (user-error "Orgify-llm needs gptel, which is not installed"))
  (let ((source (list (current-buffer)
                      (copy-marker beg)
                      (copy-marker end t)
                      (buffer-substring-no-properties beg end))))
    (gptel-request (nth 3 source)
      :system orgify-llm-system-prompt
      :callback
      (lambda (response info)
        (cond
         ((stringp response) (orgify-llm--show source response))
         ((eq response 'abort) (message "Orgify: request aborted"))
         ((null response)
          (message "Orgify: request failed: %s"
                   (or (plist-get info :status) "no response"))))))
    (message "Orgify: asking %s..." gptel-model)))

(defun orgify-llm-accept ()
  "Replace the original text with the text in this preview buffer."
  (interactive)
  (let ((source orgify-llm--source)
        (text (buffer-string)))
    (unless (orgify-llm--source-unchanged-p source)
      (user-error "The original text changed since it was sent; not applying"))
    (pcase-let ((`(,buffer ,beg ,end ,_) source))
      (with-current-buffer buffer
        (save-excursion
          (with-undo-amalgamate
            (goto-char beg)
            (delete-region beg end)
            (insert text)))))
    (orgify-llm-discard)
    (message "Orgify: applied")))

(defun orgify-llm-discard ()
  "Close this preview buffer without changing the original text."
  (interactive)
  (quit-window t))

(defun orgify-llm-diff ()
  "Show how this preview differs from the original text."
  (interactive)
  (let ((text (nth 3 orgify-llm--source))
        (original (generate-new-buffer " *orgify-original*")))
    (with-current-buffer original
      (insert text))
    (unwind-protect
        (diff-no-select original (current-buffer) nil t
                        (get-buffer-create "*orgify-diff*"))
      (kill-buffer original))
    (display-buffer "*orgify-diff*")))

;;;; Commands

;;;###autoload
(defun orgify (beg end)
  "Convert the text between BEG and END to Org.
Interactively, use the active region or else the whole buffer."
  (interactive
   (if (use-region-p)
       (list (region-beginning) (region-end))
     (list (point-min) (point-max))))
  (unless (derived-mode-p 'org-mode)
    (user-error "Orgify only works in Org buffers"))
  (with-undo-amalgamate
    (save-excursion
      (save-restriction
        (narrow-to-region beg end)
        (let ((before (buffer-string)))
          (dolist (rule orgify-rules)
            (goto-char (point-min))
            (funcall rule))
          (when (string= before (buffer-string))
            (message "Orgify: no changes")))))))

(provide 'orgify)

;;; orgify.el ends here
