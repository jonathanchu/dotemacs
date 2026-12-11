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

;;; Code:

(require 'org)
(require 'org-element)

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
        (dolist (rule orgify-rules)
          (goto-char (point-min))
          (funcall rule))))))

(provide 'orgify)

;;; orgify.el ends here
