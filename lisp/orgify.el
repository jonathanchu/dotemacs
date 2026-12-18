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
;; the buffer narrowed to the text being converted.  Rules leave literal
;; text alone -- source, example, and export blocks, inline code, link
;; targets -- along with text that is already Org, and running `orgify'
;; a second time changes nothing more.
;;
;; Rules only fix syntax.  For notes that need structure inferred --
;; which lines are headings, which belong in a list -- `orgify-llm'
;; asks a language model through gptel, if it is installed, and shows
;; the result for review before changing anything.

;;; Code:

(require 'org)
(require 'org-element)
(require 'diff)
(require 'seq)
(require 'subr-x)

(defgroup orgify nil
  "Turn loosely typed notes into proper Org."
  :group 'org
  :prefix "orgify-")

(defcustom orgify-rules
  '(orgify-fenced-code
    orgify-blockquotes
    orgify-headings
    orgify-setext-headings
    orgify-horizontal-rules
    orgify-checkboxes
    orgify-tables
    orgify-bold
    orgify-strikethrough
    orgify-links
    orgify-reference-links
    orgify-inline-code)
  "Functions that convert text to Org, run in order.
Each is called with no arguments, point at the beginning of the
buffer, and the buffer narrowed to the text being converted.

`orgify-inline-code' belongs last: the other rules leave Markdown
code spans alone, and it only converts a span once the text around it
has settled."
  :type '(repeat function))

(defconst orgify--literal-elements
  '(src-block example-block export-block comment-block fixed-width
    latex-environment keyword node-property comment)
  "Org elements whose text is literal and never converted.")

(defconst orgify--literal-objects
  '(code verbatim inline-src-block inline-babel-call latex-fragment
    export-snippet macro link)
  "Org objects whose text is literal and never converted.")

(defvar orgify--open-fence nil
  "Marker at a code fence that is never closed, or nil.
`orgify-fenced-code' sets it.  Anything after such a fence may be
code, so no rule converts text there.")

(defun orgify--inside-p (types)
  "Return non-nil if point is in an element whose type is in TYPES.
The element at point and every element containing it are checked.

Every rule calls this before it converts something, so it also returns
non-nil after `orgify--open-fence', whatever TYPES is."
  (or (and orgify--open-fence
           (eq (marker-buffer orgify--open-fence) (current-buffer))
           (>= (point) orgify--open-fence))
      (let ((element (org-element-at-point))
            (found nil))
        (while (and element (not found))
          (setq found (memq (org-element-type element) types)
                element (org-element-property :parent element)))
        found)))

(defun orgify--next-code-span (&optional bound)
  "Move past the next Markdown code span, searching up to BOUND.
Return a list (BEG CODE-BEG CODE-END END) of the positions around the
span and around the code in it, or nil if there are no more spans.  A
span is opened by a run of backticks and closed by the next run of the
same length on the same line, so a longer run can hold backticks."
  (let ((span nil))
    (while (and (not span) (re-search-forward "`+" bound t))
      (let ((beg (match-beginning 0))
            (code-beg (point))
            (eol (line-end-position)))
        ;; A backslash-escaped backtick does not open a span.
        (while (and (not span)
                    (not (eq (char-before beg) ?\\))
                    (re-search-forward "`+" eol t))
          (when (= (- (point) (match-beginning 0)) (- code-beg beg))
            (setq span (list beg code-beg (match-beginning 0) (point)))))
        (unless span
          (goto-char code-beg))))
    span))

(defun orgify--in-code-span-p ()
  "Return non-nil if point is inside a Markdown code span."
  (let ((pos (point))
        (span nil)
        (inside nil))
    (save-excursion
      (beginning-of-line)
      (while (and (not inside)
                  (setq span (orgify--next-code-span (line-end-position))))
        (setq inside (< (car span) pos (nth 3 span)))))
    inside))

(defun orgify--protected-p ()
  "Return non-nil if point is inside text that is literal.
That is an element in `orgify--literal-elements', such as a source
block, an object in `orgify--literal-objects', such as inline code,
or a Markdown code span that `orgify-inline-code' has yet to convert.
Text after a backslash also counts: in Markdown that escapes markup."
  (or (eq (char-before) ?\\)
      (orgify--inside-p orgify--literal-elements)
      (memq (org-element-type (org-element-context))
            orgify--literal-objects)
      (orgify--in-code-span-p)))

(defun orgify--bol-p ()
  "Return non-nil if point starts a line, ignoring narrowing.
When a region is converted the buffer is narrowed to it, so a region
that starts in the middle of a line looks like it starts one."
  (save-restriction
    (widen)
    (bolp)))

(defun orgify--eol-p ()
  "Return non-nil if point ends a line, ignoring narrowing.
A region that ends in the middle of a line looks like it ends one."
  (save-restriction
    (widen)
    (eolp)))

(defun orgify--replace-all (regexp replacement &optional skip-p)
  "Replace each unprotected match of REGEXP with REPLACEMENT.
REPLACEMENT is a string for `replace-match' or a function of no
arguments returning one, called with the match data set.  If REGEXP
starts with \"^\" or ends with \"$\", it only matches where a line
really starts or ends, whatever the narrowing.

A match is skipped if SKIP-P, a function of no arguments called with
point where the match begins, returns non-nil.  It defaults to
`orgify--protected-p'."
  (let ((anchored (string-prefix-p "^" regexp))
        (anchored-end (string-suffix-p "$" regexp)))
    (goto-char (point-min))
    (while (re-search-forward regexp nil t)
      (if (save-match-data
            (save-excursion
              (or (and anchored-end (not (orgify--eol-p)))
                  (progn (goto-char (match-beginning 0)) nil)
                  (and anchored (not (orgify--bol-p)))
                  (funcall (or skip-p #'orgify--protected-p)))))
          ;; Resume just past where the match began, not past its end:
          ;; a match that starts in protected text can run on into
          ;; text that is not, and hide a real match there.
          (goto-char (1+ (match-beginning 0)))
        ;; A function returns the text itself, so insert it literally:
        ;; a backslash in it is not a reference to the match.
        (if (functionp replacement)
            (replace-match (funcall replacement) t t)
          (replace-match replacement t))))))

;;;; Rules

(defun orgify-fenced-code ()
  "Convert Markdown fenced code to Org blocks.
A fence with a language becomes a source block; one without becomes
an example block.  A fence is three or more backticks or tildes,
closed by at least as many of the same, so a longer fence can hold a
shorter one as text.  A fence that is never closed is left alone, and
so is all the text after it, which may be the code it was meant for.

An indented fence, as in a list item, becomes a block with the same
indentation, so it stays part of the item."
  (setq orgify--open-fence nil)
  (goto-char (point-min))
  (while (re-search-forward
          "^\\([ \t]*\\)\\(`\\{3,\\}\\|~\\{3,\\}\\)[ \t]*\\(.*?\\)[ \t]*$" nil t)
    (let* ((beg (match-beginning 0))
           (indent (match-string 1))
           (fence (match-string 2))
           (lang (match-string 3))
           (closing (concat "^[ \t]*" fence (substring fence 0 1) "*[ \t]*$"))
           (opens (and (orgify--eol-p)
                       (not (and (string-prefix-p "`" fence)
                                 (string-search "`" lang)))
                       (save-excursion
                         (goto-char beg)
                         (and (orgify--bol-p)
                              (not (orgify--inside-p orgify--literal-elements))))))
           (end (and opens
                     (save-excursion
                       (and (zerop (forward-line 1))
                            (re-search-forward closing nil t)
                            (orgify--eol-p)
                            (point))))))
      (when (and opens (not end))
        (setq orgify--open-fence (copy-marker beg)))
      (when end
        (let ((body (org-escape-code-in-string
                     (buffer-substring-no-properties
                      (1+ (point))
                      (save-excursion (goto-char end)
                                      (line-beginning-position))))))
          (delete-region beg end)
          (insert indent
                  (if (string-empty-p lang)
                      (concat "#+begin_example\n" body indent "#+end_example")
                    (concat "#+begin_src " lang "\n" body indent "#+end_src"))))))))

(defun orgify--quote-body (lines)
  "Return LINES, the lines of a Markdown block quote, as Org text.
LINES is a list of strings without the \">\" that marked them.  Return
nil if a line would be read as a heading or a comment, neither of
which can be the text of a quote block.  Return the symbol
`open-fence' if a code fence in the quote is never closed."
  (with-temp-buffer
    (delay-mode-hooks (org-mode))
    (dolist (line lines)
      (insert line "\n"))
    (let ((orgify--open-fence nil)
          (ok t))
      (orgify-fenced-code)
      ;; Org quote blocks do not nest, so a quote in the quote joins it.
      (orgify--replace-all "^\\(?:>[ \t]?\\)+" "" #'orgify--literal-line-p)
      ;; After \">\", \"* \" can only be a Markdown bullet.
      (orgify--replace-all "^\\*\\([ \t]\\)" "-\\1" #'orgify--literal-line-p)
      (goto-char (point-min))
      (while (and ok (re-search-forward "^\\(?:\\*+\\|#\\)\\(?:[ \t]\\|$\\)" nil t))
        (setq ok (save-excursion
                   (beginning-of-line)
                   (orgify--inside-p
                    (remq 'comment orgify--literal-elements)))))
      (cond (orgify--open-fence 'open-fence)
            (ok (buffer-string))))))

(defun orgify-blockquotes ()
  "Convert Markdown block quotes to Org quote blocks.
Consecutive lines starting with \">\" become one quote block, indented
like the first of them, so a quote in a list item stays in the item.
In the quote, fenced code is converted, a quote within the quote is
merged into it, since Org quote blocks do not nest, and a \"* \" bullet
becomes \"- \".

A quote with a line that would be an Org heading or comment inside the
block, such as \"> # Title\", is left alone."
  (goto-char (point-min))
  (while (re-search-forward "^\\([ \t]*\\)>" nil t)
    (let* ((indent (match-string 1))
           (marker (concat (regexp-quote indent) ">[ \t]?"))
           (beg (match-beginning 0))
           (lines nil))
      (goto-char beg)
      (if (or (not (orgify--bol-p))
              (orgify--inside-p (cons 'quote-block orgify--literal-elements)))
          (forward-line 1)
        (while (and (not (eobp)) (looking-at marker))
          (push (buffer-substring-no-properties (match-end 0)
                                                (line-end-position))
                lines)
          (forward-line 1))
        (let ((body (and (or (bolp) (orgify--eol-p))
                         (orgify--quote-body (nreverse lines))))
              (newline (if (bolp) "\n" "")))
          (cond
           ((eq body 'open-fence)
            ;; As for any unclosed fence, leave the rest alone.
            (setq orgify--open-fence (copy-marker beg)))
           (body
            (delete-region beg (point))
            (insert indent "#+begin_quote\n"
                    (replace-regexp-in-string "^." (concat indent "\\&") body)
                    indent "#+end_quote" newline))))))))

(defconst orgify--containers
  '(quote-block center-block special-block verse-block dynamic-block
    drawer footnote-definition plain-list table)
  "Org elements that a heading cannot be put inside without breaking.")

(defun orgify--file-variables-p ()
  "Return non-nil if the line at point sets file-local variables.
That is a \"-*- mode: org -*-\" line or a line of a \"Local Variables:\"
list, which Emacs only reads from comments."
  (or (looking-at-p ".*-\\*-.*-\\*-")
      (save-excursion
        (save-restriction
          (widen)
          (let ((bol (point)))
            (end-of-line)
            (and (re-search-backward "^# Local Variables:[ \t]*$" nil t)
                 (not (re-search-forward "^# End:[ \t]*$" bol t))))))))

(defun orgify--heading-forbidden-p ()
  "Return non-nil if the line at point must not become a heading.
That is a line in literal text or in a block, drawer, or list, which
a heading would cut in two, or a comment setting file-local variables."
  (or (orgify--inside-p (append orgify--containers
                                ;; Org reads \"# Title\" as a comment.
                                (remq 'comment orgify--literal-elements)))
      (orgify--file-variables-p)))

(defun orgify-headings ()
  "Convert Markdown ATX headings to Org headings.
\"## Title\" becomes \"** Title\".  The space after the hashes is
required, so #tags and #+keywords are left alone.  Closing hashes are
dropped, but only after a space: \"# C#\" keeps its title.  Note that
a single \"# \" line is an Org comment; this rule treats it as a
heading, except inside a block or drawer."
  (orgify--replace-all
   "^\\(#\\{1,6\\}\\)[ \t]+\\(.*?\\)\\(?:[ \t]+#+\\)?[ \t]*$"
   (lambda ()
     (concat (make-string (length (match-string 1)) ?*)
             " " (match-string 2)))
   #'orgify--heading-forbidden-p))

(defun orgify--org-code-p (beg end)
  "Return non-nil if Org reads the text from BEG to END as one code object."
  (save-excursion
    (goto-char beg)
    (let ((object (org-element-context)))
      (and (memq (org-element-type object) '(code verbatim))
           (= beg (org-element-property :begin object))
           (= end (- (org-element-property :end object)
                     (org-element-property :post-blank object)))))))

(defun orgify-inline-code ()
  "Convert Markdown inline code to Org code.
\"`x`\" becomes \"~x~\", or \"=x=\" when the code contains a tilde.  A
span opened by several backticks, which can hold backticks, converts
the same way.  Spaces padding the code are dropped, since Org code
cannot start or end with one.

Org only reads \"~x~\" as code next to whitespace or certain
punctuation.  A span Org would not read as code, such as the one in
\"`x`s\", is left as it is: converted, nothing would mark its text as
code any more, and other rules could change it."
  (let ((span nil))
    (while (setq span (orgify--next-code-span))
      (pcase-let* ((`(,beg ,code-beg ,code-end ,end) span)
                   (original (buffer-substring beg end))
                   (code (string-trim (buffer-substring-no-properties
                                       code-beg code-end))))
        (cond
         ((save-excursion
            (goto-char beg)
            (or (orgify--inside-p orgify--literal-elements)
                ;; A span in a link's description can convert; one
                ;; in its target fails the check below.
                (memq (org-element-type (org-element-context))
                      (remq 'link orgify--literal-objects))))
          ;; Not a span, but text in an Org literal that happens to
          ;; hold backticks: one of them may still open a real span.
          (goto-char (1+ beg)))
         ((not (string-empty-p code))
          (let ((markers (if (string-search "~" code) '("=" "~") '("~" "=")))
                (converted nil))
            (while (and markers (not converted))
              (delete-region beg end)
              (insert (car markers) code (car markers))
              (setq end (point)
                    converted (orgify--org-code-p beg end)
                    markers (cdr markers)))
            (unless converted
              (delete-region beg end)
              (insert original)))))))))

(defun orgify--literal-line-p ()
  "Return non-nil if the line at point is literal text.
Rules that convert whole lines use this in place of
`orgify--protected-p', which also looks at markup inside the line."
  (orgify--inside-p orgify--literal-elements))

(defun orgify-setext-headings ()
  "Convert Markdown headings underlined with equals signs.
A line of text with \"===\" under it becomes a level 1 heading.

Text underlined with hyphens, a level 2 heading in Markdown, is not
converted: with five or more hyphens it is already valid Org, a
paragraph followed by a horizontal rule."
  (orgify--replace-all
   "^\\([^ \t\n].*?\\)[ \t]*\n=\\{3,\\}[ \t]*$"
   (lambda () (concat "* " (match-string 1)))
   (lambda ()
     (or (not (eq (org-element-type (org-element-at-point)) 'paragraph))
         (orgify--heading-forbidden-p)))))

(defun orgify-horizontal-rules ()
  "Convert Markdown horizontal rules to Org ones.
A line of three or more hyphens, asterisks, or underscores becomes
\"-----\".  Five or more hyphens are already an Org rule.  Rules
written with spaces, such as \"* * *\" and \"- - -\", are left alone:
in Org the first is a heading and the second a list item."
  (orgify--replace-all
   "^\\([ \t]*\\)\\(?:-\\{3,4\\}\\|\\*\\{3,\\}\\|_\\{3,\\}\\)[ \t]*$"
   (lambda () (concat (match-string 1) "-----"))
   #'orgify--literal-line-p))

(defun orgify-checkboxes ()
  "Convert Markdown task checkboxes to Org checkboxes.
In a list item, \"[x]\" becomes \"[X]\" and \"[]\" becomes \"[ ]\": Org
only reads those two forms, and \"[-]\", as checkboxes."
  (orgify--replace-all
   (concat "^\\(\\(?:[ \t]*\\(?:[-+]\\|[0-9]+[.)]\\)\\|[ \t]+\\*\\)[ \t]+\\)"
           "\\[\\(x?\\)\\]\\([ \t]\\|$\\)")
   (lambda ()
     (concat (match-string 1)
             (if (string-empty-p (match-string 2)) "[ ]" "[X]")
             (match-string 3)))
   #'orgify--literal-line-p))

(defun orgify--align-table ()
  "Align the table at point, if all of it is being converted.
A table that is only partly in the region is not aligned: that would
change text outside the region, or break rows the region cuts."
  (let ((min (point-min))
        (max (point-max))
        (begin nil)
        (end nil))
    (save-restriction
      (widen)
      (setq begin (org-table-begin)
            end (org-table-end)))
    (when (<= min begin end max)
      ;; Aligning ends the buffer's last line; undo that.
      (let ((open (not (eq (char-before end) ?\n))))
        (org-table-align)
        (when (and open (eq (char-before (point-max)) ?\n))
          (delete-region (1- (point-max)) (point-max)))))))

(defun orgify-tables ()
  "Convert the separator row of Markdown tables.
When the second row of a table is a Markdown separator that Org reads
as cells of hyphens, such as \"| --- | --- |\" or \"|:--|--:|\", it
becomes an Org rule and the table is realigned.  The colons, which set
column alignment in Markdown, are dropped.  \"|---|---|\" is already
an Org rule, so such a table is left alone."
  (goto-char (point-min))
  (while (re-search-forward
          (concat "^\\([ \t]*\\)|[ \t]*:?-+:?[ \t]*"
                  "\\(?:|[ \t]*:?-+:?[ \t]*\\)*|?[ \t]*$")
          nil t)
    (let ((indent (match-string 1))
          (row (match-string 0)))
      (when (and (not (string-match-p "\\`[ \t]*|-" row))
                 (orgify--eol-p)
                 (save-match-data
                   (save-excursion
                     (beginning-of-line)
                     (and (orgify--bol-p)
                          (not (orgify--literal-line-p))
                          ;; Only the second row can be the separator.
                          (zerop (forward-line -1))
                          (looking-at-p "[ \t]*|")
                          (or (not (zerop (forward-line -1)))
                              (not (looking-at-p "[ \t]*|")))))))
        (replace-match (concat indent "|-") t t)
        (orgify--align-table)
        (goto-char (org-table-end))))))

(defun orgify-bold ()
  "Convert Markdown bold to Org bold.
\"**x**\" becomes \"*x*\", and bold italic \"***x***\" becomes
\"*/x/*\".  Single-asterisk Markdown italics are left alone, since
they are already valid Org bold."
  (orgify--replace-all
   "\\*\\*\\*\\([^*[:space:]]\\(?:[^*\n]*[^*[:space:]]\\)?\\)\\*\\*\\*"
   "*/\\1/*")
  (orgify--replace-all
   "\\*\\*\\([^*[:space:]]\\(?:[^*\n]*[^*[:space:]]\\)?\\)\\*\\*"
   "*\\1*"))

(defun orgify-strikethrough ()
  "Convert Markdown strikethrough to Org strike-through.
\"~~x~~\" becomes \"+x+\"."
  (orgify--replace-all
   "~~\\([^~[:space:]]\\(?:[^~\n]*[^~[:space:]]\\)?\\)~~"
   "+\\1+"
   (lambda ()
     (let ((object (org-element-context)))
       (or (eq (char-before) ?\\)
           (orgify--inside-p orgify--literal-elements)
           (orgify--in-code-span-p)
           (and (memq (org-element-type object) orgify--literal-objects)
                ;; Org reads \"~~x~~\" itself as code holding \"~x~\",
                ;; which is no reason to skip it.
                (not (and (eq (org-element-type object) 'code)
                          (= (point) (org-element-property :begin object))))))))))

(defun orgify--link-target (target)
  "Return Markdown link TARGET as an Org link target.
A target with no URL scheme is a path, which Org only treats as a
file, and only displays as an image, with a \"file:\" prefix.  Without
it Org searches the current buffer for the path as text.

Markdown allows angle brackets around a target, as in \"(<url>)\".
They are not part of it and are dropped.

A target like \"www.example.com\" is meant as a web address, not a
file, so it gets \"https://\"."
  (when (and (string-prefix-p "<" target) (string-suffix-p ">" target))
    (setq target (substring target 1 -1)))
  (cond
   ((string-match-p "\\`\\(?:[[:alpha:]][[:alnum:]+.-]*:\\|#\\)" target)
    target)
   ;; "www." and at least two more labels: "www.md" is a file.
   ((let ((case-fold-search t))
      (string-match-p "\\`www\\.[^./]+\\.[^./]" target))
    (concat "https://" target))
   (t (concat "file:" target))))

(defun orgify-links ()
  "Convert Markdown links and images to Org links.
\"[text](url)\" becomes \"[[url][text]]\" and \"![alt](url)\" becomes
\"[[url]]\", so Org displays the image inline.  The URL may contain
balanced parentheses.  A link title, as in \"[text](url \\\"title\\\")\",
is dropped, since Org links have none.  A path gets a \"file:\"
prefix; URLs and \"#anchor\" targets are kept as they are."
  (orgify--replace-all
   (concat "\\(!\\)?\\[\\([^][\n]*\\)\\]"
           "(\\(\\(?:[^()[:space:]]\\|([^()[:space:]]*)\\)+\\)"
           "\\(?:[ \t]+\\(?:\"[^\"\n]*\"\\|'[^'\n]*'\\)\\)?)")
   (lambda ()
     (let ((text (match-string 2))
           (url (orgify--link-target (match-string 3))))
       (if (or (match-string 1) (string-empty-p text))
           (format "[[%s]]" url)
         (format "[[%s][%s]]" url text))))))

(defun orgify--reference-definitions ()
  "Return the Markdown link definitions in the buffer.
Each is a list (LABEL TARGET MARKER USED) for a line \"[label]: url\":
the label in lower case, the Org link target, a marker where the line
starts, and nil."
  (let ((definitions nil))
    (goto-char (point-min))
    (while (re-search-forward
            (concat "^[ \t]*\\[\\([^]^\n][^]\n]*\\)\\]:[ \t]+"
                    "<?\\([^[:space:]>]+\\)>?"
                    "\\(?:[ \t]+\\(?:\"[^\"\n]*\"\\|'[^'\n]*'\\|([^)\n]*)\\)\\)?"
                    "[ \t]*$")
            nil t)
      (let ((label (downcase (match-string 1)))
            (target (orgify--link-target (match-string 2)))
            (marker (copy-marker (match-beginning 0))))
        (when (and (orgify--eol-p)
                   (save-excursion
                     (goto-char marker)
                     (and (orgify--bol-p) (not (orgify--literal-line-p)))))
          (push (list label target marker nil) definitions))))
    (nreverse definitions)))

(defun orgify-reference-links ()
  "Convert Markdown reference-style links to Org links.
Given a definition line \"[label]: url\", the references \"[text][label]\",
\"[label][]\", and \"[label]\" become Org links to the URL, and
\"![alt][label]\" a link Org can display as an image.  Labels ignore
case.  The definition line is deleted once something has used it,
since Org has no such syntax; one that nothing refers to is kept.

Only definitions in the text being converted are used."
  (let ((definitions (orgify--reference-definitions)))
    (goto-char (point-min))
    (while (and definitions
                (re-search-forward
                 "\\(!\\)?\\[\\([^][\n]+\\)\\]\\(?:\\[\\([^][\n]*\\)\\]\\)?"
                 nil t))
      (let* ((beg (match-beginning 0))
             (image (match-beginning 1))
             (text (match-string 2))
             (label (match-string 3))
             (definition (assoc (downcase (if (member label '(nil "")) text label))
                                definitions)))
        (if (or (not definition)
                (eq (char-before beg) ?\[)
                (eq (char-after) ?\()
                (save-match-data
                  (save-excursion
                    (goto-char beg)
                    (or (orgify--protected-p)
                        ;; A definition is not a reference to itself.
                        (progn (skip-chars-backward " \t")
                               (seq-some (lambda (other) (= (point) (nth 2 other)))
                                         definitions))))))
            (goto-char (1+ beg))
          (replace-match (if image
                             (format "[[%s]]" (nth 1 definition))
                           (format "[[%s][%s]]" (nth 1 definition) text))
                         t t)
          (setcar (nthcdr 3 definition) t))))
    (dolist (definition definitions)
      (when (nth 3 definition)
        (goto-char (nth 2 definition))
        (delete-region (point) (min (point-max) (1+ (line-end-position))))
        ;; Do not leave two blank lines where the definition was.
        (when (and (looking-at-p "[ \t]*$")
                   (zerop (forward-line -1))
                   (looking-at-p "[ \t]*$"))
          (delete-region (point) (min (point-max) (1+ (line-end-position))))))
      (set-marker (nth 2 definition) nil))))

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
        (let ((before (buffer-string))
              (orgify--open-fence nil))
          (dolist (rule orgify-rules)
            (goto-char (point-min))
            (funcall rule))
          (when (string= before (buffer-string))
            (message "Orgify: no changes")))))))

(provide 'orgify)

;;; orgify.el ends here
