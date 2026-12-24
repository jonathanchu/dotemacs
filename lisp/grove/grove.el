;;; grove.el --- Obsidian-like Org and Markdown notes -*- lexical-binding: t -*-

;; Copyright 2026 Jonathan Chu

;; Author: Jonathan Chu <me@jonathanchu.is>
;; URL: https://github.com/jonathanchu/grove
;; Version: 0.2.0
;; Package-Requires: ((emacs "29.1"))
;; Keywords: notes outlines tools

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

;; Grove is a simple, fast note-taking mode for Emacs that provides an
;; Obsidian-like experience for a directory of notes.  One keybinding
;; opens a full UI with a file tree sidebar and note editing area.
;; Org and Markdown notes can share one vault.
;;
;; Features:
;; - Org and Markdown notes side by side in one vault
;; - Built-in file tree sidebar
;; - Quick note capture
;; - Wikilinks with backlinks (ripgrep-powered, no database)
;; - Daily notes
;; - Full-text and tag search (Consult integration optional)
;; - Graph view (Graphviz-based)
;; - Inbox review for triaging untagged notes
;;
;; Usage:
;;   ;;;; Single note location
;;   (setq grove-directory "~/notes/")
;;   ;;;; Profile mode for different storage locations.
;;   (setq grove-profiles
;;         '((personal :directory "~/remoteFolder/personal")
;;           (work     :directory "~/localFolder/work")
;;           (other    :directory "~/otherNotes")))
;;   (global-grove-mode 1)   ; auto-enable grove-mode in vault files
;;   (grove-open)

;;; Code:

(require 'grove-core)
(require 'grove-ui)
(require 'grove-capture)
(require 'grove-search)
(require 'grove-daily)
(require 'grove-backlink)
(require 'grove-inbox)
(require 'grove-link)
(require 'grove-graph)

;;;; Minor mode

(defvar grove-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-l") #'grove-link-insert)
    map)
  "Keymap for `grove-mode'.")

(define-minor-mode grove-mode
  "Minor mode active in buffers visiting a note in a grove vault."
  :lighter " Grove"
  :keymap grove-mode-map
  (if grove-mode
      (grove-link-setup-font-lock)
    (grove-link-remove-font-lock)))

(defun grove--turn-on ()
  "Turn on `grove-mode' if the current buffer is visiting a grove note.
Keyed on the file rather than the major mode, so wikilinks work in
Markdown notes whether or not `markdown-mode' is installed."
  (when-let* ((file (buffer-file-name)))
    (when (and (grove--note-file-p file)
               (grove-file-p file))
      (grove-mode 1))))

;;;###autoload
(define-globalized-minor-mode global-grove-mode
  grove-mode
  grove--turn-on
  :group 'grove)

;;;; Profile switching

;;;###autoload
(defun grove-switch-profile (name)
  "Switch the active grove profile to NAME.
NAME is a symbol or string naming a key in `grove-profiles'."
  (interactive
   (list (progn
           (unless grove-profiles
             (user-error "No grove profiles configured; see `grove-profiles'"))
           (completing-read "Grove profile: "
                            (mapcar (lambda (p) (symbol-name (car p)))
                                    grove-profiles)
                            nil t))))
  (let ((profile (if (symbolp name) name (intern name)))
        (previous grove--active-profile))
    (unless (assq profile grove-profiles)
      (user-error "Unknown grove profile: %s" profile))
    (setq grove--active-profile profile)
    ;; Restore the previous profile if the switch is aborted, so grove is
    ;; never left half-switched.
    (condition-case err
        (when (get-buffer grove-tree-buffer-name)
          (grove-tree-refresh))
      (error (setq grove--active-profile previous)
             (signal (car err) (cdr err))))
    (message "Grove profile: %s (%s)"
             profile
             (abbreviate-file-name (grove--active-directory)))))

;;;; Global keymap

(defvar grove-command-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "v") #'grove-open)
    (define-key map (kbd "q") #'grove-close)
    (define-key map (kbd "n") #'grove-capture)
    (define-key map (kbd "f") #'grove-find)
    (define-key map (kbd "s") #'grove-search)
    (define-key map (kbd "t") #'grove-search-tag)
    (define-key map (kbd "d") #'grove-daily)
    (define-key map (kbd "b") #'grove-backlinks)
    (define-key map (kbd "i") #'grove-inbox-review)
    (define-key map (kbd "l") #'grove-link-insert)
    (define-key map (kbd "g") #'grove-graph)
    (define-key map (kbd "p") #'grove-switch-profile)
    map)
  "Keymap for grove commands, bound under a prefix key.
Bind this to a prefix key in your init file, e.g.:
  (global-set-key (kbd \"C-c v\") grove-command-map)")

(provide 'grove)
;;; grove.el ends here
