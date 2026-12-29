;; -*- lexical-binding: t; -*-
(when (bound-and-true-p enable-notes)
  (defvar-keymap az-notes-map
    :doc "Notes commands on C-l C-n.")
  (keymap-set az-map "C-n" az-notes-map)

  (defun az-search-notes ()
    "Switch to the notes perspective and prompt to open or create a note."
    (interactive)
    ;; Load denote first, so that consult-denote replaces its file prompt.
    (require 'denote)
    (persp-switch "notes")
    (call-interactively #'denote-open-or-create))

  (defun az-open-notes ()
    "Toggle the notes perspective.
  On notes, go back to the previous perspective. Otherwise switch to
  notes and create it with a prompt to open or create a note."
    (interactive)
    (cond
     ((string= (persp-current-name) "notes")
      (persp-prev))
     ((member "notes" (persp-names))
      (persp-switch "notes"))
     (t
      (az-search-notes))))

  (defun az-ripgrep-notes (directory &optional initial)
    "Run `consult-ripgrep' in DIRECTORY, without the folders denote excludes.
  INITIAL is the initial input."
    ;; The globs must match denote-excluded-directories-regexp.
    (let ((consult-ripgrep-args (concat consult-ripgrep-args
                                        " --glob=!20_pictures/"
                                        " --glob=!98_applications/"
                                        " --glob=!attachments/")))
      (consult-ripgrep directory initial)))

  (use-package denote
    :bind
    (("<f5>" . az-open-notes)
     ("S-<f5>" . az-search-notes)
     :map az-notes-map
     ("C-f" . denote-open-or-create)
     ("C-p" . az-note-from-region)
     ("C-l" . denote-link)
     ("C-n" . denote-subdirectory))
    :config
    (defvar az-denote-org-front-matter
      (concat "#+title: %s\n:preamble:\n"
              "#+date: %s\n"
              "#+filetags: %s\n"
              "#+identifier: %s\n"
              "#+author: Andreas Zweili\n"
              "#+setupfile: " az-org-html-setup-file "\n"
              "#+latex_header: \\input{" az-org-latex-style-file "}\n"
              ":end:\n\n"))
    (defun az-note-from-region (beg end)
      "Create note whose contents include the text between BEG and END. Prompt
    for title and keywords of the new note."
      (interactive "r")
      (if-let (((region-active-p))
               (text
                (buffer-substring-no-properties beg end)))
          (progn (denote
                  (denote-title-prompt) (denote-keywords-prompt)) (insert text))
        (user-error
         "No region is available")))
    (add-hook 'text-mode-hook #'denote-fontify-links-mode-maybe)
    (add-hook 'dired-mode-hook #'denote-dired-mode-in-directories)
    (denote-rename-buffer-mode 1)
    (setopt denote-file-type 'org
            denote-directory az-data-dir
            denote-dired-directories (list denote-directory)
            denote-dired-directories-include-subdirectories t
            denote-excluded-directories-regexp
            ;; /attachments must match az-notebook-attachments-directory.
            ;; Keep az-ripgrep-notes in sync with this list.
            "20_pictures\\|98_applications\\|/attachments\\'")
    (setq denote-org-front-matter az-denote-org-front-matter
          denote-yaml-front-matter "---\ntitle: %s\ndate: %s\ntags: %s\nidentifier: %S\n---\n\n"))

  (use-package consult-denote
    :after denote
    :bind
    (:map az-notes-map
          ("C-s" . consult-denote-grep))
    :config
    (setopt consult-denote-grep-command #'az-ripgrep-notes)
    (consult-denote-mode 1))

  (use-package denote-org)

  (use-package denote-journal
    :bind
    (:map az-notes-map
          ("C-t" . denote-journal-new-or-existing-entry))
    :config
    ;; The year here is computed once, at load time.  az_org_log.el advises
    ;; the journal entry points to recompute it, so a daemon running past New
    ;; Year does not keep writing into the previous year's directory.
    (setopt denote-journal-directory (concat denote-directory "99_archive/" (format-time-string "%Y") "/journal/")
            denote-journal-title-format 'day-date-month-year)))
