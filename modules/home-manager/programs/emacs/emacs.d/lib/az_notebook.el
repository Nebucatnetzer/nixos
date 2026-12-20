;; -*- lexical-binding: t; -*-
;; A notebook is a directory that holds one denote note with the same name.
;; Pasted screenshots go into the attachments directory of the notebook.
(when (bound-and-true-p enable-notes)
  (require 'denote)
  (require 'dired-aux)

  (defconst az-notebook-attachments-directory "attachments/"
    "Directory inside a notebook for pasted screenshots.")

  (defconst az-notebook-image-max-width 800
    "Maximum display width of a pasted screenshot, in pixels.")

  (defconst az-notebook-image-max-height 600
    "Maximum display height of a pasted screenshot, in pixels.")

  (defun az-notebook-directory (file)
    "Return the notebook directory of FILE, or nil if FILE is no notebook note."
    (let ((directory (file-name-directory file)))
      (when (string= (file-name-base file)
                     (file-name-nondirectory (directory-file-name directory)))
        directory)))

  (defun az-notebook-screenshot-file (notebook-directory identifier title)
    "Return the screenshot file in NOTEBOOK-DIRECTORY for IDENTIFIER and TITLE."
    (denote-format-file-name
     (expand-file-name az-notebook-attachments-directory notebook-directory)
     identifier nil title ".png" nil))

  (defun az-notebook-image-display-width (width height)
    "Return the width that fits a WIDTH x HEIGHT image into the maximum size.
Smaller images keep their own size."
    (let ((scale (min 1.0
                      (/ (float az-notebook-image-max-width) width)
                      (/ (float az-notebook-image-max-height) height))))
      (floor (* width scale))))

  (defun az-notebook-create (title keywords parent-directory)
    "Create a notebook in PARENT-DIRECTORY and open its note.
The notebook directory and its note get the same denote name from
TITLE and KEYWORDS."
    (interactive
     (list (denote-title-prompt)
           (denote-keywords-prompt)
           (denote-subdirectory-prompt)))
    (let* ((sorted-keywords (denote-keywords-sort keywords))
           (identifier (denote-generate-identifier-as-date nil nil))
           (notebook-directory
            (file-name-as-directory
             (denote-format-file-name (file-name-as-directory parent-directory)
                                      identifier sorted-keywords title "" ""))))
      (make-directory notebook-directory)
      (denote title sorted-keywords 'org notebook-directory nil nil nil identifier)))

  (defun az-notebook-paste-screenshot ()
    "Save the PNG on the clipboard into this notebook and link it at point."
    (interactive)
    (unless (derived-mode-p 'org-mode)
      (user-error "Not an org buffer"))
    (let ((notebook-directory (and buffer-file-name
                                   (az-notebook-directory buffer-file-name)))
          (image-data (gui-get-selection 'CLIPBOARD 'image/png)))
      (unless notebook-directory
        (user-error "This note is not in a notebook"))
      (unless image-data
        (user-error "The clipboard holds no PNG image"))
      (let* ((title (read-string "Screenshot title (empty for none): "))
             (identifier (format-time-string denote-date-identifier-format))
             (image-file (az-notebook-screenshot-file
                          notebook-directory identifier title))
             (pixel-size (image-size (create-image image-data 'png t :scale 1) t))
             (display-width (az-notebook-image-display-width
                             (car pixel-size) (cdr pixel-size))))
        (make-directory (file-name-directory image-file) t)
        (let ((coding-system-for-write 'no-conversion))
          (write-region image-data nil image-file nil nil nil 'excl))
        (end-of-line)
        (unless (bolp)
          (insert "\n"))
        (let ((start (point)))
          (insert (format "#+attr_org: :width %d\n" display-width)
                  (org-link-make-string
                   (concat "file:" (file-relative-name image-file notebook-directory)))
                  "\n")
          (org-link-preview-region nil t start (point))))))

  (defun az-notebook-sync-directory-name (note-file)
    "Rename the directory of NOTE-FILE to the base name of NOTE-FILE.
Return the new path of NOTE-FILE."
    (let* ((old-directory (directory-file-name (file-name-directory note-file)))
           (new-directory (expand-file-name (file-name-base note-file)
                                            (file-name-directory old-directory))))
      (unless (string= old-directory new-directory)
        (dired-rename-file old-directory new-directory nil)
        (denote-update-dired-buffers))
      (expand-file-name (file-name-nondirectory note-file) new-directory)))

  (defun az-notebook-rename-file ()
    "Rename a file with `denote-rename-file'.
When the file is a notebook note, rename its notebook directory too."
    (interactive)
    (let* ((old-file (if (derived-mode-p 'dired-mode)
                         (dired-get-filename nil t)
                       buffer-file-name))
           (notebook-p (and old-file (az-notebook-directory old-file)))
           (new-file (call-interactively #'denote-rename-file)))
      (when (and notebook-p (file-exists-p new-file))
        (az-notebook-sync-directory-name new-file))))

  (keymap-set az-notes-map "C-b" #'az-notebook-create)
  (keymap-set az-notes-map "C-r" #'az-notebook-rename-file)
  (keymap-set az-notes-map "C-y" #'az-notebook-paste-screenshot))
