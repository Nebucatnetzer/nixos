;; -*- lexical-binding: t; -*-
;; Run from emacs.d/lib with:
;;   emacs --batch --load tests/az_notebook-tests.el \
;;     --funcall ert-run-tests-batch-and-exit
;; No -Q: denote and org 9.8 come from the Nix package set.
(require 'ert)
(require 'denote)

(setq enable-notes t)
(defvar-keymap az-notes-map)

(load (expand-file-name "../az_notebook.el"
                        (file-name-directory (or load-file-name buffer-file-name)))
      nil t)

(defun az-notebook-test-kill-buffers (directory)
  "Kill the buffers that visit files in DIRECTORY without saving them."
  (dolist (buffer (buffer-list))
    (let ((file (buffer-file-name buffer)))
      (when (and file (string-prefix-p (file-name-as-directory directory) file))
        (with-current-buffer buffer
          (set-buffer-modified-p nil)
          (kill-buffer))))))

(ert-deftest az-notebook-display-width-keeps-small-images ()
  (should (= (az-notebook-image-display-width 400 300) 400)))

(ert-deftest az-notebook-display-width-limits-wide-images ()
  (should (= (az-notebook-image-display-width 1600 600) 800)))

(ert-deftest az-notebook-display-width-limits-tall-images ()
  (should (= (az-notebook-image-display-width 800 1200) 400)))

(ert-deftest az-notebook-directory-of-notebook-note ()
  (should (equal (az-notebook-directory
                  "/notes/20261219T100000--book/20261219T100000--book.org")
                 "/notes/20261219T100000--book/")))

(ert-deftest az-notebook-directory-of-plain-note ()
  (should-not (az-notebook-directory
               "/notes/02_projects/20261219T100000--note.org")))

(ert-deftest az-notebook-screenshot-file-with-title ()
  (should (equal (az-notebook-screenshot-file
                  "/notes/book/" "20261219T101500" "Some Screenshot")
                 "/notes/book/attachments/20261219T101500--some-screenshot.png")))

(ert-deftest az-notebook-screenshot-file-without-title ()
  (should (equal (az-notebook-screenshot-file
                  "/notes/book/" "20261219T101500" "")
                 "/notes/book/attachments/20261219T101500.png")))

(ert-deftest az-notebook-create-names-directory-like-note ()
  (let* ((denote-directory (make-temp-file "az-notebook-tests" t))
         (note (az-notebook-create "Some Note" '("zeta" "alpha") denote-directory)))
    (unwind-protect
        (progn
          (should (az-notebook-directory note))
          (should (file-directory-p (file-name-directory note)))
          (should (string-suffix-p "--some-note__alpha_zeta.org" note)))
      (with-current-buffer (get-file-buffer note)
        (set-buffer-modified-p nil)
        (kill-buffer))
      (delete-directory denote-directory t))))

(ert-deftest az-notebook-sync-directory-name-follows-renamed-note ()
  (let* ((denote-directory (make-temp-file "az-notebook-tests" t))
         (denote-rename-confirmations nil)
         (note (az-notebook-create "Old Title" nil denote-directory)))
    (unwind-protect
        (progn
          (with-current-buffer (get-file-buffer note)
            (save-buffer))
          (let* ((renamed (denote-rename-file note "New Title" nil
                                              'keep-current 'keep-current
                                              'keep-current))
                 (moved (az-notebook-sync-directory-name renamed)))
            (should (az-notebook-directory moved))
            (should (file-regular-p moved))
            (should (string-suffix-p "--new-title.org" moved))
            (should (get-file-buffer moved))))
      (az-notebook-test-kill-buffers denote-directory)
      (delete-directory denote-directory t))))
