;; -*- lexical-binding: t; -*-
(when (bound-and-true-p enable-email)
  (use-package mu4e
    :if (az-is-linux-p)
    :bind
    ([f4] . az-open-mail)
    (:map mu4e-main-mode-map
          ("J" . mu4e-search-maildir))
    :config

    ;; Start mu4e-compose-mode in insert mode
    (evil-set-initial-state 'mu4e-compose-mode 'insert)
    (evil-define-key 'normal mu4e-view-mode-map (kbd "SPC") 'god-execute-with-current-bindings)

    ;; msmtpq queues mail when offline. A systemd timer sends the queue later.
    (setopt message-send-mail-function 'message-send-mail-with-sendmail
            sendmail-program "msmtpq")

    (setopt mail-user-agent 'mu4e-user-agent

            mu4e-drafts-folder "/personal/Drafts"
            mu4e-sent-folder   "/personal/Sent"
            mu4e-trash-folder  "/personal/Trash"
            mu4e-refile-folder "/personal/Archive"
            )

    (setopt mu4e-headers-fields
            '((:date          .  10)    ;; alternatively, use :human-date
              (:flags         .   5)
              (:from          .  22)
              (:subject       .  nil))) ;; alternatively, use :thread-subject

    (setopt message-dont-reply-to-names #'mu4e-personal-or-alternative-address-or-empty-p
            message-signature nil
            mu4e-get-mail-command "offlineimap -qo"
            mu4e-headers-auto-update t
            mu4e-compose-format-flowed t
            mu4e-index-update-in-background t
            mu4e-attachment-dir az-org-inbox-dir
            ;; don't show threading by default:
            mu4e-search-threads nil
            ;; hide annoying "mu4e Retrieving mail..." msg in mini buffer:
            mu4e-hide-index-messages t
            ;; Don't show related messages
            mu4e-search-include-related nil)

    (add-hook 'mu4e-view-mode-hook 'visual-line-mode)

    ;; Show Accept, Tentative and Decline buttons on meeting invitations.
    (require 'mu4e-icalendar)

    (defun az--mu4e-import-invitation (data)
      "Import an accepted invitation into the default Akonadi calendar.
DATA is the argument of `mu4e-icalendar-reply': handle, status, event.
Akonadi then syncs the event to the CalDAV server."
      (when (and (memq (cadr data) '(accepted tentative))
                 (executable-find "konsolekalendar"))
        (let ((ics-file (make-temp-file "az-invitation-" nil ".ics")))
          (gnus-icalendar-with-decoded-handle (car data)
                                              (let ((coding-system-for-write 'utf-8))
                                                (write-region (point-min) (point-max) ics-file nil 'silent)))
          (make-process
           :name "konsolekalendar-import"
           :buffer "*konsolekalendar-import*"
           :command (list "konsolekalendar" "--import" ics-file)
           :sentinel
           (lambda (process _event)
             (unless (process-live-p process)
               (delete-file ics-file)
               (if (zerop (process-exit-status process))
                   (message "Invitation imported into the calendar")
                 (message "Calendar import failed, see *konsolekalendar-import*"))))))))

    (advice-add 'mu4e-icalendar-reply :after #'az--mu4e-import-invitation)

    (defun az--icalendar-keep-only-own-attendee ()
      "Delete every ATTENDEE line of each event except the user's own.
Runs in the unfolded buffer, so each property is on one line.
Alarms keep their attendees, because EMAIL alarms need them."
      (let ((case-fold-search t)
            (inside-alarm nil)
            (own-attendee-found nil))
        (goto-char (point-min))
        (while (not (eobp))
          (cond
           ((looking-at-p "BEGIN:VEVENT")
            (setq own-attendee-found nil)
            (forward-line 1))
           ((looking-at-p "BEGIN:VALARM")
            (setq inside-alarm t)
            (forward-line 1))
           ((looking-at-p "END:VALARM")
            (setq inside-alarm nil)
            (forward-line 1))
           ((or inside-alarm (not (looking-at-p "ATTENDEE[;:]")))
            (forward-line 1))
           ((and (not own-attendee-found)
                 (looking-at ".*mailto:\\([^\r\n]+\\)")
                 (mu4e-personal-address-p (match-string-no-properties 1)))
            (setq own-attendee-found t)
            (forward-line 1))
           (t
            (delete-line))))))

    ;; Emacs 31 copies all attendees into the reply, and Google ignores it.
    ;; RFC 5546 allows only the replying attendee in a REPLY.
    (defun az--mu4e-icalendar-reply-own-attendee (orig-function data)
      "Call ORIG-FUNCTION with DATA and keep only our ATTENDEE in the reply."
      (let ((icalendar-pre-parsing-hook
             (cons #'az--icalendar-keep-only-own-attendee
                   icalendar-pre-parsing-hook)))
        (funcall orig-function data)))

    (advice-add 'mu4e-icalendar-reply :around
                #'az--mu4e-icalendar-reply-own-attendee)

    ;; Emacs 31 creates a hidden unfolded copy for each parse and never kills it.
    (defun az--icalendar-kill-unfolded-buffers (orig-function &rest arguments)
      "Call ORIG-FUNCTION with ARGUMENTS, then kill the unfolded buffers it made."
      (let ((old-buffers (buffer-list)))
        (unwind-protect
            (apply orig-function arguments)
          (dolist (buffer (buffer-list))
            (when (and (not (memq buffer old-buffers))
                       (string-prefix-p " *UNFOLDED:" (buffer-name buffer)))
              (kill-buffer buffer))))))

    (advice-add 'gnus-icalendar-event-from-buffer :around
                #'az--icalendar-kill-unfolded-buffers)
    (advice-add 'gnus-icalendar-event-reply-from-buffer :around
                #'az--icalendar-kill-unfolded-buffers)

    (setopt mu4e-maildir-shortcuts
            '(("/personal/INBOX" . ?i)
              ("/personal/Sent" . ?s)
              ("/personal/Trash" . ?t)
              ("/personal/Archive" . ?a)
              ("/personal/Drafts" . ?d)))

    (setopt message-kill-buffer-on-exit t)
    ;; Don't ask for a 'context' upon opening mu4e
    (setopt mu4e-context-policy 'pick-first)
    ;; Don't ask to quit
    (setopt mu4e-confirm-quit nil)

    ;; A function to create a persp for reading mail
    (defun az-open-mail ()
      "Create a mail perspective and open mu4e"
      (interactive)
      (persp-switch "mail")
      (mu4e))

    ;; spell check
    (add-hook 'mu4e-compose-mode-hook
              (defun az-do-compose-stuff ()
                "My settings for message composition."
                (use-hard-newlines -1)
                (visual-line-mode 1)
                (flyspell-mode)))))
