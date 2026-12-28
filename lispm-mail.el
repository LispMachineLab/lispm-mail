;;; lispm-mail.el --- Emacs's own mail, in a classic-style window  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-mail
;; Version: 0.5.1
;; Package-Requires: ((emacs "30.1") (lispm-ui "0.12.0"))
;; Keywords: mail
;; SPDX-License-Identifier: AGPL-3.0-or-later

;; This file is not part of GNU Emacs.

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU Affero General Public License as published
;; by the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU Affero General Public License for more details.

;; You should have received a copy of the GNU Affero General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; LispM Mail reads and sends mail with Emacs's own libraries, imap.el,
;; smtpmail, message mode, mm and shr, in a window laid out as the
;; classic Mac's mail programs laid theirs, Outlook Express and Eudora:
;; a folder list on the left, with how many messages are unread; a
;; table of the folder's messages, sorted by any column, the unread ones
;; bold; the message chosen under it, or beside it, its headers in a box
;; over its text.  Accounts are added in its settings window, with
;; their servers filled in from the address.  Nothing waits on the
;; network: an Emacs of each account's own fetches and sends in the
;; background, and what was fetched is kept, shown at once next time.
;;
;; M-x lispm-mail opens it.  Every command has a key and a menu item:
;; n and p go from message to message, TAB from pane to pane; c writes
;; a message, r replies, a replies to all, f forwards; e archives, d
;; deletes, m moves, u marks read or unread, ! flags; / searches the
;; messages listed; g gets mail; , opens the settings.  C-h m lists
;; them all.
;;
;; It is Emacs's mail too, unless `lispm-mail-use-for-emacs' says not:
;; C-x m and mailto: links write with it, Read Mail opens it, and the
;; mail flag of `display-time-mode' shows its unread mail.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'svg)
(require 'tabulated-list)
(require 'lispm-kit-commands)
(require 'lispm-mail-style)
(require 'lispm-ui-ask)
(require 'lispm-ui-text)
(require 'lispm-mail-accounts)
(require 'lispm-mail-data)
(require 'lispm-mail-view)
(require 'lispm-mail-compose)
(require 'lispm-mail-settings)
(require 'lispm-mail-ui)

;;;; Commands: mailboxes

(defun lispm-mail-mailboxes-open ()
  "List the mailbox at point."
  (interactive)
  (when-let* ((place (get-text-property (point) 'lispm-mail-place)))
    (lispm-mail-show-place place)))

(defun lispm-mail-mailboxes-next ()
  "List the next mailbox."
  (interactive)
  (let ((here (get-text-property (point) 'lispm-mail-place))
        (point (point)))
    (when here
      (setq point (or (next-single-property-change point 'lispm-mail-place) (point-max))))
    (when-let* ((next (text-property-not-all point (point-max) 'lispm-mail-place nil)))
      (goto-char next)
      (lispm-mail-mailboxes-open))))

(defun lispm-mail-mailboxes-previous ()
  "List the previous mailbox."
  (interactive)
  (let ((start (line-beginning-position))
        (found nil))
    (save-excursion
      (goto-char start)
      (while (and (not found) (zerop (forward-line -1)))
        (when (get-text-property (point) 'lispm-mail-place)
          (setq found (point)))))
    (when found
      (goto-char found)
      (lispm-mail-mailboxes-open))))

(defun lispm-mail-mailboxes-click (event)
  "List the mailbox clicked, EVENT the click."
  (interactive "e")
  (let ((position (event-start event)))
    (with-selected-window (posn-window position)
      (goto-char (posn-point position))
      (lispm-mail-mailboxes-open))))

;;;; Commands: places

(defun lispm-mail-show-place (place)
  "List PLACE, (ID . MAILBOX) or (outbox)."
  (unless (equal place lispm-mail--place)
    (setq lispm-mail--place place
          lispm-mail--query nil
          lispm-mail--marked nil)
    (setq lispm-mail--shown nil
          lispm-mail--list-top t)
    (lispm-mail--draw-message))
  (lispm-mail--draw-mailboxes)
  (lispm-mail--draw-list)
  (when (and (consp place) (stringp (cdr place)))
    (let ((box (lispm-mail--box (car place) (cdr place))))
      (when (or (null (lispm-mail--box-synced box))
                (> (- (float-time) (lispm-mail--box-synced box)) 30))
        (lispm-mail-sync (car place) (cdr place))))))

(defun lispm-mail-go-to-mailbox ()
  "List a mailbox, chosen by its name."
  (interactive)
  (let* ((choices
          (apply #'append
                 (mapcar (lambda (account)
                           (let ((id (lispm-mail-account-id account)))
                             (mapcar (lambda (mailbox)
                                       (cons (cons id (plist-get mailbox :name))
                                             (format "%s — %s" (lispm-mail--mailbox-title id (plist-get mailbox :name))
                                                     (lispm-mail-account-title account))))
                                     (seq-filter #'lispm-mail-mailbox-selectable-p
                                                 (lispm-mail-mailboxes id)))))
                         lispm-mail-accounts)))
         (chosen (lispm-ui-choose choices lispm-mail--place nil "Go to mailbox")))
    (if chosen
        (lispm-mail-show-place (car chosen))
      (signal 'quit nil))))

(defun lispm-mail-get-mail ()
  "Check every account for new mail now."
  (interactive)
  (if (null lispm-mail-accounts)
      (lispm-mail-add-account)
    (lispm-mail-check)
    (message "Getting mail…")))

(defun lispm-mail-load-more-messages ()
  "List more of the mailbox's messages, older ones."
  (interactive)
  (when (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place)))
    (lispm-mail-load-more (car lispm-mail--place) (cdr lispm-mail--place))))

(defun lispm-mail-search (words)
  "List only the messages holding WORDS, searched as they are typed.
Empty words list them all again."
  (interactive
   (let ((before lispm-mail--query))
     (condition-case nil
         (list (lispm-ui-read-string
                "Search messages: "
                :initial lispm-mail--query
                :on-change (lambda (words)
                             (setq lispm-mail--query (and (not (string-blank-p words)) words))
                             (lispm-mail--draw-list)
                             (force-mode-line-update t))))
       (quit (setq lispm-mail--query before)
             (lispm-mail--draw-list)
             (signal 'quit nil)))))
  (setq lispm-mail--query (and (not (string-blank-p words)) words))
  (lispm-mail--draw-list)
  (force-mode-line-update t))

;;;; Commands: messages

(defun lispm-mail--targets (&optional one)
  "Return the messages a command acts on: (ID MAILBOX UIDS).
They are those selected together, unless ONE, else the one chosen."
  (unless (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place)))
    (user-error "No message here"))
  (let* ((id (car lispm-mail--place))
         (mailbox (cdr lispm-mail--place))
         (uid (with-current-buffer (lispm-mail--list-buffer)
                (or (get-text-property (point) 'lispm-mail-uid)
                    (and (equal (seq-take lispm-mail--shown 2) (list id mailbox))
                         (nth 2 lispm-mail--shown))))))
    (cond ((and lispm-mail--marked (not one)) (list id mailbox lispm-mail--marked))
          (uid (list id mailbox (list uid)))
          (t (user-error "No message chosen")))))

(defun lispm-mail--after-taking (uids)
  "Choose the message after the last of UIDS, about to go from the list."
  (with-current-buffer (lispm-mail--list-buffer)
    (let* ((rows (let (rows)
                   (save-excursion
                     (goto-char (point-min))
                     (let (match)
                       (while (setq match (text-property-search-forward 'lispm-mail-uid nil nil t))
                         (push (prop-match-value match) rows))))
                   (nreverse rows)))
           (positions (delq nil (mapcar (lambda (uid) (seq-position rows uid)) uids)))
           (after (and positions
                       (or (seq-find (lambda (uid) (not (memq uid uids)))
                                     (nthcdr (1+ (apply #'max positions)) rows))
                           (seq-find (lambda (uid) (not (memq uid uids)))
                                     (reverse (seq-take rows (apply #'min positions))))))))
      (setq lispm-mail--marked nil)
      (when-let* ((found (and after (text-property-any (point-min) (point-max) 'lispm-mail-uid after))))
        (goto-char found))
      (when (and lispm-mail--shown (memq (nth 2 lispm-mail--shown) uids))
        (setq lispm-mail--shown nil)
        (if after
            (lispm-mail--show (car lispm-mail--place) (cdr lispm-mail--place) after)
          (lispm-mail--draw-message))))))

(defun lispm-mail--with-file (id mailbox uid function)
  "Call FUNCTION with the headers and file of message UID, once fetched."
  (let ((headers (lispm-mail-message id mailbox uid)))
    (lispm-mail-fetch id mailbox uid
                      (lambda (file error)
                        (if error
                            (message "Could not fetch the message: %s" error)
                          (funcall function
                                   (append headers (lispm-mail-view--file-headers file))
                                   file))))))

(defun lispm-mail-view--file-headers (file)
  "Return what the headers of FILE say that a list's message does not."
  (let ((own (car (lispm-mail-view-parse file))))
    (list :message-id (plist-get own :message-id)
          :references (plist-get own :references))))

(defun lispm-mail-new-message ()
  "Write a new message."
  (interactive)
  (let ((account (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place))
                      (lispm-mail-account (car lispm-mail--place)))))
    (lispm-mail-compose :account account)))

(defun lispm-mail-reply-to-message (&optional all)
  "Reply to the message chosen; with ALL, to everyone it went to too."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets t)))
    (lispm-mail--with-file id mailbox (car uids)
                           (lambda (headers file) (lispm-mail-reply id headers file all)))))

(defun lispm-mail-reply-all ()
  "Reply to the message chosen, to everyone it went to."
  (interactive)
  (lispm-mail-reply-to-message t))

(defun lispm-mail-forward-message ()
  "Forward the message chosen."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets t)))
    (lispm-mail--with-file id mailbox (car uids)
                           (lambda (headers file) (lispm-mail-forward id headers file)))))

(defun lispm-mail-open-message ()
  "Open the message chosen: a draft to write on, else in the message pane."
  (interactive)
  (cond
   ((equal lispm-mail--place '(outbox))
    (when-let* ((entry (get-text-property (point) 'lispm-mail-outbox)))
      (lispm-mail-outbox-action entry)))
   (t
    (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets t)))
      (if (eq (plist-get (lispm-mail-mailbox id mailbox) :role) 'drafts)
          (lispm-mail--with-file id mailbox (car uids)
                                 (lambda (_headers file) (lispm-mail-edit-draft id file)))
        (lispm-mail--show id mailbox (car uids))
        (when-let* ((window (lispm-mail--pane 'message)))
          (select-window window)))))))

(defun lispm-mail-outbox-action (entry)
  "Send ENTRY of the Outbox again, or take it out."
  (pcase (lispm-ui-alert 'note (format "\"%s\"" (plist-get entry :subject))
                         '(("Delete" delete nil ?d)
                           ("Cancel" cancel cancel)
                           ("Send Again" send default ?s))
                         "Try to send it again, or take it out of the Outbox, unsent.")
    ('send (lispm-mail-outbox-send entry))
    ('delete (lispm-mail-outbox-remove entry))))

(defun lispm-mail-delete-message ()
  "Delete the messages chosen: to the Trash, or for good from it."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets)))
    (lispm-mail--after-taking uids)
    (lispm-mail-delete id mailbox uids)))

(defun lispm-mail-archive-message ()
  "Archive the messages chosen."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets)))
    (let ((archive (or (lispm-mail-archive-mailbox id)
                       (user-error "%s has no Archive mailbox"
                                   (lispm-mail-account-title (lispm-mail-account id))))))
      (when (equal archive mailbox)
        (user-error "They are in the archive already"))
      (lispm-mail--after-taking uids)
      (lispm-mail-move id mailbox uids archive))))

(defun lispm-mail-junk-message ()
  "Move the messages chosen to Junk, or out of it to the Inbox."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets)))
    (let* ((junk (or (lispm-mail-mailbox-of-role id 'junk)
                     (user-error "This account has no Junk mailbox")))
           (to (if (equal junk mailbox) "INBOX" junk)))
      (lispm-mail--after-taking uids)
      (lispm-mail-move id mailbox uids to))))

(defun lispm-mail-move-message (to)
  "Move the messages chosen to the mailbox TO."
  (interactive
   (let* ((id (car (lispm-mail--targets)))
          (names (remove (cdr lispm-mail--place)
                         (mapcar (lambda (mailbox) (plist-get mailbox :name))
                                 (seq-filter #'lispm-mail-mailbox-selectable-p (lispm-mail-mailboxes id)))))
          (choices (mapcar (lambda (name) (cons name name)) names))
          (chosen (lispm-ui-choose choices nil nil "Move to")))
     (if chosen (list (car chosen)) (signal 'quit nil))))
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets)))
    (lispm-mail--after-taking uids)
    (lispm-mail-move id mailbox uids to)))

(defun lispm-mail--chosen-message ()
  "Return the message chosen, a plist, or nil."
  (ignore-errors
    (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets t)))
      (lispm-mail-message id mailbox (car uids)))))

(defun lispm-mail-toggle-read ()
  "Mark the messages chosen read, or unread when the first is read."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets)))
    (let ((seen (lispm-mail-seen-p (lispm-mail-message id mailbox (car uids)))))
      (when lispm-mail--read-timer (cancel-timer lispm-mail--read-timer))
      (lispm-mail-set-flag id mailbox uids "\\Seen" (not seen)))))

(defun lispm-mail-toggle-flag ()
  "Flag the messages chosen, or no longer when the first is."
  (interactive)
  (pcase-let ((`(,id ,mailbox ,uids) (lispm-mail--targets)))
    (let ((flagged (lispm-mail-flagged-p (lispm-mail-message id mailbox (car uids)))))
      (lispm-mail-set-flag id mailbox uids "\\Flagged" (not flagged)))))

(defun lispm-mail-mark-all-read ()
  "Mark every message of the mailbox listed read."
  (interactive)
  (pcase-let ((`(,id . ,mailbox) lispm-mail--place))
    (unless (stringp mailbox) (user-error "No mailbox listed"))
    (let ((unread (mapcar (lambda (message) (plist-get message :uid))
                          (seq-remove #'lispm-mail-seen-p (lispm-mail-messages id mailbox)))))
      (if unread
          (lispm-mail-set-flag id mailbox unread "\\Seen" t)
        (message "Every message is read")))))

(defun lispm-mail-toggle-mark ()
  "Select the message chosen with the others, or no longer, and go to the next."
  (interactive)
  (with-current-buffer (lispm-mail--list-buffer)
    (when-let* ((uid (get-text-property (point) 'lispm-mail-uid)))
      (setq lispm-mail--marked (if (memq uid lispm-mail--marked)
                                   (delq uid lispm-mail--marked)
                                 (cons uid lispm-mail--marked)))
      (lispm-mail--draw-list)
      (lispm-mail-next-message))))

(defun lispm-mail-unmark-all ()
  "Select no message together."
  (interactive)
  (setq lispm-mail--marked nil)
  (lispm-mail--draw-list))

(defun lispm-mail-save-attachments ()
  "Save the attachments of the message shown."
  (interactive)
  (let ((handles (with-current-buffer (lispm-mail--message-buffer)
                   (lispm-mail-view-attachments-here))))
    (unless handles (user-error "The message has no attachments"))
    (let ((directory (or (lispm-ui-choose-directory
                          :title "Save Attachments In"
                          :directory (expand-file-name "~/Downloads/"))
                         (signal 'quit nil))))
      (dolist (handle handles)
        (lispm-mail-view-save-attachment
         handle (expand-file-name (file-name-nondirectory (lispm-mail-view-attachment-name handle))
                                  directory))))))

(defun lispm-mail-show-pictures ()
  "Show the pictures from the web of the message shown, this once."
  (interactive)
  (with-current-buffer (lispm-mail--message-buffer)
    (lispm-mail-view-show-pictures)))

;;;; Commands: moving

(defun lispm-mail--move-row (direction &optional unread)
  "Choose the row DIRECTION rows away, 1 or -1; with UNREAD, the next unread."
  (with-current-buffer (lispm-mail--list-buffer)
    (let ((window (get-buffer-window (current-buffer) t))
          (found nil))
      (save-excursion
        (let ((bounds (lispm-mail--row-bounds)))
          (goto-char (if bounds (if (> direction 0) (cdr bounds) (car bounds)) (point)))
          (while (and (not found)
                      (if (> direction 0) (< (point) (point-max)) (> (point) (point-min))))
            (when (< direction 0) (backward-char))
            (let ((uid (get-text-property (point) 'lispm-mail-uid)))
              (if (and uid
                       (or (not unread)
                           (not (lispm-mail-seen-p (lispm-mail-message (car lispm-mail--place)
                                                                      (cdr lispm-mail--place) uid)))))
                  (setq found (text-property-any (point-min) (point-max) 'lispm-mail-uid uid))
                (if (> direction 0)
                    (goto-char (or (next-single-property-change (point) 'lispm-mail-uid) (point-max)))
                  (goto-char (or (previous-single-property-change (point) 'lispm-mail-uid)
                                 (point-min)))))))))
      (if (not found)
          (message (if (> direction 0) "No more messages" "No messages before"))
        (goto-char found)
        (when window (set-window-point window found))
        (lispm-mail--follow)))))

(defun lispm-mail-next-message ()
  "Choose the next message."
  (interactive)
  (lispm-mail--move-row 1))

(defun lispm-mail-previous-message ()
  "Choose the previous message."
  (interactive)
  (lispm-mail--move-row -1))

(defun lispm-mail-next-unread ()
  "Choose the next unread message."
  (interactive)
  (lispm-mail--move-row 1 t))

(defun lispm-mail--panes ()
  "Return the panes there are, in the order TAB goes through them."
  (delq nil (mapcar #'lispm-mail--pane '(mailboxes list message))))

(defun lispm-mail-next-pane (&optional backwards)
  "Go to the next pane, or with BACKWARDS the previous one."
  (interactive)
  (let* ((panes (lispm-mail--panes))
         (panes (if backwards (reverse panes) panes))
         (here (seq-position panes (selected-window))))
    (when panes
      (select-window (nth (mod (1+ (or here -1)) (length panes)) panes)))))

(defun lispm-mail-previous-pane ()
  "Go to the previous pane."
  (interactive)
  (lispm-mail-next-pane t))

(defun lispm-mail-toggle-mailboxes ()
  "Show the mailboxes on the left, or no longer."
  (interactive)
  (customize-save-variable 'lispm-mail-show-mailboxes (not lispm-mail-show-mailboxes))
  (lispm-mail--layout))

(defun lispm-mail-toggle-layout ()
  "Show the message beside the list, or below it."
  (interactive)
  (customize-save-variable 'lispm-mail-layout (if (eq lispm-mail-layout 'beside) 'below 'beside))
  (lispm-mail--layout))

(defun lispm-mail-quit ()
  "Close LispM Mail, the windows put back as they were."
  (interactive)
  (let ((saved lispm-mail--saved-windows))
    (setq lispm-mail--saved-windows nil)
    (dolist (name (list lispm-mail-mailboxes-buffer-name lispm-mail-message-buffer-name))
      (when-let* ((buffer (get-buffer name)))
        (dolist (window (get-buffer-window-list buffer nil t))
          (set-window-dedicated-p window nil))))
    (if (and saved (eq (window-configuration-frame saved) (selected-frame)))
        (set-window-configuration saved)
      (dolist (window (window-list nil 'never))
        (set-window-parameter window 'lispm-mail-pane nil))
      (bury-buffer (lispm-mail--list-buffer))
      (quit-window))))

;;;; Modes

(lispm-kit-define-commands lispm-mail-mode
  (lispm-mail-next-message :key ("n" "<down>" "C-n" "j") :help "Choose the next message")
  (lispm-mail-previous-message :key ("p" "<up>" "C-p" "k") :help "Choose the previous message")
  ;; The main commands, in the order of their buttons; their items are
  ;; in the menus below.
  (lispm-mail-get-mail :key "g" :help "Check every account for new mail" :label "Get Mail"
                       :button "Get Mail")
  (lispm-mail-new-message :key "c" :help "Write a new message" :label "New Message" :button "New"
                          :enabled lispm-mail-accounts)
  (lispm-mail-reply-to-message :key "r" :help "Reply to the sender" :label "Reply" :button "Reply"
                               :enabled (lispm-mail--chosen-message))
  (lispm-mail-reply-all :key "a" :help "Reply to everyone it went to" :label "Reply All"
                        :button "Reply All" :enabled (lispm-mail--chosen-message))
  (lispm-mail-forward-message :key "f" :help "Forward it" :label "Forward" :button "Forward"
                              :enabled (lispm-mail--chosen-message))
  (lispm-mail-archive-message :key "e" :help "Archive it" :label "Archive" :button "Archive"
                              :enabled (and (lispm-mail--chosen-message)
                                            (lispm-mail-archive-mailbox (car lispm-mail--place))))
  (lispm-mail-delete-message :key ("d" "<delete>" "<deletechar>") :help "Move it to the Trash"
                             :label "Delete" :button "Delete" :enabled (lispm-mail--chosen-message))
  (lispm-mail-search :key ("/" "s") :help "List the messages holding words" :label "Search…"
                     :button "Search" :enabled lispm-mail-accounts)
  (lispm-mail-settings :key "," :help "Accounts, checking, reading and writing"
                       :label "Settings…" :button "Settings")
  :menu "Mailbox"
  lispm-mail-get-mail
  (lispm-mail-go-to-mailbox :key "G" :help "List another mailbox, by its name"
                            :label "Go to Mailbox…" :enabled lispm-mail-accounts)
  lispm-mail-search
  (lispm-mail-load-more-messages :key "+" :help "List older messages too" :label "More Messages"
                                 :enabled (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place))
                                               (lispm-mail-mailbox-more-p (car lispm-mail--place)
                                                                          (cdr lispm-mail--place))))
  (lispm-mail-mark-all-read :key "M" :help "Mark every message of the mailbox read"
                            :label "Mark All as Read" :enabled (consp lispm-mail--place))
  "---"
  lispm-mail-settings
  (lispm-mail-quit :key "q" :help "Close Mail" :label "Close Mail")
  :menu "Message"
  lispm-mail-new-message
  lispm-mail-reply-to-message
  lispm-mail-reply-all
  lispm-mail-forward-message
  (lispm-mail-open-message :key "RET" :help "Read it, or write on a draft" :label "Open")
  "---"
  lispm-mail-archive-message
  lispm-mail-delete-message
  (lispm-mail-junk-message :key "J" :help "Move it to Junk, or out of it" :label "Junk"
                           :enabled (lispm-mail--chosen-message))
  (lispm-mail-move-message :key "m" :help "Move it to another mailbox" :label "Move to…"
                           :enabled (lispm-mail--chosen-message))
  "---"
  (lispm-mail-toggle-read :key "u" :help "Mark it read, or unread"
                          :label (if (lispm-mail-seen-p (lispm-mail--chosen-message))
                                     "Mark as Unread" "Mark as Read")
                          :enabled (lispm-mail--chosen-message))
  (lispm-mail-toggle-flag :key ("!" "F") :help "Flag it, or no longer" :label "Flag"
                          :style toggle :selected (lispm-mail-flagged-p (lispm-mail--chosen-message))
                          :enabled (lispm-mail--chosen-message))
  (lispm-mail-toggle-mark :key "x" :help "Select it with others, or no longer" :label "Select"
                          :enabled (lispm-mail--chosen-message))
  (lispm-mail-unmark-all :key "U" :help "Select none together" :label "Select None"
                         :enabled lispm-mail--marked)
  (lispm-mail-save-attachments :key "S" :help "Save the attachments of the message shown"
                               :label "Save Attachments…" :enabled lispm-mail--shown)
  (lispm-mail-show-pictures :key "P" :help "Show the pictures from the web, this once"
                            :label "Show Pictures" :enabled lispm-mail--shown)
  :menu "View"
  (lispm-mail-next-unread :key ("N" "M-n") :help "Choose the next unread message"
                          :label "Next Unread")
  (lispm-mail-next-pane :key "TAB" :help "Go to the next pane" :label "Next Pane")
  (lispm-mail-previous-pane :key "<backtab>" :help "Go to the previous pane" :label "Previous Pane")
  "---"
  (lispm-mail-toggle-mailboxes :key "\\" :help "Show the mailboxes, or no longer"
                               :label "Show Mailboxes" :style toggle :selected lispm-mail-show-mailboxes)
  (lispm-mail-toggle-layout :key "L" :help "Show the message beside the list, or below"
                            :label "Message Beside the List" :style toggle
                            :selected (eq lispm-mail-layout 'beside)))

(define-derived-mode lispm-mail-mode tabulated-list-mode "Mail"
  "LispM Mail: the messages of the mailbox chosen, a table with a column
each, sorted by clicking its name.
\\{lispm-mail-mode-map}"
  (setq buffer-read-only t
        truncate-lines t
        cursor-type nil
        tabulated-list-padding 1
        tabulated-list-printer #'lispm-mail--print-entry
        tabulated-list-sort-key (cons "Received" t))
  (lispm-mail-style-dress)
  ;; The columns' names and the status line in the window's own face.
  (dolist (face '(header-line mode-line-active mode-line-inactive))
    (face-remap-add-relative face 'lispm-mail-ui))
  ;; A status line under the table, as classic mail programs had.
  (setq-local mode-line-format '(:eval (lispm-mail--status-line))
              line-spacing 3
              revert-buffer-function (lambda (&rest _) (lispm-mail-get-mail)))
  (add-hook 'post-command-hook #'lispm-mail--follow nil t)
  (add-hook 'window-selection-change-functions #'lispm-mail--highlight nil t)
  (add-hook 'window-size-change-functions
            (lambda (_) (setq lispm-mail--redraw-list t) (lispm-mail--redraw-changed nil nil))
            nil t))

(defvar-keymap lispm-mail-mailboxes-mode-map
  :parent lispm-mail-mode-map
  "RET" #'lispm-mail-mailboxes-open
  "n" #'lispm-mail-mailboxes-next
  "p" #'lispm-mail-mailboxes-previous
  "<down>" #'lispm-mail-mailboxes-next
  "<up>" #'lispm-mail-mailboxes-previous
  "C-n" #'lispm-mail-mailboxes-next
  "C-p" #'lispm-mail-mailboxes-previous
  "j" #'lispm-mail-mailboxes-next
  "k" #'lispm-mail-mailboxes-previous
  "<mouse-1>" #'lispm-mail-mailboxes-click)

(define-derived-mode lispm-mail-mailboxes-mode special-mode "Folders"
  "LispM Mail's folder list: RET, or a click, lists a folder.
\\{lispm-mail-mailboxes-mode-map}"
  (setq buffer-read-only t
        truncate-lines t
        cursor-type nil
        mode-line-format nil)
  (lispm-mail-style-dress)
  (setq-local line-spacing 0))

(defvar-keymap lispm-mail-message-mode-map
  :parent lispm-mail-mode-map
  "SPC" #'lispm-mail-scroll-message
  "S-SPC" #'scroll-down-command
  "DEL" #'scroll-down-command
  "RET" #'push-button
  "<mouse-2>" #'push-button
  "TAB" #'lispm-mail-next-pane
  "C-n" #'next-line
  "C-p" #'previous-line
  "<down>" #'next-line
  "<up>" #'previous-line)

(define-derived-mode lispm-mail-message-mode special-mode "Message"
  "LispM Mail's message shown.
\\{lispm-mail-message-mode-map}"
  (setq buffer-read-only t
        mode-line-format nil)
  (lispm-mail-style-dress)
  (setq-local lispm-mail-view-redraw-function (lambda () (lispm-mail--draw-message t))
              cursor-in-non-selected-windows nil
              left-margin-width 2
              right-margin-width 2
              word-wrap t
              truncate-lines nil
              line-spacing 3)
  (visual-line-mode 1)
  (add-hook 'kill-buffer-hook #'lispm-mail-view-release nil t))

(defun lispm-mail-scroll-message ()
  "Read on in the message shown, and at its end, go to the next one."
  (interactive)
  (let ((window (or (lispm-mail--pane 'message) (selected-window))))
    (if (with-selected-window window
          (pos-visible-in-window-p (point-max) window))
        (lispm-mail-next-message)
      (with-selected-window window (scroll-up-command)))))

;;;; Emacs's mail

(defcustom lispm-mail-use-for-emacs t
  "Non-nil to make LispM Mail Emacs's mail.
C-x m and mailto: links then write with it, Read Mail opens it, and
the mail flag of `display-time-mode' shows its unread mail; each only
while left as Emacs has it, never over a choice of yours."
  :type 'boolean
  :group 'lispm-mail
  :set (lambda (symbol value)
         (set-default-toplevel-value symbol value)
         (when (fboundp 'lispm-mail--use-for-emacs)
           (lispm-mail--use-for-emacs value))))

;; In the autoloads whole, to run as Emacs starts without loading the rest.
;;;###autoload
(progn
  (defun lispm-mail--use-for-emacs-at-start ()
    "Make LispM Mail Emacs's mail as Emacs starts, before it is loaded,
unless `lispm-mail-use-for-emacs' was set to nil, or saved so."
    (let ((saved (get 'lispm-mail-use-for-emacs 'saved-value)))
      (unless (or (and (boundp 'lispm-mail-use-for-emacs) (not lispm-mail-use-for-emacs))
                  (and saved (not (ignore-errors (eval (car saved) t)))))
        (when (memq read-mail-command '(rmail nil))
          (setq read-mail-command 'lispm-mail))
        (when (memq mail-user-agent '(message-user-agent sendmail-user-agent))
          (setq mail-user-agent 'lispm-mail-user-agent))
        (when (and (boundp 'display-time-mail-function) (null display-time-mail-function))
          (setq display-time-mail-function 'lispm-mail-new-mail-p)))))
  ;; Installed while Emacs runs, it is so at once.
  (if after-init-time
      (lispm-mail--use-for-emacs-at-start)
    (add-hook 'after-init-hook #'lispm-mail--use-for-emacs-at-start)))

(defun lispm-mail--use-for-emacs (on)
  "Make LispM Mail Emacs's mail when ON, or no longer."
  (if on
      (progn
        (when (memq read-mail-command '(rmail nil))
          (setq read-mail-command #'lispm-mail))
        (when (memq mail-user-agent '(message-user-agent sendmail-user-agent))
          (setq mail-user-agent 'lispm-mail-user-agent))
        (when (and (boundp 'display-time-mail-function) (null display-time-mail-function))
          (setq display-time-mail-function #'lispm-mail-new-mail-p)))
    (when (eq read-mail-command #'lispm-mail)
      (setq read-mail-command 'rmail))
    (when (eq mail-user-agent 'lispm-mail-user-agent)
      (setq mail-user-agent 'message-user-agent))
    (when (and (boundp 'display-time-mail-function)
               (eq display-time-mail-function #'lispm-mail-new-mail-p))
      (setq display-time-mail-function nil))))

(defun lispm-mail-notify (id _mailbox messages)
  "Say that MESSAGES came for account ID.
This is one of `lispm-mail-new-mail-functions'."
  (let ((first (car messages)))
    (message "New mail%s: %s, \"%s\"%s"
             (if (cdr lispm-mail-accounts)
                 (format " for %s" (lispm-mail-account-title (lispm-mail-account id)))
               "")
             (lispm-mail-address-text (plist-get first :from) t)
             (plist-get first :subject)
             (if (cdr messages) (format " and %d more" (1- (length messages))) ""))))

(defun lispm-mail--show-compose (buffer)
  "Show BUFFER, a message written, in the message pane, or else popped to."
  (if-let* ((window (lispm-mail--pane 'message)))
      (progn (set-window-buffer window buffer)
             (select-window window))
    (pop-to-buffer buffer)))

(setq lispm-mail-compose-display-function #'lispm-mail--show-compose)

(defun lispm-mail--started ()
  "Hook LispM Mail into what tells it of changes, once."
  (add-hook 'lispm-mail-changed-functions #'lispm-mail--redraw-changed)
  (add-hook 'lispm-mail-watched-functions #'lispm-mail--watched)
  (add-hook 'lispm-mail-new-mail-functions #'lispm-mail-notify)
  (add-hook 'lispm-mail-settings-changed-hook #'lispm-mail--settings-changed)
  (unless lispm-mail-outbox
    (lispm-mail-outbox-load))
  (unless lispm-mail--timer
    (lispm-mail-start-checking)))

(defun lispm-mail--settings-changed ()
  "Show anew what the settings changed.
This is in `lispm-mail-settings-changed-hook'."
  (unless (and (consp lispm-mail--place)
               (or (equal lispm-mail--place '(outbox))
                   (lispm-mail-account (car lispm-mail--place))))
    (setq lispm-mail--place (lispm-mail--default-place)
          lispm-mail--shown nil))
  (when (get-buffer lispm-mail-list-buffer-name)
    (setq lispm-mail--redraw-list t)
    (lispm-mail--redraw)
    (lispm-mail--draw-message t))
  (lispm-mail-start-checking))

;;;###autoload
(defun lispm-mail ()
  "Open LispM Mail: the mailboxes, their messages and the message chosen."
  (interactive)
  (lispm-mail--started)
  (unless (or lispm-mail--saved-windows (lispm-mail--pane 'list))
    (setq lispm-mail--saved-windows (current-window-configuration)))
  (unless (and lispm-mail--place
               (or (equal lispm-mail--place '(outbox))
                   (lispm-mail-account (car lispm-mail--place))))
    (setq lispm-mail--place (lispm-mail--default-place)))
  (lispm-mail--layout)
  (lispm-mail--draw-mailboxes)
  (lispm-mail--draw-list)
  (lispm-mail--draw-message)
  (when lispm-mail-accounts
    (lispm-mail-check)))

(lispm-mail--use-for-emacs lispm-mail-use-for-emacs)

(provide 'lispm-mail)
;;; lispm-mail.el ends here
