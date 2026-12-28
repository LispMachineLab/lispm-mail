;;; lispm-mail-ui.el --- Three-pane UI layout and renderers for LispM Mail  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Ryan.K

;; Author: Ryan.K
;; URL: https://github.com/LispMachineLab/lispm-mail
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

;; Window layout, pane state, and rendering for LispM Mail's three-pane
;; interface: the mailboxes sidebar, the tabulated message list (plus
;; welcome and outbox views), the message preview pane, and debounced
;; redraw scheduling.  Interactive commands and major modes live in
;; `lispm-mail.el'.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'tabulated-list)
(require 'lispm-mail-style)
(require 'lispm-ui-text)
(require 'lispm-mail-accounts)
(require 'lispm-mail-data)
(require 'lispm-mail-view)
(require 'lispm-mail-compose)
(require 'lispm-mail-settings)

(declare-function lispm-mail-load-more-messages "lispm-mail" ())

(defcustom lispm-mail-layout 'below
  "Where the message chosen is shown: `below' the list, or `beside' it."
  :type '(choice (const :tag "Below the list" below)
                 (const :tag "Beside the list" beside))
  :group 'lispm-mail)

(defcustom lispm-mail-show-mailboxes t
  "Non-nil to show the mailboxes on the left."
  :type 'boolean
  :group 'lispm-mail)

(defcustom lispm-mail-sidebar-width 28
  "The width of the mailboxes on the left, in columns."
  :type 'natnum
  :group 'lispm-mail)

(defcustom lispm-mail-mark-read 0
  "When a message shown is marked read: after so many seconds, or never."
  :type '(choice (const :tag "As soon as it is shown" 0)
                 (number :tag "After seconds")
                 (const :tag "Never" nil))
  :group 'lispm-mail)

(defface lispm-mail-account-heading '((t :weight bold))
  "Face of an account's name over its folders."
  :group 'lispm-mail)

(defface lispm-mail-count '((t :weight bold))
  "Face of a folder's count of unread messages."
  :group 'lispm-mail)

(defface lispm-mail-date '((t nil))
  "Face of a message's date in the list."
  :group 'lispm-mail)

(defface lispm-mail-title '((t :weight bold))
  "Face of the name of the mailbox listed, in its status line."
  :group 'lispm-mail)

(defconst lispm-mail-list-buffer-name "*Mail*"
  "The name of the buffer listing messages.")

(defconst lispm-mail-mailboxes-buffer-name "*Mail Mailboxes*"
  "The name of the buffer of the mailboxes.")

(defconst lispm-mail-message-buffer-name "*Mail Message*"
  "The name of the buffer showing the message chosen.")

(defvar lispm-mail--place nil
  "The mailbox listed: (ID . MAILBOX), or (outbox).")

(defvar lispm-mail--query nil
  "The words the messages listed are searched for, or nil.")

(defvar lispm-mail--marked nil
  "The UIDs of the messages selected together, in the mailbox listed.")

(defvar lispm-mail--shown nil
  "The message shown: (ID MAILBOX UID).")

(defvar lispm-mail--list-top nil
  "Non-nil when the list is to be drawn from its top, a mailbox newly listed.")

(defvar lispm-mail--saved-windows nil
  "The windows before LispM Mail was opened, put back as it closes.")

;;;; Buffers and windows

(defun lispm-mail--buffer (name mode)
  "Return the buffer NAME, in MODE."
  (let ((buffer (get-buffer-create name)))
    (with-current-buffer buffer
      (unless (derived-mode-p mode) (funcall mode)))
    buffer))

(defun lispm-mail--list-buffer ()
  "Return the buffer listing messages."
  (lispm-mail--buffer lispm-mail-list-buffer-name 'lispm-mail-mode))

(defun lispm-mail--mailboxes-buffer ()
  "Return the buffer of the mailboxes."
  (lispm-mail--buffer lispm-mail-mailboxes-buffer-name 'lispm-mail-mailboxes-mode))

(defun lispm-mail--message-buffer ()
  "Return the buffer of the message shown."
  (lispm-mail--buffer lispm-mail-message-buffer-name 'lispm-mail-message-mode))

(defun lispm-mail--pane (pane &optional frame)
  "Return the window of PANE, `mailboxes', `list' or `message', or nil."
  (seq-find (lambda (window) (eq (window-parameter window 'lispm-mail-pane) pane))
            (window-list frame 'never)))

(defun lispm-mail--set-pane (window pane buffer)
  "Make WINDOW the pane PANE, showing BUFFER."
  (set-window-buffer window buffer)
  (set-window-parameter window 'lispm-mail-pane pane)
  (set-window-dedicated-p window (and (eq pane 'mailboxes) t))
  ;; The panes draw their own edges:
  ;; no fringes, a line too long ending in an ellipsis, and no scroll
  ;; bars.
  (set-window-fringes window 0 0)
  (set-window-scroll-bars window 0 nil 0 nil))

(defun lispm-mail--layout ()
  "Lay the mailboxes, the list and the message out in the selected frame."
  (let ((list (lispm-mail--list-buffer)))
    (delete-other-windows)
    (dolist (window (window-list nil 'never))
      (set-window-parameter window 'lispm-mail-pane nil))
    (let ((list-window (selected-window)))
      (set-window-dedicated-p list-window nil)
      (lispm-mail--set-pane list-window 'list list)
      (when lispm-mail-accounts
        (when (and lispm-mail-show-mailboxes
                   (> (window-total-width list-window) (+ lispm-mail-sidebar-width 40)))
          (let ((side (split-window list-window (- lispm-mail-sidebar-width) 'left)))
            (lispm-mail--set-pane side 'mailboxes (lispm-mail--mailboxes-buffer))
            (window-preserve-size side t t)))
        (let ((view (if (eq lispm-mail-layout 'beside)
                        (split-window list-window (max 36 (floor (* 0.42 (window-total-width list-window))))
                                      'right)
                      (split-window list-window (max 6 (floor (* 0.42 (window-total-height list-window))))
                                    'below))))
          (lispm-mail--set-pane view 'message (lispm-mail--message-buffer))))
      (select-window list-window))))

(defun lispm-mail--ensure-layout ()
  "Lay LispM Mail's panes out again if they are not all there."
  (unless (and (lispm-mail--pane 'list)
               (or (null lispm-mail-accounts) (lispm-mail--pane 'message)))
    (lispm-mail--layout)))

;;;; Places

(defun lispm-mail--listed-messages ()
  "Return the messages listed: of the mailbox listed, found by the search."
  (pcase lispm-mail--place
    (`(outbox) nil)
    (`(,id . ,mailbox)
     (let ((messages (lispm-mail-messages id mailbox)))
       (if (and lispm-mail--query (not (string-blank-p lispm-mail--query)))
           (let ((words (split-string (downcase lispm-mail--query) nil t)))
             (seq-filter (lambda (message)
                           (let ((text (downcase
                                        (concat (plist-get message :subject) " "
                                                (lispm-mail-address-text (plist-get message :from)) " "
                                                (mapconcat #'lispm-mail-address-text
                                                           (plist-get message :to) " ")
                                                " " (or (plist-get message :snippet) "")))))
                             (seq-every-p (lambda (word) (string-search word text)) words)))
                         messages))
         messages)))))

(defun lispm-mail--mailbox-title (id mailbox)
  "Return what MAILBOX of account ID is called."
  (let* ((box (lispm-mail-mailbox id mailbox))
         (delimiter (plist-get box :delimiter)))
    (cond ((string-equal-ignore-case mailbox "INBOX") "Inbox")
          ((and delimiter (not (string-empty-p delimiter)))
           (car (last (split-string mailbox (regexp-quote delimiter)))))
          (t mailbox))))

(defun lispm-mail--default-place ()
  "Return the place listed first: the default account's Inbox."
  (when-let* ((account (lispm-mail-default-account)))
    (cons (lispm-mail-account-id account) "INBOX")))

;;;; The mailboxes

(defun lispm-mail--state-dot (id)
  "Return what says how account ID's connection is.
Returns an empty string while healthy, else a short status indicator."
  (pcase (lispm-mail-worker-state id)
    (`(connecting . ,_) (propertize " …" 'face 'lispm-mail-dim 'help-echo "Connecting…"))
    (`(offline . ,error) (propertize " ⚠" 'face 'lispm-mail-error 'help-echo error))
    (_ "")))

(defconst lispm-mail-sidebar-padding 6
  "Pixels from the folder list's left edge to its disclosure triangles.")

(defun lispm-mail--mailbox-line (place role title count &optional depth bold)
  "Insert the line of a folder PLACE, of ROLE, called TITLE, COUNT after it.
DEPTH indents it under the folder it is in; BOLD sets it so, as one
holding mail unread."
  (let ((start (point))
        (selected (equal place lispm-mail--place)))
    (insert (lispm-ui-text-space (+ lispm-mail-sidebar-padding 18 (* 16 (or depth 0))))
            (lispm-mail-style-icon (or role 'folder))
            (lispm-ui-text-space 6)
            (propertize title 'face (and bold 'lispm-mail-strong))
            (if (and count (> count 0))
                (propertize (format " (%d)" count) 'face (if bold 'lispm-mail-count 'lispm-mail-dim))
              "")
            (propertize "\n" 'line-spacing 3))
    (put-text-property start (point) 'lispm-mail-place place)
    (when selected
      (add-face-text-property start (point) 'lispm-mail-selected-active))))

(defun lispm-mail--mailboxes-width ()
  "Return the width the mailboxes are drawn at, in pixels."
  (if-let* ((window (or (lispm-mail--pane 'mailboxes)
                        (get-buffer-window lispm-mail-mailboxes-buffer-name t))))
      (window-body-width window t)
    220))

(defun lispm-mail--draw-mailboxes ()
  "Draw the folder list again.
Renders each account with a disclosure triangle and its name over its
folders."
  (when-let* ((buffer (get-buffer lispm-mail-mailboxes-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (place (get-text-property (point) 'lispm-mail-place)))
        (erase-buffer)
        (insert (lispm-mail-style-blank-line))
        (when lispm-mail-outbox
          (lispm-mail--mailbox-line '(outbox) 'outbox "Outbox" (length lispm-mail-outbox) -1
                                    (seq-find (lambda (entry) (eq (plist-get entry :state) 'failed))
                                              lispm-mail-outbox)))
        (dolist (account lispm-mail-accounts)
          (let ((id (lispm-mail-account-id account)))
            (insert (lispm-ui-text-space lispm-mail-sidebar-padding)
                    (propertize "▾" 'face 'lispm-mail-dim)
                    (lispm-ui-text-space 5)
                    (lispm-mail-style-icon 'account)
                    (lispm-ui-text-space 6)
                    (propertize (lispm-mail-account-title account) 'face 'lispm-mail-account-heading)
                    (lispm-mail--state-dot id)
                    (propertize "\n" 'line-spacing 3))
            (let ((mailboxes (lispm-mail-mailboxes id)))
              (if (null mailboxes)
                  (lispm-mail--mailbox-line (cons id "INBOX") 'inbox "Inbox" nil)
                (dolist (mailbox mailboxes)
                  (let* ((name (plist-get mailbox :name))
                         (role (plist-get mailbox :role))
                         (delimiter (plist-get mailbox :delimiter))
                         (depth (if (and delimiter (not (string-empty-p delimiter)) (not role))
                                    (1- (length (split-string name (regexp-quote delimiter))))
                                  0))
                         (unseen (plist-get mailbox :unseen)))
                    (if (lispm-mail-mailbox-selectable-p mailbox)
                        (lispm-mail--mailbox-line
                         (cons id name) (or role 'folder) (lispm-mail--mailbox-title id name)
                         (if (eq role 'drafts) (plist-get mailbox :messages)
                           (and (not (memq role '(sent trash all))) unseen))
                         depth (and (memq role '(inbox nil)) unseen (> unseen 0)))
                      (unless (string-prefix-p "[" name)
                        (insert (lispm-ui-text-space (+ lispm-mail-sidebar-padding 18 (* 16 depth)))
                                (propertize (lispm-mail--mailbox-title id name) 'face 'lispm-mail-dim)
                                (propertize "\n" 'line-spacing 3)))))))))
          (insert (lispm-mail-style-blank-line)))
        (goto-char (point-min))
        (when-let* ((found (or (and place (text-property-any (point-min) (point-max)
                                                             'lispm-mail-place place))
                               (text-property-any (point-min) (point-max)
                                                  'lispm-mail-place lispm-mail--place))))
          (goto-char found))
        (when-let* ((window (get-buffer-window buffer t)))
          (set-window-point window (point)))))))

;;;; The list

(defun lispm-mail--sender (message)
  "Return whom MESSAGE is shown as from.
Returns its sender, or for mail sent, whom it went to."
  (let ((from (plist-get message :from))
        (role (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place))
                   (plist-get (lispm-mail-mailbox (car lispm-mail--place) (cdr lispm-mail--place)) :role))))
    (if (and (memq role '(sent drafts)) (plist-get message :to))
        (concat "To " (mapconcat (lambda (entry) (lispm-mail-address-text entry t))
                                 (plist-get message :to) ", "))
      (lispm-mail-address-text from t))))

(defun lispm-mail--subject (message)
  "Return MESSAGE's subject, or words saying it has none."
  (let ((subject (plist-get message :subject)))
    (if (string-blank-p (or subject "")) "(no subject)" (string-trim subject))))

(defun lispm-mail--entry (message)
  "Return MESSAGE as a row of the table: (UID [STATUS FLAG CLIP WHO SUBJECT DATE]).
An unread message's row is bold, and marked by a closed envelope; one
answered by an arrow."
  (let* ((unread (not (lispm-mail-seen-p message)))
         (face (and unread 'lispm-mail-strong))
         (flags (plist-get message :flags)))
    (list (plist-get message :uid)
          (vector (cond (unread (propertize (lispm-mail-style-icon 'unread 14) 'help-echo "Unread"))
                        ((lispm-mail-answered-p message)
                         (propertize (lispm-mail-style-icon 'reply 14) 'help-echo "Answered"))
                        ((member "$Forwarded" flags)
                         (propertize (lispm-mail-style-icon 'forward 14) 'help-echo "Forwarded"))
                        (t ""))
                  (if (lispm-mail-flagged-p message)
                      (propertize (lispm-mail-style-icon 'flag 14) 'help-echo "Flagged")
                    "")
                  (if (plist-get message :attachment)
                      (propertize (lispm-mail-style-icon 'clip 14) 'help-echo "Attachments")
                    "")
                  (propertize (lispm-mail--sender message) 'face face)
                  (propertize (replace-regexp-in-string "[\t\n]+" " " (lispm-mail--subject message))
                              'face face
                              'help-echo (let ((snippet (plist-get message :snippet)))
                                           (and snippet (not (string-empty-p snippet)) snippet)))
                  (propertize (lispm-mail-date-text (plist-get message :date)) 'face face)))))

(defun lispm-mail--sort-by (key)
  "Return a predicate ordering the table's rows by KEY of their messages."
  (lambda (a b)
    (pcase-let ((`(,id . ,mailbox) lispm-mail--place))
      (let ((ma (lispm-mail-message id mailbox (car a)))
            (mb (lispm-mail-message id mailbox (car b))))
        (pcase key
          (:date (< (or (plist-get ma :date) 0) (or (plist-get mb :date) 0)))
          (:from (string-collate-lessp (downcase (lispm-mail--sender ma))
                                       (downcase (lispm-mail--sender mb)) nil t))
          (:subject (string-collate-lessp (downcase (lispm-mail--subject ma))
                                          (downcase (lispm-mail--subject mb)) nil t)))))))

(defun lispm-mail--columns (width)
  "Return the table's columns for a window WIDTH columns wide.
Formats columns as `tabulated-list-format' expects; Subject takes what
the other columns leave."
  (let* ((sent (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place))
                    (memq (plist-get (lispm-mail-mailbox (car lispm-mail--place) (cdr lispm-mail--place)) :role)
                          '(sent drafts))))
         (who (max 14 (min 26 (/ width 4))))
         (date 11)
         (subject (max 16 (- width 9 who date 5))))
    (vector (list (propertize "*" 'display (and (lispm-mail-style-svg-p)
                                               (get-text-property 0 'display (lispm-mail-style-icon 'unread 12))))
                  3 nil)
            (list (propertize "*" 'display (and (lispm-mail-style-svg-p)
                                               (get-text-property 0 'display (lispm-mail-style-icon 'flag 12))))
                  3 nil)
            (list (propertize "*" 'display (and (lispm-mail-style-svg-p)
                                               (get-text-property 0 'display (lispm-mail-style-icon 'clip 12))))
                  3 nil)
            (list (if sent "To" "From") who (lispm-mail--sort-by :from))
            (list "Subject" subject (lispm-mail--sort-by :subject))
            (list "Received" date (lispm-mail--sort-by :date)))))

(defun lispm-mail--print-entry (id cols)
  "Print the row ID of COLS, as `tabulated-list-printer', the message's UID on it."
  (let ((start (point)))
    (tabulated-list-print-entry id cols)
    (put-text-property start (point) 'lispm-mail-uid id)
    (when (memq id lispm-mail--marked)
      (add-face-text-property start (point) 'lispm-mail-marked t))))

(defun lispm-mail--list-width ()
  "Return the width the table is drawn at, in columns."
  (if-let* ((window (or (lispm-mail--pane 'list)
                        (get-buffer-window lispm-mail-list-buffer-name t))))
      (window-body-width window)
    100))

(defun lispm-mail--draw-welcome ()
  "Draw the page asking for a first account."
  (cl-flet ((centred (text)
              (insert (propertize " " 'display `(space :align-to (- center (,(/ (lispm-ui-text-width text) 2)))))
                      text "\n")))
    (insert (lispm-mail-style-blank-line))
    (centred (lispm-mail-style-icon 'inbox 64))
    (insert (lispm-mail-style-blank-line))
    (centred (propertize "Welcome to Mail" 'face '(:weight bold :height 1.4)))
    (insert (lispm-mail-style-blank-line))
    (centred "Read and send your mail from Emacs: Gmail, iCloud, Outlook,")
    (centred "QQ Mail, NetEase, Fastmail, or any server speaking IMAP.")
    (insert (lispm-mail-style-blank-line))
    (let ((label " Add Account… "))
      (insert (propertize " " 'display `(space :align-to (- center (,(/ (lispm-ui-text-width label) 2))))))
      (insert-text-button label 'face 'lispm-mail-button 'mouse-face 'lispm-mail-button-pressed
                          'follow-link t 'help-echo "Add a mail account"
                          'action (lambda (_) (lispm-mail-add-account)))
      (insert "\n"))))

(defun lispm-mail--draw-outbox ()
  "List the Outbox's messages, each not sent or being sent."
  (dolist (entry lispm-mail-outbox)
    (let ((start (point))
          (failed (eq (plist-get entry :state) 'failed)))
      (insert (lispm-ui-text-space 8)
              (lispm-mail-style-icon (if failed 'junk 'outbox) 14)
              (lispm-ui-text-space 8)
              (propertize (plist-get entry :subject) 'face 'lispm-mail-strong)
              "   "
              (if failed
                  (propertize (concat "Not sent: " (plist-get entry :error)) 'face 'lispm-mail-error)
                (propertize "Sending…" 'face 'lispm-mail-dim))
              (lispm-ui-text-to 120 t)
              (propertize (lispm-mail-account-title (lispm-mail-account (plist-get entry :account)))
                          'face 'lispm-mail-dim)
              "\n")
      (put-text-property start (point) 'lispm-mail-outbox entry))))

(defun lispm-mail--empty (text &optional face)
  "Insert TEXT, saying the list is empty, centred under its top.
Uses FACE when provided, defaulting to `lispm-mail-dim'."
  (let ((text (propertize text 'face (or face 'lispm-mail-dim))))
    (insert (lispm-mail-style-blank-line)
            (propertize " " 'display `(space :align-to (- center (,(/ (lispm-ui-text-width text) 2)))))
            text "\n")))

(defun lispm-mail--draw-list ()
  "Draw the table again, the message at point kept there."
  (when-let* ((buffer (get-buffer lispm-mail-list-buffer-name)))
    (with-current-buffer buffer
      (let* ((inhibit-read-only t)
             (window (or (lispm-mail--pane 'list) (get-buffer-window buffer t)))
             (top lispm-mail--list-top)
             (start-uid (and window (not top) (get-text-property (window-start window) 'lispm-mail-uid)))
             (uid (and (not top)
                       (or (get-text-property (if window (window-point window) (point)) 'lispm-mail-uid)
                           (nth 2 lispm-mail--shown)))))
        (setq lispm-mail--list-top nil)
        (cond
         ((null lispm-mail-accounts)
          (setq tabulated-list-format [] tabulated-list-entries nil
                header-line-format nil)
          (erase-buffer)
          (lispm-mail--draw-welcome))
         ((equal lispm-mail--place '(outbox))
          (setq tabulated-list-format [] tabulated-list-entries nil
                header-line-format nil)
          (erase-buffer)
          (insert (lispm-mail-style-blank-line))
          (if lispm-mail-outbox
              (lispm-mail--draw-outbox)
            (lispm-mail--empty "The Outbox is empty.")))
         (t
          (let ((messages (lispm-mail--listed-messages))
                (state (lispm-mail-mailbox-state (car lispm-mail--place) (cdr lispm-mail--place))))
            (setq tabulated-list-format (lispm-mail--columns (lispm-mail--list-width))
                  tabulated-list-entries (mapcar #'lispm-mail--entry messages))
            (unless (and (consp tabulated-list-sort-key)
                         (seq-find (lambda (column) (equal (car column) (car tabulated-list-sort-key)))
                                   tabulated-list-format))
              (setq tabulated-list-sort-key (cons "Received" t)))
            (tabulated-list-init-header)
            (tabulated-list-print)
            (goto-char (point-max))
            (cond
             (messages
              (when (and (not lispm-mail--query)
                         (lispm-mail-mailbox-more-p (car lispm-mail--place) (cdr lispm-mail--place)))
                (insert (lispm-mail-style-blank-line)
                        (propertize " " 'display '(space :align-to (- center (70)))))
                (insert-text-button " Load More Messages " 'face 'lispm-mail-button
                                    'mouse-face 'lispm-mail-button-pressed 'follow-link t
                                    'action (lambda (_) (lispm-mail-load-more-messages)))
                (insert "\n")))
             (lispm-mail--query (lispm-mail--empty "No message kept here holds those words."))
             ((eq (car state) 'failed)
              (lispm-mail--empty (concat "Could not open it: " (cdr state)) 'lispm-mail-error))
             ((memq (car state) '(nil syncing)) (lispm-mail--empty "Fetching the messages…"))
             (t (lispm-mail--empty "No Messages"))))))
        (goto-char (or (and uid (text-property-any (point-min) (point-max) 'lispm-mail-uid uid))
                       (text-property-not-all (point-min) (point-max) 'lispm-mail-uid nil)
                       (point-min)))
        (when window
          (set-window-point window (point))
          (set-window-start window (or (and start-uid (text-property-any (point-min) (point-max)
                                                                         'lispm-mail-uid start-uid))
                                       (point-min))
                            t))
        (lispm-mail--highlight)
        ;; The message chosen is shown, the first when none was, left
        ;; unread until chosen.
        (when-let* ((uid (get-text-property (point) 'lispm-mail-uid))
                    ((not lispm-mail--shown))
                    ((consp lispm-mail--place))
                    ((stringp (cdr lispm-mail--place)))
                    ((lispm-mail--pane 'message)))
          (lispm-mail--show (car lispm-mail--place) (cdr lispm-mail--place) uid t))))))

(defvar-local lispm-mail--highlight-overlay nil
  "The overlay over the message chosen.")

(defun lispm-mail--row-bounds (&optional position)
  "Return the start and end of the row at POSITION, or nil."
  (let ((position (or position (point))))
    (when (get-text-property position 'lispm-mail-uid)
      (cons (or (previous-single-property-change (1+ position) 'lispm-mail-uid) (point-min))
            (or (next-single-property-change position 'lispm-mail-uid) (point-max))))))

(defun lispm-mail--highlight (&rest _)
  "Highlight the row at point.
Uses the accent colour while the list is the pane in front, and grey
otherwise."
  (when-let* ((buffer (get-buffer lispm-mail-list-buffer-name)))
    (with-current-buffer buffer
      (unless (overlayp lispm-mail--highlight-overlay)
        (setq lispm-mail--highlight-overlay (make-overlay 1 1))
        (overlay-put lispm-mail--highlight-overlay 'priority 10))
      (let* ((window (or (lispm-mail--pane 'list) (get-buffer-window buffer t)))
             (bounds (lispm-mail--row-bounds (if window (window-point window) (point)))))
        (overlay-put lispm-mail--highlight-overlay 'face
                     (if (and window (eq window (selected-window)))
                         'lispm-mail-selected-active
                       'lispm-mail-selected))
        (if bounds
            (move-overlay lispm-mail--highlight-overlay (car bounds) (cdr bounds) buffer)
          (delete-overlay lispm-mail--highlight-overlay))))))

(defun lispm-mail-list-title ()
  "Return the title of the list: the mailbox listed, and its account's name."
  (pcase lispm-mail--place
    (`(outbox) "Outbox")
    (`(,id . ,mailbox)
     (if-let* ((account (lispm-mail-account id)))
         (format "%s — %s" (lispm-mail--mailbox-title id mailbox) (lispm-mail-account-title account))
       "Mail"))
    (_ "Mail")))

(defun lispm-mail-message-title ()
  "Return the title of the message shown: its subject."
  (pcase lispm-mail--shown
    (`(,id ,mailbox ,uid)
     (let ((subject (plist-get (lispm-mail-message id mailbox uid) :subject)))
       (if (string-blank-p (or subject "")) "(no subject)" subject)))
    (_ "No Message")))

(defun lispm-mail-list-status ()
  "Return what the list says of itself, as strings.
Includes unread counts, sync progress, and connection errors."
  (pcase lispm-mail--place
    (`(outbox) (list (format "%d not sent" (length lispm-mail-outbox))))
    (`(,id . ,mailbox)
     (let ((unseen (plist-get (lispm-mail-mailbox id mailbox) :unseen))
           (state (lispm-mail-mailbox-state id mailbox))
           (connection (lispm-mail-worker-state id)))
       (delq nil
             (list (let ((count (length (lispm-mail--listed-messages))))
                     (concat (format "%d %s" count (if (= count 1) "message" "messages"))
                             (if (and unseen (> unseen 0)) (format ", %d unread" unseen) "")))
                   (cond ((eq (car connection) 'offline) (cdr connection))
                         ((eq (car state) 'syncing) "Updating…")
                         ((eq (car state) 'failed) (cdr state)))))))))

(defun lispm-mail-search-label ()
  "Return what the list is searched for, as a label, or nil."
  (and lispm-mail--query (format "Search: %s" lispm-mail--query)))

(defun lispm-mail--status-line ()
  "Return the list's status line.
Shows the mailbox, its account, message and unread counts, active
search query, and connection or sync status."
  (pcase lispm-mail--place
    ('nil "")
    (`(outbox) (concat " " (propertize "Outbox" 'face 'lispm-mail-title)
                       (format "   %d not sent" (length lispm-mail-outbox))))
    (`(,id . ,mailbox)
     (let* ((account (lispm-mail-account id))
            (shown (length tabulated-list-entries))
            (state (lispm-mail-mailbox-state id mailbox))
            (connection (lispm-mail-worker-state id))
            (unseen (plist-get (lispm-mail-mailbox id mailbox) :unseen))
            (going (cond ((eq (car connection) 'offline)
                          (propertize (cdr connection) 'face 'lispm-mail-error))
                         ((eq (car state) 'failed) (propertize (cdr state) 'face 'lispm-mail-error))
                         ((eq (car state) 'syncing) "Updating…")
                         ((eq (car connection) 'connecting) "Connecting…")
                         (t ""))))
       (concat " " (propertize (lispm-mail--mailbox-title id mailbox) 'face 'lispm-mail-title)
               (if account (concat " — " (lispm-mail-account-title account)) "")
               (format "    %d %s" shown (if (= shown 1) "message" "messages"))
               (if (and unseen (> unseen 0)) (format ", %d unread" unseen) "")
               (if lispm-mail--query (format "    Searching for “%s”" lispm-mail--query) "")
               (propertize " " 'display `(space :align-to (- right ,(+ 2 (string-width going)))))
               going)))))

;;;; The message

(defun lispm-mail--draw-message (&optional keep-point)
  "Draw the message shown again; KEEP-POINT keeps where it was read."
  (when-let* ((buffer (get-buffer lispm-mail-message-buffer-name)))
    (with-current-buffer buffer
      (let ((inhibit-read-only t)
            (point (point)))
        (lispm-mail-view-release)
        (erase-buffer)
        (pcase lispm-mail--shown
          ('nil
           (insert "\n\n" (propertize " " 'display '(space :align-to (- center 9)))
                   (propertize "No message chosen" 'face 'lispm-mail-dim)))
          (`(,id ,mailbox ,uid)
           (let ((message (lispm-mail-message id mailbox uid))
                 (file (lispm-mail-message-file id mailbox uid)))
             (if (file-exists-p file)
                 (condition-case err
                     (lispm-mail-view-insert file message)
                   (error (insert "\n" (propertize (format "Could not show the message: %s"
                                                           (error-message-string err))
                                                   'face 'lispm-mail-error))))
               (when message
                 (lispm-mail-view--header message))
               (insert (propertize "Fetching the message…" 'face 'lispm-mail-dim) "\n")
               (lispm-mail-fetch id mailbox uid
                                 (lambda (_file error)
                                   (when (equal lispm-mail--shown (list id mailbox uid))
                                     (if error
                                         (with-current-buffer buffer
                                           (let ((inhibit-read-only t))
                                             (goto-char (point-max))
                                             (insert (propertize (concat "Could not fetch it: " error)
                                                                 'face 'lispm-mail-error))))
                                       (lispm-mail--draw-message))))))))
          (_ nil))
        (goto-char (if keep-point (min point (point-max)) (point-min)))
        (when-let* ((window (get-buffer-window buffer t)))
          (set-window-point window (point))
          (unless keep-point (set-window-start window (point-min))))))))

(defvar lispm-mail--read-timer nil
  "The timer marking the message shown read.")

(defun lispm-mail--show (id mailbox uid &optional unread)
  "Show message UID of MAILBOX of account ID; UNREAD leaves it unread."
  (unless (equal lispm-mail--shown (list id mailbox uid))
    (setq lispm-mail--shown (and uid (list id mailbox uid)))
    (let ((message-window (lispm-mail--pane 'message)))
      (when (and message-window
                 (not (eq (window-buffer message-window) (get-buffer lispm-mail-message-buffer-name)))
                 (not (with-current-buffer (window-buffer message-window)
                        (derived-mode-p 'lispm-mail-compose-mode))))
        (set-window-buffer message-window (lispm-mail--message-buffer))))
    (lispm-mail--draw-message)
    (when lispm-mail--read-timer
      (cancel-timer lispm-mail--read-timer)
      (setq lispm-mail--read-timer nil))
    (when-let* ((message (and uid (not unread) (lispm-mail-message id mailbox uid)))
                ((not (lispm-mail-seen-p message)))
                ((numberp lispm-mail-mark-read)))
      (if (<= lispm-mail-mark-read 0)
          (lispm-mail-set-flag id mailbox (list uid) "\\Seen" t)
        (setq lispm-mail--read-timer
              (run-at-time lispm-mail-mark-read nil
                           (lambda ()
                             (when (equal lispm-mail--shown (list id mailbox uid))
                               (lispm-mail-set-flag id mailbox (list uid) "\\Seen" t)))))))))

(defvar lispm-mail--show-timer nil
  "The timer showing the message chosen, a moment after it is.")

(defun lispm-mail--follow ()
  "Show the message at point, a moment after, unless another is chosen.
This is in `post-command-hook' of the list."
  (lispm-mail--highlight)
  (let ((uid (get-text-property (point) 'lispm-mail-uid)))
    (when (and uid (consp lispm-mail--place) (stringp (cdr lispm-mail--place))
               (not (equal (nth 2 lispm-mail--shown) uid)))
      (when lispm-mail--show-timer (cancel-timer lispm-mail--show-timer))
      (let ((place lispm-mail--place))
        (setq lispm-mail--show-timer
              (run-with-idle-timer 0.05 nil
                                   (lambda ()
                                     (setq lispm-mail--show-timer nil)
                                     (when (equal place lispm-mail--place)
                                       (lispm-mail--show (car place) (cdr place) uid)))))))))

;;;; Drawing again

(defvar lispm-mail--redraw-timer nil
  "The timer drawing again what changed, a moment after.")

(defvar lispm-mail--redraw-list nil
  "Non-nil when the list is to be drawn again.")

(defun lispm-mail--redraw ()
  "Draw again what changed."
  (setq lispm-mail--redraw-timer nil)
  (lispm-mail--draw-mailboxes)
  (when lispm-mail--redraw-list
    (setq lispm-mail--redraw-list nil)
    (lispm-mail--draw-list))
  (force-mode-line-update t))

(defun lispm-mail--redraw-changed (id mailbox)
  "Draw again, a moment after, what of account ID's MAILBOX changed.
This is one of `lispm-mail-changed-functions'."
  (when (or (null id) (null mailbox)
            (equal (cons id mailbox) lispm-mail--place)
            (equal lispm-mail--place '(outbox)))
    (setq lispm-mail--redraw-list t))
  (unless lispm-mail--redraw-timer
    (setq lispm-mail--redraw-timer (run-at-time 0.05 nil #'lispm-mail--redraw))))

(defun lispm-mail--watched ()
  "Return the mailbox listed, checked with the Inboxes.
This is one of `lispm-mail-watched-functions'."
  (and (consp lispm-mail--place) (stringp (cdr lispm-mail--place))
       (list lispm-mail--place)))

(provide 'lispm-mail-ui)
;;; lispm-mail-ui.el ends here
