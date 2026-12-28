;;; lispm-mail-worker-transport.el --- OAuth, HTTPS API and SMTP transport for LispM Mail's worker  -*- lexical-binding: t; -*-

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

;; Transport and authentication helpers for LispM Mail's background worker
;; (`lispm-mail-worker.el'): IPC answer printing, OAuth 2.0 access token
;; exchange and refresh, SASL XOAUTH2 encoding, HTTPS provider API sending
;; and checking, and SMTP sending and connectivity checks.

;;; Code:

(require 'cl-lib)
(require 'seq)
(require 'subr-x)
(require 'smtpmail)
(require 'url)
(require 'url-http)
(require 'url-util)

(defconst lispm-mail-worker-tag "\e[lispm-mail] "
  "What begins each answer of a background Emacs, on a line of its own.")

(defvar lispm-mail-worker--token nil
  "The access token got last: (TOKEN EXPIRES REFRESH-TOKEN).
EXPIRES is a `float-time', and REFRESH-TOKEN is the one to get the next with.")

;;;; Saying

(defun lispm-mail-worker-print (form)
  "Return FORM printed on one line of ASCII, to be read back."
  (let ((print-length nil)
        (print-level nil)
        (print-circle nil)
        (print-escape-newlines t)
        (print-escape-control-characters t)
        (print-escape-nonascii t)
        (print-escape-multibyte t))
    (prin1-to-string form)))

(defun lispm-mail-worker--say (form)
  "Say FORM, an answer, on standard output."
  ;; Unlike `princ', which batch Emacs keeps until it exits, this
  ;; reaches the Emacs asking at once.
  (send-string-to-terminal (concat "\n" lispm-mail-worker-tag (lispm-mail-worker-print form) "\n")))

;;;; Signing in with a token

(defun lispm-mail-worker-xoauth2 (user token)
  "Return what SASL XOAUTH2 says to log USER in with TOKEN, base64-encoded."
  (base64-encode-string
   (encode-coding-string (concat "user=" user "\1auth=Bearer " token "\1\1") 'utf-8)
   t))

(defun lispm-mail-worker--token-error (answer)
  "Return what ANSWER, a token endpoint's refusal, says, in words."
  (let ((code (alist-get 'error answer))
        (text (alist-get 'error_description answer)))
    (cond
     ((member code '("invalid_grant" "interaction_required" "consent_required"))
      "The account is no longer signed in: sign in again in its settings")
     ((stringp text)
      ;; Microsoft follows what it says with its trace and correlation IDs.
      (string-trim (car (split-string text "\\(\r?\n\\| Trace ID:\\)"))))
     (t (format "The sign-in failed: %s" code)))))

(defun lispm-mail-worker-token-answer (buffer)
  "Return what BUFFER, a token endpoint's HTTP response, gives.
Returns a plist (:access-token :refresh-token :expires-in).  Signal an
error saying why when it refuses."
  (with-current-buffer buffer
    (goto-char (point-min))
    (let ((answer (and (re-search-forward "\r?\n\r?\n" nil t)
                       (condition-case nil
                           (json-parse-string
                            (decode-coding-string (buffer-substring-no-properties (point) (point-max))
                                                  'utf-8)
                            :object-type 'alist :null-object nil)
                         ((json-error coding-system-error) nil)))))
      (cond
       ((stringp (alist-get 'access_token answer))
        (list :access-token (alist-get 'access_token answer)
              :refresh-token (alist-get 'refresh_token answer)
              :expires-in (let ((expires (alist-get 'expires_in answer)))
                            (if (stringp expires) (string-to-number expires) (or expires 3600)))))
       ((alist-get 'error answer)
        (error "%s" (lispm-mail-worker--token-error answer)))
       (t (error "The sign-in server did not answer"))))))

(defun lispm-mail-worker-token-request (fields)
  "Return FIELDS, ((NAME VALUE) ...), as a token request's body.
Omits entries whose VALUE is nil."
  (url-build-query-string (seq-filter #'cadr fields)))

(defun lispm-mail-worker-access-token (oauth)
  "Return an access token for OAUTH, a server's :oauth.
Uses the token given, or one fetched with its refresh token and cached
until it expires."
  (or (plist-get oauth :access-token)
      (pcase-let ((`(,token ,expires) lispm-mail-worker--token))
        (and token (< (float-time) (- expires 60)) token))
      (let* ((refresh (or (nth 2 lispm-mail-worker--token) (plist-get oauth :refresh-token)))
             (url-request-method "POST")
             (url-request-extra-headers '(("Content-Type" . "application/x-www-form-urlencoded")))
             (url-request-data (lispm-mail-worker-token-request
                                `(("client_id" ,(plist-get oauth :client-id))
                                  ("client_secret" ,(plist-get oauth :client-secret))
                                  ("grant_type" "refresh_token")
                                  ("refresh_token" ,refresh)
                                  ("scope" ,(plist-get oauth :scope)))))
             (buffer (progn
                       (unless (and refresh (plist-get oauth :client-id))
                         (error "The account is not signed in: sign in in its settings"))
                       (url-retrieve-synchronously (plist-get oauth :token-url) t t 60))))
        (unless buffer
          (error "The sign-in server did not answer"))
        (let ((answer (unwind-protect (lispm-mail-worker-token-answer buffer)
                        (kill-buffer buffer))))
          (let ((newer (or (plist-get answer :refresh-token) refresh)))
            (setq lispm-mail-worker--token (list (plist-get answer :access-token)
                                                 (+ (float-time) (plist-get answer :expires-in))
                                                 newer))
            (unless (equal newer refresh)
              (lispm-mail-worker--say (list nil 'refresh-token newer))))
          (plist-get answer :access-token)))))

;;;; Sending via SMTP and provider HTTPS API

(defun lispm-mail-worker--smtp-type (security)
  "Return smtpmail's stream type for SECURITY."
  (pcase security
    ('tls 'ssl)
    ('starttls 'starttls)
    (_ 'plain)))

(defun lispm-mail-worker--send-smtp (smtp file separator)
  "Send the message of FILE, its headers ended by SEPARATOR, through SMTP."
  (let* ((user (plist-get smtp :user))
         (oauth (plist-get smtp :oauth))
         ;; Signing in, the access token is given as the password.
         (password (if oauth (lispm-mail-worker-access-token oauth) (plist-get smtp :password))))
    (with-temp-buffer
      (let ((coding-system-for-read 'raw-text))
        (insert-file-contents file))
      (let ((mail-header-separator separator)
            (smtpmail-smtp-server (plist-get smtp :host))
            (smtpmail-smtp-service (plist-get smtp :port))
            (smtpmail-stream-type (lispm-mail-worker--smtp-type (plist-get smtp :security)))
            (smtpmail-smtp-user user)
            (smtpmail-queue-mail nil)
            (smtpmail-debug-info nil)
            (smtpmail-warn-about-unknown-extensions nil)
            (smtpmail-auth-supported (if oauth '(xoauth2) smtpmail-auth-supported)))
        ;; smtpmail asks auth-source for the password, which is given
        ;; here; it logs in when the server offers to.
        (cl-letf (((symbol-function 'auth-source-search)
                   (lambda (&rest _)
                     (and user password
                          (list (list :host smtpmail-smtp-server :port smtpmail-smtp-service
                                      :user user :secret password))))))
          (smtpmail-send-it))))))

(defun lispm-mail-worker-message-bytes (file separator)
  "Return the message of FILE, its headers ended by SEPARATOR, as API bytes.
Replaces the separator with a blank line and normalizes line endings to
CRLF.  Its Bcc stays: the provider sends to it, and takes it out."
  (with-temp-buffer
    (set-buffer-multibyte nil)
    (let ((coding-system-for-read 'binary))
      (insert-file-contents file))
    (goto-char (point-min))
    (when (re-search-forward (concat "^" (regexp-quote separator) "\n") nil t)
      (replace-match "\n" t t))
    (goto-char (point-min))
    (while (search-forward "\n" nil t)
      (unless (eq (char-before (1- (point))) ?\r)
        (replace-match "\r\n" t t)))
    (buffer-string)))

(defun lispm-mail-worker-http-answer (buffer)
  "Return what BUFFER, an HTTP response, says as (STATUS . ANSWER).
STATUS is the numeric code, and ANSWER is its body parsed as a JSON
alist, or nil."
  (with-current-buffer buffer
    (goto-char (point-min))
    (cons (and (looking-at "HTTP/[0-9.]+ \\([0-9]+\\)") (string-to-number (match-string 1)))
          (and (re-search-forward "\r?\n\r?\n" nil t)
               (condition-case nil
                   (json-parse-string
                    (decode-coding-string (buffer-substring-no-properties (point) (point-max)) 'utf-8)
                    :object-type 'alist :null-object nil)
                 ((json-error coding-system-error) nil))))))

(defun lispm-mail-worker--api (oauth url &optional message)
  "Ask the provider's API at URL, signed in with OAUTH.
POST MESSAGE, a message's bytes, or GET without.  Return its ANSWER,
read as JSON, an alist.  An access token refused is got anew, once: it
was taken back before it expired.  Signal an error saying why when the
API refuses."
  (let ((again t)
        answer)
    (while again
      (let* ((url-request-method (if message "POST" "GET"))
             (url-request-extra-headers
              `(("Authorization" . ,(concat "Bearer " (lispm-mail-worker-access-token oauth)))
                ,@(and message '(("Content-Type" . "message/rfc822")))))
             (url-request-data message)
             (buffer (url-retrieve-synchronously url t t 300))
             (said (if buffer
                       (unwind-protect (lispm-mail-worker-http-answer buffer)
                         (kill-buffer buffer))
                     (error "%s did not answer" (url-host (url-generic-parse-url url))))))
        (cond ((and (car said) (<= 200 (car said) 299))
               (setq answer (cdr said) again nil))
              ((and (eql (car said) 401) (eq again t))
               ;; Got anew, once: the one given, or kept, no longer.
               (setq oauth (plist-put (copy-sequence oauth) :access-token nil)
                     lispm-mail-worker--token (and lispm-mail-worker--token
                                                   (list nil 0 (nth 2 lispm-mail-worker--token)))
                     again 'once))
              (t
               (error "%s" (lispm-mail-worker--api-error said))))))
    answer))

(defun lispm-mail-worker--api-error (said)
  "Return what SAID, (STATUS . ANSWER) of a provider's API refusing, says."
  (pcase-let* ((`(,status . ,answer) said)
               (text (alist-get 'message (alist-get 'error answer))))
    (cond ((eql status 401) "The account is no longer signed in: sign in again in its settings")
          ((stringp text) (format "The server refused: %s" text))
          (status (format "The server refused (HTTP %d)" status))
          (t "The server's answer could not be read"))))

(defun lispm-mail-worker--send-https (oauth file separator)
  "Send the message of FILE, its headers ended by SEPARATOR, via OAUTH's API.
Return the message's ID from the provider, or t."
  (or (alist-get 'id (lispm-mail-worker--api oauth (plist-get oauth :send-url)
                                             (lispm-mail-worker-message-bytes file separator)))
      t))

(defun lispm-mail-worker-check-https (server)
  "Ask the API SERVER's :oauth sends through whether it would, signed in.
Return t, or signal an error saying what went wrong."
  (let ((oauth (plist-get server :oauth)))
    (unless oauth
      (error "The account is not signed in: sign in in its settings"))
    (lispm-mail-worker--api oauth (plist-get oauth :send-check-url))
    t))

;;;; Checking an SMTP server

(defun lispm-mail-worker--smtp-reply (process)
  "Wait for the SMTP server's reply on PROCESS as (CODE . TEXT)."
  (with-current-buffer (process-buffer process)
    (let ((deadline (+ (float-time) 30)))
      (while (and (not (save-excursion
                         (goto-char (point-min))
                         (re-search-forward "^[0-9][0-9][0-9] .*\r?\n" nil t)))
                  (process-live-p process)
                  (< (float-time) deadline))
        (accept-process-output process 1))
      (goto-char (point-min))
      (if (re-search-forward "^\\([0-9][0-9][0-9]\\) .*?\r?\n" nil t)
          (prog1 (cons (string-to-number (match-string 1))
                       (string-trim (buffer-substring (point-min) (point))))
            (delete-region (point-min) (point)))
        (error "The server did not answer")))))

(defun lispm-mail-worker--smtp-say (process text)
  "Send TEXT, an SMTP command, on PROCESS and return the reply."
  (with-current-buffer (process-buffer process) (erase-buffer))
  (process-send-string process (concat text "\r\n"))
  (lispm-mail-worker--smtp-reply process))

(defconst lispm-mail-worker-smtp-greeting-timeout 30
  "Seconds an SMTP server checked has to greet and say what it can do.")

(defun lispm-mail-worker--smtp-authenticate (process server capabilities)
  "Authenticate PROCESS to SMTP SERVER given server CAPABILITIES."
  (let* ((user (plist-get server :user))
         (password (plist-get server :password))
         (oauth (plist-get server :oauth))
         (reply
          (cond
           (oauth
            (unless (string-match-p "AUTH.*XOAUTH2" capabilities)
              (error "The server offers no sign-in with a token"))
            (let ((reply (lispm-mail-worker--smtp-say
                          process (concat "AUTH XOAUTH2 "
                                          (lispm-mail-worker-xoauth2
                                           user (lispm-mail-worker-access-token oauth))))))
              ;; Refusing, the server says why in a challenge,
              ;; to be answered empty.
              (if (= (car reply) 334)
                  (lispm-mail-worker--smtp-say process "")
                reply)))
           ((string-match-p "AUTH.*PLAIN" capabilities)
            (lispm-mail-worker--smtp-say
             process (concat "AUTH PLAIN "
                             (base64-encode-string
                              (encode-coding-string (concat "\0" user "\0" password)
                                                    'utf-8)
                              t))))
           ((string-match-p "AUTH.*LOGIN" capabilities)
            (lispm-mail-worker--smtp-say process "AUTH LOGIN")
            (lispm-mail-worker--smtp-say
             process (base64-encode-string (encode-coding-string user 'utf-8) t))
            (lispm-mail-worker--smtp-say
             process (base64-encode-string (encode-coding-string password 'utf-8) t)))
           (t (error "The server offers no way to log in that LispM Mail knows")))))
    (unless (= (car reply) 235)
      (error (if oauth
                 "The server refused the sign-in: %s"
               "The server refused the user name or password: %s")
             (cdr reply)))))

(defun lispm-mail-worker-check-smtp (server)
  "Connect to SERVER, an SMTP server as `send' takes it, and log in.
Return t, or signal an error saying what went wrong."
  (let ((buffer (generate-new-buffer " *lispm-mail smtp*"))
        (security (plist-get server :security))
        (process nil))
    (unwind-protect
        (let* ((result (with-timeout (lispm-mail-worker-smtp-greeting-timeout
                                      (error (concat "%s did not answer at port %s: a firewall"
                                                     " or proxy may be stopping mail from being sent")
                                             (plist-get server :host) (plist-get server :port)))
                         (open-network-stream
                          "lispm-mail-smtp" buffer (plist-get server :host) (plist-get server :port)
                          :type (pcase security ('tls 'tls) ('starttls 'starttls) (_ 'plain))
                          :return-list t
                          :end-of-command "^[0-9][0-9][0-9] .*\r?\n"
                          :success "^2"
                          :capability-command "EHLO lispm\r\n"
                          :starttls-function (lambda (capabilities)
                                               (and (string-match-p "STARTTLS" capabilities)
                                                    "STARTTLS\r\n")))))
               ;; Over TLS, what the server can do was asked as it was
               ;; connected to; in plain text, it is asked now.
               (capabilities (plist-get (cdr result) :capabilities)))
          (setq process (car result))
          (unless (and process (process-live-p process))
            (error "%s" (or (plist-get (cdr result) :error)
                            (format "Cannot reach %s at port %s"
                                    (plist-get server :host) (plist-get server :port)))))
          (unless capabilities
            (setq capabilities (cdr (lispm-mail-worker--smtp-say process "EHLO lispm"))))
          (when-let* ((user (plist-get server :user))
                      ((not (string-empty-p user)))
                      ((or (plist-get server :oauth) (plist-get server :password))))
            (lispm-mail-worker--smtp-authenticate process server capabilities))
          (when (process-live-p process)
            (condition-case nil
                (lispm-mail-worker--smtp-say process "QUIT")
              ((file-error error) nil)))
          t)
      ;; The connection's, even while it was being opened.
      (when-let* ((live (get-buffer-process buffer)))
        (delete-process live))
      (kill-buffer buffer))))

(provide 'lispm-mail-worker-transport)
;;; lispm-mail-worker-transport.el ends here
