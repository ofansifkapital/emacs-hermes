;;; hermes-onboarding.el --- Provider onboarding for Hermes  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Thanos Apollo

;; Author: Thanos Apollo <public@thanosapollo.org>
;; Maintainer: Yurii Tovarnov <jurystepanovich@gmail.com>
;; Assisted-by: Hermes:MoA
;; Keywords: tools, convenience

;; This program is free software; you can redistribute it and/or modify
;; it under the terms of the GNU General Public License as published by
;; the Free Software Foundation, either version 3 of the License, or
;; (at your option) any later version.

;; This program is distributed in the hope that it will be useful,
;; but WITHOUT ANY WARRANTY; without even the implied warranty of
;; MERCHANTABILITY or FITNESS FOR A PARTICULAR PURPOSE.  See the
;; GNU General Public License for more details.

;; You should have received a copy of the GNU General Public License
;; along with this program.  If not, see <https://www.gnu.org/licenses/>.

;;; Commentary:

;; Connect an API-key provider to Hermes from Emacs: the dashboard's
;; onboarding card runs `hermes-onboarding-connect-provider', which saves the
;; key through `model.save_key'.  Provider setup otherwise belongs to the
;; `hermes setup' and `hermes auth' commands.
;;
;; Provider membership and authentication policy remain backend-owned.  This
;; file also names the profile a REST request is scoped to.

;;; Code:

(require 'hermes-buffer)
(require 'cl-lib)
(require 'seq)
(require 'hermes-promise)
(require 'hermes-transport)
(require 'hermes-dashboard-transport)
(require 'hermes-dashboard-rpc)
(require 'hermes-browser)

(defvar hermes-chat--profile)

(defvar hermes-onboarding-auth-changed-function #'ignore
  "Function called after provider authentication changes successfully.")

(defun hermes-onboarding-set-auth-changed-function (function)
  "Set FUNCTION to run after a provider authentication change."
  (setq hermes-onboarding-auth-changed-function function))

(defun hermes-onboarding--auth-changed ()
  "Invalidate provider data and report a successful authentication change."
  (hermes-dashboard-transport-invalidate-model-options)
  (funcall hermes-onboarding-auth-changed-function))

;;; Pure provider model

(defun hermes-onboarding--unauthed-p (provider)
  "Return non-nil when PROVIDER is not yet authenticated."
  (not (eq (hermes-transport--get provider 'authenticated) t)))

(defun hermes-onboarding--unauthed-providers (result)
  "Return unauthenticated API-key providers in `model.options' RESULT."
  (seq-filter (lambda (provider)
                (and (hermes-onboarding--unauthed-p provider)
                     (equal (hermes-transport--display-field
                             provider 'auth_type)
                            "api_key")))
              (hermes-transport--get result 'providers)))

(defun hermes-onboarding--provider-name (provider)
  "Return PROVIDER's display name, falling back to its slug."
  (or (hermes-transport--scalar-string (hermes-transport--get provider 'name))
      (hermes-transport--scalar-string (hermes-transport--get provider 'slug))
      "provider"))

;;; User interaction

(defun hermes-onboarding--choose-provider (result)
  "Return an API-key provider chosen with completion from RESULT.
The candidate is the provider name; an `:annotation-function' tags each API.
Signal a `user-error' when none are connectable."
  (let ((providers (hermes-onboarding--unauthed-providers result)))
    (unless providers
      (user-error "No API-key providers to connect"))
    (let* ((candidates (mapcar (lambda (p)
                                 (cons (hermes-onboarding--provider-name p) p))
                               providers))
           (completion-extra-properties
            (list :annotation-function
                  (lambda (_name)
                    (concat "  " (propertize
                                  "API" 'face 'completions-annotations)))))
           (choice (completing-read "Connect provider: " candidates nil t)))
      (or (cdr (assoc choice candidates))
          (user-error "No provider selected")))))

(defun hermes-onboarding--read-key (provider)
  "Read an API key for PROVIDER with `read-passwd'; signal when empty.
The key is never echoed and never stored in this module."
  (let ((key (read-passwd
              (format "%s API key: " (hermes-onboarding--provider-name provider)))))
    (if (string-empty-p key)
        (user-error "No API key entered")
      key)))

;;; Command

;;;###autoload
(defun hermes-onboarding-connect-provider ()
  "Connect an API-key provider to Hermes by pasting its key.
List the dashboard's unauthenticated API-key providers, read a key for the
chosen one, and save it through `model.save_key'.  A failed save is reported
with the dashboard's own message."
  (interactive)
  (hermes-browser--next-request-generation)
  (let ((current-p (hermes-browser--dispatch-guard nil))
        (buffer (current-buffer)))
    (hermes-browser--run-owned
     (lambda (client active)
       (let ((token hermes-dashboard-transport-request-owner))
         (hermes--promise-then
          (hermes-dashboard-transport-call-fn
           #'hermes-dashboard-transport-model-options-cached client)
          (lambda (result)
            (when (funcall active)
              (with-current-buffer buffer
                (when-let* ((provider (hermes-onboarding--choose-provider result))
                            ((funcall active))
                            (key (hermes-onboarding--read-key provider))
                            ((funcall active)))
                  (let ((hermes-dashboard-transport-dispatch-guard active)
                        (hermes-dashboard-transport-request-owner token))
                    (hermes-dashboard-transport-call-fn
                     #'hermes-dashboard-transport-model-save-key client
                     (hermes-transport--scalar-string
                      (hermes-transport--get provider 'slug))
                     key)))))))))
     current-p
     (lambda (result)
       (hermes-onboarding--auth-changed)
       (when (funcall current-p)
         (message "Connected Hermes provider %s"
                  (hermes-onboarding--provider-name
                   (hermes-transport--get result 'provider)))))
     (lambda (reason) (message "Hermes: %s" reason)))))

(defun hermes-onboarding--profile-query (profile)
  "Return a REST query for PROFILE, or nil for the default profile."
  (when-let* ((profile (hermes-transport--non-blank-string profile)))
    `((profile . ,profile))))

(defun hermes-onboarding--current-profile ()
  "Return the profile owned by the current Hermes chat buffer, if any."
  (and (derived-mode-p 'hermes-chat-mode)
       (boundp 'hermes-chat--profile)
       hermes-chat--profile))

(provide 'hermes-onboarding)
;;; hermes-onboarding.el ends here
