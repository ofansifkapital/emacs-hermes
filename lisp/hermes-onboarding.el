;;; hermes-onboarding.el --- Profile scoping for Hermes REST requests  -*- lexical-binding: t; -*-

;; Copyright (C) 2026  Thanos Apollo

;; Author: Thanos Apollo <public@thanosapollo.org>
;; Maintainer: ofansifkapital <ofansifkapital@users.noreply.github.com>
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

;; Name the profile a REST request is scoped to: the query for an explicit
;; profile and the profile owned by the current chat buffer.  Provider setup
;; is not done from Emacs; it belongs to the `hermes setup' and `hermes auth'
;; commands.

;;; Code:

(require 'hermes-transport)

(defvar hermes-chat--profile)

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
