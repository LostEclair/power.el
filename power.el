;;; power.el --- Power menu for emacs -*- lexical-binding: t; -*-

;; Copyright (C) 2026 LostEclair
;; Author: LostEclair
;; Version: 0.1.0
;; Package-Requires: ((emacs "27.1"))
;; Keywords: power, hardware, profiles
;; URL: https://github.com/LostEclair/power.el


;; This file is NOT part of GNU Emacs.
 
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


;;; Code:

(require 'seq)
(require 'battery)

;;; some random bs
(defgroup power nil
  "Power profile management."
  :group 'emacs)

(defgroup power-powerprofilesctl nil
  "powerprofilesctl backend settings."
  :group 'power)

(defcustom power-powerprofilesctl-plan-listing-match-expr "^[[:space:]]*\\*?[[:space:]]*\\([a-z-]+\\):$"
  "Regular expression, which is used to extract power plans from powerprofilesctl."
  :type 'string
  :group 'power-powerprofilesctl)

(defconst power--backends '("powerprofilesctl")
  "List of supported backends")


;;; powerprofilesctl
(defun power--powerprofilesctl-get-current-plan ()
  (with-temp-buffer
    (condition-case nil
        (when (zerop (call-process "powerprofilesctl" nil t nil "get"))
          (string-trim (buffer-string)))
      (file-missing nil))))

(defun power--powerprofilesctl-get-possible-plans ()
  (with-temp-buffer
    (condition-case nil
        (when (zerop (call-process "powerprofilesctl" nil t nil "list"))
          (let* ((output (buffer-string))
                 (lines (split-string output "\n")))
            (delq nil
                  (mapcar (lambda (line)
                            (when (string-match power-powerprofilesctl-plan-listing-match-expr
                                                line)
                              (match-string 1 line)))
                          lines))))
      (file-missing nil))))

(defun power--powerprofilesctl-set-plan (plan)
  (zerop (shell-command (format "powerprofilesctl set %s" plan))))

(defun power--call-backend (for &rest args)
  "Find suitable backend and call it.
FOR is symbol naming backend function suffix.
ARGS are passed to backend function."
  (let ((backend (car (seq-filter (lambda (backend)
                                    (executable-find backend))
                                  power--backends))))
    (if backend
        (apply (intern (format "power--%s-%s" backend (symbol-name for)))
               args)
      (display-warning 'power "I guess don't have a backend for your system. Sorry... :(")
      nil)))
                       

;;; proxys
(defun power--get-current-plan ()
  "Proxy for getting current power plan."
  (power--call-backend 'get-current-plan))

(defun power--get-possible-plans ()
  "Proxy for getting all possible power plans."
  (power--call-backend 'get-possible-plans))

(defun power--set-plan (plan)
  "Proxy for setting PLAN as power plan."
  (power--call-backend 'set-plan plan))


(defun power--decide-face-from-name (plan)
  (let ((plan-lower (downcase plan)))
    (cond
     ((string-match-p "performance\\|high\\|high.*" plan-lower) 'error)
     ((string-match-p "balanced\\|normal\\|default" plan-lower) 'warning)
     ((string-match-p "power.sav.*\\|powersav.*\\|low\\|eco" plan-lower) 'success)
     (t 'bold))))

;;; ui
;;;###autoload
(defun power-set-plan ()
  "Set a power plan."
  (interactive)
  (let ((current (power--get-current-plan))
        (plans (power--get-possible-plans)))
    (if (and current plans)
        (let ((choice (completing-read (format "Select power plan (current: %s): " current)
                                       plans
                                       nil
                                       t)))
          (if (string-equal current choice)
              (message
               (propertize "...But nothing has changed..." 'face 'shadow))
            (and (power--set-plan choice)
                 (message "Well.. Now it's %s" (propertize choice 'face (power--decide-face-from-name choice))))))
      (message "I cannot do that... Sorry"))))

;;;###autoload
(defun power ()
  "Show current power plan."
  (interactive)
  (let ((plan (power--get-current-plan)))
    (if plan
        (message
         (substitute-command-keys
          (format "This system is running with %s as a power plan. \\[power-set-plan] if you want that to change..."
                  (propertize plan 'face (power--decide-face-from-name plan)))))
      (message "IDK!"))))

(provide 'power)

;;; power.el ends here
