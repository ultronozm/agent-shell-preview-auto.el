;;; agent-shell-preview-auto.el --- Live AUCTeX previews in agent-shell prompts -*- lexical-binding: t -*-

;; Copyright (C) 2026  Paul D. Nelson

;; Author: Paul D. Nelson <ultrono@gmail.com>
;; Version: 0.1.0
;; Package-Requires: ((emacs "29.3") (agent-shell "0.57.3") (preview-auto "0.5.0"))
;; Keywords: tools, tex
;; URL: https://github.com/ultronozm/agent-shell-preview-auto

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

;; This package connects `agent-shell' prompt buffers to
;; `preview-auto'.  It previews only the live, editable prompt body.
;; Once a prompt is submitted, the AUCTeX preview overlays are cleared
;; so transcript rendering can be handled by another renderer, such as
;; `agent-shell-math-renderer'.
;;
;; Prompt detection currently uses agent-shell's private
;; `agent-shell--live-input-prompt-p' predicate.  This package requires
;; agent-shell 0.57.3 or newer, where that helper is present.

;;; Code:

(require 'comint)
(require 'preview-auto)

(defvar TeX-master)
(defvar preview-protect-point)

(declare-function agent-shell-subscribe-to "agent-shell" t)
(declare-function agent-shell-unsubscribe "agent-shell" t)
(declare-function agent-shell--live-input-prompt-p "agent-shell"
                  (prompt))
(declare-function preview-clearout "preview"
                  (&optional start end timestamp exception))

(defgroup agent-shell-preview-auto nil
  "Live `preview-auto' previews for editable `agent-shell' prompts."
  :group 'agent-shell
  :prefix "agent-shell-preview-auto-")

(defcustom agent-shell-preview-auto-TeX-master nil
  "Value used for buffer-local `TeX-master' in agent-shell buffers.
When nil, leave `TeX-master' alone.  When a string, set
`TeX-master' to that file name before enabling `preview-automatic-mode'.
When a function, call it with no arguments in the agent-shell buffer;
the function may set `TeX-master' itself or return a string to use."
  :type '(choice (const :tag "Leave TeX-master unchanged" nil)
                 file
                 function)
  :group 'agent-shell-preview-auto)

(defcustom agent-shell-preview-auto-clear-on-submit t
  "Whether to clear live AUCTeX previews when a prompt is submitted.
This prevents live prompt previews from lingering in transcript text."
  :type 'boolean
  :group 'agent-shell-preview-auto)

(defcustom agent-shell-preview-auto-disable-syntax-propertize t
  "Whether to disable `syntax-propertize-function' in prompt buffers.
This avoids AUCTeX/font-latex syntax-propertization complaints under
the temporary narrowing used by preview machinery.  The old local value
is restored when `agent-shell-preview-auto-mode' is disabled."
  :type 'boolean
  :group 'agent-shell-preview-auto)

(defcustom agent-shell-preview-auto-enable-preview-auto t
  "Whether `agent-shell-preview-auto-mode' should enable `preview-automatic-mode'."
  :type 'boolean
  :group 'agent-shell-preview-auto)

(defcustom agent-shell-preview-auto-prompt-bounds-function
  #'agent-shell-preview-auto-live-input-bounds
  "Function returning the live prompt bounds to preview.
The function is called with no arguments in an `agent-shell-mode' buffer.
It should return nil or a cons cell (BEG . END)."
  :type 'function
  :group 'agent-shell-preview-auto)

(defvar-local agent-shell-preview-auto--input-subscription nil)
(defvar-local agent-shell-preview-auto--enabled-preview-auto nil)
(defvar-local agent-shell-preview-auto--saved-preview-auto-bounds-function nil)
(defvar-local agent-shell-preview-auto--had-preview-auto-bounds-function nil)
(defvar-local agent-shell-preview-auto--saved-syntax-propertize-function nil)
(defvar-local agent-shell-preview-auto--had-syntax-propertize-function nil)
(defvar-local agent-shell-preview-auto--saved-preview-protect-point nil)
(defvar-local agent-shell-preview-auto--had-preview-protect-point nil)
(defvar-local agent-shell-preview-auto--saved-TeX-master nil)
(defvar-local agent-shell-preview-auto--had-TeX-master nil)
(defvar-local agent-shell-preview-auto--saved-region-function nil)
(defvar-local agent-shell-preview-auto--had-region-function nil)
(defvar-local agent-shell-preview-auto--saved-preview-function nil)
(defvar-local agent-shell-preview-auto--had-preview-function nil)
(defvar-local agent-shell-preview-auto--applied nil)
(defvar agent-shell-preview-auto-mode)

;;;###autoload
(defun agent-shell-preview-auto-live-input-bounds ()
  "Return the editable agent-shell prompt body bounds, or nil.

Return nil unless point is inside the live prompt.  This keeps automatic
previewing focused on the prompt currently being edited."
  (when (and (derived-mode-p 'agent-shell-mode)
             (boundp 'comint-last-prompt)
             (consp comint-last-prompt)
             (markerp (cdr comint-last-prompt))
             (agent-shell--live-input-prompt-p comint-last-prompt))
    (let ((beg (marker-position (cdr comint-last-prompt)))
          (end (point-max)))
      (when (and (< beg end)
                 (<= beg (point))
                 (<= (point) end))
        (cons beg end)))))

(defun agent-shell-preview-auto--bounds ()
  "Return bounds where `preview-auto' may preview in the current buffer."
  (when agent-shell-preview-auto-prompt-bounds-function
    (funcall agent-shell-preview-auto-prompt-bounds-function)))

(defun agent-shell-preview-auto--save-local (symbol saved-symbol had-symbol)
  "Save SYMBOL's local state in SAVED-SYMBOL and HAD-SYMBOL."
  (set had-symbol (local-variable-p symbol))
  (set saved-symbol (and (local-variable-p symbol)
                         (symbol-value symbol))))

(defun agent-shell-preview-auto--restore-local (symbol saved-symbol had-symbol)
  "Restore SYMBOL's local state from SAVED-SYMBOL and HAD-SYMBOL."
  (if (symbol-value had-symbol)
      (set (make-local-variable symbol) (symbol-value saved-symbol))
    (kill-local-variable symbol)))

(defun agent-shell-preview-auto--apply-TeX-master ()
  "Apply `agent-shell-preview-auto-TeX-master' in the current buffer."
  (pcase agent-shell-preview-auto-TeX-master
    ('nil nil)
    ((pred stringp)
     (setq-local TeX-master agent-shell-preview-auto-TeX-master))
    ((pred functionp)
     (let ((value (funcall agent-shell-preview-auto-TeX-master)))
       (when (stringp value)
         (setq-local TeX-master value))))
    (_
     (user-error "Invalid agent-shell-preview-auto-TeX-master: %S"
                 agent-shell-preview-auto-TeX-master))))

(defun agent-shell-preview-auto--TeX-master-ready-p ()
  "Return non-nil when `TeX-master' names an existing file."
  (and (boundp 'TeX-master)
       (stringp TeX-master)
       (file-exists-p TeX-master)))

(defun agent-shell-preview-auto--maybe-enable-preview-auto ()
  "Enable `preview-automatic-mode' once a usable `TeX-master' is available."
  (cond
   ((bound-and-true-p preview-automatic-mode)
    (remove-hook 'post-command-hook
                 #'agent-shell-preview-auto--maybe-enable-preview-auto
                 t))
   ((and agent-shell-preview-auto-mode
         agent-shell-preview-auto-enable-preview-auto)
    (when (agent-shell-preview-auto--TeX-master-ready-p)
      (when (bound-and-true-p preview-auto-mode)
        (preview-auto-mode -1))
      (preview-auto-prepare-buffer)
      (preview-automatic-mode 1)
      (setq agent-shell-preview-auto--enabled-preview-auto t)
      (remove-hook 'post-command-hook
                   #'agent-shell-preview-auto--maybe-enable-preview-auto
                   t)))))

(defun agent-shell-preview-auto--clear-submitted-prompt (_event)
  "Remove live preview overlays from the just-submitted prompt."
  (when (and agent-shell-preview-auto-clear-on-submit
             (bound-and-true-p preview-automatic-mode))
    (let ((beg (and (boundp 'comint-last-input-start)
                    (markerp comint-last-input-start)
                    (copy-marker comint-last-input-start)))
          (end (and (boundp 'comint-last-input-end)
                    (markerp comint-last-input-end)
                    (copy-marker comint-last-input-end)))
          (buffer (current-buffer)))
      (when (and beg end
                 (marker-position beg)
                 (marker-position end)
                 (< (marker-position beg) (marker-position end)))
        ;; Defer until agent-shell has finished its submit path.  Output is
        ;; inserted after the input region, so marker bounds remain stable.
        (run-at-time
         0 nil
         (lambda (buf start-marker end-marker)
           (unwind-protect
               (when (buffer-live-p buf)
                 (with-current-buffer buf
                   (let ((start (marker-position start-marker))
                         (finish (marker-position end-marker)))
                     (when (and start finish (< start finish))
                       (preview-clearout start finish)))))
             (set-marker start-marker nil)
             (set-marker end-marker nil)))
         buffer beg end)))))

(defun agent-shell-preview-auto--subscribe ()
  "Subscribe current buffer to prompt submission events."
  (when (null agent-shell-preview-auto--input-subscription)
    (setq-local agent-shell-preview-auto--input-subscription
                (agent-shell-subscribe-to
                 :shell-buffer (current-buffer)
                 :event 'input-submitted
                 :on-event #'agent-shell-preview-auto--clear-submitted-prompt))))

(defun agent-shell-preview-auto--unsubscribe ()
  "Remove current buffer's prompt submission subscription."
  (when agent-shell-preview-auto--input-subscription
    (ignore-errors
      (agent-shell-unsubscribe
       :subscription agent-shell-preview-auto--input-subscription))
    (setq agent-shell-preview-auto--input-subscription nil)))

(defun agent-shell-preview-auto--cleanup-buffer ()
  "Disable `agent-shell-preview-auto-mode' before killing the buffer."
  (when agent-shell-preview-auto-mode
    (agent-shell-preview-auto-mode -1)))

;;;###autoload
(define-minor-mode agent-shell-preview-auto-mode
  "Preview TeX snippets only in the live editable agent-shell prompt."
  :lighter " PrvPrompt"
  :group 'agent-shell-preview-auto
  (if agent-shell-preview-auto-mode
      (progn
        (unless (derived-mode-p 'agent-shell-mode)
          (setq agent-shell-preview-auto-mode nil)
          (user-error "Not in an agent-shell buffer"))
        (unless agent-shell-preview-auto--applied
          (agent-shell-preview-auto--save-local
           'preview-automatic-region-function
           'agent-shell-preview-auto--saved-region-function
           'agent-shell-preview-auto--had-region-function)
          (agent-shell-preview-auto--save-local
           'preview-automatic-preview-function
           'agent-shell-preview-auto--saved-preview-function
           'agent-shell-preview-auto--had-preview-function)
          (agent-shell-preview-auto--save-local
           'preview-auto-bounds-function
           'agent-shell-preview-auto--saved-preview-auto-bounds-function
           'agent-shell-preview-auto--had-preview-auto-bounds-function)
          (agent-shell-preview-auto--save-local
           'syntax-propertize-function
           'agent-shell-preview-auto--saved-syntax-propertize-function
           'agent-shell-preview-auto--had-syntax-propertize-function)
          (agent-shell-preview-auto--save-local
           'preview-protect-point
           'agent-shell-preview-auto--saved-preview-protect-point
           'agent-shell-preview-auto--had-preview-protect-point)
          (agent-shell-preview-auto--save-local
           'TeX-master
           'agent-shell-preview-auto--saved-TeX-master
           'agent-shell-preview-auto--had-TeX-master)
          (agent-shell-preview-auto--apply-TeX-master)
          (setq-local preview-automatic-region-function #'preview-auto-region
                      preview-automatic-preview-function #'preview-auto-preview-region)
          (setq-local preview-auto-bounds-function
                      #'agent-shell-preview-auto--bounds)
          (when agent-shell-preview-auto-disable-syntax-propertize
            (setq-local syntax-propertize-function nil))
          ;; Some AUCTeX versions mark this obsolete, but live previewing
          ;; still benefits from keeping the point-visible behavior enabled.
          (with-suppressed-warnings ((obsolete preview-protect-point))
            (setq-local preview-protect-point t))
          (setq agent-shell-preview-auto--applied t))
        (agent-shell-preview-auto--maybe-enable-preview-auto)
        (when (and agent-shell-preview-auto-enable-preview-auto
                   (not (bound-and-true-p preview-automatic-mode)))
          (add-hook 'post-command-hook
                    #'agent-shell-preview-auto--maybe-enable-preview-auto
                    nil t))
        (agent-shell-preview-auto--subscribe)
        (add-hook 'kill-buffer-hook
                  #'agent-shell-preview-auto--cleanup-buffer nil t))
    (remove-hook 'kill-buffer-hook
                 #'agent-shell-preview-auto--cleanup-buffer t)
    (agent-shell-preview-auto--unsubscribe)
    (when (and agent-shell-preview-auto--enabled-preview-auto
               (bound-and-true-p preview-automatic-mode))
      (preview-automatic-mode -1))
    (setq agent-shell-preview-auto--enabled-preview-auto nil)
    (remove-hook 'post-command-hook
                 #'agent-shell-preview-auto--maybe-enable-preview-auto
                 t)
    (when agent-shell-preview-auto--applied
      (agent-shell-preview-auto--restore-local
       'preview-automatic-region-function
       'agent-shell-preview-auto--saved-region-function
       'agent-shell-preview-auto--had-region-function)
      (agent-shell-preview-auto--restore-local
       'preview-automatic-preview-function
       'agent-shell-preview-auto--saved-preview-function
       'agent-shell-preview-auto--had-preview-function)
      (agent-shell-preview-auto--restore-local
       'preview-auto-bounds-function
       'agent-shell-preview-auto--saved-preview-auto-bounds-function
       'agent-shell-preview-auto--had-preview-auto-bounds-function)
      (agent-shell-preview-auto--restore-local
       'syntax-propertize-function
       'agent-shell-preview-auto--saved-syntax-propertize-function
       'agent-shell-preview-auto--had-syntax-propertize-function)
      (agent-shell-preview-auto--restore-local
       'preview-protect-point
       'agent-shell-preview-auto--saved-preview-protect-point
       'agent-shell-preview-auto--had-preview-protect-point)
      (agent-shell-preview-auto--restore-local
       'TeX-master
       'agent-shell-preview-auto--saved-TeX-master
       'agent-shell-preview-auto--had-TeX-master)
      (setq agent-shell-preview-auto--applied nil))))

(defun agent-shell-preview-auto--maybe-enable ()
  "Enable `agent-shell-preview-auto-mode' in agent-shell buffers."
  (when (derived-mode-p 'agent-shell-mode)
    (agent-shell-preview-auto-mode 1)))

;;;###autoload
(define-globalized-minor-mode global-agent-shell-preview-auto-mode
  agent-shell-preview-auto-mode
  agent-shell-preview-auto--maybe-enable
  :group 'agent-shell-preview-auto)

(provide 'agent-shell-preview-auto)

;;; agent-shell-preview-auto.el ends here
