;;; as-org-yank.el --- Cross-format kill and yank -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Homepage: https://github.com/agzam/as-org.el
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Kills remember the markup format of the buffer they came from.  With
;; `as-org-yank-mode' on, Markdown pasted into an Org buffer arrives as
;; Org, and Org pasted into a Markdown buffer as Markdown.  The mode works
;; on the kill ring, so `yank', `yank-pop' and Evil's paste commands convert.

;;; Code:

(require 'as-org)

;;;; Internal variables

(defvar as-org-yank-inhibit nil
  "When non-nil, pastes insert the kill unchanged.
Bind it around a paste to opt out of conversion for that paste.")

(defconst as-org-yank--convertible-handlers '(nil evil-yank-line-handler)
  "The `yank-handler' functions whose kills can be converted.
A rectangle kill keeps its lines in its handler, out of the reach of
the conversion.")

(defvar as-org-yank--reading-kill nil
  "Non-nil while `current-kill' runs.
Text `current-kill' pulls in from another program has no buffer of
origin, so the format of the buffer being pasted into says nothing
about it.")

;;;; Kill side

(defun as-org-yank--tag-kill-a (fn &rest args)
  "Call FN with ARGS, and record the current buffer's format on the kill.
`:around' advice for `kill-new', which every kill goes through.  The tag
goes on right after `kill-transform-function', which may reject the kill
or strip its properties, and before `kill-new' looks for a duplicate."
  (if-let* (((not as-org-yank--reading-kill))
            (format (as-org--detect-source-format)))
      (let* ((transform (or kill-transform-function #'identity))
             (kill-transform-function
              (lambda (text)
                (when-let* ((kill (funcall transform text)))
                  ;; No copy: an Evil register holds this same string.
                  (put-text-property 0 (length kill) 'as-org-format format kill)
                  kill))))
        (apply fn args))
    (apply fn args)))

(defun as-org-yank--reading-kill-a (fn &rest args)
  "Call FN with ARGS while `as-org-yank--reading-kill' is t.
`:around' advice for `current-kill', which puts the text it reads from
the system clipboard on the kill ring."
  (let ((as-org-yank--reading-kill t))
    (apply fn args)))

;;;; Paste side

(defun as-org-yank--format-of (text)
  "Return the markup format TEXT was killed from, or nil.
Falls back to the kill ring entry with the same characters, whose
property survives both the clipboard round-trip and Evil, which
strips properties off charwise pastes."
  (or (get-text-property 0 'as-org-format text)
      (seq-some (lambda (kill)
                  (and (equal text kill)
                       (get-text-property 0 'as-org-format kill)))
                kill-ring)))

(defun as-org-yank--convert (text source target)
  "Convert TEXT from SOURCE format to TARGET format.
Restores the line-wise `yank-handler' and the trailing newline the
renderers drop, so a line-wise kill still pastes as whole lines."
  (let ((handler (get-text-property 0 'yank-handler text))
        (converted (as-org-render
                    target
                    (as-org-parse source (substring-no-properties text)))))
    (when handler
      (unless (string-suffix-p "\n" converted)
        (setq converted (concat converted "\n")))
      (put-text-property 0 (length converted) 'yank-handler handler converted))
    converted))

(defun as-org-yank--transform (text)
  "Convert TEXT to the markup format of the buffer receiving it.
Returns TEXT untouched when the formats match, when either end is not
a markup buffer, or when the conversion fails.  Runs from
`yank-transform-functions'."
  (let* ((source (and (stringp text)
                      (not as-org-yank-inhibit)
                      (not (equal current-prefix-arg '(4)))
                      (memq (car-safe (get-text-property 0 'yank-handler text))
                            as-org-yank--convertible-handlers)
                      (as-org-yank--format-of text)))
         (target (and source (as-org--detect-source-format))))
    (if (and target (not (eq source target)))
        (condition-case err
            (as-org-yank--convert text source target)
          (error
           (message "as-org: pasting as-is, conversion failed (%s)"
                    (error-message-string err))
           text))
      text)))

;;;; Evil

(defun as-org-yank--evil-paste-a (fn count &optional register yank-handler)
  "Paste once and unconverted on a bare \\[universal-argument].
Without this, COUNT would carry the prefix into FN and paste four
copies.  REGISTER and YANK-HANDLER pass through untouched.
`:around' advice for `evil-paste-after' and `evil-paste-before'."
  (if (equal count '(4))
      (let ((as-org-yank-inhibit t))
        (funcall fn nil register yank-handler))
    (funcall fn count register yank-handler)))

;;;; Entry point

;;;###autoload
(define-minor-mode as-org-yank-mode
  "Convert kills between Markdown and Org as they are pasted.
A kill remembers the format of the buffer it came from, and a paste into
a buffer of the other format converts it.  A bare \\[universal-argument]
before the paste, or `as-org-yank-inhibit' bound around it, pastes as is."
  :global t
  :group 'as-org
  (if as-org-yank-mode
      (progn
        (advice-add 'kill-new :around #'as-org-yank--tag-kill-a)
        (advice-add 'current-kill :around #'as-org-yank--reading-kill-a)
        (add-hook 'yank-transform-functions #'as-org-yank--transform)
        ;; Before Evil loads, Emacs keeps this advice until Evil defines them.
        (advice-add 'evil-paste-after :around #'as-org-yank--evil-paste-a)
        (advice-add 'evil-paste-before :around #'as-org-yank--evil-paste-a))
    (advice-remove 'kill-new #'as-org-yank--tag-kill-a)
    (advice-remove 'current-kill #'as-org-yank--reading-kill-a)
    (remove-hook 'yank-transform-functions #'as-org-yank--transform)
    (advice-remove 'evil-paste-after #'as-org-yank--evil-paste-a)
    (advice-remove 'evil-paste-before #'as-org-yank--evil-paste-a)))

(provide 'as-org-yank)
;;; as-org-yank.el ends here
