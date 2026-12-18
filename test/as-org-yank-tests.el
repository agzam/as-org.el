;;; as-org-yank-tests.el --- Cross-format kill and yank tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for `as-org-yank-mode'.  Conversion itself is stubbed: these
;;  specs are about which text gets converted, and about the kill-ring
;;  wiring that decides it.  No tree-sitter grammar needed.
;;
;;; Code:

(require 'buttercup)
(require 'as-org)
(require 'as-org-yank)

(defmacro as-org-yank-test-with-buffer (format &rest body)
  "Run BODY in a temp buffer posing as a FORMAT buffer.
FORMAT is `org', `markdown' or nil for a buffer of neither format."
  (declare (indent 1))
  `(with-temp-buffer
     (pcase ,format
       ('org (setq major-mode 'org-mode))
       ('markdown (setq major-mode 'markdown-mode)))
     ,@body))

(defun as-org-yank-test-stub-conversion ()
  "Stand in for the parser and renderer: render tags the text."
  (spy-on 'as-org-parse :and-call-fake (lambda (_format text) (list :ast text)))
  (spy-on 'as-org-render
          :and-call-fake (lambda (format ast)
                           (format "%s:%s" format (cadr ast)))))

(describe "as-org-yank--tag-kill"
  (it "records the format of the buffer the kill came from"
    (as-org-yank-test-with-buffer 'org
      (let ((kill-ring (list (copy-sequence "* heading"))))
        (as-org-yank--tag-kill)
        (expect (get-text-property 0 'as-org-format (car kill-ring))
                :to-be 'org))))

  (it "leaves kills from other buffers alone"
    (as-org-yank-test-with-buffer nil
      (let ((kill-ring (list (copy-sequence "plain"))))
        (as-org-yank--tag-kill)
        (expect (get-text-property 0 'as-org-format (car kill-ring))
                :to-be nil))))

  (it "leaves text read from another program alone"
    (as-org-yank-test-with-buffer 'org
      (let ((kill-ring (list (copy-sequence "* heading")))
            (as-org-yank--reading-kill t))
        (as-org-yank--tag-kill)
        (expect (get-text-property 0 'as-org-format (car kill-ring))
                :to-be nil)))))

(describe "as-org-yank--format-of"
  (it "reads the property off the text"
    (expect (as-org-yank--format-of
             (propertize "# hi" 'as-org-format 'markdown))
            :to-be 'markdown))

  (it "recovers the format from the kill ring when the property is gone"
    (let ((kill-ring (list (propertize "# hi" 'as-org-format 'markdown))))
      (expect (as-org-yank--format-of "# hi") :to-be 'markdown)))

  (it "skips an untagged duplicate to reach the tagged kill"
    ;; the clipboard round-trip pushes an untagged copy in front
    (let ((kill-ring (list "# hi"
                           (propertize "# hi" 'as-org-format 'markdown))))
      (expect (as-org-yank--format-of "# hi") :to-be 'markdown)))

  (it "returns nil for text of unknown origin"
    (let ((kill-ring (list "something else")))
      (expect (as-org-yank--format-of "# hi") :to-be nil))))

(describe "as-org-yank--transform"
  (before-each (as-org-yank-test-stub-conversion))

  (it "converts a Markdown kill pasted into Org"
    (as-org-yank-test-with-buffer 'org
      (expect (as-org-yank--transform
               (propertize "# hi" 'as-org-format 'markdown))
              :to-equal "org:# hi")))

  (it "leaves the kill alone when both ends share a format"
    (as-org-yank-test-with-buffer 'markdown
      (expect (as-org-yank--transform
               (propertize "# hi" 'as-org-format 'markdown))
              :to-equal "# hi")))

  (it "leaves the kill alone in a buffer of neither format"
    (as-org-yank-test-with-buffer nil
      (expect (as-org-yank--transform
               (propertize "# hi" 'as-org-format 'markdown))
              :to-equal "# hi")))

  (it "leaves the kill alone on a bare C-u"
    (as-org-yank-test-with-buffer 'org
      (let ((current-prefix-arg '(4)))
        (expect (as-org-yank--transform
                 (propertize "# hi" 'as-org-format 'markdown))
                :to-equal "# hi"))))

  (it "leaves the kill alone while inhibited"
    (as-org-yank-test-with-buffer 'org
      (let ((as-org-yank-inhibit t))
        (expect (as-org-yank--transform
                 (propertize "# hi" 'as-org-format 'markdown))
                :to-equal "# hi"))))

  (it "leaves a rectangle kill alone: its lines travel in the handler"
    (as-org-yank-test-with-buffer 'org
      (let ((text (propertize "# hi"
                              'as-org-format 'markdown
                              'yank-handler '(evil-yank-block-handler ("# hi")))))
        (expect (as-org-yank--transform text) :to-equal "# hi"))))

  (it "keeps a line-wise kill line-wise: trailing newline and handler"
    ;; renderers trim the trailing newline a line-wise kill needs
    (spy-on 'as-org-render
            :and-call-fake (lambda (format ast)
                             (format "%s:%s" format (string-trim (cadr ast)))))
    (as-org-yank-test-with-buffer 'org
      (let* ((handler '(evil-yank-line-handler nil t))
             (text (propertize "# hi\n"
                               'as-org-format 'markdown
                               'yank-handler handler))
             (converted (as-org-yank--transform text)))
        (expect converted :to-equal "org:# hi\n")
        (expect (get-text-property 0 'yank-handler converted)
                :to-equal handler))))

  (it "reads the handler of a one-character kill"
    (as-org-yank-test-with-buffer 'org
      (expect (as-org-yank--transform
               (propertize "x" 'as-org-format 'markdown
                           'yank-handler '(evil-yank-block-handler ("x"))))
              :to-equal "x")
      (let ((converted (as-org-yank--transform
                        (propertize "\n" 'as-org-format 'markdown
                                    'yank-handler '(evil-yank-line-handler nil t)))))
        ;; the stub renders "org:\n": a final newline it already has stays single
        (expect converted :to-equal "org:\n")
        (expect (get-text-property 0 'yank-handler converted)
                :to-equal '(evil-yank-line-handler nil t)))))

  (it "pastes as-is when the conversion fails, and says why"
    (spy-on 'as-org-parse :and-call-fake (lambda (&rest _) (error "Boom")))
    (spy-on 'message)
    (as-org-yank-test-with-buffer 'org
      (expect (as-org-yank--transform
               (propertize "# hi" 'as-org-format 'markdown))
              :to-equal "# hi"))
    (expect 'message :to-have-been-called-with
            "as-org: pasting as-is, conversion failed (%s)" "Boom")))

(describe "as-org-yank--evil-paste-a"
  (it "pastes once and unconverted on a bare C-u"
    (let (seen)
      (as-org-yank--evil-paste-a
       (lambda (count &optional _register _handler)
         (setq seen (list count as-org-yank-inhibit)))
       '(4) nil nil)
      (expect seen :to-equal '(nil t))))

  (it "passes any other count through"
    (let (seen)
      (as-org-yank--evil-paste-a
       (lambda (count &optional register _handler)
         (setq seen (list count register as-org-yank-inhibit)))
       3 ?a nil)
      (expect seen :to-equal '(3 ?a nil)))))

(describe "as-org-yank-mode"
  (after-each (as-org-yank-mode -1))

  (it "hooks the kill ring on, and off again"
    (as-org-yank-mode 1)
    (expect (memq #'as-org-yank--transform yank-transform-functions)
            :to-be-truthy)
    (expect (advice-member-p #'as-org-yank--tag-kill 'kill-new)
            :to-be-truthy)
    (expect (advice-member-p #'as-org-yank--reading-kill-a 'current-kill)
            :to-be-truthy)
    (as-org-yank-mode -1)
    (expect (memq #'as-org-yank--transform yank-transform-functions)
            :to-be nil)
    (expect (advice-member-p #'as-org-yank--tag-kill 'kill-new)
            :to-be nil)
    (expect (advice-member-p #'as-org-yank--reading-kill-a 'current-kill)
            :to-be nil))

  (it "advises Evil's paste commands whether Evil loads before the mode or after"
    ;; Emacs keeps the advice of an undefined function aside until it is defined.
    (let ((paste (lambda (count &optional _register _handler)
                   (list count as-org-yank-inhibit))))
      (cl-letf (((symbol-function 'evil-paste-after) nil)
                ((symbol-function 'evil-paste-before) paste))
        (as-org-yank-mode 1)
        (expect (fboundp 'evil-paste-after) :to-be nil)
        (defalias 'evil-paste-after paste)
        (expect (evil-paste-after '(4)) :to-equal '(nil t))
        (expect (evil-paste-before '(4)) :to-equal '(nil t))
        (as-org-yank-mode -1)
        (expect (evil-paste-after '(4)) :to-equal '((4) nil))
        (expect (evil-paste-before '(4)) :to-equal '((4) nil)))))

  (it "changes nothing in Emacs when its file loads"
    (let ((after-load-alist nil)
          (yank-transform-functions nil))
      (load "as-org-yank" nil t)
      (expect after-load-alist :to-be nil)
      (expect yank-transform-functions :to-be nil)
      (expect (advice-member-p #'as-org-yank--tag-kill 'kill-new) :to-be nil)
      (expect (advice-member-p #'as-org-yank--evil-paste-a 'evil-paste-after) :to-be nil)))

  (it "converts a real kill on a real yank"
    (as-org-yank-test-stub-conversion)
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil)
          (interprogram-paste-function nil))
      (as-org-yank-mode 1)
      (as-org-yank-test-with-buffer 'org (kill-new (copy-sequence "* heading")))
      (as-org-yank-test-with-buffer 'markdown
        (insert-for-yank (current-kill 0))
        (expect (buffer-string) :to-equal "markdown:* heading"))))

  (it "keeps text from another program out of the conversion"
    (as-org-yank-test-stub-conversion)
    (let ((kill-ring nil)
          (kill-ring-yank-pointer nil)
          (interprogram-cut-function nil)
          (interprogram-paste-function (lambda () "* not really org")))
      (as-org-yank-mode 1)
      ;; reading the clipboard in an Org buffer must not brand it Org
      (as-org-yank-test-with-buffer 'org (current-kill 0))
      (as-org-yank-test-with-buffer 'markdown
        (setq interprogram-paste-function nil)
        (insert-for-yank (current-kill 0))
        (expect (buffer-string) :to-equal "* not really org")))))

(provide 'as-org-yank-tests)
;;; as-org-yank-tests.el ends here
