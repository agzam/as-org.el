;;; as-org-fixture-tests.el --- Convert, edit and commit tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;; Round trips through a mirror buffer: convert the source, edit the
;; mirror, commit, check the source.  Properties edit generated documents;
;; fixtures pin edits the properties do not make.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'as-org)
(require 'as-org-model)
(require 'as-org-md)
(require 'as-org-org)
(require 'as-org-test-gen)

;;;; Test runner

(defun as-org-fixture--commit (source-mode source-text edit-fn)
  "Convert SOURCE-TEXT in SOURCE-MODE, call EDIT-FN in the mirror, commit.
Return the source text after the commit."
  (let ((source-buf (generate-new-buffer " *fixture-src*")))
    (unwind-protect
        (progn
          (with-current-buffer source-buf
            (insert source-text)
            (funcall source-mode)
            (goto-char (point-min)))
          (with-current-buffer (with-current-buffer source-buf (as-org))
            (funcall edit-fn)
            (as-org-commit))
          (with-current-buffer source-buf
            (buffer-substring-no-properties (point-min) (point-max))))
      (when (buffer-live-p source-buf)
        (kill-buffer source-buf))
      (dolist (buf (buffer-list))
        (when (string-prefix-p "*as-org:" (buffer-name buf))
          (let ((kill-buffer-query-functions nil)
                (as-org--skip-kill-confirm t))
            (kill-buffer buf)))))))

(defun as-org-fixture--run (source-mode source-text edits)
  "Commit SOURCE-TEXT in SOURCE-MODE after EDITS to its mirror.
EDITS is a list of (SEARCH . REPLACE) pairs; replacing keeps the text
properties around the match."
  (as-org-fixture--commit
   source-mode source-text
   (lambda ()
     (let ((case-fold-search nil))
       (dolist (edit edits)
         (goto-char (point-min))
         (unless (search-forward (car edit) nil t)
           (error "Fixture edit: could not find %S in mirror" (car edit)))
         (replace-match (cdr edit) t t))))))

(defun as-org-fixture--mode (format)
  "Return the major mode of FORMAT."
  (if (eq format 'org) #'org-mode #'markdown-mode))

(defun as-org-fixture--variant (format node text)
  "Return TEXT, the rendering of NODE in FORMAT, written another way.
The variant reads back as the same node, so a commit that leaves NODE
alone must leave the variant byte for byte."
  (pcase (list format (as-org-model-type node))
    (`(org ,(or 'code-block 'blockquote))
     (replace-regexp-in-string "^#\\+\\(begin\\|end\\)_\\(src\\|quote\\)" #'upcase text t))
    ('(org horiz-rule) "----------")
    ('(markdown horiz-rule) "***")
    ('(markdown list)
     (if (as-org-model-prop node :ordered) text (replace-regexp-in-string "^- " "* " text t t)))
    ('(markdown code-block)
     (if (or (string-search "~" text) (not (string-match-p "\\````[^`]" text)))
         text
       (replace-regexp-in-string "\\(?:\\````\\|```\\'\\)" "~~~" text t t)))
    (`(markdown ,(or 'paragraph 'heading 'table))
     (replace-regexp-in-string "\\*\\*\\([^*\n]+\\)\\*\\*" "__\\1__" text t))
    (_ text)))

(defun as-org-fixture--replace-words (node edits)
  "Return NODE with EDITS, (WORD . NEW) pairs, made in each string of its tree."
  (as-org-model-node
   (as-org-model-type node)
   :children (mapcar (lambda (child) (as-org-fixture--replace-words child edits))
                     (as-org-model-children node))
   :props (seq-mapcat (pcase-lambda (`(,key ,value))
                        (list key (if (stringp value)
                                      (seq-reduce (lambda (s edit) (string-replace (car edit) (cdr edit) s))
                                                  edits value)
                                    value)))
                      (seq-partition (as-org-model-props node) 2))))

(defun as-org-fixture--expected (pairs separators trailing)
  "Return the source of PAIRS, (INDEX . TEXT) of each block, then TRAILING.
Blocks that were neighbors keep their separator, the INDEX-th of
SEPARATORS in turn; a new block, its INDEX nil, gets a blank line."
  (concat (cdar pairs)
          (apply #'concat
                 (seq-mapn (lambda (prev next)
                             (concat (if (and (car prev) (car next) (= (car next) (1+ (car prev))))
                                         (aref separators (mod (car prev) (length separators)))
                                       "\n\n")
                                     (cdr next)))
                           pairs (cdr pairs)))
          trailing))

(defun as-org-fixture--source (format doc separators trailing)
  "Return the blocks of DOC in FORMAT joined by SEPARATORS, then TRAILING.
SEPARATORS is a vector, used in turn."
  (as-org-fixture--expected
   (seq-map-indexed (lambda (node i) (cons i (as-org-render-node format node)))
                    (as-org-model-children doc))
   separators trailing))

(defun as-org-fixture--once-words (text)
  "Return the generated words that occur exactly once in TEXT."
  (seq-filter (lambda (word) (= 2 (length (split-string text (regexp-quote word)))))
              as-org-test-gen-words))

(defmacro as-org-fixture-with-source (mode text &rest body)
  "Run BODY in a buffer of TEXT in MODE, point at its start, shown in the window.
Kill it, and every mirror and diff buffer, afterwards."
  (declare (indent 2))
  `(let ((source (generate-new-buffer " *fixture-src*")))
     (unwind-protect
         (progn
           (switch-to-buffer source)
           (insert ,text)
           (funcall ,mode)
           (goto-char (point-min))
           ,@body)
       (let ((kill-buffer-query-functions nil)
             (as-org--skip-kill-confirm t))
         (dolist (buf (cons source (buffer-list)))
           (when (and (buffer-live-p buf)
                      (or (eq buf source)
                          (string-prefix-p "*as-org" (buffer-name buf))))
             (kill-buffer buf)))))))

(defun as-org-fixture--header ()
  "Return the text of the header line; `format-mode-line' gives \"\" in batch."
  (mapconcat (lambda (part) (or part "")) header-line-format ""))

(defun as-org-fixture--screen-line ()
  "Return the line of point counted from the top of the window."
  (count-lines (window-start) (line-beginning-position)))

(defun as-org-fixture--at (text)
  "Move point to the start of the first TEXT in the buffer."
  (goto-char (point-min))
  (search-forward text)
  (goto-char (match-beginning 0)))

(defun as-org-fixture--node-region (idx)
  "Return (START . END) of the mirror text of source node IDX."
  (save-excursion
    (goto-char (point-min))
    (when-let* ((match (text-property-search-forward 'as-org-node-idx idx t)))
      (cons (prop-match-beginning match) (prop-match-end match)))))

;;;; Properties

(describe "Fixtures: edits in generated documents"

  (it "change exactly the edited words in the source, and leave the other blocks as written"
    (tc/checking "edit words" (:num-tests 100 :seed 42)
        [doc as-org-test-gen-document
         format (gen/elements '(markdown org))
         separators (gen/vector (gen/elements '("\n\n" "\n\n\n" "\n\n\n\n")) 1 3)
         trailing (gen/elements '("" "\n"))
         picks (gen/vector gen/nat 1 3)
         variants (gen/vector gen/boolean 5)]
      (let* ((nodes (as-org-model-children doc))
             (words (as-org-fixture--once-words (as-org-fixture--source format doc ["\n\n"] "")))
             (edits (when words
                      (mapcar (lambda (word) (cons word (concat (upcase word) "Q")))
                              (seq-uniq (mapcar (lambda (i) (nth (mod i (length words)) words))
                                                picks)))))
             (texts (seq-map-indexed
                     (lambda (node i)
                       (let ((text (as-org-render-node format node)))
                         (cond ((seq-some (lambda (edit) (string-search (car edit) text)) edits)
                                (list text (as-org-render-node
                                            format (as-org-fixture--replace-words node edits))))
                               ((aref variants i)
                                (make-list 2 (as-org-fixture--variant format node text)))
                               (t (list text text)))))
                     nodes)))
        (when edits
          (expect (as-org-fixture--run
                   (as-org-fixture--mode format)
                   (as-org-fixture--expected (seq-map-indexed (lambda (pair i) (cons i (car pair))) texts)
                                             separators trailing)
                   edits)
                  :to-equal (as-org-fixture--expected
                             (seq-map-indexed (lambda (pair i) (cons i (cadr pair))) texts)
                             separators trailing))))))

  (it "add a paragraph inserted after any block, and keep the other blocks and their spacing"
    (tc/checking "insert paragraph" (:num-tests 100 :seed 42)
        [doc as-org-test-gen-document
         format (gen/elements '(markdown org))
         separators (gen/vector (gen/elements '("\n\n" "\n\n\n")) 1 3)
         trailing (gen/elements '("" "\n"))
         k gen/nat]
      (when-let* ((pairs (seq-map-indexed (lambda (node i) (cons i (as-org-render-node format node)))
                                          (as-org-model-children doc)))
                  (k (mod k (length pairs))))
        (expect (as-org-fixture--commit
                 (as-org-fixture--mode format) (as-org-fixture--expected pairs separators trailing)
                 (lambda ()
                   (goto-char (cdr (as-org-fixture--node-region k)))
                   (insert "\n\nzz new")))
                :to-equal (as-org-fixture--expected
                           (append (seq-take pairs (1+ k)) '((nil . "zz new")) (seq-drop pairs (1+ k)))
                           separators trailing)))))

  (it "drop a deleted block, and keep the other blocks and their spacing"
    ;; An Org source is left out: in its Markdown mirror a deletion can put
    ;; two lists side by side, which Markdown reads as one list.
    (tc/checking "delete block" (:num-tests 100 :seed 42)
        [doc as-org-test-gen-document
         separators (gen/vector (gen/elements '("\n\n" "\n\n\n")) 1 3)
         trailing (gen/elements '("" "\n"))
         k gen/nat]
      (let ((pairs (seq-map-indexed (lambda (node i) (cons i (as-org-render-node 'markdown node)))
                                    (as-org-model-children doc))))
        (when (cdr pairs)
          (let ((k (mod k (length pairs))))
            (expect (as-org-fixture--commit
                     #'markdown-mode (as-org-fixture--expected pairs separators trailing)
                     (lambda ()
                       (pcase-let ((`(,beg . ,end) (as-org-fixture--node-region k)))
                         (if (= k 0)
                             (delete-region beg (min (point-max) (+ end 2)))
                           (delete-region (- beg 2) end)))))
                    :to-equal (as-org-fixture--expected
                               (append (seq-take pairs k) (seq-drop pairs (1+ k)))
                               separators trailing))))))))

(describe "Fixtures: edits the properties do not make"

  (it "a new paragraph that repeats a block reaches the source"
    (expect (as-org-fixture--commit #'markdown-mode "a"
                                    (lambda () (goto-char (point-max)) (insert "\n\na")))
            :to-equal "a\n\na"))

  (it "a block whose mirror reads back as two blocks stays byte for byte"
    (expect (as-org-fixture--run #'org-mode "* h\n\na\n---\nb" '(("h" . "H")))
            :to-equal "* H\n\na\n---\nb"))

  (it "a table of rules alone survives an edit in the Markdown mirror"
    (expect (as-org-fixture--run #'org-mode "A\n\n|---+---|\n\nB" '(("B" . "Bx")))
            :to-equal "A\n\n|---+---|\n\nBx"))

  (it "an untouched code block keeps its own fences and keywords"
    (expect (as-org-fixture--run #'markdown-mode "~~~\n~~~\n\na" '(("a" . "b")))
            :to-equal "~~~\n~~~\n\nb")
    (expect (as-org-fixture--run #'org-mode "#+BEGIN_SRC\n#+END_SRC\n\na" '(("a" . "b")))
            :to-equal "#+BEGIN_SRC\n#+END_SRC\n\nb"))

  (it "a block retyped without its text properties keeps the spacing around it"
    (expect (as-org-fixture--commit #'markdown-mode "a\n\n\nb\n\n\nc"
                                    (lambda ()
                                      (goto-char (point-min))
                                      (search-forward "b")
                                      (delete-region (match-beginning 0) (match-end 0))
                                      (insert "x")))
            :to-equal "a\n\n\nx\n\n\nc")))

;;;; MD -> Org -> MD fixtures

(defvar as-org-fixture--md-to-org
  '((:name "edit: code block language"
     :source "```python\nx = 1\n```"
     :edits (("#+begin_src python" . "#+begin_src ruby"))
     :expected "```ruby\nx = 1\n```")

    (:name "edit: header cell"
     :source "| Test | Operation |\n|------|-----------|\n| A1 | edit |"
     :edits (("Operation" . "Action"))
     :expected "| Test | Action |\n|------|--------|\n| A1 | edit |")

    (:name "edge: empty code block"
     :source "```\n```"
     :edits (("#+begin_src " . "#+begin_src \nadded"))
     :expected "```\nadded\n```")

    (:name "edge: new block keeps YAML front matter"
     :source "---\ntitle: x\n---\n\n# Hi\n\nText"
     :edits (("Text" . "Text\n\nMore"))
     :expected "---\ntitle: x\n---\n\n# Hi\n\nText\n\nMore")

    (:name "edge: new block keeps the final newline"
     :source "pim\n"
     :edits (("pim" . "pim\n\nzz new"))
     :expected "pim\n\nzz new\n")

    (:name "edit: item next to a nested list keeps the nested items"
     :source "1. a\n   - b\n   - c\n2. d"
     :edits (("d" . "dd"))
     :expected "1. a\n   - b\n   - c\n2. dd")

    (:name "edit: nested item"
     :source "- a\n  - b\n\n  ```sh\n  x\n\n\n  y\n  ```\n- c"
     :edits (("b" . "bb"))
     :expected "- a\n  - bb\n\n  ```sh\n  x\n\n\n  y\n  ```\n- c"))

  "Fixture cases for MD -> Org -> MD round-trip testing.
Each entry is a plist with :name, :source, :edits and :expected.")

;;;; Org -> MD -> Org fixtures

(defvar as-org-fixture--org-to-md
  '((:name "edit: code block language"
     :source "#+begin_src python\nx = 1\n#+end_src"
     :edits (("```python" . "```ruby"))
     :expected "#+begin_src ruby\nx = 1\n#+end_src")

    (:name "edit: Org markup line added to code block"
     :source "#+begin_src org\n,* TODO x\n,#+end_src\n#+end_src"
     :edits (("#+end_src\n```" . "#+end_src\n* added\n```"))
     :expected "#+begin_src org\n,* TODO x\n,#+end_src\n,* added\n#+end_src")

    (:name "edit: item next to a nested list keeps the nested items"
     :source "1. a\n   - b\n\n   #+begin_src sh\n   x\n   #+end_src\n2. d"
     :edits (("d" . "dd"))
     :expected "1. a\n   - b\n\n   #+begin_src sh\n   x\n   #+end_src\n2. dd"))

  "Fixture cases for Org -> MD -> Org round-trip testing.")

(describe "Fixtures: MD -> Org -> MD"

  (dolist (case as-org-fixture--md-to-org)
    (let ((source (plist-get case :source))
          (edits (plist-get case :edits))
          (expected (plist-get case :expected)))
      (it (plist-get case :name)
        (expect (as-org-fixture--run #'markdown-mode source edits)
                :to-equal expected)))))

(describe "Fixtures: Org -> MD -> Org"

  (dolist (case as-org-fixture--org-to-md)
    (let ((source (plist-get case :source))
          (edits (plist-get case :edits))
          (expected (plist-get case :expected)))
      (it (plist-get case :name)
        (expect (as-org-fixture--run #'org-mode source edits)
                :to-equal expected)))))

;;;; Rearrangement fixtures (require text property preservation)

(defvar as-org-fixture--rearrangements
  '((:name "B1: metaup step 2 before step 1"
     :source "# Guide\n\n## Steps\n\n### Step 1\n\nDo first thing\n\n### Step 2\n\nDo second thing"
     :target-line "*** Step 2"
     :operation metaup
     :verify (lambda (result)
               (let ((s2 (string-match "Step 2" result))
                     (s1 (string-match "Step 1" result)))
                 (and s2 s1 (< s2 s1)
                      (string-match "Do first thing" result)
                      (string-match "Do second thing" result)))))

    (:name "B2: metaup step 3 before step 2"
     :source "# Guide\n\n### Step 1\n\nFirst\n\n### Step 2\n\nSecond\n\n### Step 3\n\nThird"
     :target-line "*** Step 3"
     :operation metaup
     :verify (lambda (result)
               (let ((s3 (string-match "Step 3" result))
                     (s2 (string-match "Step 2" result)))
                 (and s3 s2 (< s3 s2)
                      (string-match "Third" result)))))

    (:name "B3: metadown step 1 after step 2"
     :source "# Guide\n\n### Step 1\n\nFirst\n\n### Step 2\n\nSecond"
     :target-line "*** Step 1"
     :operation metadown
     :verify (lambda (result)
               (let ((s1 (string-match "Step 1" result))
                     (s2 (string-match "Step 2" result)))
                 (and s1 s2 (> s1 s2)
                      (string-match "First" result)
                      (string-match "Second" result)))))

    (:name "B4: metaup h2 section"
     :source "# Project\n\n## Installation\n\nInstall steps\n\n## Usage\n\nUsage info"
     :target-line "** Usage"
     :operation metaup
     :verify (lambda (result)
               (let ((usage (string-match "Usage" result))
                     (install (string-match "Installation" result)))
                 (and usage install (< usage install)))))

    (:name "B5: metaup troubleshooting before architecture"
     :source "# Docs\n\n## Architecture\n\nArch details\n\n## Troubleshooting\n\nTrouble details"
     :target-line "** Troubleshooting"
     :operation metaup
     :verify (lambda (result)
               (let ((trouble (string-match "Troubleshooting" result))
                     (arch (string-match "Architecture" result)))
                 (and trouble arch (< trouble arch)))))

    (:name "B6: metadown installation after configuration"
     :source "# Docs\n\n## Installation\n\nInstall info\n\n## Configuration\n\nConfig info"
     :target-line "** Installation"
     :operation metadown
     :verify (lambda (result)
               (let ((install (string-match "Installation" result))
                     (config (string-match "Configuration" result)))
                 (and install config (> install config)))))

    ;; An unescaped `* TODO x' in the mirror is a sibling heading of `* Beta'.
    (:name "B7: metaup past a code block holding an Org heading"
     :source "# Alpha\n\n```org\n* TODO x\n```\n\n# Beta\n\nBeta text"
     :target-line "* Beta"
     :operation metaup
     :verify (lambda (result)
               (equal result
                      "# Beta\n\nBeta text\n\n# Alpha\n\n```org\n* TODO x\n```"))))

  "Rearrangement test cases requiring org-metaup/metadown.")


(defun as-org-fixture--run-rearrangement (case)
  "Run a rearrangement fixture CASE."
  (as-org-fixture--commit
   #'markdown-mode (plist-get case :source)
   (lambda ()
     (goto-char (point-min))
     (unless (search-forward (plist-get case :target-line) nil t)
       (error "Cannot find target line %S" (plist-get case :target-line)))
     (beginning-of-line)
     (pcase (plist-get case :operation)
       ('metaup (org-metaup))
       ('metadown (org-metadown))))))

(describe "Fixtures: Rearrangements"

  (dolist (case as-org-fixture--rearrangements)
    (let ((name (plist-get case :name))
          (verify-fn (plist-get case :verify)))
      (it name
        (let ((result (as-org-fixture--run-rearrangement case)))
          (expect (funcall verify-fn result) :to-be-truthy))))))

;;;; Edge case tests (programmatic)

(describe "Edge cases"

  (it "no-change commit: returns to source cleanly"
    (expect (as-org-fixture--commit #'markdown-mode "# Hello\n\nWorld" #'ignore)
            :to-equal "# Hello\n\nWorld"))

  (it "a short new paragraph in a long document reaches the source"
    (let ((source (mapconcat (lambda (i) (format "Paragraph %d with some words in it." i))
                             (number-sequence 1 12) "\n\n")))
      (expect (as-org-fixture--run #'markdown-mode source
                                   '(("Paragraph 1 with some words in it."
                                      . "Paragraph 1 with some words in it.\n\nNew para")))
              :to-equal (string-replace "Paragraph 1 with some words in it."
                                        "Paragraph 1 with some words in it.\n\nNew para"
                                        source))))

  (it "region conversion: edits change the region alone, point on the same text"
    (as-org-fixture-with-source #'markdown-mode "# Keep This\n\n## Convert This\n\nOld text\n\n# Keep That"
      (let ((source (current-buffer)))
        (search-forward "Old text")
        (set-mark (point))
        (as-org-fixture--at "## Convert")
        (activate-mark)
        (with-current-buffer (as-org)
          (expect (as-org-fixture--header) :to-match " \\[region\\] ")
          (expect (point) :to-equal 1)
          (with-current-buffer source (goto-char (point-max)))
          (as-org-fixture--at "Old")
          (replace-match "New" t t)
          (as-org-fixture--at "New")
          (as-org-commit))
        (expect (buffer-string) :to-equal "# Keep This\n\n## Convert This\n\nNew text\n\n# Keep That")
        (expect (buffer-substring (point) (+ 3 (point))) :to-equal "New")
        (as-org-fixture--at "## Convert")
        (set-mark (point))
        (search-forward "New text")
        (activate-mark)
        (with-current-buffer (as-org)
          (as-org-fixture--at "New")
          (as-org-cancel))
        (expect (buffer-substring (point) (+ 3 (point))) :to-equal "New")))))

(describe "Commands"

  (it "convert shows the mirror in the other format, unmodified, point on the same text"
    (as-org-fixture-with-source #'markdown-mode "**x**\n\nB para"
      (as-org-fixture--at "B")
      (let ((mirror (as-org)))
        (expect (window-buffer) :to-be mirror)
        (expect (list major-mode (buffer-modified-p) (buffer-string) (point))
                :to-equal '(org-mode nil "*x*\n\nB para" 6))))
    (as-org-fixture-with-source #'org-mode "* a"
      (expect (with-current-buffer (as-org) major-mode) :to-be 'markdown-mode)))

  (it "convert opens Markdown in text-mode when markdown-mode is not installed"
    (cl-letf (((symbol-function 'markdown-mode) nil))
      (as-org-fixture-with-source #'org-mode "* a"
        (expect (with-current-buffer (as-org)
                  (list major-mode as-org-mirror-mode (buffer-string)))
                :to-equal '(text-mode t "# a")))))

  (it "convert and commit work in the markdown-ts-mode that comes with Emacs"
    (assume (require 'markdown-ts-mode nil t) "This Emacs has no markdown-ts-mode")
    (expect (as-org-fixture--run #'markdown-ts-mode "# a\n\n| b |\n|---|\n| c |" '(("c" . "d")))
            :to-equal "# a\n\n| b |\n|---|\n| d |"))

  (it "convert replaces a stale mirror, even a read-only one"
    (as-org-fixture-with-source #'markdown-mode "# a"
      (with-current-buffer (get-buffer-create (format "*as-org:%s:org*" (buffer-name)))
        (insert "stale")
        (setq buffer-read-only t))
      (expect (with-current-buffer (as-org) (buffer-string)) :to-equal "* a")))

  (it "convert, commit and cancel keep the screen line of point"
    (as-org-fixture-with-source
        #'markdown-mode (mapconcat (lambda (i) (format "Para %d" i)) (number-sequence 1 30) "\n\n")
      (let ((source (current-buffer)))
        (as-org-fixture--at "Para 20")
        (forward-char 2)
        (set-window-start nil (save-excursion (forward-line -4) (point)))
        (as-org)
        (expect (as-org-fixture--screen-line) :to-equal 4)
        (as-org-fixture--at "Para 21")
        (insert "z")
        (set-window-start nil (save-excursion (forward-line -6) (point)))
        (as-org-commit)
        (expect (list (current-buffer) (as-org-fixture--screen-line)) :to-equal (list source 6))
        (as-org)
        (set-window-start nil (save-excursion (forward-line -2) (point)))
        (as-org-cancel)
        (expect (list (current-buffer) (as-org-fixture--screen-line)) :to-equal (list source 2))
        (as-org)
        (set-window-start nil (save-excursion (forward-line -3) (point)))
        (as-org-commit)
        (expect (list (current-buffer) (as-org-fixture--screen-line)) :to-equal (list source 3)))))

  (it "commit goes back to the source at the same text, without the mirror, counting changes"
    (as-org-fixture-with-source #'markdown-mode "**x**\n\nB para\n\nC"
      (let ((source (current-buffer))
            (mirror (as-org)))
        (spy-on 'message)
        (as-org-fixture--at "C")
        (insert "D")
        (as-org-fixture--at "B")
        (as-org-commit)
        (expect (list (buffer-live-p mirror) (window-buffer) (buffer-string) (point))
                :to-equal (list nil source "**x**\n\nB para\n\nDC" 8))
        (expect 'message :to-have-been-called-with "as-org: committed %d change(s)" 1))))

  ;; A yank from another mirror keeps that mirror's `as-org-node-idx', which
  ;; can name no block of this source.
  (it "commit takes a block pasted from another mirror, whatever index it carries"
    (tc/checking "foreign index" (:num-tests 20 :seed 42)
        [idx (gen/choose 1 4)
         word (gen/fmap (lambda (s) (concat "w" s)) gen/string-alphanumeric)]
      (as-org-fixture-with-source #'markdown-mode "a"
        (with-current-buffer (as-org)
          (goto-char (point-max))
          (insert "\n\n" (propertize word 'as-org-node-idx idx))
          (as-org-commit))
        (expect (buffer-string) :to-equal (concat "a\n\n" word)))))

  (it "commit counts a pasted block whose index equals the mirror's block count"
    (as-org-fixture-with-source #'markdown-mode "a"
      (spy-on 'message)
      (with-current-buffer (as-org)
        (goto-char (point-max))
        (insert "\n\n" (propertize "b" 'as-org-node-idx 1))
        (as-org-commit))
      (expect (buffer-string) :to-equal "a\n\nb")
      (expect 'message :to-have-been-called-with "as-org: committed %d change(s)" 1)))

  (it "commit with nothing changed goes back to the same text without asking"
    (as-org-fixture-with-source #'markdown-mode "**x**\n\nB para"
      (let ((source (current-buffer))
            (mirror (as-org)))
        (spy-on 'message)
        (spy-on 'yes-or-no-p)
        (insert "z")
        (delete-char -1)
        (as-org-fixture--at "B")
        (as-org-commit)
        (expect (list (buffer-live-p mirror) (window-buffer) (point)) :to-equal (list nil source 8))
        (expect 'yes-or-no-p :not :to-have-been-called)
        (expect 'message :to-have-been-called-with "as-org: no changes to commit"))))

  (it "commit writes into a read-only source"
    (as-org-fixture-with-source #'markdown-mode "a"
      (setq buffer-read-only t)
      (with-current-buffer (as-org)
        (insert "z")
        (as-org-commit))
      (expect (buffer-string) :to-equal "za")))

  (it "commit asks before it overwrites a source changed since the conversion"
    (as-org-fixture-with-source #'markdown-mode "a\n\nb"
      (let ((source (current-buffer))
            (mirror (as-org)))
        (with-current-buffer source (insert "s"))
        (insert "z")
        (spy-on 'yes-or-no-p :and-return-value nil)
        (expect (as-org-commit) :to-throw 'user-error)
        (expect (spy-calls-args-for 'yes-or-no-p 0)
                :to-equal '("Source buffer was modified since conversion.  Commit anyway? "))
        (expect (list (with-current-buffer source (buffer-string)) (buffer-live-p mirror))
                :to-equal (list "sa\n\nb" t))
        (spy-on 'yes-or-no-p :and-return-value t)
        (as-org-commit)
        (expect (buffer-string) :to-equal "za\n\nb"))))

  (it "commit does not ask when only text properties of the source changed, as when it is redrawn"
    (as-org-fixture-with-source #'markdown-mode "a"
      (let ((source (current-buffer)))
        (spy-on 'yes-or-no-p)
        (with-current-buffer (as-org)
          (with-current-buffer source
            (with-silent-modifications (put-text-property 1 2 'face 'bold)))
          (insert "z")
          (as-org-commit))
        (expect 'yes-or-no-p :not :to-have-been-called)
        (expect (buffer-string) :to-equal "za"))))

  (it "commit asks exactly when an edit touched the source, however often it was redrawn"
    (spy-on 'yes-or-no-p :and-return-value t)
    (tc/checking "source changes" (:num-tests 50 :seed 42)
        [changes (gen/vector (gen/elements '(insert delete redraw)) 0 4)]
      (spy-calls-reset 'yes-or-no-p)
      (as-org-fixture-with-source #'markdown-mode "pim dax"
        (let ((source (current-buffer)))
          (with-current-buffer (as-org)
            (with-current-buffer source
              (seq-do (lambda (change)
                        (pcase change
                          ('insert (insert "x"))
                          ('delete (delete-char 1))
                          ;; A fresh list, as setting an `eq' value changes nothing.
                          ('redraw (with-silent-modifications
                                     (put-text-property (point-min) (point-max)
                                                        'face (list 'bold))))))
                      changes))
            (insert "z")
            (as-org-commit))))
      (expect (spy-calls-count 'yes-or-no-p)
              :to-equal (if (seq-intersection changes '(insert delete)) 1 0))))

  (it "commit refuses when the source is gone, and outside a mirror"
    (as-org-fixture-with-source #'markdown-mode "a"
      (let ((source (current-buffer)))
        (with-current-buffer (as-org)
          (insert "z")
          (kill-buffer source)
          (expect (as-org-commit) :to-throw 'error '("Source buffer no longer exists")))))
    (with-temp-buffer
      (dolist (command '(as-org-commit as-org-cancel as-org-diff))
        (expect (funcall command) :to-throw 'error '("Not in an as-org mirror buffer")))))

  (it "commit keeps the mirror when a structural edit would change nothing"
    (as-org-fixture-with-source #'markdown-mode "a\n\nb"
      (let ((mirror (as-org)))
        (spy-on 'as-org--build-unified-replacement :and-return-value "a\n\nb")
        (goto-char (point-max))
        (insert "\n\nc")
        (expect (as-org-commit) :to-throw 'error)
        (expect (buffer-live-p mirror) :to-be-truthy)
        (expect (with-current-buffer source (buffer-string)) :to-equal "a\n\nb"))))

  (it "cancel goes back to the untouched source at the same text"
    (as-org-fixture-with-source #'markdown-mode "**x**\n\nB para"
      (let ((source (current-buffer))
            (mirror (as-org)))
        (spy-on 'message)
        (as-org-fixture--at "B")
        (as-org-cancel)
        (expect (list (buffer-live-p mirror) (window-buffer) (buffer-string) (point))
                :to-equal (list nil source "**x**\n\nB para" 8))
        (expect 'message :to-have-been-called-with "as-org: conversion cancelled"))))

  (it "cancel and kill-buffer ask before they drop edits, and keep them on no"
    (as-org-fixture-with-source #'markdown-mode "a"
      (let ((mirror (as-org)))
        (spy-on 'yes-or-no-p :and-return-value nil)
        (insert "z")
        (expect (as-org-cancel) :to-throw 'user-error)
        (expect (kill-buffer mirror) :to-be nil)
        (expect (mapcar #'car (spy-calls-all-args 'yes-or-no-p))
                :to-equal '("Mirror buffer has unsaved changes.  Cancel anyway? "
                            "Mirror buffer has uncommitted changes.  Kill anyway? "))
        (set-buffer-modified-p nil)
        (spy-calls-reset 'yes-or-no-p)
        (expect (kill-buffer mirror) :to-be t)
        (expect 'yes-or-no-p :not :to-have-been-called)))
    (as-org-fixture-with-source #'markdown-mode "a"
      (let ((mirror (as-org)))
        (spy-on 'yes-or-no-p :and-return-value t)
        (insert "z")
        (as-org-cancel)
        (expect (buffer-live-p mirror) :to-be nil)
        (expect (spy-calls-count 'yes-or-no-p) :to-equal 1))))

  (it "diff counts the blocks edited in the mirror, in the mirror's format"
    (as-org-fixture-with-source #'markdown-mode "| a |\n|---|\n| 1 |\n\nB\n\nC"
      (as-org)
      (as-org-diff)
      (expect (with-current-buffer "*as-org-diff*" (buffer-string))
              :to-equal "Modified: 0 node(s)\nInserted: 0 node(s)\nDeleted:  0 node(s)\nUnchanged: 3 node(s)\n")
      (as-org-fixture--at "B")
      (insert "B")
      (goto-char (point-max))
      (insert "\n\nD")
      (as-org-diff)
      (expect (with-current-buffer "*as-org-diff*" (buffer-string))
              :to-equal "Modified: 1 node(s)\nInserted: 1 node(s)\nDeleted:  0 node(s)\nUnchanged: 2 node(s)\n")))

  (it "names the formats, the source and the keys in the header line"
    (as-org-fixture-with-source #'markdown-mode "a"
      (let ((name (buffer-name)))
        (as-org)
        (expect (as-org-fixture--header)
                :to-equal (format " as-org: markdown -> org  [%s]  │ C-c C-c commit │ C-c C-k cancel"
                                  name))))
    (with-temp-buffer
      (as-org-mirror-mode 1)
      (expect (as-org-fixture--header)
              :to-equal " as-org: ? -> ?  │ C-c C-c commit │ C-c C-k cancel"))
    (expect (as-org--key-for 'as-org) :to-equal "???"))

  (it "leaves C-c C-p, the previous heading, to Org and markdown-mode"
    (dolist (mode '(org-mode markdown-mode))
      (with-temp-buffer
        (funcall mode)
        (let ((binding (key-binding (kbd "C-c C-p"))))
          (as-org-mirror-mode 1)
          (expect (key-binding (kbd "C-c C-p")) :to-be binding))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; as-org-fixture-tests.el ends here
