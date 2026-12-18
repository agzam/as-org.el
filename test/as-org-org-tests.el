;;; as-org-org-tests.el --- Org parser and conversion tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for the Org parser and renderer.  Properties check generated
;;  documents and text; examples pin the syntax and each bug they found.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'as-org)
(require 'as-org-model)
(require 'as-org-org)
(require 'as-org-test-gen)
(require 'as-org-test-spec)

(defun as-org-test-org->md (org)
  "Parse ORG text, render to Markdown."
  (as-org-render 'markdown (as-org-parse 'org org)))

(defun as-org-test-org-roundtrip (org)
  "Parse ORG, render back to Org."
  (as-org-render 'org (as-org-parse 'org org)))

(defun as-org-test-org-types (org)
  "Return the types of the top-level nodes of ORG."
  (mapcar #'as-org-model-type (as-org-model-children (as-org-parse 'org org))))

(defun as-org-test-org-inline-types (org)
  "Return the types of the inline nodes of the first block of ORG."
  (mapcar #'as-org-model-type
          (as-org-model-children (car (as-org-model-children (as-org-parse 'org org))))))

(defconst as-org-test-org-inline-text
  (gen/fmap (lambda (pieces) (apply #'concat pieces))
            (gen/list (gen/elements ["pim" "dax" " " "\t" "*" "/" "~" "=" "+" "-" "." "," ":"
                                     ";" "!" "?" "'" "\"" "(" ")" "[[pim" "][dax" "]]" "]"])))
  "Generator of a line of Org emphasis markers, link brackets and punctuation.")

(defun as-org-test-org-spans (nodes)
  "Return (TYPE START END CHILDREN) for the markup in NODES, named as in Org."
  (seq-keep (lambda (node)
              (when-let* ((type (alist-get (as-org-model-type node)
                                           '((strong . bold) (emphasis . italic) (code . code)
                                             (verbatim . verbatim) (strike . strike-through)
                                             (link . link)))))
                (list type (as-org-model-start node) (as-org-model-end node)
                      (unless (eq type 'link)
                        (as-org-test-org-spans (as-org-model-children node))))))
            nodes))

(defun as-org-test-org-element-spans (objects)
  "Return (TYPE START END CHILDREN) for the markup org-element found in OBJECTS.
START and END count from 0, and END comes before any blanks after the markup."
  (seq-keep (lambda (object)
              (when (memq (org-element-type object)
                          '(bold italic code verbatim strike-through link))
                (list (org-element-type object)
                      (1- (org-element-property :begin object))
                      (- (org-element-property :end object)
                         (org-element-property :post-blank object)
                         1)
                      (unless (eq (org-element-type object) 'link)
                        (as-org-test-org-element-spans (org-element-contents object))))))
            objects))

(defun as-org-test-org-dedent (text node)
  "Return a function that drops the indentation of NODE in TEXT after a newline.
That is the column of NODE, which a block inside a list item has."
  (let* ((start (as-org-model-start node))
         (column (- start 1 (or (cl-position ?\n text :end start :from-end t) -1))))
    (lambda (s) (replace-regexp-in-string (format "\n[ \t]\\{0,%d\\}" column) "\n" s t t))))

(defun as-org-test-org-reads-back (text node depth)
  "Expect the text of NODE in TEXT to parse to NODE, DEPTH levels down."
  (let ((nodes (seq-reduce (lambda (nodes _)
                             (expect (length nodes) :to-equal 1)
                             (as-org-model-children (car nodes)))
                           (number-sequence 2 depth)
                           (as-org-model-children
                            (as-org-parse 'org (funcall (as-org-test-org-dedent text node)
                                                        (substring text (as-org-model-start node)
                                                                   (as-org-model-end node))))))))
    (expect (mapcar #'as-org-test-gen-shape nodes)
            :to-equal (list (as-org-test-gen-shape node)))))

(defun as-org-test-org-inline-sits (text node fix)
  "Expect inline NODE to render as its text in TEXT after FIX, its children too.
FIX is the change the parser makes to values, such as unescaping pipes."
  (let ((source (substring text (as-org-model-start node) (as-org-model-end node))))
    (if (eq (as-org-model-type node) 'linebreak)
        (expect source :to-match "\\`\\\\\\\\[ \t]*\n[ \t]*\\'")
      (expect (funcall fix source) :to-equal (as-org-org-render-node node))))
  (dolist (child (as-org-model-children node))
    (as-org-test-org-inline-sits text child fix)))

(defun as-org-test-org-block-sits (text node)
  "Expect block NODE to cover its own source in TEXT, its children too."
  (as-org-test-org-reads-back text node 1)
  (dolist (child (as-org-model-children node))
    (pcase (as-org-model-type node)
      ('blockquote (as-org-test-org-block-sits text child))
      ('list
       (as-org-test-org-reads-back text child 2)
       ;; The values of the text of an item drop all the indentation.
       (seq-do-indexed (lambda (block i)
                         (if (and (= i 0) (eq (as-org-model-type block) 'paragraph))
                             (dolist (inline (as-org-model-children block))
                               (as-org-test-org-inline-sits
                                text inline (lambda (s) (replace-regexp-in-string "\n[ \t]+" "\n" s))))
                           (as-org-test-org-block-sits text block)))
                       (as-org-model-children child)))
      ('table
       (as-org-test-org-reads-back text child 2)
       (dolist (cell (as-org-model-children child))
         (expect (string-trim (substring text (as-org-model-start cell) (as-org-model-end cell)))
                 :to-equal (as-org-org--render-cell-content cell))
         (dolist (inline (as-org-model-children cell))
           (as-org-test-org-inline-sits
            text inline (lambda (s) (string-replace "\\|" "|" s))))))
      (_ (as-org-test-org-inline-sits text child (as-org-test-org-dedent text node))))))

(defun as-org-test-org-adjacent-texts (node)
  "Return the pairs of adjacent text nodes in the tree of NODE."
  (append (seq-filter (lambda (pair) (and (eq (as-org-model-type (car pair)) 'text)
                                          (eq (as-org-model-type (cadr pair)) 'text)))
                      (seq-mapn #'list (as-org-model-children node)
                                (cdr (as-org-model-children node))))
          (seq-mapcat #'as-org-test-org-adjacent-texts (as-org-model-children node))))

(defconst as-org-test-org-code-body
  (gen/fmap (lambda (lines)
              (mapconcat (lambda (pieces) (concat (apply #'concat pieces) "\n")) lines ""))
            (gen/vector (gen/list (gen/elements [" " "\t" "," "*" "#" "+" "#+" "a" "-"]))
                        0 5))
  "Generator of code block bodies whose lines mix commas, stars and #+.")

(describe "Org syntax"

  (dolist (row as-org-test-syntax)
    (let ((org (nth 1 row))
          (md (nth 2 row)))
      (it (format "writes the Markdown of: %s" (car row))
        (expect (as-org-test-org->md org) :to-equal md))))

  (it "writes verbatim as Markdown code"
    (expect (as-org-test-org->md "=verb=") :to-equal "`verb`"))

  (it "renders an empty quote as its two lines alone"
    (expect (as-org-org-render-node (as-org-model-node 'blockquote))
            :to-equal "#+begin_quote\n#+end_quote"))

  (it "writes one Markdown separator row for a table with many hlines, or none"
    (expect (as-org-test-org->md "| A | B |\n|---+---|\n| 1 | 2 |\n|---+---|\n| 3 | 4 |\n")
            :to-equal "| A | B |\n|---|---|\n| 1 | 2 |\n| 3 | 4 |")
    (expect (as-org-test-org->md "| A | B |\n| 1 | 2 |\n")
            :to-equal "| A | B |\n|---|---|\n| 1 | 2 |"))

  (it "reads an hline with | joiners"
    (expect (mapcar #'as-org-model-type
                    (as-org-model-children
                     (car (as-org-model-children
                           (as-org-parse 'org "| A | B |\n|---|---|\n| 1 | 2 |\n")))))
            :to-equal '(table-row table-separator table-row))))

(describe "Org documents"

  (it "read back as the documents they were written from, each node over its own text"
    (tc/checking "org document" (:num-tests 200 :seed 42)
        [doc as-org-test-gen-document]
      (let* ((text (as-org-render 'org doc))
             (ast (as-org-parse 'org text)))
        (expect (as-org-test-gen-shape ast t) :to-equal (as-org-test-gen-shape doc t))
        (dolist (child (as-org-model-children ast))
          (as-org-test-org-block-sits text child)))))

  (it "read the same blocks when indented, as inside a list item, each node over its own text"
    (tc/checking "org indented" (:num-tests 200 :seed 42)
        [doc as-org-test-gen-document
         indent (gen/elements '(" " "  " "   " "    " "\t" " \t"))]
      (let* ((text (as-org-render 'org doc))
             (moved (mapconcat (lambda (line) (if (string-empty-p line) line (concat indent line)))
                               (split-string text "\n") "\n"))
             (nodes (as-org-org--parse-indented (split-string moved "\n") 0)))
        (expect (mapcar (lambda (node) (as-org-test-gen-shape node t)) nodes)
                :to-equal (mapcar (lambda (node) (as-org-test-gen-shape node t))
                                  (as-org-model-children (as-org-parse 'org text))))
        (dolist (node nodes)
          (as-org-test-org-block-sits moved node)))))

  (it "keep the paragraphs of a quote apart"
    (let ((org "#+begin_quote\na\n\nb\n#+end_quote"))
      (expect (mapcar #'as-org-model-type
                      (as-org-model-children
                       (car (as-org-model-children (as-org-parse 'org org)))))
              :to-equal '(paragraph paragraph))
      (expect (as-org-test-org-roundtrip org) :to-equal org)
      (expect (as-org-test-org->md org) :to-equal "> a\n>\n> b")))

  (it "keep a quote inside a quote"
    (let ((org "#+begin_quote\n#+begin_quote\nx\n#+end_quote\n#+end_quote"))
      (expect (as-org-test-org-types org) :to-equal '(blockquote))
      (expect (as-org-test-org-roundtrip org) :to-equal org)))

  (it "write an empty code block without a blank line"
    (expect (as-org-test-org->md "#+begin_src elisp\n#+end_src\n")
            :to-equal "```elisp\n```")
    (expect (as-org-test-org-roundtrip "#+begin_src elisp\n#+end_src\n")
            :to-equal "#+begin_src elisp\n#+end_src")))

(describe "Org text of any shape"

  (it "parses into model nodes that cover their own text, and settles after one render"
    (tc/checking "org text" (:num-tests 300 :seed 42)
        [text as-org-test-gen-noise]
      (let* ((ast (as-org-parse 'org text))
             (once (as-org-test-org-roundtrip text)))
        (expect ast :to-conform-to :as-org/node)
        (expect (as-org-test-spec-formats ast) :to-equal '(org))
        (expect (list (as-org-model-start ast) (as-org-model-end ast))
                :to-equal (list 0 (length text)))
        (expect (as-org-test-org-adjacent-texts ast) :to-be nil)
        (dolist (child (as-org-model-children ast))
          (as-org-test-org-block-sits text child))
        (seq-mapn (lambda (node next)
                    (expect (substring text (as-org-model-end node) (as-org-model-start next))
                            :to-match "\\`[ \t\n]*\\'"))
                  (as-org-model-children ast) (cdr (as-org-model-children ast)))
        (expect (as-org-test-org-roundtrip once) :to-equal once))))

  (it "keeps every word of the text in its Markdown, and in its Org again"
    (tc/checking "org words" (:num-tests 300 :seed 42)
        [text as-org-test-gen-noise]
      (let ((ast (as-org-parse 'org text)))
        (expect (as-org-test-gen-pims (as-org-render 'markdown ast))
                :to-equal (as-org-test-gen-pims text))
        (expect (as-org-test-gen-pims (as-org-render 'org ast))
                :to-equal (as-org-test-gen-pims text)))))

  (it "reads a block it has no node for, or a stray end line, as a paragraph"
    (expect (as-org-test-org-roundtrip "#+begin_example\nx\n#+end_example\n")
            :to-equal "#+begin_example\nx\n#+end_example")
    (expect (as-org-test-org-types "#+end_src\n") :to-equal '(paragraph)))

  (it "keeps the blocks of an unclosed quote inside the text"
    (let ((text "#+begin_quote\n#+begin_src"))
      (expect (as-org-model-end (car (as-org-model-children
                                      (car (as-org-model-children (as-org-parse 'org text))))))
              :to-equal (length text))))

  (it "reads block keywords in any case, whatever case-fold-search says"
    (let ((case-fold-search nil))
      (expect (as-org-test-org-types "#+BEGIN_SRC R\nx\n#+END_SRC\n\n#+BEGIN_QUOTE\ny\n#+END_QUOTE")
              :to-equal '(code-block blockquote))
      (expect (as-org-test-org-types "a\n#+END_SRC") :to-equal '(paragraph paragraph))
      (expect (as-org-test-org->md "- a\n    - b\n  #+BEGIN_SRC sh\n  x\n      y\n  #+END_SRC")
              :to-equal "- a\n  - b\n\n  ```sh\n  x\n      y\n  ```")))

  (it "keeps the case and the header arguments of a code block language"
    (expect (as-org-test-org->md "#+begin_src R :results output\nx\n#+end_src")
            :to-equal "```R :results output\nx\n```"))

  (it "keeps the lines of a list item that line up under its text"
    (expect (as-org-test-org-types "- a\n  b\n- c") :to-equal '(list))
    (expect (as-org-test-org->md "- a\n  b\n- c") :to-equal "- a\n  b\n- c")
    (expect (as-org-test-org-roundtrip "10. a\n    *b*") :to-equal "1. a\n   *b*"))

  (it "reads the blocks inside a list item"
    (expect (as-org-test-org->md "1. a\n   - b\n     c\n   - d\n\n   e\n2. f")
            :to-equal "1. a\n   - b\n     c\n   - d\n\n   e\n2. f")
    ;; A code block keeps its indentation under its own #+begin_src line.
    (expect (as-org-test-org->md
             "- a\n    - b\n  c\n\n  #+begin_src python\n  def f():\n      pass\n  #+end_src")
            :to-equal "- a\n  - b\n\n  c\n\n  ```python\n  def f():\n      pass\n  ```"))

  (it "reads a bullet that ends its line as a list item"
    (expect (as-org-test-org-types "-") :to-equal '(list))
    (expect (as-org-test-org->md "-\n  - a\n- b") :to-equal "-\n  - a\n- b"))

  (it "keeps the text after a block keyword"
    (expect (as-org-test-org->md "#+begin_quote a\nb\n#+end_quote c")
            :to-equal "#+begin_quote a\nb\n\n#+end_quote c")
    (expect (as-org-model-prop (car (as-org-model-children
                                     (as-org-parse 'org "#+begin_src\n#+end_src x\n#+end_src")))
                               :body)
            :to-equal "#+end_src x\n"))

  (it "places the inline nodes of a cell after an escaped pipe"
    (let* ((text "| \\| *b* |")
           (cell (car (as-org-model-children
                       (car (as-org-model-children
                             (car (as-org-model-children (as-org-parse 'org text)))))))))
      (expect (mapcar (lambda (node) (substring text (as-org-model-start node) (as-org-model-end node)))
                      (as-org-model-children cell))
              :to-equal '("\\| " "*b*")))))

(describe "Org inline markup"

  (it "reads emphasis and links where org-element does"
    (require 'org-element)
    (tc/checking "org inline" (:num-tests 500 :seed 42)
        [text as-org-test-org-inline-text]
      (expect (as-org-test-org-spans (as-org-org--parse-inlines text 0))
              :to-equal (as-org-test-org-element-spans
                         (org-element-parse-secondary-string
                          text '(bold italic code verbatim strike-through link))))))

  (it "reads no markup around nothing"
    (expect (as-org-test-org->md "==") :to-equal "==")
    (expect (as-org-test-org->md "a ** b") :to-equal "a ** b"))

  (it "reads emphasis that ! or ? follows"
    (expect (as-org-test-org->md "*a*! /b/?") :to-equal "**a**! *b*?"))

  (it "reads no emphasis after a bracket or a period, or around a tab"
    (expect (as-org-test-org-inline-types "[*a*]") :to-equal '(text))
    (expect (as-org-test-org-inline-types ".*a*") :to-equal '(text))
    (expect (as-org-test-org-inline-types "*\ta*") :to-equal '(text)))

  (it "closes emphasis at the first marker that may close it"
    (expect (as-org-test-org->md "*a*b c*") :to-equal "**a*b c**"))

  (it "reads no link whose target holds a bracket"
    (expect (as-org-test-org-inline-types "[[a]b]]") :to-equal '(text))
    (expect (as-org-test-org->md "[[a] b [[c][d]]") :to-equal "[[a] b [d](c)"))

  (it "reads \\\\ at the end of a line as a line break"
    (expect (as-org-test-org-inline-types "a\\\\\n  b") :to-equal '(text linebreak text))
    (expect (as-org-test-org->md "a\\\\\n  b") :to-equal "a  \nb")
    (expect (as-org-test-org-inline-types "a\\\\\\\nb") :to-equal '(text))
    (expect (as-org-test-org-inline-types "a\\\\") :to-equal '(text))))

(describe "Org tables"

  (it "read the text after the last pipe of a row as a cell"
    (expect (as-org-test-org-roundtrip "| a | b") :to-equal "| a | b |")
    (expect (as-org-test-org-roundtrip "|") :to-equal "|   |"))

  (it "write a pipe in a cell escaped"
    (expect (as-org-test-org-roundtrip "| a \\| b |") :to-equal "| a \\| b |"))

  (it "read a row with a hyphen or with empty cells as a row, not a rule"
    (expect (mapcar #'as-org-model-type
                    (as-org-model-children
                     (car (as-org-model-children (as-org-parse 'org "| a-b |\n|   |\n|---|")))))
            :to-equal '(table-row table-row table-separator)))

  (it "write a table of rules alone as an empty header row and a rule, as GFM needs a header"
    (expect (as-org-test-org->md "|---+---|") :to-equal "|  |\n|---|"))

  (it "line up their rows"
    (tc/checking "org table" (:num-tests 200 :seed 42)
        [table as-org-test-gen-table]
      (let ((lines (split-string (as-org-render 'org (as-org-model-document :children (list table)))
                                 "\n")))
        (expect (length (seq-uniq (mapcar #'string-width lines))) :to-equal 1)))))

(describe "Org code-block escaping"

  (it "puts a comma before body lines Org would read as markup"
    (let ((ast (as-org-model-document
                :children (list (as-org-model-code-block
                                 :language "org"
                                 :body "* x\n  #+end_src\n,* y\n#c\nplain\n")))))
      (expect (as-org-render 'org ast)
              :to-equal
              "#+begin_src org\n,* x\n  ,#+end_src\n,,* y\n#c\nplain\n#+end_src")))

  (it "drops one comma from each escaped line on parse"
    (let* ((ast (as-org-parse
                 'org
                 "#+begin_src org\n,* x\n  ,#+end_src\n,,* y\n#c\nplain\n#+end_src\n"))
           (cb (car (as-org-model-children ast))))
      (expect (as-org-model-prop cb :body)
              :to-equal "* x\n  #+end_src\n,* y\n#c\nplain\n")))

  (it "escapes and unescapes as org-src does"
    (require 'org-src)
    (tc/checking "org escaping" (:num-tests 300 :seed 42)
        [body as-org-test-org-code-body]
      (expect (as-org-org--escape-code body) :to-equal (org-escape-code-in-string body))
      (expect (as-org-org--unescape-code body) :to-equal (org-unescape-code-in-string body))
      (expect (as-org-org--unescape-code (as-org-org--escape-code body)) :to-equal body))))

(provide 'as-org-org-tests)

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; as-org-org-tests.el ends here
