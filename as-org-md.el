;;; as-org-md.el --- Markdown parser and renderer of as-org -*- lexical-binding: t; package-lint-main-file: "as-org.el"; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Read Markdown into the document tree of as-org-model.el, with the
;; tree-sitter grammars markdown and markdown-inline, and write the
;; tree back out as Markdown.

;;; Code:

(require 'cl-lib)
(require 'treesit)
(require 'as-org-model)

;;;; Grammar availability

(defconst as-org-md--grammar-recipes
  '((markdown "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
              "split_parser" "tree-sitter-markdown/src")
    (markdown-inline "https://github.com/tree-sitter-grammars/tree-sitter-markdown"
                     "split_parser" "tree-sitter-markdown-inline/src"))
  "Install recipes for the tree-sitter grammars of the Markdown parser.
Both grammars live in one repository; the block and inline parsers
are built from different subdirectories.")

(defun as-org-md--ensure-grammars ()
  "Signal a clear error when required tree-sitter grammars are missing.
Without this check a missing grammar surfaces as an opaque dlopen
failure from `treesit-parser-create'."
  (when-let* ((missing (cl-remove-if #'treesit-language-available-p
                                     '(markdown markdown-inline))))
    (user-error "Missing tree-sitter grammar(s): %s.  \
Run M-x as-org-md-install-grammars"
                (mapconcat #'symbol-name missing ", "))))

;;;###autoload
(defun as-org-md-install-grammars ()
  "Install the tree-sitter grammars required for Markdown parsing.
Skips grammars that are already available."
  (interactive)
  (let ((treesit-language-source-alist
         (append as-org-md--grammar-recipes
                 (bound-and-true-p treesit-language-source-alist))))
    (dolist (lang '(markdown markdown-inline))
      (unless (treesit-language-available-p lang)
        (treesit-install-language-grammar lang))))
  (message "as-org: markdown grammars ready"))

;;;; Tree-sitter helpers

(defun as-org-md--nodes-in-range (root start end)
  "Return the named children of ROOT that lie between START and END."
  (seq-filter (lambda (child)
                (and (<= start (treesit-node-start child))
                     (<= (treesit-node-end child) end)))
              (treesit-node-children root t)))

(defun as-org-md--child-by-type (node type)
  "Return the first named child of NODE whose type is TYPE."
  (seq-find (lambda (child) (string= (treesit-node-type child) type))
            (treesit-node-children node t)))

(defun as-org-md--children-by-type (node type)
  "Return the children of NODE, named or not, whose type is TYPE."
  (seq-filter (lambda (child) (string= (treesit-node-type child) type))
              (treesit-node-children node)))

(defun as-org-md--content-range (node delimiter-type)
  "Return (START . END) of the content of NODE between its delimiters.
The delimiters are the children of DELIMITER-TYPE: the first half of
them opens the content, the second half closes it."
  (let* ((delims (as-org-md--children-by-type node delimiter-type))
         (mid (/ (length delims) 2)))
    (when (<= 2 (length delims))
      (cons (treesit-node-end (nth (1- mid) delims))
            (treesit-node-start (nth mid delims))))))

;;;; Parser - public API

(defun as-org-md-parse (text)
  "Parse Markdown TEXT into a document tree.
The positions of the nodes are offsets into TEXT, counted from 0."
  (as-org-md--ensure-grammars)
  (with-temp-buffer
    (insert text)
    ;; tree-sitter-markdown misreads a block that ends the input without a
    ;; newline: a closing fence stays open, a thematic break becomes text.
    (unless (string-suffix-p "\n" text)
      (insert "\n"))
    (let* ((block-parser (treesit-parser-create 'markdown))
           (inline-parser (treesit-parser-create 'markdown-inline))
           (block-root (treesit-parser-root-node block-parser))
           (inline-root (treesit-parser-root-node inline-parser))
           (buf-text (buffer-string)))
      ;; Prepend a NUL so (substring text buf-pos) works directly with
      ;; tree-sitter's 1-based buffer positions during parsing.
      ;; The final AST positions are shifted to 0-based via
      ;; as-org-md--shift-positions before returning.
      (let* ((nul-text (concat "\0" buf-text))
             (ast (as-org-model-document
                   :start 1 :end (1+ (length text))
                   :source-format 'markdown
                   :children (as-org-md--process-block-children
                              block-root inline-root
                              nul-text))))
        (as-org-md--shift-positions ast -1 (length text))))))

;;;; Position normalization

(defun as-org-md--shift-positions (node offset limit)
  "Shift all :start/:end positions in NODE tree by OFFSET, capped at LIMIT."
  (let ((start (as-org-model-start node))
        (end (as-org-model-end node))
        (children (as-org-model-children node))
        (props (as-org-model-props node)))
    (list :type (as-org-model-type node)
          :start (when start (min limit (+ start offset)))
          :end (when end (min limit (+ end offset)))
          :source-format (as-org-model-source-format node)
          :children (mapcar (lambda (c)
                              (as-org-md--shift-positions c offset limit))
                            children)
          :props (as-org-md--shift-props props offset limit))))

(defun as-org-md--shift-props (props offset limit)
  "Shift any node-valued entries in PROPS by OFFSET, capped at LIMIT."
  (when props
    (let (result)
      (cl-loop for (k v) on props by #'cddr
               do (push k result)
                  (push (if (as-org-model-node-p v)
                            (as-org-md--shift-positions v offset limit)
                          v)
                        result))
      (nreverse result))))

;;;; Block-level processing

(defun as-org-md--content-node-p (type)
  "Return non-nil if TYPE is a content block node type.
Front matter, HTML blocks, link reference definitions and the text that
tree-sitter fails to parse are content too: they pass through verbatim."
  (member type '("section" "atx_heading" "setext_heading" "paragraph" "list"
                 "list_item" "fenced_code_block" "indented_code_block" "block_quote"
                 "thematic_break" "pipe_table" "html_block" "link_reference_definition"
                 "minus_metadata" "plus_metadata" "ERROR")))

(defun as-org-md--process-block-children (parent inline-root text)
  "Process named children of PARENT, unwrapping sections transparently.
INLINE-ROOT is the inline tree-sitter root.  TEXT is the buffer text
\(NUL-prefixed so positions are 1-based)."
  (let (result)
    (dolist (child (treesit-node-children parent t))
      (let ((type (treesit-node-type child)))
        (when (as-org-md--content-node-p type)
          (if (string= type "section")
              (dolist (sub (as-org-md--process-block-children
                           child inline-root text))
                (push sub result))
            (when-let* ((node (as-org-md--process-block
                               child inline-root text)))
              (push node result))))))
    (nreverse result)))

(defun as-org-md--process-block (node inline-root text)
  "Convert a block-level treesit NODE to a model node.
INLINE-ROOT is the inline tree-sitter root; TEXT is the source string.
The model node ends before the newlines that tree-sitter counts as its own."
  (when-let* ((block (as-org-md--block-node node inline-root text)))
    (as-org-model-node (as-org-model-type block)
                       :start (as-org-model-start block)
                       :end (as-org-md--trim-end text (as-org-model-start block)
                                                 (as-org-model-end block))
                       :source-format 'markdown
                       :children (as-org-model-children block)
                       :props (as-org-model-props block))))

(defun as-org-md--trim-end (text start end)
  "Return END moved back over the newlines that end TEXT between START and END."
  (if (and (< start end) (= (aref text (1- end)) ?\n))
      (as-org-md--trim-end text start (1- end))
    end))

(defun as-org-md--block-node (node inline-root text)
  "Return the model node of the block-level treesit NODE.
INLINE-ROOT is the inline tree-sitter root; TEXT is the source string."
  (let ((type (treesit-node-type node))
        (start (treesit-node-start node))
        (end (treesit-node-end node)))
    (pcase type
      ("atx_heading"
       (as-org-md--process-heading node inline-root text))
      ("setext_heading"
       (as-org-model-heading
        :level (if (as-org-md--child-by-type node "setext_h1_underline") 1 2)
        :children (when-let* ((para (as-org-md--child-by-type node "paragraph")))
                    (as-org-md--inline-children para inline-root text))
        :start start :end end :source-format 'markdown))
      ("paragraph"
       (as-org-md--process-paragraph node inline-root text))
      ("list"
       (as-org-md--process-list node inline-root text))
      ("fenced_code_block"
       (as-org-md--process-code-block node text))
      ("indented_code_block"
       (as-org-md--process-indented-code node text))
      ("block_quote"
       (as-org-md--process-blockquote node inline-root text))
      ("pipe_table"
       (as-org-md--process-table node inline-root text))
      ("thematic_break"
       (as-org-model-horiz-rule
        :start start :end end :source-format 'markdown))
      (_
       (as-org-model-passthrough
        :text (string-trim-right
               (as-org-md--slice text start end (as-org-md--holes node)) "\n")
        :start start :end end :source-format 'markdown)))))

(defun as-org-md--holes (node)
  "Return (START . END) of each block_continuation inside NODE, in order.
A block_continuation is the prefix of a line that its containers own, such
as the indentation of a list item or the \"> \" of a quote."
  (seq-mapcat (lambda (child)
                (if (string= (treesit-node-type child) "block_continuation")
                    (list (cons (treesit-node-start child) (treesit-node-end child)))
                  (as-org-md--holes child)))
              (treesit-node-children node t)))

(defun as-org-md--inline-children (node inline-root text)
  "Return inline children list parsed from NODE's \"inline\" child, or nil.
INLINE-ROOT is the inline tree-sitter root; TEXT is the source string."
  (when-let* ((inline-node (as-org-md--child-by-type node "inline")))
    (as-org-md--process-inlines inline-node inline-root text)))

(defun as-org-md--heading-level (node)
  "Return heading level (1-6) for an atx_heading NODE."
  (if-let* ((marker (treesit-node-child node 0))
            (mtype (treesit-node-type marker))
            ((string-match "atx_h\\([1-6]\\)_marker" mtype)))
      (string-to-number (match-string 1 mtype))
    1))

(defun as-org-md--process-heading (node inline-root text)
  "Process an atx_heading NODE.
INLINE-ROOT and TEXT are forwarded to inline parsing."
  (as-org-model-heading
   :level (as-org-md--heading-level node)
   :children (as-org-md--inline-children node inline-root text)
   :start (treesit-node-start node)
   :end (treesit-node-end node)
   :source-format 'markdown))

(defun as-org-md--process-paragraph (node inline-root text)
  "Process a paragraph NODE.
INLINE-ROOT and TEXT are forwarded to inline parsing."
  (as-org-model-paragraph
   :children (as-org-md--inline-children node inline-root text)
   :start (treesit-node-start node)
   :end (treesit-node-end node)
   :source-format 'markdown))

(defun as-org-md--process-list (node inline-root text)
  "Process a list NODE.
INLINE-ROOT and TEXT are forwarded to inline parsing."
  (let* ((start (treesit-node-start node))
         (end (treesit-node-end node))
         (items (as-org-md--children-by-type node "list_item"))
         (ordered (when (car items)
                    (not (null (as-org-md--child-by-type
                                (car items) "list_marker_dot")))))
         (children (mapcar (lambda (item)
                             (as-org-md--process-list-item
                              item inline-root text))
                           items)))
    (as-org-model-list
     :ordered ordered :children children
     :start start :end end :source-format 'markdown)))

(defun as-org-md--list-item-checkbox (node)
  "Return checkbox state for NODE: `checked', `unchecked', or nil."
  (cond ((as-org-md--child-by-type node "task_list_marker_checked")
         'checked)
        ((as-org-md--child-by-type node "task_list_marker_unchecked")
         'unchecked)))

(defun as-org-md--process-list-item (node inline-root text)
  "Process a list_item NODE into a `list-item' with all of its blocks.
Its first paragraph is the text of the item.  INLINE-ROOT and TEXT are
forwarded to the parsing of the blocks."
  (as-org-model-list-item
   :checkbox (as-org-md--list-item-checkbox node)
   :children (as-org-md--process-block-children node inline-root text)
   :start (treesit-node-start node)
   :end (treesit-node-end node)
   :source-format 'markdown))

(defun as-org-md--process-indented-code (node text)
  "Return the `code-block' of an indented_code_block NODE in TEXT.
After the first line, each line loses the prefix of its containers, as
wide as the column of NODE; then each loses the four columns of code."
  (let* ((start (treesit-node-start node))
         (column (- start 1 (or (cl-position ?\n text :end start :from-end t) 0)))
         (lines (split-string (substring text start (treesit-node-end node)) "\n"))
         (body (mapcar (lambda (line)
                         (substring line (if (string-match "\\` \\{0,3\\}\t\\|\\` \\{1,4\\}" line)
                                             (match-end 0)
                                           0)))
                       (cons (car lines)
                             (mapcar (lambda (line) (substring line (min column (length line))))
                                     (cdr lines)))))
         (last (cl-position-if-not (lambda (line) (string-empty-p (string-trim line)))
                                   body :from-end t)))
    (as-org-model-code-block
     :language nil
     :body (mapconcat (lambda (line) (concat line "\n")) (seq-take body (1+ (or last -1))) "")
     :start start :end (treesit-node-end node) :source-format 'markdown)))

(defun as-org-md--process-code-block (node text)
  "Process a fenced_code_block NODE, whose body comes from TEXT.
The body leaves out the prefix that the containers of NODE own on each
line, such as the indentation of a list item."
  (let* ((start (treesit-node-start node))
         (end (treesit-node-end node))
         (info (as-org-md--child-by-type node "info_string"))
         ;; The whole info string, as Org keeps the header arguments too
         (language (when-let* ((info)
                               (text (string-trim (treesit-node-text info t)))
                               ((not (string-empty-p text))))
                     text))
         (content-node (as-org-md--child-by-type
                        node "code_fence_content"))
         (raw-body (if content-node
                       (as-org-md--slice text (treesit-node-start content-node)
                                         (treesit-node-end content-node)
                                         (as-org-md--holes content-node))
                     ""))
         (body (if (or (string-empty-p raw-body)
                       (string-suffix-p "\n" raw-body))
                   raw-body
                 (concat raw-body "\n"))))
    (as-org-model-code-block
     :language language :body body
     :start start :end end :source-format 'markdown)))

(defun as-org-md--process-blockquote (node inline-root text)
  "Process a block_quote NODE.
INLINE-ROOT and TEXT are forwarded to inline parsing."
  (let* ((start (treesit-node-start node))
         (end (treesit-node-end node))
         (content-children
          (seq-filter
           (lambda (c)
             (as-org-md--content-node-p (treesit-node-type c)))
           (treesit-node-children node t)))
         (children
          (seq-remove
           #'null
           (mapcar (lambda (c)
                     (as-org-md--process-block c inline-root text))
                   content-children))))
    (as-org-model-blockquote
     :children children
     :start start :end end :source-format 'markdown)))

;;;; Table processing

(defun as-org-md--process-table (node inline-root text)
  "Process a pipe_table NODE.
INLINE-ROOT and TEXT are forwarded to cell inline parsing."
  (let ((alignments nil)
        (children nil))
    (dolist (child (treesit-node-children node t))
      (pcase (treesit-node-type child)
        ("pipe_table_header"
         (push (as-org-md--process-table-row child inline-root text)
               children))
        ("pipe_table_delimiter_row"
         (setq alignments (as-org-md--table-alignments child))
         (push (as-org-model-table-separator
                :start (treesit-node-start child)
                :end (treesit-node-end child)
                :source-format 'markdown)
               children))
        ("pipe_table_row"
         (push (as-org-md--process-table-row child inline-root text)
               children))))
    (as-org-model-table
     :alignments alignments
     :children (nreverse children)
     :start (treesit-node-start node)
     :end (treesit-node-end node)
     :source-format 'markdown)))

(defun as-org-md--process-table-row (node inline-root text)
  "Convert a pipe_table_header/pipe_table_row NODE to a `table-row'.
INLINE-ROOT and TEXT are forwarded to cell inline parsing."
  (let ((cells
         (cl-loop for c in (treesit-node-children node t)
                  when (string= (treesit-node-type c) "pipe_table_cell")
                  collect (as-org-md--process-table-cell
                           c inline-root text))))
    (as-org-model-table-row
     :children cells
     :start (treesit-node-start node)
     :end (treesit-node-end node)
     :source-format 'markdown)))

(defun as-org-md--process-table-cell (node inline-root text)
  "Convert a pipe_table_cell NODE to a `table-cell'.
The cell text, from TEXT, is trimmed, and its inline children come from
INLINE-ROOT.  A \\| in their values becomes |; the renderer escapes it
again."
  (let* ((start (treesit-node-start node))
         (end (treesit-node-end node))
         (raw (substring text start end))
         (trimmed (string-trim raw))
         (lead (- (length raw) (length (string-trim-left raw))))
         (trail (- (length raw) (length (string-trim-right raw))))
         (inner-start (+ start lead))
         (inner-end (- end trail))
         (children
          (if (string-empty-p trimmed)
              nil
            (let* ((nodes (as-org-md--nodes-in-range
                           inline-root inner-start inner-end))
                   (raw-children (as-org-md--fill-text-gaps
                                  nodes inner-start inner-end text)))
              (mapcar #'as-org-md--unescape-cell-pipes
                      raw-children)))))
    (as-org-model-table-cell
     :children children
     :start start :end end :source-format 'markdown)))

(defun as-org-md--unescape-cell-pipes (node)
  "Return NODE with \\| as | in its text and code values, its children too.
GFM unescapes a pipe of a cell inside any inline span.  An escape the
inline grammar parsed apart, a `passthrough' of \\|, becomes text."
  (pcase (as-org-model-type node)
    ((or 'text 'code)
     (as-org-model-node (as-org-model-type node)
                        :start (as-org-model-start node)
                        :end (as-org-model-end node)
                        :source-format 'markdown
                        :props (list :value (string-replace
                                             "\\|" "|" (as-org-model-prop node :value)))))
    ('passthrough
     (if (equal (as-org-model-prop node :text) "\\|")
         (as-org-model-text :value "|"
                            :start (as-org-model-start node)
                            :end (as-org-model-end node)
                            :source-format 'markdown)
       node))
    (_ (as-org-model-node (as-org-model-type node)
                          :start (as-org-model-start node)
                          :end (as-org-model-end node)
                          :source-format 'markdown
                          :children (mapcar #'as-org-md--unescape-cell-pipes
                                            (as-org-model-children node))
                          :props (as-org-model-props node)))))

(defun as-org-md--render-cell-child (child)
  "Render CHILD of a table cell, with each `|' as `\\|'.
A `passthrough' child already holds its escapes and stays as it is."
  (let ((rendered (as-org-md--render-node child)))
    (if (eq (as-org-model-type child) 'passthrough)
        rendered
      (replace-regexp-in-string "|" "\\\\|" rendered))))

(defun as-org-md--table-alignments (delimiter-row)
  "Extract column alignments from DELIMITER-ROW.
DELIMITER-ROW is a pipe_table_delimiter_row tree-sitter node.
Returns list of `:left', `:right', `:center', or `:default'."
  (cl-loop for cell in (treesit-node-children delimiter-row t)
           when (string= (treesit-node-type cell)
                         "pipe_table_delimiter_cell")
           collect
           (let* ((kids (treesit-node-children cell))
                  (types (mapcar #'treesit-node-type kids))
                  (has-left (member "pipe_table_align_left" types))
                  (has-right (member "pipe_table_align_right" types)))
             (cond ((and has-left has-right) :center)
                   (has-left :left)
                   (has-right :right)
                   (t :default)))))

;;;; Inline processing

(defun as-org-md--process-inlines (inline-node inline-root text)
  "Build the inline model nodes of the text that INLINE-NODE spans.
INLINE-ROOT gives the inline elements; the text between them becomes
text nodes, taken from TEXT."
  (let* ((start (treesit-node-start inline-node))
         (end (treesit-node-end inline-node))
         (nodes (as-org-md--nodes-in-range inline-root start end))
         (holes (mapcar (lambda (c)
                          (cons (treesit-node-start c) (treesit-node-end c)))
                        (as-org-md--children-by-type
                         inline-node "block_continuation"))))
    (as-org-md--fill-text-gaps nodes start end text holes)))

(defun as-org-md--slice (text start end holes)
  "Return TEXT from START to END without the characters in HOLES.
HOLES lists (START . END) ranges in ascending order, such as the \"> \"
that opens each continuation line of a quoted paragraph."
  (let ((bounds (append (list start)
                        (seq-mapcat (lambda (hole)
                                      (when (and (< (car hole) end)
                                                 (< start (cdr hole)))
                                        (list (max start (car hole))
                                              (min end (cdr hole)))))
                                    holes)
                        (list end))))
    (mapconcat (pcase-lambda (`(,from ,to)) (substring text from to))
               (seq-partition bounds 2) "")))

(defun as-org-md--fill-text-gaps (nodes start end text &optional holes)
  "Build a list of inline children: NODES, and text nodes between them.
START and END bound the range to fill, and TEXT holds its text.  Text
in HOLES, block continuation markers, stays out of the values."
  (let ((result nil)
        (pos start)
        (sorted (sort (copy-sequence nodes)
                      (lambda (a b)
                        (< (treesit-node-start a)
                           (treesit-node-start b))))))
    (dolist (node sorted)
      (let ((ns (treesit-node-start node))
            (ne (treesit-node-end node)))
        (when (< pos ns)
          (push (as-org-model-text
                 :value (as-org-md--slice text pos ns holes)
                 :start pos :end ns :source-format 'markdown)
                result))
        (push (as-org-md--process-inline-node node text holes) result)
        (setq pos ne)))
    (when (< pos end)
      (push (as-org-model-text
             :value (as-org-md--slice text pos end holes)
             :start pos :end end :source-format 'markdown)
            result))
    (nreverse result)))

(defun as-org-md--process-inline-node (node text &optional holes)
  "Convert an inline treesit NODE to a model node.
Values come from TEXT, without the characters in HOLES."
  (let ((type (treesit-node-type node))
        (start (treesit-node-start node))
        (end (treesit-node-end node)))
    (pcase type
      ("strong_emphasis"
       (as-org-md--process-emphasis node text 'strong holes))
      ("emphasis"
       (as-org-md--process-emphasis node text 'emphasis holes))
      ("code_span"
       (let* ((range (as-org-md--content-range node "code_span_delimiter"))
              (value (if range
                         (as-org-md--slice text (car range) (cdr range) holes)
                       "")))
         (as-org-model-code
          :value value :start start :end end :source-format 'markdown)))
      ("hard_line_break"
       (as-org-model-linebreak :start start :end end :source-format 'markdown))
      ("inline_link"
       (let* ((lt (as-org-md--child-by-type node "link_text"))
              (ld (as-org-md--child-by-type node "link_destination"))
              (desc (when lt (as-org-md--slice text (treesit-node-start lt)
                                               (treesit-node-end lt) holes)))
              (url (when ld (treesit-node-text ld t)))
              (children (unless (member desc '(nil ""))
                          (list (as-org-model-text
                                 :value desc
                                 :start (treesit-node-start lt)
                                 :end (treesit-node-end lt)
                                 :source-format 'markdown)))))
         (as-org-model-link
          :url url :children children
          :start start :end end :source-format 'markdown)))
      ("image"
       (let* ((desc (as-org-md--child-by-type node "image_description"))
              (dest (as-org-md--child-by-type node "link_destination"))
              (alt (when desc (as-org-md--slice text (treesit-node-start desc)
                                                (treesit-node-end desc) holes)))
              (url (when dest (treesit-node-text dest t))))
         (as-org-model-image
          :url url :alt alt
          :start start :end end :source-format 'markdown)))
      ("strikethrough"
       (if (as-org-md--flanked-p node text)
           (as-org-model-strike
            :children (as-org-md--strike-children node text holes)
            :start start :end end :source-format 'markdown)
         (as-org-model-text
          :value (as-org-md--slice text start end holes)
          :start start :end end :source-format 'markdown)))
      (_
       (as-org-model-passthrough
        :text (as-org-md--slice text start end holes)
        :start start :end end :source-format 'markdown)))))

(defun as-org-md--flanked-p (node text)
  "Return nil when whitespace opens or closes the content of NODE in TEXT.
GFM looks past the whole run of tildes on each side; tree-sitter-markdown
splits a run, and takes ~~a ~~ for the strikethrough of \"a ~\"."
  (if-let* ((range (as-org-md--content-range node "emphasis_delimiter")))
      (let ((first (cl-loop for i from (car range) below (cdr range)
                            unless (= (aref text i) ?~) return (aref text i)))
            (last (cl-loop for i downfrom (1- (cdr range)) to (car range)
                           unless (= (aref text i) ?~) return (aref text i))))
        (and first
             (not (memq first '(?\s ?\t ?\n)))
             (not (memq last '(?\s ?\t ?\n)))))
    t))

(defun as-org-md--strike-children (node text holes)
  "Return the inline children of a strikethrough NODE.
The grammar reads ~~x~~ as one strikethrough inside another and ~x~ as
one; both give the children of x.  TEXT and HOLES as in
`as-org-md--fill-text-gaps'."
  (let* ((range (as-org-md--content-range node "emphasis_delimiter"))
         (cs (if range (car range) (treesit-node-start node)))
         (ce (if range (cdr range) (treesit-node-end node)))
         (nested (seq-remove (lambda (c)
                               (string= (treesit-node-type c) "emphasis_delimiter"))
                             (treesit-node-children node)))
         (inner (car nested)))
    (if (and inner (null (cdr nested))
             (string= (treesit-node-type inner) "strikethrough")
             (= (treesit-node-start inner) cs)
             (= (treesit-node-end inner) ce))
        (as-org-md--strike-children inner text holes)
      (as-org-md--fill-text-gaps nested cs ce text holes))))

(defun as-org-md--process-emphasis (node text kind &optional holes)
  "Process strong_emphasis or emphasis NODE into KIND model node.
KIND is `strong' or `emphasis'.  Values come from TEXT, without the
characters in HOLES."
  (let* ((start (treesit-node-start node))
         (end (treesit-node-end node))
         (range (as-org-md--content-range node "emphasis_delimiter"))
         (cs (if range (car range) start))
         (ce (if range (cdr range) end))
         (nested (seq-remove
                  (lambda (c)
                    (string= (treesit-node-type c) "emphasis_delimiter"))
                  (treesit-node-children node)))
         (children (as-org-md--fill-text-gaps nested cs ce text holes)))
    (as-org-model-node kind
                       :children children
                       :start start :end end
                       :source-format 'markdown)))

;;;; Renderer - public API

(defun as-org-md-render (ast)
  "Render model AST to Markdown format string."
  (as-org-md--render-node ast))

(defun as-org-md--render-node (node)
  "Render a single model NODE to Markdown."
  (pcase (as-org-model-type node)
    ('document
     (as-org-md--render-blocks (as-org-model-children node)))
    ('heading
     (let ((level (or (as-org-model-prop node :level) 1)))
       (concat (make-string level ?#) " "
               (as-org-md--render-children node))))
    ('paragraph (as-org-md--render-children node))
    ('text (as-org-model-prop node :value))
    ('strong (concat "**" (as-org-md--render-children node) "**"))
    ('emphasis (concat "*" (as-org-md--render-children node) "*"))
    ('code (concat "`" (as-org-model-prop node :value) "`"))
    ('verbatim (concat "`" (as-org-model-prop node :value) "`"))
    ('strike (concat "~~" (as-org-md--render-children node) "~~"))
    ('link
     (let ((url (or (as-org-model-prop node :url) ""))
           (desc (as-org-md--render-children node)))
       (format "[%s](%s)" desc url)))
    ('image
     (let ((url (or (as-org-model-prop node :url) ""))
           (alt (or (as-org-model-prop node :alt) "")))
       (format "![%s](%s)" alt url)))
    ('linebreak "  \n")
    ('code-block
     (let* ((lang (or (as-org-model-prop node :language) ""))
            (body (or (as-org-model-prop node :body) ""))
            (fence (as-org-md--fence body)))
       (concat fence lang "\n" body
               (if (or (string-empty-p body) (string-suffix-p "\n" body)) "" "\n")
               fence)))
    ('list (as-org-md--render-list node))
    ('list-item (as-org-md--render-list-item node "- "))
    ('table (as-org-md--render-table node))
    ('blockquote
     (mapconcat (lambda (line) (if (string-empty-p line) ">" (concat "> " line)))
                (split-string (as-org-md--render-blocks (as-org-model-children node))
                              "\n")
                "\n"))
    ('horiz-rule "---")
    ('passthrough
     (string-trim-right (or (as-org-model-prop node :text) "") "\n"))
    (_ (or (as-org-model-prop node :text)
           (as-org-md--render-children node)))))

(defun as-org-md--fence (body)
  "Return a backtick fence longer than any backtick run in BODY.
tree-sitter-markdown closes a fence at a long enough run anywhere in a
line, not only at the start as CommonMark does."
  (make-string (seq-reduce (lambda (n run) (max n (1+ (length run))))
                           (split-string body "[^`]+" t)
                           3)
               ?`))

(defun as-org-md--render-blocks (nodes)
  "Render block-level NODES, separated by blank lines."
  (as-org-model-render-blocks nodes #'as-org-md--render-node))

(defun as-org-md--render-children (node)
  "Render children of NODE concatenated."
  (mapconcat #'as-org-md--render-node
             (as-org-model-children node) ""))

(defun as-org-md--render-list (node)
  "Render a list NODE."
  (let ((ordered (as-org-model-prop node :ordered)))
    (mapconcat #'identity
               (seq-map-indexed (lambda (item i)
                                  (as-org-md--render-list-item
                                   item (if ordered (format "%d. " (1+ i)) "- ")))
                                (as-org-model-children node))
               "\n")))

(defun as-org-md--render-list-item (node marker)
  "Render the list-item NODE after MARKER."
  (as-org-model-render-item node marker
                            (pcase (as-org-model-prop node :checkbox)
                              ('checked "[x] ")
                              ('unchecked "[ ] ")
                              (_ ""))
                            #'as-org-md--render-node))

(defun as-org-md--render-cell-content (cell)
  "Render the inline children of CELL, with each bare `|' as `\\|'.
A `passthrough' child already holds its escapes and stays as it is."
  (mapconcat #'as-org-md--render-cell-child
             (as-org-model-children cell) ""))

(defun as-org-md--alignment-dashes (align width)
  "Return separator dashes for ALIGN at column WIDTH.
WIDTH is the column content width; the emitted segment has WIDTH+2
characters total (matching the cell's outer padding of one space)."
  (let* ((total (max 3 (+ width 2)))
         (dashes (make-string total ?-)))
    (pcase align
      (:left  (concat ":" (substring dashes 1)))
      (:right (concat (substring dashes 0 (1- total)) ":"))
      (:center (concat ":" (substring dashes 1 (1- total)) ":"))
      (_ dashes))))

(defun as-org-md--render-table (node)
  "Render a `table' NODE as a GFM table.
Cells get one space of padding and no column alignment, as people write
them by hand.  GFM has one separator row, right after the header, so the
other separators go, and a missing one is added."
  (let* ((children (as-org-model-children node))
         (rows-only (or (cl-remove-if
                         (lambda (c)
                           (eq (as-org-model-type c) 'table-separator))
                         children)
                        ;; A table of rules alone gets an empty header row:
                        ;; GFM has no table without one, and a table with no
                        ;; text in the mirror would be deleted on commit.
                        (list (as-org-model-table-row
                               :children (list (as-org-model-table-cell))))))
         (effective
          (let (acc inserted)
            (dolist (c rows-only)
              (push c acc)
              (when (and (not inserted)
                         (eq (as-org-model-type c) 'table-row))
                (push (as-org-model-table-separator
                       :source-format 'markdown)
                      acc)
                (setq inserted t)))
            (nreverse acc)))
         (first-row (car rows-only))
         (header-widths
          (when first-row
            (mapcar (lambda (cell)
                      (string-width
                       (as-org-md--render-cell-content cell)))
                    (as-org-model-children first-row))))
         (ncols (length header-widths))
         (alignments (or (as-org-model-prop node :alignments)
                         (make-list ncols :default))))
    (mapconcat
     (lambda (child)
       (pcase (as-org-model-type child)
         ('table-row
          (concat "| "
                  (mapconcat #'as-org-md--render-cell-content
                             (as-org-model-children child)
                             " | ")
                  " |"))
         ('table-separator
          (concat "|"
                  (mapconcat
                   (lambda (pair)
                     (as-org-md--alignment-dashes
                      (car pair) (cdr pair)))
                   (cl-mapcar #'cons alignments header-widths)
                   "|")
                  "|"))))
     effective
     "\n")))

(provide 'as-org-md)
;;; as-org-md.el ends here

