;;; as-org-model.el --- Document tree of as-org -*- lexical-binding: t; package-lint-main-file: "as-org.el"; -*-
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

;; The document tree that the Markdown and Org parsers build and the
;; renderers write out.  A node is a plist with :type, :start, :end,
;; :source-format, :children and :props; :start and :end are offsets
;; into the parsed text.

;;; Code:

(require 'cl-lib)

;;;; Core constructor

(defun as-org-model-node (type &rest args)
  "Create a model node of TYPE.
ARGS accepts :start, :end, :source-format, :children, :props."
  (list :type type
        :start (plist-get args :start)
        :end (plist-get args :end)
        :source-format (plist-get args :source-format)
        :children (plist-get args :children)
        :props (plist-get args :props)))

;;;; Predicate

(defun as-org-model-node-p (node)
  "Return non-nil if NODE is a model node."
  (and (listp node)
       (plist-get node :type)
       t))

;;;; Accessors

(defun as-org-model-type (node)
  "Return the type symbol of NODE."
  (plist-get node :type))

(defun as-org-model-start (node)
  "Return the start offset of NODE in the parsed text."
  (plist-get node :start))

(defun as-org-model-end (node)
  "Return the end offset of NODE in the parsed text."
  (plist-get node :end))

(defun as-org-model-source-format (node)
  "Return source format symbol of NODE."
  (plist-get node :source-format))

(defun as-org-model-children (node)
  "Return children list of NODE."
  (plist-get node :children))

(defun as-org-model-props (node)
  "Return props plist of NODE."
  (plist-get node :props))

(defun as-org-model-prop (node key)
  "Return value of KEY from NODE's props."
  (plist-get (as-org-model-props node) key))

;;;; Content hashing

(defun as-org-model-content-hash (node)
  "Compute SHA-1 hash of NODE for fast equality check.
Hashes type, props, and children.  Excludes positions and source-format
so identical content at different locations produces the same hash."
  (secure-hash 'sha1 (as-org-model--hash-string node)))

(defun as-org-model--hash-string (node)
  "Build canonical string representation of NODE for hashing."
  (if (not (as-org-model-node-p node))
      (format "%S" node)
    (format "(%s %s %s)"
            (as-org-model-type node)
            (as-org-model--hash-props (as-org-model-props node))
            (mapconcat #'as-org-model--hash-string
                       (as-org-model-children node) " "))))

(defun as-org-model--hash-props (props)
  "Build canonical string for PROPS plist.
Recursively hashes node-valued properties."
  (if (null props)
      ""
    (let (parts)
      (cl-loop for (k v) on props by #'cddr
               do (push (format "%s=%s" k
                                (if (as-org-model-node-p v)
                                    (as-org-model--hash-string v)
                                  (format "%S" v)))
                        parts))
      (mapconcat #'identity (nreverse parts) ","))))

;;;; Rendering helpers

(defun as-org-model-render-blocks (nodes render-fn)
  "Render block-level NODES to a single string via RENDER-FN.
RENDER-FN is a function taking one node and returning its rendered
string.  Consecutive non-empty parts are separated by \"\\n\\n\",
unless the previous part already ends with two newlines."
  (let (parts)
    (dolist (node nodes)
      (let ((rendered (funcall render-fn node)))
        (when (and parts
                   (not (string-empty-p rendered))
                   (not (string-suffix-p "\n\n" (car parts))))
          (push "\n\n" parts))
        (push rendered parts)))
    (apply #'concat (nreverse parts))))

(defun as-org-model-render-item (item marker checkbox render-fn)
  "Return the text of the list ITEM, written after MARKER and CHECKBOX.
RENDER-FN renders a block.  A first paragraph shares the line of MARKER,
and the lines after it sit under that paragraph.  Each later block comes
after a blank line, but a list right after a paragraph needs none."
  (let* ((children (as-org-model-children item))
         (lead (and (eq (as-org-model-type (car children)) 'paragraph) (car children)))
         (blocks (if lead (cdr children) children))
         (head (if (or lead (not (string-empty-p checkbox)))
                   (concat marker checkbox (and lead (funcall render-fn lead)))
                 (string-trim-right marker))))
    (as-org-model--indent
     (apply #'concat head
            (seq-mapn (lambda (previous block)
                        (concat (if (as-org-model--joins-p previous block) "\n" "\n\n")
                                (funcall render-fn block)))
                      (cons lead blocks) blocks))
     (make-string (length marker) ?\s))))

(defun as-org-model--joins-p (previous block)
  "Return non-nil when BLOCK may start on the line after PREVIOUS in a list item.
PREVIOUS is nil for the line of the marker.  A list follows a paragraph
directly only when its first item has text, as Markdown reads a lone
bullet after a paragraph as the underline of a heading."
  (or (null previous)
      (and (eq (as-org-model-type previous) 'paragraph)
           (eq (as-org-model-type block) 'list)
           (eq (as-org-model-type (car (as-org-model-children
                                        (car (as-org-model-children block)))))
               'paragraph))))

(defun as-org-model--indent (text indent)
  "Return TEXT with INDENT before each line after the first that is not empty."
  (let ((lines (split-string text "\n")))
    (mapconcat #'identity
               (cons (car lines)
                     (mapcar (lambda (line) (if (string-empty-p line) line (concat indent line)))
                             (cdr lines)))
               "\n")))

(defun as-org-model-table-column-widths (table render-cell-fn)
  "Return the display width of each column of the `table' node TABLE.
RENDER-CELL-FN returns the text of a `table-cell'.  Separator rows do
not count, a row short of cells counts 0 for the missing ones, and a
column is at least 1 wide, so an empty cell still shows."
  (let* ((rows (cl-remove-if-not
                (lambda (c) (eq (as-org-model-type c) 'table-row))
                (as-org-model-children table)))
         (ncols (apply #'max 0 (mapcar (lambda (r)
                                         (length (as-org-model-children r)))
                                       rows))))
    (cl-loop for col from 0 below ncols
             collect
             (apply #'max 1
                    (mapcar
                     (lambda (row)
                       (let ((cell (nth col (as-org-model-children row))))
                         (if cell
                             (string-width
                              (funcall render-cell-fn cell))
                           0)))
                     rows)))))

;;;; Convenience constructor helpers

(defun as-org-model--extract-props (args keys)
  "Extract KEYS from plist ARGS, return a new plist with matching entries."
  (let (result)
    (dolist (key keys)
      (when (plist-member args key)
        (push (plist-get args key) result)
        (push key result)))
    result))

(defmacro as-org-model--define-node (name prop-keys)
  "Define constructor as-org-model-NAME for node type NAME.
PROP-KEYS lists keyword args that go into :props.
Standard keys :start :end :source-format :children are handled automatically."
  (let ((fn-name (intern (format "as-org-model-%s" name))))
    `(defun ,fn-name (&rest args)
       ,(format "Create a `%s' node.\nAccepts :start :end :source-format :children%s."
                name
                (if prop-keys
                    (format " and %s" prop-keys)
                  ""))
       (as-org-model-node ',name
         :start (plist-get args :start)
         :end (plist-get args :end)
         :source-format (plist-get args :source-format)
         :children (plist-get args :children)
         :props ,(if prop-keys
                     `(as-org-model--extract-props args ',prop-keys)
                   nil)))))

;;;; Document node constructors

(as-org-model--define-node document nil)
(as-org-model--define-node heading (:level))
(as-org-model--define-node paragraph nil)
(as-org-model--define-node list (:ordered))
;; The children of a list item are blocks; a first paragraph is its text.
(as-org-model--define-node list-item (:checkbox))
(as-org-model--define-node code-block (:language :body))
(as-org-model--define-node blockquote nil)
(as-org-model--define-node table (:alignments))
(as-org-model--define-node table-row nil)
(as-org-model--define-node table-separator nil)
(as-org-model--define-node table-cell nil)
(as-org-model--define-node horiz-rule nil)
(as-org-model--define-node passthrough (:text))

;;;; Inline node constructors

(as-org-model--define-node text (:value))
(as-org-model--define-node strong nil)
(as-org-model--define-node emphasis nil)
(as-org-model--define-node code (:value))
(as-org-model--define-node verbatim (:value))
(as-org-model--define-node link (:url))
(as-org-model--define-node image (:url :alt))
(as-org-model--define-node linebreak nil)
(as-org-model--define-node strike nil)

(provide 'as-org-model)
;;; as-org-model.el ends here

