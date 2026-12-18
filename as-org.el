;;; as-org.el --- Edit Markdown as Org and Org as Markdown -*- lexical-binding: t; -*-
;;
;; Copyright (C) 2026 Ag Ibragimov
;;
;; Author: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Assisted-by: ECA:claude-opus-5
;; Maintainer: Ag Ibragimov <agzam.ibragimov@gmail.com>
;; Created: May 09, 2026
;; Version: 1.3.0
;; Keywords: text outlines convenience
;; Homepage: https://github.com/agzam/as-org.el
;; Package-Requires: ((emacs "29.1"))
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;; This file is not part of GNU Emacs.

;;; Commentary:

;; Edit a Markdown buffer in Org mode, or an Org buffer in Markdown.
;; M-x as-org opens the buffer, or the region, in the other
;; format.  C-c C-c there writes the edits back and leaves the rest of
;; the source as it was.  `as-org-yank-mode' converts kills on paste.

;;; Code:

(require 'cl-lib)
(require 'as-org-model)

(defgroup as-org nil
  "Edit Markdown as Org and Org as Markdown."
  :group 'tools
  :prefix "as-org-")

;; The parsers and renderers load on first use.
(declare-function as-org-md-parse "as-org-md")
(declare-function as-org-md-render "as-org-md")
(declare-function as-org-org-parse "as-org-org")
(declare-function as-org-org-render "as-org-org")
(declare-function as-org-diff-ast "as-org-diff")
(declare-function as-org-md--render-node "as-org-md")
(declare-function as-org-org--render-node "as-org-org")

;;;; Internal variables

(defvar-local as-org--source-buffer nil
  "Reference to the source buffer in a mirror buffer.")

(defvar-local as-org--source-ast nil
  "AST from the initial parse of the source buffer.")

(defvar-local as-org--source-format nil
  "Format symbol of the source buffer (e.g. `markdown').")

(defvar-local as-org--target-format nil
  "Format symbol of the mirror buffer (e.g. `org').")

(defvar-local as-org--source-tick nil
  "Source buffer `buffer-modified-tick' at conversion time.")

(defvar-local as-org--source-text nil
  "Original source text at conversion time.")

(defvar-local as-org--mirror-text nil
  "Original rendered mirror text, for diffing on commit.")

(defvar-local as-org--render-map nil
  "List of (NODE-INDEX SOURCE-NODE MIRROR-START MIRROR-END).
Maps each top-level source node to its range in the mirror text.")

(defvar-local as-org--region-bounds nil
  "When non-nil, (START . END) buffer positions of the converted region.
Nil means the entire buffer was converted.")

(defvar-local as-org--source-texts nil
  "Vector of original source text per top-level node.
Indexed by render-map node index.")

(defvar-local as-org--mirror-texts nil
  "Vector of original mirror text per top-level node.
Indexed by render-map node index.")

;;;; Format detection

(defun as-org--detect-source-format (&optional buffer)
  "Detect the source format of BUFFER (or current buffer)."
  (with-current-buffer (or buffer (current-buffer))
    (cond
     ((derived-mode-p 'gfm-mode 'markdown-mode) 'markdown)
     ((derived-mode-p 'org-mode) 'org)
     (t nil))))

(defun as-org--target-for-source (source-format)
  "Return default target format for SOURCE-FORMAT."
  (pcase source-format
    ('markdown 'org)
    ('org 'markdown)
    (_ nil)))

(defun as-org--major-mode-for-format (format)
  "Return the major mode function for FORMAT.
Markdown falls back to `text-mode' when `markdown-mode' is not installed."
  (pcase format
    ('org 'org-mode)
    ('markdown (if (fboundp 'markdown-mode) 'markdown-mode 'text-mode))
    (_ 'fundamental-mode)))

;;;; Public API

(defun as-org-parse (format text)
  "Parse TEXT, written in FORMAT, into a document tree.
FORMAT is `markdown' or `org'.  The tree is made of the nodes of
as-org-model.el."
  (pcase format
    ('markdown
     (require 'as-org-md)
     (as-org-md-parse text))
    ('org
     (require 'as-org-org)
     (as-org-org-parse text))
    (_ (error "Unsupported parse format: %s" format))))

(defun as-org-render (format ast)
  "Return the text of the document tree AST, written in FORMAT.
FORMAT is `markdown' or `org'."
  (pcase format
    ('org
     (require 'as-org-org)
     (as-org-org-render ast))
    ('markdown
     (require 'as-org-md)
     (as-org-md-render ast))
    (_ (error "Unsupported render format: %s" format))))

;;;; Render with map

(defun as-org-render-with-map (format ast)
  "Render AST to FORMAT, return (RENDERED-TEXT . RENDER-MAP).
RENDER-MAP is a list of (INDEX SOURCE-NODE MIRROR-START MIRROR-END)."
  (let ((children (as-org-model-children ast))
        (pos 0)
        (parts nil)
        (render-map nil)
        (idx 0))
    (dolist (node children)
      (when (and parts (not (string-empty-p (car parts))))
        ;; Add block separator if previous part doesn't already end with \n\n
        (unless (string-suffix-p "\n\n" (car parts))
          (push "\n\n" parts)
          (setq pos (+ pos 2))))
      (let* ((rendered (as-org-render-node format node))
             (len (length rendered))
             (start pos)
             (end (+ pos len)))
        (push (list idx node start end) render-map)
        (push rendered parts)
        (setq pos end)
        (cl-incf idx)))
    (cons (apply #'concat (nreverse parts))
          (nreverse render-map))))

(defun as-org-render-node (format node)
  "Render a single NODE to FORMAT string."
  (pcase format
    ('org
     (require 'as-org-org)
     (as-org-org--render-node node))
    ('markdown
     (require 'as-org-md)
     (as-org-md--render-node node))
    (_ (error "Unsupported render format: %s" format))))

;;;; Commit

(defun as-org--scan-property-intervals ()
  "Scan current buffer for `as-org-node-idx' property intervals.
Return list of (BUF-START BUF-END NODE-IDX-OR-NIL)."
  (cl-loop with pos = (point-min)
           while (< pos (point-max))
           for next = (or (next-single-property-change
                           pos 'as-org-node-idx)
                          (point-max))
           collect (list pos next
                         (get-text-property pos 'as-org-node-idx))
           do (setq pos next)))

(defun as-org--node-indices (node segments)
  "Return the node indices of the SEGMENTS that overlap the text of NODE."
  (when-let* ((ns (as-org-model-start node))
              (ne (as-org-model-end node)))
    ;; String positions are buffer positions minus one.
    (seq-uniq (seq-keep (pcase-lambda (`(,ss ,se ,si))
                          (and si (< ss (1+ ne)) (< (1+ ns) se) si))
                        segments))))

(defun as-org--match-nodes (new-children segments &optional num-old-nodes)
  "Return a vector with the old node index of each of NEW-CHILDREN, or nil.
SEGMENTS are the intervals of `as-org--scan-property-intervals'.  When
NUM-OLD-NODES equals the count of NEW-CHILDREN, unmatched nodes take the
unclaimed old indices in order, if the result keeps increasing."
  (let* ((n (length new-children))
         (matches (make-vector n nil))
         (claim-map (make-hash-table :test 'eql)))
    ;; Phase 1: a node whose text carries a single index is its candidate
    (cl-loop
     for node in new-children
     for i from 0
     do (pcase (as-org--node-indices node segments)
          (`(,idx) (aset matches i idx))))
    ;; Phase 2: resolve conflicts (multiple new nodes claiming same old)
    (cl-loop
     for i from 0 below n
     for idx = (aref matches i)
     when idx
     do (pcase (gethash idx claim-map :unclaimed)
          (:unclaimed (puthash idx i claim-map))
          ((pred integerp)
           (aset matches (gethash idx claim-map) nil)
           (aset matches i nil)
           (puthash idx :conflict claim-map))
          (:conflict
           (aset matches i nil))))
    ;; Phase 3: text that an edit replaced has lost its index.  While the
    ;; node count is the same, unmatched nodes take the unclaimed indices.
    (when (and num-old-nodes (= n num-old-nodes))
      (let ((claimed (make-hash-table :test 'eql)))
        (cl-loop for i from 0 below n
                 for idx = (aref matches i)
                 when idx do (puthash idx t claimed))
        (let ((unclaimed
               (cl-loop for idx from 0 below num-old-nodes
                        unless (gethash idx claimed)
                        collect idx))
              (gaps (cl-loop for i from 0 below n
                             unless (aref matches i) collect i)))
          (when (and gaps unclaimed (= (length gaps) (length unclaimed)))
            (let ((candidate (copy-sequence matches)))
              (cl-loop for g in gaps
                       for u in unclaimed
                       do (aset candidate g u))
              ;; Accept only if result is monotonically increasing
              (let ((mono t) (prev -1))
                (cl-loop for i from 0 below n
                         for v = (aref candidate i)
                         while mono
                         do (if (and v (< prev v))
                                (setq prev v)
                              (when (and v (<= v prev))
                                (setq mono nil))))
                (when mono
                  (setq matches candidate))))))))
    matches))

(defun as-org--same-structure-p (matches num-old-nodes)
  "Return t when MATCHES pairs each of NUM-OLD-NODES nodes with itself.
That is, the edits kept the number and the order of the top-level nodes."
  (and (= (length matches) num-old-nodes)
       (cl-loop for i from 0 below num-old-nodes
                always (eql (aref matches i) i))))

(defun as-org--patchable-p (matches num-old-nodes
                                       new-children new-mirror mirror-texts
                                       segments)
  "Return t when patching the source in place would lose no edit.
MATCHES maps NEW-CHILDREN to the NUM-OLD-NODES old nodes.  Each old node
needs one matched new node, or new nodes that carry its index alone in
SEGMENTS and whose text in NEW-MIRROR equals its text in MIRROR-TEXTS."
  (let* ((keys (cl-loop for node in new-children
                        for i from 0
                        collect (or (aref matches i)
                                    (pcase (as-org--node-indices node segments)
                                      (`(,idx) (list idx))))))
         (olds (mapcar (lambda (key) (if (consp key) (car key) key)) keys)))
    (and (seq-every-p #'identity keys)
         (equal olds (sort (copy-sequence olds) #'<))
         (equal (seq-uniq olds) (number-sequence 0 (1- num-old-nodes)))
         (seq-every-p
          (lambda (idx)
            (let ((own (seq-filter (lambda (key) (eql idx (if (consp key) (car key) key)))
                                   keys)))
              (or (equal own (list idx))
                  ;; The parser split the old node, but its text is unchanged.
                  (and (seq-every-p #'consp own)
                       (equal (string-trim (as-org--run-text idx segments new-mirror))
                              (string-trim (aref mirror-texts idx)))))))
          (seq-uniq olds)))))

(defun as-org--run-text (idx segments mirror)
  "Return the text of MIRROR that the SEGMENTS of node index IDX cover."
  (mapconcat (pcase-lambda (`(,ss ,se ,si))
               (if (eql si idx) (substring mirror (1- ss) (1- se)) ""))
             segments ""))

(defun as-org--patch-in-place
    (source-text render-map matches new-children new-mirror
     mirror-texts source-fmt target-fmt)
  "Return SOURCE-TEXT with the edited nodes rewritten in place.
MATCHES pairs NEW-CHILDREN, parsed from NEW-MIRROR, with the nodes of
RENDER-MAP.  A node whose text differs from its entry in MIRROR-TEXTS
converts from TARGET-FMT to SOURCE-FMT; the rest of the text stays."
  (let ((ops nil))
    (cl-loop
     for node in new-children
     for i from 0
     do (when-let* ((old-idx (aref matches i))
                    (ns (as-org-model-start node))
                    (ne (as-org-model-end node))
                    (cur-text (substring new-mirror ns ne)))
          (unless (string= cur-text (aref mirror-texts old-idx))
            (let* ((entry (nth old-idx render-map))
                   (src-node (nth 1 entry))
                   (src-start (as-org-model-start src-node))
                   (src-end (as-org-model-end src-node))
                   (orig-slice (substring source-text src-start src-end))
                   (rendered (as-org-render
                              source-fmt
                              (as-org-parse target-fmt cur-text)))
                   ;; Keep the trailing newlines of the original
                   (orig-trail (if (string-match "\n+\\'" orig-slice)
                                   (match-string 0 orig-slice)
                                 ""))
                   (new-trail (if (string-match "\n+\\'" rendered)
                                  (match-string 0 rendered)
                                ""))
                   (adjusted
                    (if (string= orig-trail new-trail)
                        rendered
                      (concat (replace-regexp-in-string "\n+\\'" "" rendered)
                              orig-trail))))
              (push (list src-start src-end adjusted) ops)))))
    ;; Apply in reverse position order so earlier offsets stay valid
    (setq ops (sort ops (lambda (a b) (< (car b) (car a)))))
    (let ((result source-text))
      (dolist (op ops)
        (let ((s (nth 0 op))
              (e (nth 1 op))
              (text (nth 2 op)))
          (setq result (concat (substring result 0 s)
                               text
                               (substring result e)))))
      result)))

(defun as-org--build-unified-replacement
    (new-children mirror-text matches
     source-texts mirror-texts source-fmt target-fmt
     &optional source-text render-map)
  "Return the source rebuilt from NEW-CHILDREN, the nodes of MIRROR-TEXT.
An unchanged node, per MATCHES and MIRROR-TEXTS, takes its SOURCE-TEXTS
entry; others convert from TARGET-FMT to SOURCE-FMT.  With SOURCE-TEXT
and RENDER-MAP, unchanged neighbors keep the gap they had."
  (let (parts)
    (cl-loop
     for node in new-children
     for i from 0
     do (let* ((ns (as-org-model-start node))
               (ne (as-org-model-end node))
               (cur-text (substring mirror-text ns ne))
               (old-idx (aref matches i))
               (part
                (if (and old-idx
                         (< old-idx (length mirror-texts))
                         (string= cur-text (aref mirror-texts old-idx)))
                    ;; Unchanged node: its original source text
                    (aref source-texts old-idx)
                  ;; Changed or new node: converted back to the source format
                  (as-org-render source-fmt (as-org-parse target-fmt cur-text)))))
          (push part parts)))
    (setq parts (nreverse parts))
    ;; Source nodes by index, for the gaps between blocks
    (let ((src-nodes (when render-map
                       (let ((v (make-vector (length render-map) nil)))
                         (dolist (entry render-map)
                           (aset v (nth 0 entry) (nth 1 entry)))
                         v))))
      (let ((trimmed (mapcar (lambda (p)
                               (replace-regexp-in-string "\n+\\'" "" p))
                             parts))
            result-parts)
        (cl-loop
         for i from 0 below (length trimmed)
         do (push (nth i trimmed) result-parts)
         ;; The separator before the next block
         when (< i (1- (length trimmed)))
         do (let* ((cur-idx (aref matches i))
                   (next-idx (when (< (1+ i) (length matches))
                               (aref matches (1+ i))))
                   (sep
                    (if (and source-text src-nodes
                             cur-idx next-idx
                             (< cur-idx (length src-nodes))
                             (< next-idx (length src-nodes))
                             ;; Consecutive in original order only
                             (= next-idx (1+ cur-idx))
                             (aref src-nodes cur-idx)
                             (aref src-nodes next-idx))
                        (let* ((end-cur (as-org-model-end
                                         (aref src-nodes cur-idx)))
                               (start-next (as-org-model-start
                                            (aref src-nodes next-idx)))
                               ;; The parts lost their trailing newlines, so
                               ;; the separator starts where the text ends.
                               (src-cur-text
                                (substring source-text
                                           (as-org-model-start
                                            (aref src-nodes cur-idx))
                                           end-cur))
                               (content-end
                                (if (string-match "\n+\\'" src-cur-text)
                                    (+ (as-org-model-start
                                        (aref src-nodes cur-idx))
                                       (match-beginning 0))
                                  end-cur)))
                          (if (< content-end start-next)
                              (substring source-text content-end start-next)
                            "\n\n"))
                      "\n\n")))
              (push sep result-parts)))
        ;; The parts lost their trailing newlines; the source keeps its own.
        (concat (apply #'concat (nreverse result-parts))
                (if (and source-text (string-match "\n+\\'" source-text))
                    (match-string 0 source-text)
                  ""))))))

;;;; Cursor position mapping

(defun as-org--find-node-at-pos (pos children)
  "Find the top-level node in CHILDREN whose range covers POS.
Return (INDEX . NODE) or nil."
  (cl-loop for node in children
           for i from 0
           when (and (as-org-model-start node)
                     (as-org-model-end node)
                     (<= (as-org-model-start node) pos)
                     (< pos (as-org-model-end node)))
           return (cons i node)))

(defun as-org--map-position (pos source-children target-children)
  "Map cursor POS from source coordinate space to target.
Finds which node in SOURCE-CHILDREN contains POS, looks up the
corresponding node in TARGET-CHILDREN by index, and computes
a proportional offset within that node."
  (if-let* ((match (as-org--find-node-at-pos pos source-children))
            (idx (car match))
            (src-node (cdr match))
            (tgt-node (nth idx target-children))
            (src-start (as-org-model-start src-node))
            (src-end (as-org-model-end src-node))
            (src-span (max 1 (- src-end src-start)))
            (tgt-start (as-org-model-start tgt-node))
            (tgt-end (as-org-model-end tgt-node))
            (tgt-span (- tgt-end tgt-start))
            (ratio (/ (float (- pos src-start)) src-span)))
      (+ tgt-start (round (* ratio tgt-span)))
    ;; Fallback: proportional position in whole document
    (if (and source-children target-children)
        (let* ((src-last (car (last source-children)))
               (tgt-last (car (last target-children)))
               (src-total (or (as-org-model-end src-last) 1))
               (tgt-total (or (as-org-model-end tgt-last) 1)))
          (min tgt-total
               (round (* (/ (float pos) (max 1 src-total)) tgt-total))))
      (min pos 1))))

;;;; Interactive commands

;;;###autoload
(defun as-org (&optional target-format)
  "Open the current buffer, or the active region, in a mirror buffer.
The mirror holds the text in TARGET-FORMAT, by default the other format:
Org for Markdown, Markdown for Org.  Edit it there, then commit with
\\<as-org-mirror-mode-map>\\[as-org-commit] or cancel with \\[as-org-cancel]."
  (interactive)
  (let* ((source-buf (current-buffer))
         (source-fmt (or (as-org--detect-source-format)
                         (error "This buffer is neither Markdown nor Org")))
         (target-fmt (or target-format
                         (as-org--target-for-source source-fmt)
                         (error "No target for %s" source-fmt)))
         (region-active (use-region-p))
         (region-beg (when region-active (region-beginning)))
         (region-end (when region-active (region-end)))
         (source-text (if region-active
                          (buffer-substring-no-properties region-beg region-end)
                        (buffer-substring-no-properties (point-min) (point-max))))
         (source-ast (as-org-parse source-fmt source-text))
         (mirror-name (format "*as-org:%s:%s*"
                              (buffer-name source-buf) target-fmt))
         (mirror-buf (get-buffer-create mirror-name))
         (source-tick (buffer-modified-tick source-buf)))
    (let* ((source-pos (- (point) (if region-active region-beg 1)))
           (win-offset (as-org--window-line))
           (render-result (as-org-render-with-map target-fmt source-ast))
           (rendered (car render-result))
           (render-map (cdr render-result))
           (target-pos (as-org--map-position
                        source-pos
                        (as-org-model-children source-ast)
                        ;; Stand-in nodes that only hold mirror positions
                        (mapcar (lambda (entry)
                                  (list :type 'mirror-pos
                                        :start (nth 2 entry)
                                        :end (nth 3 entry)))
                                render-map))))
      (with-current-buffer mirror-buf
        (let ((inhibit-read-only t))
          (erase-buffer)
          (insert rendered)
          ;; Tag the text of each node with its index.  The property moves
          ;; with the text through kill, yank and `org-metaup', so commit
          ;; can find the source node of moved text.
          (dolist (entry render-map)
            (let ((idx (nth 0 entry))
                  (mstart (nth 2 entry))
                  (mend (nth 3 entry)))
              (when (< mstart mend)
                (put-text-property (1+ mstart) (1+ mend)
                                   'as-org-node-idx idx)))))
        (funcall (as-org--major-mode-for-format target-fmt))
        (setq as-org--source-buffer source-buf
              as-org--source-ast source-ast
              as-org--source-format source-fmt
              as-org--target-format target-fmt
              as-org--source-tick source-tick
              as-org--source-text source-text
              as-org--mirror-text rendered
              as-org--render-map render-map
              as-org--region-bounds
              (when region-active (cons region-beg region-end))
              as-org--source-texts
              (vconcat
               (mapcar (lambda (entry)
                         (let ((sn (nth 1 entry)))
                           (substring source-text
                                      (as-org-model-start sn)
                                      (as-org-model-end sn))))
                       render-map))
              as-org--mirror-texts
              (vconcat
               (mapcar (lambda (entry)
                         (substring rendered (nth 2 entry) (nth 3 entry)))
                       render-map)))
        (as-org-mirror-mode 1)
        (set-buffer-modified-p nil))
      (switch-to-buffer mirror-buf)
      (goto-char (min (1+ target-pos) (point-max)))
      (when win-offset (recenter win-offset)))
    mirror-buf))

(defvar as-org-mirror-mode)            ; defined by define-minor-mode below

(defvar as-org--skip-kill-confirm nil
  "When non-nil, skip `kill-buffer' confirmation in mirror mode.")

(defun as-org-commit ()
  "Write the edits of this mirror buffer back to its source buffer.
Only the blocks you changed are rewritten in the source; the rest of it
stays as it was.  Then kill the mirror and go back to the source."
  (interactive)
  (unless as-org-mirror-mode
    (error "Not in an as-org mirror buffer"))
  (let* ((source-buf as-org--source-buffer)
         (source-ast as-org--source-ast)
         (source-fmt as-org--source-format)
         (target-fmt as-org--target-format)
         (source-text as-org--source-text)
         (source-tick as-org--source-tick)
         (old-mirror as-org--mirror-text)
         (render-map as-org--render-map)
         (source-texts as-org--source-texts)
         (mirror-texts as-org--mirror-texts)
         (region-bounds as-org--region-bounds)
         (mirror-pos (1- (point)))
         (win-offset (as-org--window-line))
         (new-mirror (buffer-substring-no-properties
                      (point-min) (point-max)))
         (target-pos (as-org--map-position
                      mirror-pos
                      (mapcar (lambda (entry)
                                (list :type 'mirror-pos
                                      :start (nth 2 entry)
                                      :end (nth 3 entry)))
                              render-map)
                      (as-org-model-children source-ast))))
    (unless (buffer-live-p source-buf)
      (error "Source buffer no longer exists"))
    (when (and source-tick
               (/= source-tick (buffer-modified-tick source-buf)))
      (unless (yes-or-no-p
               "Source buffer was modified since conversion.  Commit anyway? ")
        (user-error "Commit cancelled")))
    (if (string= old-mirror new-mirror)
        ;; No changes: return to source
        (progn
          (let ((as-org--skip-kill-confirm t))
            (kill-buffer (current-buffer)))
          (switch-to-buffer source-buf)
          (goto-char (as-org--source-point target-pos region-bounds))
          (when win-offset (recenter win-offset))
          (message "as-org: no changes to commit"))
      ;; Parse the mirror again, match its nodes to the source nodes, rebuild
      (let* ((segments (as-org--scan-property-intervals))
             (new-ast (as-org-parse target-fmt new-mirror))
             (new-children (as-org-model-children new-ast))
             (matches (as-org--match-nodes
                       new-children segments (length mirror-texts)))
             (same-structure (or (as-org--same-structure-p
                                  matches (length mirror-texts))
                                 (as-org--patchable-p
                                  matches (length mirror-texts)
                                  new-children new-mirror mirror-texts
                                  segments)))
             (patched (if same-structure
                          (as-org--patch-in-place
                           source-text render-map matches
                           new-children new-mirror
                           mirror-texts source-fmt target-fmt)
                        (as-org--build-unified-replacement
                         new-children new-mirror matches
                         source-texts mirror-texts
                         source-fmt target-fmt
                         source-text render-map)))
             (nchanged
              (cl-loop
               for i from 0 below (length new-children)
               for node in new-children
               for old-idx = (aref matches i)
               count (or (null old-idx)
                         (>= old-idx (length mirror-texts))
                         (not (string= (substring new-mirror
                                                  (as-org-model-start node)
                                                  (as-org-model-end node))
                                       (aref mirror-texts old-idx)))))))
        ;; A rebuild that gives back the source unchanged has lost the edits.
        ;; A patch in place may, when only blank lines between blocks changed.
        (when (and (not same-structure)
                   (string= patched source-text))
          (error "Edits detected in mirror but patch produced \
no source changes.  Mirror preserved - your edits are safe.  \
Please report this as a bug"))
        (with-current-buffer source-buf
          (let ((inhibit-read-only t))
            (if region-bounds
                (progn
                  (delete-region (car region-bounds) (cdr region-bounds))
                  (goto-char (car region-bounds))
                  (insert patched))
              (erase-buffer)
              (insert patched))))
        (let ((as-org--skip-kill-confirm t))
          (kill-buffer (current-buffer)))
        (switch-to-buffer source-buf)
        (goto-char (as-org--source-point target-pos region-bounds))
        (when win-offset (recenter win-offset))
        (message "as-org: committed %d change(s)" nchanged)))))

(defun as-org-cancel ()
  "Kill this mirror buffer and go back to its source, unchanged."
  (interactive)
  (unless as-org-mirror-mode
    (error "Not in an as-org mirror buffer"))
  (when (and (buffer-modified-p)
             (not (yes-or-no-p "Mirror buffer has unsaved changes.  Cancel anyway? ")))
    (user-error "Cancel aborted"))
  (let* ((source-buf as-org--source-buffer)
         (source-ast as-org--source-ast)
         (target-fmt as-org--target-format)
         (region-bounds as-org--region-bounds)
         (mirror-pos (1- (point)))
         (win-offset (as-org--window-line))
         (mirror-text (buffer-substring-no-properties
                       (point-min) (point-max)))
         (mirror-ast (as-org-parse target-fmt mirror-text))
         (target-pos (as-org--map-position
                      mirror-pos
                      (as-org-model-children mirror-ast)
                      (as-org-model-children source-ast)))
         (as-org--skip-kill-confirm t))
    (kill-buffer (current-buffer))
    (when (buffer-live-p source-buf)
      (switch-to-buffer source-buf)
      (goto-char (as-org--source-point target-pos region-bounds))
      (when win-offset (recenter win-offset)))
    (message "as-org: conversion cancelled")))

(defun as-org--window-line ()
  "Return the line of point counted from the top of the window, or nil.
Nil when the selected window does not show the current buffer."
  (when (eq (window-buffer) (current-buffer))
    (count-lines (window-start) (line-beginning-position))))

(defun as-org--source-point (pos region-bounds)
  "Return the source buffer position of POS, an offset in the converted text.
REGION-BOUNDS, when non-nil, holds the start of the converted region."
  (min (+ pos (if region-bounds (car region-bounds) 1))
       (point-max)))

(defun as-org-diff ()
  "Show how many blocks of the mirror changed since the conversion."
  (interactive)
  (unless as-org-mirror-mode
    (error "Not in an as-org mirror buffer"))
  (let* ((target-fmt as-org--target-format)
         (mirror-text (buffer-substring-no-properties
                       (point-min) (point-max)))
         ;; Both texts parse in one format: the Markdown and the Org parser
         ;; can read the same block into nodes with different props.
         (diff (progn
                 (require 'as-org-diff)
                 (as-org-diff-ast (as-org-parse target-fmt as-org--mirror-text)
                                  (as-org-parse target-fmt mirror-text)))))
    (with-output-to-temp-buffer "*as-org-diff*"
      (princ (format "Modified: %d node(s)\n" (length (plist-get diff :modified))))
      (princ (format "Inserted: %d node(s)\n" (length (plist-get diff :inserted))))
      (princ (format "Deleted:  %d node(s)\n" (length (plist-get diff :deleted))))
      (princ (format "Unchanged: %d node(s)\n" (length (plist-get diff :unchanged)))))))

;;;; Mirror minor mode

(defvar as-org-mirror-mode-map
  (let ((map (make-sparse-keymap)))
    (define-key map (kbd "C-c C-c") #'as-org-commit)
    (define-key map (kbd "C-c C-k") #'as-org-cancel)
    map)
  "Keymap for `as-org-mirror-mode'.")

(define-minor-mode as-org-mirror-mode
  "Minor mode of the mirror buffers that `as-org' opens.

\\{as-org-mirror-mode-map}"
  :lighter " as-org"
  :keymap as-org-mirror-mode-map
  (if as-org-mirror-mode
      (progn
        (add-hook 'kill-buffer-query-functions
                  #'as-org--kill-buffer-query nil t)
        (as-org--set-header-line))
    (remove-hook 'kill-buffer-query-functions
                 #'as-org--kill-buffer-query t)
    (setq header-line-format nil)))

(defun as-org--key-for (cmd)
  "Return a human-readable key string for CMD in the mirror mode map."
  (if-let* ((key (where-is-internal cmd as-org-mirror-mode-map t)))
      (key-description key)
    "???"))

(defun as-org--set-header-line ()
  "Set `header-line-format' showing source info and keybindings."
  (setq header-line-format
        (list
         (propertize (format " as-org: %s -> %s "
                             (or as-org--source-format "?")
                             (or as-org--target-format "?"))
                     'face 'font-lock-function-name-face)
         (when as-org--source-buffer
           (propertize (format " [%s] "
                               (buffer-name as-org--source-buffer))
                       'face 'font-lock-string-face))
         (when as-org--region-bounds
           (propertize " [region] " 'face 'warning))
         (propertize " │ " 'face 'shadow)
         (propertize (as-org--key-for #'as-org-commit) 'face 'success)
         (propertize " commit " 'face 'shadow)
         (propertize "│ " 'face 'shadow)
         (propertize (as-org--key-for #'as-org-cancel) 'face 'error)
         (propertize " cancel" 'face 'shadow))))

(defun as-org--kill-buffer-query ()
  "Warn before killing a modified mirror buffer."
  (or as-org--skip-kill-confirm
      (not (buffer-modified-p))
      (yes-or-no-p "Mirror buffer has uncommitted changes.  Kill anyway? ")))

(provide 'as-org)
;;; as-org.el ends here
