;;; as-org-diff-tests.el --- Diff algorithm tests -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Tests for as-org-diff.el, which compares the blocks of two documents.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'as-org-model)
(require 'as-org-diff)
(require 'as-org-test-gen)

(defconst as-org-test-diff-pair
  (gen/let [old (gen/vector as-org-test-gen-block 0 5)
            keep (gen/vector gen/boolean 5)
            fresh (gen/vector as-org-test-gen-block 0 3)
            reverse gen/boolean]
    (let ((new (append (seq-filter #'identity
                                   (seq-mapn (lambda (node kept) (and kept node)) old keep))
                       fresh nil)))
      (list (as-org-model-document :children (append old nil))
            (as-org-model-document :children (if reverse (reverse new) new)))))
  "Generator of (OLD NEW) documents; NEW keeps some children of OLD.")

(defun as-org-test-diff-tweak (node)
  "Return NODE with an x after each string of its tree."
  (as-org-model-node (as-org-model-type node)
                     :children (mapcar #'as-org-test-diff-tweak (as-org-model-children node))
                     :props (seq-mapcat (pcase-lambda (`(,key ,value))
                                          (list key (if (stringp value) (concat value "x") value)))
                                        (seq-partition (as-org-model-props node) 2))))

(defun as-org-test-subsequence-p (items seq)
  "Return non-nil when ITEMS occur in SEQ in the same order, by `eq'."
  (null (seq-reduce (lambda (wanted node) (if (eq node (car wanted)) (cdr wanted) wanted))
                    seq items)))

(defun as-org-test-same-count-p (nodes others)
  "Return non-nil when each node of NODES occurs in OTHERS as often, by `eq'."
  (and (= (length nodes) (length others))
       (seq-every-p (lambda (node)
                      (= (seq-count (lambda (n) (eq n node)) nodes)
                         (seq-count (lambda (n) (eq n node)) others)))
                    nodes)))

(describe "as-org-diff"

  (it "classifies every child once, unchanged ones in order"
    (tc/checking "diff" (:num-tests 200 :seed 42)
        [[old new] as-org-test-diff-pair]
      (let* ((d (as-org-diff-ast old new))
             (unchanged (plist-get d :unchanged))
             (modified (plist-get d :modified))
             (hash #'as-org-model-content-hash))
        (expect (as-org-test-same-count-p
                 (as-org-model-children old)
                 (append (mapcar #'car unchanged) (mapcar #'car modified)
                         (plist-get d :deleted)))
                :to-be-truthy)
        (expect (as-org-test-same-count-p
                 (as-org-model-children new)
                 (append (mapcar #'cdr unchanged) (mapcar #'cdr modified)
                         (plist-get d :inserted)))
                :to-be-truthy)
        (dolist (pair unchanged)
          (expect (funcall hash (car pair)) :to-equal (funcall hash (cdr pair))))
        (dolist (pair modified)
          (expect (as-org-model-type (car pair)) :to-be (as-org-model-type (cdr pair)))
          (expect (funcall hash (car pair)) :not :to-equal (funcall hash (cdr pair))))
        (expect (as-org-test-subsequence-p (mapcar #'car unchanged) (as-org-model-children old))
                :to-be-truthy)
        (expect (as-org-test-subsequence-p (mapcar #'cdr unchanged) (as-org-model-children new))
                :to-be-truthy)
        (expect (as-org-test-subsequence-p (mapcar #'car modified) (as-org-model-children old))
                :to-be-truthy)
        (expect (as-org-test-subsequence-p (mapcar #'cdr modified) (as-org-model-children new))
                :to-be-truthy))))

  (it "reports a child edited in place as modified, and the others unchanged"
    (tc/checking "edit one child" (:num-tests 200 :seed 42)
        [doc as-org-test-gen-document
         k gen/nat]
      (when-let* ((children (as-org-model-children doc))
                  (k (mod k (length children)))
                  (old (nth k children))
                  (edited (as-org-test-diff-tweak old))
                  ;; Content repeated elsewhere may match first; a rule has none to edit.
                  ((= 1 (seq-count (lambda (node) (equal (as-org-model-content-hash node)
                                                         (as-org-model-content-hash old)))
                                   children)))
                  ((not (equal (as-org-model-content-hash old) (as-org-model-content-hash edited)))))
        (let ((d (as-org-diff-ast doc (as-org-model-document
                                       :children (append (seq-take children k) (list edited)
                                                         (seq-drop children (1+ k)))))))
          (expect (plist-get d :modified) :to-equal (list (cons old edited)))
          (expect (mapcar #'car (plist-get d :unchanged)) :to-equal (remq old children))
          (expect (append (plist-get d :inserted) (plist-get d :deleted)) :to-be nil)))))

  (it "finds a document unchanged against itself"
    (tc/checking "self diff" (:num-tests 100 :seed 42)
        [doc as-org-test-gen-document]
      (let ((d (as-org-diff-ast doc doc)))
        (expect (mapcar #'car (plist-get d :unchanged)) :to-equal (as-org-model-children doc))
        (expect (append (plist-get d :modified) (plist-get d :inserted) (plist-get d :deleted))
                :to-be nil))))

  (it "reports a moved paragraph as deleted and inserted, not modified"
    (let* ((p1 (as-org-model-paragraph :children (list (as-org-model-text :value "a"))))
           (p2 (as-org-model-paragraph :children (list (as-org-model-text :value "b"))))
           (d (as-org-diff-ast (as-org-model-document :children (list p1 p2))
                               (as-org-model-document :children (list p2 p1)))))
      (expect (length (plist-get d :unchanged)) :to-equal 1)
      (expect (plist-get d :modified) :to-be nil)
      (expect (length (plist-get d :inserted)) :to-equal 1)
      (expect (length (plist-get d :deleted)) :to-equal 1))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; as-org-diff-tests.el ends here
