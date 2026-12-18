;;; as-org-test-spec.el --- Specs of the model -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  spec.el specs of model nodes, which both parsers make and both
;;  renderers read, and function contracts of the pure helpers.
;;
;;; Code:

(require 'spec-test)
(require 'test-check)
(require 'as-org-model)

(s/def :as-org/type '(document heading paragraph list list-item code-block blockquote
                      table table-row table-separator table-cell horiz-rule passthrough
                      text strong emphasis code verbatim link image linebreak strike))
(s/def :as-org/start (s/nilable natnump))
(s/def :as-org/end (s/nilable natnump))
(s/def :as-org/source-format (s/nilable '(org markdown)))
(s/def :as-org/children (s/coll-of :as-org/node :kind listp))

(s/def :as-org.props/level (s/and integerp (lambda (%) (< 0 %))))
(s/def :as-org.props/ordered booleanp)
(s/def :as-org.props/checkbox '(nil checked unchecked))
(s/def :as-org.props/language (s/nilable (s/and stringp (lambda (%) (not (string-empty-p %))))))
(s/def :as-org.props/body stringp)
(s/def :as-org.props/alignments (s/coll-of '(:left :right :center :default) :kind listp))
(s/def :as-org.props/text stringp)
(s/def :as-org.text/value (s/and stringp (lambda (%) (not (string-empty-p %)))))
(s/def :as-org.code/value stringp)
(s/def :as-org.props/url (s/nilable stringp))
(s/def :as-org.props/alt (s/nilable stringp))

(defconst as-org-test-spec-props
  `((heading . ,(s/keys :req-un [:as-org.props/level]))
    (list . ,(s/keys :req-un [:as-org.props/ordered]))
    (list-item . ,(s/keys :req-un [:as-org.props/checkbox]))
    (code-block . ,(s/keys :req-un [:as-org.props/language :as-org.props/body]))
    (table . ,(s/keys :opt-un [:as-org.props/alignments]))
    (passthrough . ,(s/keys :req-un [:as-org.props/text]))
    (text . ,(s/keys :req-un [:as-org.text/value]))
    (code . ,(s/keys :req-un [:as-org.code/value]))
    (verbatim . ,(s/keys :req-un [:as-org.code/value]))
    (link . ,(s/keys :req-un [:as-org.props/url]))
    (image . ,(s/keys :req-un [:as-org.props/url :as-org.props/alt])))
  "The spec of the props of each node type; other types have none.")

(defun as-org-test-spec-props-fit-p (node)
  "Return non-nil when the props of NODE are those of its type."
  (if-let* ((spec (alist-get (plist-get node :type) as-org-test-spec-props)))
      (s/valid? spec (plist-get node :props))
    (null (plist-get node :props))))

(defun as-org-test-spec-ordered-p (node)
  "Return non-nil when NODE has no positions, or a start not past its end."
  (let ((start (plist-get node :start))
        (end (plist-get node :end)))
    (or (and (null start) (null end))
        (and start end (<= start end)))))

(s/def :as-org/node
  (s/and (s/keys :req-un [:as-org/type :as-org/start :as-org/end :as-org/source-format
                          :as-org/children])
         as-org-test-spec-props-fit-p
         as-org-test-spec-ordered-p))

(defun as-org-test-spec-formats (node)
  "Return the source formats in the tree of NODE, each once."
  (seq-uniq (cons (as-org-model-source-format node)
                  (seq-mapcat #'as-org-test-spec-formats (as-org-model-children node)))))

;;;; Function contracts

(defun as-org-test-spec-fence-fits-p (call)
  "Return non-nil when the fence of CALL closes its body and only it.
The fence is backticks only, at least three, longer than any run in the
body, and one longer than a run when it is longer than three."
  (let ((fence (plist-get call :ret))
        (runs (mapcar #'length (split-string (map-nested-elt call '(:args :body)) "[^`]+" t))))
    (and (string-match-p "\\``\\{3,\\}\\'" fence)
         (seq-every-p (lambda (run) (< run (length fence))) runs)
         (or (= 3 (length fence)) (memq (1- (length fence)) runs)))))

(s/fdef as-org-md--fence
  :args (s/cat :body (s/with-gen stringp
                       (lambda ()
                         (gen/fmap (lambda (pieces) (apply #'concat pieces))
                                   (gen/list (gen/elements '("a" " " "\n" "`" "``" "````")))))))
  :ret stringp
  :fn as-org-test-spec-fence-fits-p)

(defun as-org-test-spec-dashes-fit-p (call)
  "Return non-nil when the separator cell of CALL suits its alignment.
It is as wide as the column plus its two spaces, three at least, and a
colon marks each side the alignment names."
  (let* ((align (map-nested-elt call '(:args :align)))
         (width (map-nested-elt call '(:args :width)))
         (dashes (plist-get call :ret))
         (left (memq align '(:left :center)))
         (right (memq align '(:right :center))))
    (and (= (length dashes) (max 3 (+ width 2)))
         (string-match-p "\\`:?-+:?\\'" dashes)
         (eq (and left t) (string-prefix-p ":" dashes))
         (eq (and right t) (string-suffix-p ":" dashes)))))

(s/fdef as-org-md--alignment-dashes
  :args (s/cat :align '(:left :right :center :default) :width (s/int-in 0 12))
  :ret stringp
  :fn as-org-test-spec-dashes-fit-p)

(provide 'as-org-test-spec)

;; Local Variables:
;; read-symbol-shorthands: (("s/" . "spec-") ("stest/" . "spec-test-") ("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; as-org-test-spec.el ends here
