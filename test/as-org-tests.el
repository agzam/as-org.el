;;; as-org-tests.el --- Tests for as-org -*- lexical-binding: t; no-byte-compile: t; -*-
;;
;; SPDX-License-Identifier: GPL-3.0-or-later
;;
;;; Commentary:
;;  Unit tests for as-org-model.el.  Its constructors and accessors
;;  run in every parse and render, so the round-trip properties cover them.
;;
;;; Code:

(require 'buttercup)
(require 'test-check)
(require 'as-org)
(require 'as-org-model)
(require 'as-org-test-gen)

(defun as-org-test-strip (node)
  "Return NODE without positions and source format, its children too."
  (list (as-org-model-type node)
        (as-org-model-props node)
        (mapcar #'as-org-test-strip (as-org-model-children node))))

(describe "as-org-model"

  (it "recognizes only plists with a type as nodes"
    (expect (as-org-model-node-p (as-org-model-node 'text :props '(:value "hi")))
            :to-be-truthy)
    (expect (as-org-model-node-p nil) :to-be nil)
    (expect (as-org-model-node-p "string") :to-be nil)
    (expect (as-org-model-node-p 42) :to-be nil)
    (expect (as-org-model-node-p '(1 2 3)) :to-be nil))

  (it "hashes two nodes alike exactly when their content is equal"
    (tc/checking "content hash" (:num-tests 200 :seed 42)
        [a as-org-test-gen-block
         b as-org-test-gen-block
         same gen/boolean
         offset gen/nat]
      (let* ((one (as-org-test-gen-placed a 0 'org))
             (other (as-org-test-gen-placed (if same a b) offset 'markdown))
             (hash (as-org-model-content-hash one)))
        (expect hash :to-match "\\`[0-9a-f]\\{40\\}\\'")
        (expect (equal hash (as-org-model-content-hash other))
                :to-be (equal (as-org-test-strip one) (as-org-test-strip other)))))))

;; Local Variables:
;; read-symbol-shorthands: (("gen/" . "test-check-gen-") ("prop/" . "test-check-prop-") ("tc/" . "test-check-"))
;; End:
;;; as-org-tests.el ends here
