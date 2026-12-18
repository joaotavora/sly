;;;; -*- indent-tabs-mode: nil -*-

(in-package :slynk-backend)

(import-slynk-mop-symbols
 :miser-mop '(:class-name :method-qualifiers :slot-definition-documentation))
(import-to-slynk-mop '(cl:class-name cl:method-qualifiers))

(defun slynk-mop:slot-definition-documentation (slot)
  (documentation slot t))

(defimplementation gray-package-name ()
  "MISER-GRAY")
