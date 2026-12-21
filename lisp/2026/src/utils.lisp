(defpackage :aoc2026/utils
  (:use :cl)
  (:export #:assoc-comp))

(in-package :aoc2026/utils)

(defun assoc-comp (v k at)
  (equal v (cdr (assoc k at :test #'equal))))
