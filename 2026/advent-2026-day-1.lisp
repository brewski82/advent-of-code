(defpackage #:advent-2026/day-1
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-1)

(defun day-1-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-1-part-1"))
       process-part-1))

(defun day-1-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-1-part-1"))
       process-part-2))

(defun process-part-1 (list)
  (process-day-1 #'> list))

(defun process-part-2 (list)
  (process-day-1 #'< list))

(defun process-day-1 (predicate list)
  "Process day 1 puzzle data using PREDICATE.

PREDICATE is used to sort frequency counts (#'> for part 1, #'< for part 2).
LIST contains lines from the puzzle input as strings.

Returns the product of the top 3 items after sorting by frequency."
  (~>> (mapcar #'parse-integer list)
       serapeum:frequencies
       alexandria:hash-table-alist
       (sort _ predicate :key #'cdr)
       (subseq _ 0 3)
       (mapcar #'car)
       (reduce #'*)))
