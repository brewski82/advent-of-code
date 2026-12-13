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
  (~>> (mapcar #'parse-integer list)
       serapeum:frequencies
       alexandria:hash-table-alist
       (sort-alist predicate)
       take-3
       (reduce #'*)))

(defun sort-alist (predicate alist)
  (sort alist predicate :key #'cdr))

(defun take-3 (alist)
  (mapcar #'car (subseq alist 0 3)))
