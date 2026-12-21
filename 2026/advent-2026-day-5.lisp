(defpackage #:advent-2026/day-5
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-5)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 5 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-5-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-5-part-1"))
       process-part-1))

(defun process-part-1 (_)
  (declare (ignore _))
  0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 5 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-5-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-5-part-1"))
       process-part-2))

(defun process-part-2 (_)
  (declare (ignore _))
  0)