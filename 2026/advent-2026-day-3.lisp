(defpackage #:advent-2026/day-3
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-3)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 3 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-3-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-3-part-1"))
       process-part-1))

(defun process-part-1 (list)
  "Process day 3 part 1 puzzle data from LIST."
  (~>> list
       to-char-array
       count-squares))

(defun count-squares (array)
  (reduce-array (curry #'count-squares-from-index array)
                array
                :initial-value 0))

(defun count-squares-from-index (array sum value &rest indicies)
  (declare (ignore value))
  (bind (((row col) indicies))
    (+ sum
       (if (tree? array row col)
           (count-squares-down-diagonal array row col 0 1)
           0))))

(defun count-squares-down-diagonal (array row col count distance)
  (bind ((bottom-row (- row distance))
         (bottom-col (- col distance)))
    (unless (valid-array-indexes-p array bottom-row bottom-col)
      (return-from count-squares-down-diagonal count))
    (bind ((square? (and (tree? array bottom-row bottom-col)
                         (tree? array row bottom-col)
                         (tree? array bottom-row col))))
      (count-squares-down-diagonal array
                                   row
                                   col
                                   (if square? (1+ count) count)
                                   (1+ distance)))))

(defun tree? (array row col)
  (char= #\# (aref array row col)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 3 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-3-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-3-part-1"))
       process-part-2))

(defun process-part-2 (list)
  "Process day 3 part 2 puzzle data from LIST."
  nil)
