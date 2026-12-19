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
  (~>> list
       to-char-array
       count-rotated-squares))

(defun count-rotated-squares (array)
  (bind ((total (reduce-array (curry #'count-rotated-squares-from-index array)
                             array
                             :initial-value 0)))
    (/ total 4)))

(defun count-rotated-squares-from-index (array sum value &rest indicies)
  (declare (ignore value))
  (bind (((row col) indicies))
    (+ sum
       (if (tree? array row col)
           (count-rotated-squares-from-tree array row col)
           0))))

(defun count-rotated-squares-from-tree (array start-row start-col)
  (reduce-array (lambda (sum value &rest indicies)
                  (declare (ignore value))
                  (bind (((r c) indicies)
                         (cols (array-dimension array 1)))
                    (if (and (tree? array r c)
                             ;; row-major order comparison to avoid counting same pair twice
                             (> (+ (* r cols) c) (+ (* start-row cols) start-col)))
                        (+ sum
                           (if (tree-clockwise? array start-row start-col r c) 1 0)
                           (if (tree-counter-clockwise? array start-row start-col r c) 1 0))
                        sum)))
                array
                :initial-value 0))

(defun tree-clockwise? (array p1-row p1-col p2-row p2-col)
  (bind ((drow (- p2-row p1-row))
         (dcol (- p2-col p1-col))
         (p3-row (+ p2-row dcol))
         (p3-col (- p2-col drow))
         (p4-row (+ p1-row dcol))
         (p4-col (- p1-col drow)))
    (and (valid-array-indexes-p array p3-row p3-col)
         (valid-array-indexes-p array p4-row p4-col)
         (tree? array p3-row p3-col)
         (tree? array p4-row p4-col))))

(defun tree-counter-clockwise? (array p1-row p1-col p2-row p2-col)
  (bind ((drow (- p2-row p1-row))
         (dcol (- p2-col p1-col))
         (p3-row (- p2-row dcol))
         (p3-col (+ p2-col drow))
         (p4-row (- p1-row dcol))
         (p4-col (+ p1-col drow)))
    (and (valid-array-indexes-p array p3-row p3-col)
         (valid-array-indexes-p array p4-row p4-col)
         (tree? array p3-row p3-col)
         (tree? array p4-row p4-col))))
