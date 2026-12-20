(defpackage #:advent-2026/day-4
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-4)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 4 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-4-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-4-part-1"))
       process-part-1))

(defun process-part-1 (strings)
  (~>> strings
       (mapcar #'calculate-total-instructions)
       (reduce #'+)))

(defparameter *checked* (fset:empty-set))

(defun calculate-total-instructions (string &optional (length 1))
  (or (possible? string length)
      (calculate-total-instructions string (1+ length))))

(defun possible? (string candidate-length &optional (index 0))
  (when (zerop index)
    ;; reset cache
    (setf *checked* (fset:empty-set)))
  (cond ((>= index (length string))
         candidate-length)
        ((or (fset:contains? *checked* index)
             (char= #\? (aref string index))
             (all-steps-match string candidate-length index (aref string index)))
         ;; Length is valid so far. Check next character in the candidate.
         (possible? string candidate-length (1+ index)))
        (t nil)))

(defun all-steps-match (string candidate-length index char)
  (cond ((>= index (length string))
         ;; done and valid.
         candidate-length)
        ((and (char/= #\? (aref string index)) (char/= char (aref string index)))
         ;; invalid - return
         nil)
        (t
         ;; still valid - move length steps ahead and check
         (fset:includef *checked* index)
         (all-steps-match string candidate-length (+ index candidate-length) char))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 4 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-4-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-4-part-1"))
       (apply #'concat)
       list
       process-part-1))
