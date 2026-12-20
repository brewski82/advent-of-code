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

(defparameter *checked* (fset:empty-set)
  "Set of indices that have been checked to avoid redundant calculations.")

(defun calculate-total-instructions (string &optional (length 1))
  "Find the minimum instruction length for STRING.

STRING contains characters and '?' wildcards.
LENGTH is the candidate instruction length to test.
Returns the smallest valid instruction length for STRING."
  (or (possible? string length)
      (calculate-total-instructions string (1+ length))))

(defun possible? (string candidate-length &optional (index 0))
  "Check if CANDIDATE-LENGTH works for STRING starting at INDEX.

Returns CANDIDATE-LENGTH if valid, NIL otherwise."
  (when (zerop index)
    ;; reset cache at start of new candidate
    (setf *checked* (fset:empty-set)))
  (cond ((>= index (length string))
         ;; reached end of string - success!
         candidate-length)
        ((or (fset:contains? *checked* index) ; index already checked
             (char= #\? (aref string index))  ; wildcard character - always valid
             ;; check repeating pattern
             (all-steps-match string candidate-length index (aref string index)))
         ;; valid so far, check next index
         (possible? string candidate-length (1+ index)))
        (t nil)))

(defun all-steps-match (string candidate-length index char)
  "Check if CHAR repeats every CANDIDATE-LENGTH characters starting at INDEX.

STRING contains characters and '?' wildcards.
Adds indices to *checked* cache to avoid redundant checking.
Returns CANDIDATE-LENGTH if pattern holds, NIL otherwise."
  (cond ((>= index (length string))
         ;; reached end - pattern holds!
         candidate-length)
        ((and (char/= #\? (aref string index))
              (char/= char (aref string index)))
         ;; pattern broken - fail
         nil)
        (t
         (fset:includef *checked* index)
         ;; jump ahead and continue
         (all-steps-match string candidate-length (+ index candidate-length) char))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 4 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-4-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-4-part-1"))
       (apply #'concat)
       list
       process-part-1))
