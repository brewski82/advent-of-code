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

;; (defun calculate-total-instructions (string)
;;   (when (every (curry #'char= #\?) string)
;;     (return-from calculate-total-instructions 1))
;;   (foo string))

(defun calculate-total-instructions (string &optional (length 1))
  (or (possible? string length)
      (calculate-total-instructions string (1+ length))))


(defparameter *checked* (fset:empty-set))

(defun possible? (string candidate-length &optional (index 0))
  (when (>= index (length string))
    (return-from possible? candidate-length))
  (when (zerop index)
    (setf *checked* (fset:empty-set)))
  (when (or (fset:contains? *checked* index) (char= #\? (aref string index)))
    (return-from possible?
      (possible? string candidate-length (1+ index))))
  (if (all-steps-match string candidate-length index (aref string index))
   (possible? string candidate-length (1+ index))
   nil))

(defun all-steps-match (string candidate-length index char)
  (when (>= index (length string))
    (return-from all-steps-match candidate-length))
  (when (and (char/= #\? (aref string index)) (char/= char (aref string index)))
    (return-from all-steps-match nil))
  (fset:includef *checked* index)
  (all-steps-match string candidate-length (+ index candidate-length) char))


(defun foo (string &optional (end 1))
  (or (recurse string (subseq string 0 end) 0)
      (foo string (1+ end))))

(defun recurse (string candidate start)
  (cond ((every (curry #'char= #\?) candidate) nil)
        ((> start (length string))  (length candidate))
        ((matches string candidate start) (recurse string
                                                   candidate
                                                   (+ start (length candidate))))
        (t nil)))

(defun matches (string candidate start)
  (bind ((end (min (length string)
                   (+ start (length candidate))))
         (effective-candidate (subseq candidate 0 (- end start)))
         (string-to-match (subseq string start end)))
    (print end)
    (print effective-candidate)
    (print string-to-match)
    (every #'instruction-equal effective-candidate string-to-match)))

(defun instruction-equal (a b)
  (cond ((char= #\? a) t)
        ((char= #\? b) t)
        (t (char= a b))))



;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 4 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-4-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-4-part-1"))
       process-part-2))

(defun process-part-2 (_)
  (declare (ignore _))
  0)
