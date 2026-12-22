(defpackage #:advent-2026/day-5
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-5)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 5 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-5-part-1 ()
  (~>> (uiop:read-file-string (downloaded-pathname "day-5-part-1"))
       process-part-1))

(defun process-part-1 (string)
  (~>> string
       serapeum:tokens
       (mapcar #'parse-operation)
       calculate-possible-numbers
       remove-duplicates
       (reduce #'+)))

(defun parse-operation (string)
  (cond ((string-equal "[oct]" string) `(:operator :oct))
        ((string-equal "[bksp]" string) `(:operator :bksp))
        (t (cl-ppcre:register-groups-bind (a b)
               ("\\[(\\d)->(\\d)\\]" string)
             (return-from parse-operation `(:operator :replace :from ,a :to ,b)))
           (cl-ppcre:register-groups-bind ((#'parse-integer a))
               ("\\[/(\\d)\\]" string)
             (return-from parse-operation `(:operator :divide :number ,a)))
           (cl-ppcre:register-groups-bind ((#'parse-integer a))
               ("\\[\\*(\\d)\\]" string)
             (return-from parse-operation `(:operator :multiply :number ,a)))
           (cl-ppcre:register-groups-bind ((#'parse-integer a))
               ("\\[(\\d)\\]" string)
             (return-from parse-operation `(:operator :append :number ,a)))
           (error "Unknown operation: ~A" string))))

(defun calculate-possible-numbers (operations &key (results (list 0)) prev-operations (attempts 0))
  (when prev-operations
    (serapeum/bundle:map-permutations (lambda (perm)
                                        (serapeum:nconc1 results
                                                         (calculate-operations perm)))
                                      prev-operations))
  (when (and (< attempts 3) operations)
    (maplist (lambda (rest)
              (calculate-possible-numbers rest
                                          :attempts (1+ attempts)
                                          :results results
                                          :prev-operations (serapeum:append1 prev-operations
                                                                             (first rest))))
             operations))
  results)

(defun calculate-operations (operations &optional (result 0))
  (unless operations
    (return-from calculate-operations result))
  (bind (((:plist operator number from to) (first operations))
         (new-result (ecase operator
                       (:append  (+ number (* 10 result)))
                       (:multiply (* result number))
                       (:divide (floor result number))
                       (:replace (parse-integer (serapeum:string-replace-all from
                                                                             (serapeum:string+ result)
                                                                             to)))
                       (:oct (parse-integer (format nil "~o" result)))
                       (:bksp (floor result 10)))))
    (calculate-operations (rest operations) new-result)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 5 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-5-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-5-part-1"))
       process-part-2))

(defun process-part-2 (_)
  (declare (ignore _))
  0)
