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
  (bind ((new-result (calculate-operation (first operations) result)))
    (calculate-operations (rest operations) new-result)))

(defun calculate-operation (operation prev-result)
  (bind (((:plist operator number from to) operation))
    (ecase operator
      (:append  (+ number (* 10 prev-result)))
      (:multiply (* prev-result number))
      (:divide (floor prev-result number))
      (:replace (parse-integer (serapeum:string-replace-all from
                                                            (serapeum:string+ prev-result)
                                                            to)))
      (:oct (parse-integer (format nil "~o" prev-result)))
      (:bksp (floor prev-result 10)))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 5 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-5-part-2 ()
  (~>> (uiop:read-file-string (downloaded-pathname "day-5-part-1"))
       process-part-2))

(defun process-part-2 (string)
  (~>> string
       serapeum:tokens
       (mapcar #'parse-operation)
       all-presses
       (fset:reduce #'+)))

(defun all-presses (operations)
  (bind ((seen (fset:empty-set)))
    (bfs :init-item 0
         :done? (lambda (item) nil)
         :next (lambda (item)
                 (fset:includef seen item)
                 (remove-if (curry #'fset:contains? seen)
                            (mapcar (lambda (operation)
                                      (bind ((possible-next (calculate-operation operation item)))
                                        (if (> possible-next 9999)
                                            item
                                            possible-next)))
                                    operations))))
    seen))
