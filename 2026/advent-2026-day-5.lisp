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
       calculate-three-presses
       (fset:reduce #'+)))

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

(defun calculate-three-presses (operations)
  (bind ((seen (fset:empty-set)))
    (bfs :init-item `(:value 0 :presses 0)
         :done? (constantly nil)
         :next (lambda (item)
                 (bind (((:plist value presses) item))
                   (fset:includef seen value)
                   (if (>= presses 3)
                       nil
                       (t:transduce (t:comp (t:map (curry #'next-press value presses))
                                            (t:filter (lambda (item)
                                                        (not (fset:contains? seen (getf item :value))))))
                                    #'t:cons
                                    operations)))))
    seen))

(defun next-press (value presses operation)
  `(:presses ,(1+ presses)
    :value ,(calculate-operation operation value)))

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
       calculate-all-presses
       (fset:reduce #'+)))

(defun calculate-all-presses (operations)
  (bind ((seen (fset:empty-set)))
    (bfs :init-item 0
         :done? (constantly nil)
         :next (lambda (item)
                 (fset:includef seen item)
                 (t:transduce (t:comp (t:map (curry #'next-capped-value item))
                                      (t:filter (t:comp #'not (curry #'fset:contains? seen))))
                              #'t:cons
                              operations)))
    seen))

(defun next-capped-value (value operation)
  (bind ((possible-next (calculate-operation operation value)))
    (if (> possible-next 9999)
        value
        possible-next)))
