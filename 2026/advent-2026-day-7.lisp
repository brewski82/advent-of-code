(defpackage #:advent-2026/day-7
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-7)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 7 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-7-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-7-part-1"))
       process-part-1))

(defun process-part-1 (lines)
  (~>> lines
       (mapcar #'parse-line)
       to-map
       find-shovel
       format-coordinates))

(defun parse-line (line)
  (cl-ppcre:register-groups-bind (location (#'parse-integer x y))
      ("(\\w+) is at (\\d+),(\\d+)" line)
    (return-from parse-line `(:location ,location  :type :absolute
                              :x ,x :y ,y)))
  (cl-ppcre:register-groups-bind (location (#'parse-integer x y) from)
      ("(\\w+) is ([-+]?\\d+),([-+]?\\d+) from (\\w+)" line)
    (return-from parse-line `(:location ,location  :type :relative
                              :from ,from :x ,x :y ,y)))
  (cl-ppcre:register-groups-bind (location start end)
      ("(\\w+) is between (\\w+) and (\\w+)" line)
    (return-from parse-line `(:location ,location  :type :between
                              :start ,start :end ,end)))
  (error "unable to parse ~A" line))

(defun to-map (locations)
  (bind ((map (fset2:empty-map :no-default? t)))
    (mapc (lambda (location)
            (fset:includef map
                           (getf location :location)
                           location))
          locations)
    map))

(defun find-shovel (map)
  (process-stack :initial-elements (list (fset:@ map "SHOVEL"))
                 :process-element-fn (lambda (location)
                                       (ecase (getf location :type)
                                         (:relative (bind (((:plist (id location) from x y) location))
                                                      (if (have-coordinates? map from)
                                                          (bind (((x . y) (calculate-relative-coordinates map from x y)))
                                                            (fset:includef map id
                                                                           `(:location ,id  :type :absolute
                                                                             :x ,x :y ,y))
                                                            nil)
                                                          (list location (fset:@ map from)))))
                                         (:between (bind (((:plist (id location) start end) location)
                                                          (missing-coordinates (remove-if (curry #'have-coordinates? map)
                                                                                          (list start end))))
                                                     (if missing-coordinates
                                                         (append (list location) (mapcar (lambda (l) (fset:@ map l)) missing-coordinates))
                                                         (bind (((x . y) (calculate-between-coordinates map start end)))
                                                           (fset:includef map id
                                                                          `(:location ,id  :type :absolute
                                                                            :x ,x :y ,y))
                                                           nil))))
                                         (:absolute nil))))
  map)

(defun have-coordinates? (map location-id)
  (eql :absolute (getf (fset:@ map location-id) :type)))

(defun calculate-relative-coordinates (map from dx dy)
  (bind ((from-location (fset:@ map from))
         ((:plist x y) from-location))
    (cons (+ x dx)
          (+ y dy))))

(defun calculate-between-coordinates (map start end)
  (bind ((start-location (fset:@ map start))
         (end-location (fset:@ map end))
         (start-x (getf start-location :x))
         (start-y (getf start-location :y))
         (end-x (getf end-location :x))
         (end-y (getf end-location :y))
         (absx (abs (- start-x end-x)))
         (absy (abs (- start-y end-y)))
         (new-x (+ (min start-x end-x) (/ absx 2)))
         (new-y (+ (min start-y end-y) (/ absy 2))))
    (cons new-x new-y)))

(defun format-coordinates (map)
  (bind ((shovel (fset:@ map "SHOVEL"))
         ((:plist x y) shovel))
    (format nil "~A,~A" x y)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 7 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-7-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-7-part-1"))
       process-part-2))

(defun process-part-2 (_)
  "Process Day 7 Part 2 puzzle input.

  _ is a list of strings from the puzzle input.

  Returns the solution for part 2."
  (declare (ignore _))
  0)
