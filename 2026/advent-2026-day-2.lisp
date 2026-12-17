(defpackage #:advent-2026/day-2
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-2)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 2 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-2-part-1 ()
  (~>> (uiop:read-file-string (downloaded-pathname "day-2-part-1"))
       serapeum:trim-whitespace
       process-part-1))

(defun process-part-1 (string)
  "Calculate total distance between colors in STRING."
  (~>> (t:transduce #'t:pass
                    (t:fold #'next-distance
                            `(:distance 0 :prev-color #\r))
                    string)
       (getf _ :distance)))

(defun next-distance (state next-color)
  "Calculate the distance between PREV-COLOR and NEXT-COLOR.

STATE is a plist with :distance and :prev-color keys.
NEXT-COLOR is the next color character.

Returns updated state with cumulative distance."
  (bind (((:plist distance prev-color) state)
         (next-color-index (color-index next-color))
         (prev-color-index (color-index prev-color))
         (next-distance (if (< prev-color-index next-color-index)
                            (+ distance (- next-color-index prev-color-index))
                            (+ distance next-color-index (- 6 prev-color-index)))))
    `(:distance ,next-distance
      :prev-color ,next-color)))

(defun color-index (color)
  "Convert COLOR character to its position index.

COLOR is one of: #\\r, #\\o, #\\y, #\\g, #\\b, #\\v.
Returns an integer from 0-5."
  (ecase color
    (#\r 0)
    (#\o 1)
    (#\y 2)
    (#\g 3)
    (#\b 4)
    (#\v 5)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 2 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *colors* (serapeum:vect #\r #\o #\y #\g #\b #\v))

(defun lookup-color (index)
  (aref *colors* index))

(defun day-2-part-2 ()
  (~>> (uiop:read-file-string (downloaded-pathname "day-2-part-1"))
       serapeum:trim-whitespace
       process-part-2))

(defun process-part-2 (string)
  "Calculate optimal distance for rearranging colors in STRING."
  (~>> string
       serapeum:frequencies
       alexandria:hash-table-alist
       to-map
       calculate))

(defun to-map (alist)
  (reduce (lambda (map pair)
            (fset:with map (car pair) (cdr pair)))
          alist
          :initial-value (fset:empty-map 0)))

(defun calculate (color-map &key (color-index 0) (sum 0))
  "Calculate total distance for optimal color arrangement.

COLOR-MAP is an FSet map of colors to their frequencies.
COLOR-INDEX is the starting color index (default 0).
SUM is the accumulated total distance.

Returns the minimum total distance."
  (if (fset:empty? color-map)
      sum
      (bind (((:plist next-color-index distance)
              (farthest-away-from color-index color-map))
             (next-color (lookup-color next-color-index))
             (occurences (fset:@ color-map next-color))
             (sum (+ sum distance (* (1- occurences) 6))))
        (calculate (fset:less color-map next-color)
                   :color-index next-color-index
                   :sum sum))))

(defun farthest-away-from (color-index color-map &optional (distance 6))
  "Find the farthest color from COLOR-INDEX that exists in COLOR-MAP.

COLOR-INDEX is the starting color index.
COLOR-MAP is an FSet map of colors to frequencies.
DISTANCE is the current distance being checked (default 6).

Returns a plist with :next-color-index and :distance keys."
  (bind ((next-index (if (zerop color-index)
                         5
                         (1- color-index)))
         (value (fset:@ color-map (lookup-color color-index))))
    (if (zerop value)
        (farthest-away-from next-index color-map (1- distance))
        `(:next-color-index ,color-index :distance ,distance))))
