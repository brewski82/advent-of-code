(defpackage #:advent-2026/day-6
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)
                    (:s :serapeum)))

(in-package #:advent-2026/day-6)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 6 part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-6-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-6-part-1"))
       process-part-1))

(defun process-part-1 (strings)
  (~>> strings
       (mapcan #'parse-nodes)
       make-graph
       find-center))

(defun parse-nodes (string)
  (bind ((split (str:split "-" string))
         ((light connected-lights) split)
         (light (parse-integer light))
         (connected-lights (str:split "," connected-lights))
         (connected-lights (mapcar #'parse-integer connected-lights)))
    (s:append1
     (mapcar (rcurry #'make-node (fset:set light))
             connected-lights)
     (make-node light (fset:convert 'fset:set connected-lights)))))

(defun make-graph (nodes)
  (bind ((set (fset:empty-set)))
    (mapc (lambda (node)
            (bind (((:values exists? matching-node)
                    (fset:lookup set node)))
              (when exists?
                (fset:excludef set matching-node))
              (fset:includef set (merge-lights node matching-node))))
          nodes)
    set))

(defun find-center (graph)
  (if (= 1 (fset:size graph))
      (id (fset:arb graph))
      (find-center (remove-borders graph))))

(defun remove-borders (graph)
  (bind ((border-nodes (fset:filter (compose (rcurry #'<= 2) #'fset:size #'neighbors)
                                    graph))
         (border-ids (fset:image #'id border-nodes)))
    (fset:set-difference (fset:image (curry #'remove-border-neighbors border-ids)
                                     graph)
                         border-nodes)))

(defun remove-border-neighbors (border-ids node)
  (make-node (id node)
             (fset:set-difference (neighbors node)
                                  border-ids)))

(defun merge-lights (a b)
  (make-node (id a)
             (fset:set (fset:$ (neighbors a))
                       (fset:$ (if b
                                   (neighbors b)
                                   (fset:empty-set))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 6 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-6-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-6-part-1"))
       process-part-2))

(defparameter *anchors*
  '((1 47 . 30)
    (2 29 . 59)
    (3 56 . 35))
  "Required positions of known lights, as (ID X . Y).")

(defun process-part-2 (strings &optional (anchors *anchors*) (target 2026))
  (s:~> (mapcan #'parse-nodes strings)
      make-graph
      (calculate-coordinate anchors target)
      format-coordinates))

(defun calculate-coordinate (graph anchors target)
  "Return the position of light TARGET once the ANCHORS are in place."
  (bind ((positions (grid-positions (adjacency-table graph))))
    ;; Try all 8 rotations/reflections. The right one needs the same
    ;; translation to move every anchor into place.
    (dolist (transform (orientations))
      (bind ((offsets (mapcar (lambda (anchor)
                                (bind (((id . goal) anchor)
                                       (p (funcall transform (gethash id positions))))
                                  (cons (- (car goal) (car p))
                                        (- (cdr goal) (cdr p)))))
                              anchors))
             (offset (first offsets)))
        (when (every (curry #'equal offset) offsets)
          (bind ((p (funcall transform (gethash target positions))))
            (return (cons (+ (car p) (car offset))
                          (+ (cdr p) (cdr offset))))))))))

(defun adjacency-table (graph)
  "Hash table of light ID to a list of neighbor IDs."
  (bind ((table (make-hash-table)))
    (fset:do-set (node graph table)
      (setf (gethash (id node) table)
            (fset:convert 'list (neighbors node))))))

(defun distances (table start)
  "Breadth-first search: hash table of light ID to steps from START."
  (bind ((dist (make-hash-table))
         (frontier (list start)))
    (setf (gethash start dist) 0)
    (loop :for steps :from 1
          :while frontier
          :do (setf frontier
                    (loop :for id :in frontier
                          :nconc (loop :for next :in (gethash id table)
                                       :unless (gethash next dist)
                                         :do (setf (gethash next dist) steps)
                                         :and :collect next))))
    dist))

(defun grid-positions (table)
  "Hash table of light ID to (X . Y), in an arbitrary orientation.

Take two corners A = (0,0) and B = (MAX,0). A light's distance from A is
x + y and its distance from B is (MAX - x) + y, which we solve for x and y."
  (bind ((max (1- (isqrt (hash-table-count table))))
         (corners (loop :for id :being :the :hash-keys :of table
                          :using (hash-value adjacent)
                        :when (= 2 (length adjacent))
                          :collect id))
         (from-a (distances table (first corners)))
         ;; The opposite corner is 2*MAX away, the other two are MAX away.
         (b (find max (rest corners) :key (rcurry #'gethash from-a)))
         (from-b (distances table b))
         (positions (make-hash-table)))
    (loop :for id :being :the :hash-keys :of from-a :using (hash-value da)
          :for db := (gethash id from-b)
          :do (setf (gethash id positions)
                    (cons (/ (+ da (- db) max) 2)
                          (/ (+ da db (- max)) 2))))
    positions))

(defun orientations ()
  "The 8 ways to rotate and flip a point (X . Y) about the origin."
  (loop :for swap :in '(nil t)
        :nconc (loop :for sx :in '(1 -1)
                     :nconc (loop :for sy :in '(1 -1)
                                  :collect (let ((swap swap) (sx sx) (sy sy))
                                             (lambda (p)
                                               (bind (((x . y) p))
                                                 (when swap (rotatef x y))
                                                 (cons (* sx x) (* sy y)))))))))

(defun format-coordinates (coordinates)
  (format nil "~A,~A" (car coordinates) (cdr coordinates)))
