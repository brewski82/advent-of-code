(defpackage #:advent-utils
  (:use #:common-lisp)
  (:import-from #:metabang-bind #:bind)
  (:import-from #:alexandria #:curry #:compose)
  (:local-nicknames (:t :transducers)
                    (:s :serapeum))
  (:export #:map-array
           #:mapc-array
           #:reduce-array
           #:neighbors
           #:neighbor-points
           #:valid-array-indexes-p
           #:to-char-array
           #:array-to-lists
           #:transpose
           #:point
           #:distance
           #:x
           #:y
           #:z
           #:csv-line-to-2d-point
           #:csv-lines-to-2d-points
           #:area
           #:make-grid
           #:row
           #:col
           #:make-edge
           #:point-a
           #:point-b
           #:node
           #:make-node
           #:id
           #:export-all-symbols
           #:bfs
           #:dfs
           #:process-stack))

(in-package #:advent-utils)

;;; Arrays

(defun map-array (fn arr)
  "Return a new array with the same dimensions as ARR. FN is called as (fn value
&rest indexes)."
  (let* ((dims (array-dimensions arr))
         (result (make-array dims
                             :element-type (array-element-type arr))))

    (labels ((walk (dims index-so-far)
               (if (null dims)
                   (let* ((indexes (reverse index-so-far))
                          (value   (apply #'aref arr indexes)))
                     (setf (apply #'aref result indexes)
                           (apply fn value indexes)))
                   (dotimes (i (car dims))
                     (walk (cdr dims) (cons i index-so-far))))))

      (walk dims '())
      result)))


(defun mapc-array (fn arr)
  "Call FN on every element of ARR. FN is called as (fn value &rest indexes)."
  (labels ((walk (dims index-so-far)
             (if (null dims)
                 (let* ((indexes (reverse index-so-far))
                        (value   (apply #'aref arr indexes)))
                   (apply fn value indexes))
                 (dotimes (i (car dims))
                   (walk (cdr dims) (cons i index-so-far))))))
    (walk (array-dimensions arr) '())
    arr))

(defun reduce-array (fn arr &key (initial-value nil initial-p))
  "Reduce over ARR. FN is called as (fn acc value &rest indexes). Returns the final
accumulated value."

  (let* ((dims (array-dimensions arr))
         (acc initial-value)
         (first? t))

    (labels ((walk (dims index-so-far)
               (if (null dims)
                   (let* ((indexes (reverse index-so-far))
                          (value   (apply #'aref arr indexes)))
                     (cond
                       ;; No initial value: first element becomes accumulator
                       ((and (not initial-p) first?)
                        (setf acc value
                              first? nil))
                       ;; Normal reduction
                       (t
                        (setf acc
                              (apply fn acc value indexes)))))
                   (dotimes (i (car dims))
                     (walk (cdr dims) (cons i index-so-far))))))

      (walk dims '())
      acc)))

(defun valid-array-indexes-p (arr row col)
  "Return T if ROW and COL are valid indices for 2D array ARR."
  (let* ((array-dimensions (array-dimensions arr))
         (rows (first array-dimensions))
         (cols (second array-dimensions)))
    (and (< -1 row rows)
         (< -1 col cols))))

(defun neighbor-points (arr row col)
  "Returns the eight neighbors of a 2D array as a list of list of (row col)."
  (remove-if #'null
               (list (and (valid-array-indexes-p arr (1- row) (1- col))
                          (list (1- row) (1- col)))
                     (and (valid-array-indexes-p arr (1- row) col)
                          (list (1- row) col))
                     (and (valid-array-indexes-p arr (1- row) (1+ col))
                          (list (1- row) (1+ col)))
                     (and (valid-array-indexes-p arr row (1+ col))
                          (list row (1+ col)))
                     (and (valid-array-indexes-p arr (1+ row) (1+ col))
                          (list (1+ row) (1+ col)))
                     (and (valid-array-indexes-p arr (1+ row) col)
                          (list (1+ row) col))
                     (and (valid-array-indexes-p arr (1+ row) (1- col))
                          (list (1+ row) (1- col)))
                     (and (valid-array-indexes-p arr row (1- col))
                          (list row (1- col))))))

(defun to-char-array (lines)
  "Convert list of lines into a 2D character array."
  (make-array (list (length lines)
                    (length (first lines)))
              :initial-contents lines))

(defun array-to-lists (array)
  "Convert a 2D array into a list of lists."
  (mapcar (lambda (i)
            (mapcar (lambda (j)
                      (aref array i j))
                    (alexandria:iota (array-dimension array 1))))
          (alexandria:iota (array-dimension array 0))))

(defun transpose (matrix)
  "Transpose a matrix (list of lists)."
  (apply #'mapcar #'list matrix))

;;; Geometry

(defclass point ()
  ((x :accessor x :initarg :x)
   (y :accessor y :initarg :y))
  (:documentation "Base class for geometric points with X and Y coordinates."))

(fset2:define-equality-slots point 'x 'y)

(defclass 2d-point (point)
  ()
  (:documentation "A 2D point with X and Y coordinates."))

(defmethod print-object ((p 2d-point) stream)
  (print-unreadable-object (p stream :type t :identity nil)
    (format stream "(~a, ~a)" (x p) (y p))))

(defclass 3d-point (point)
  ((z :accessor z :initarg :z))
  (:documentation "A 3D point with X, Y, and Z coordinates."))

(fset2:define-equality-slots 3d-point 'x 'y 'z)

(defmethod print-object ((p 3d-point) stream)
  (print-unreadable-object (p stream :type t :identity nil)
    (format stream "(~a, ~a, ~a)" (x p) (y p) (z p))))

(defclass edge ()
  ((point-a :accessor point-a :initarg :point-a)
   (point-b :accessor point-b :initarg :point-b))
  (:documentation "An edge connecting two points."))

(defmethod fset2:compare ((e1 edge) (e2 edge))
  (fset2:compare-slots e1 e2 'point-a 'point-b))

(defun make-edge (p1 p2)
  "Create an edge between P1 and P2, normalizing order for consistent comparison."
  (case (fset2:compare p1 p2)
    (:greater (make-instance 'edge :point-a p2 :point-b p1))
    (otherwise (make-instance 'edge :point-a p1 :point-b p2))))

(defmethod print-object ((e edge) stream)
  (print-unreadable-object (e stream :type t :identity nil)
    (format stream "edge(~a, ~a)" (point-a e) (point-b e))))

(defgeneric row (point)
  (:documentation "Get the row coordinate (Y value) of a point.")
  (:method ((point 2d-point))
    (y point)))

(defgeneric col (point)
  (:documentation "Get the column coordinate (X value) of a point.")
  (:method ((point 2d-point))
    (x point)))

(defgeneric distance (a b)
  (:documentation "Calculate Euclidean distance between two points.")
  (:method ((a 2d-point) (b 2d-point))
    (sqrt (+ (expt (- (x a) (x b)) 2)
             (expt (- (y a) (y b)) 2))))
  (:method ((a 3d-point) (b 3d-point))
    (sqrt (+ (expt (- (x a) (x b)) 2)
             (expt (- (y a) (y b)) 2)
             (expt (- (z a) (z b)) 2)))))

(defgeneric area (a b)
  (:documentation "Calculate bounding box area between two points (inclusive).")
  (:method ((a 2d-point) (b 2d-point))
    (* (1+ (abs (- (x a) (x b))))
       (1+ (abs (- (y a) (y b)))))))

(defun point (&key x y z row col)
  "Create a 2D or 3D point.
Coordinates can be specified as X/Y or ROW/COL. If Z is provided, creates 3D point."
  (if z
      (make-instance '3d-point :x x :y y :z z)
      (make-instance '2d-point :x (or x col) :y (or y row))))

;;; Graphs

(defclass node ()
  ((id :accessor id :initarg :id)
   (neighbors :initarg :neighbors)))

(fset2:define-equality-slots node 'id)

(defmethod print-object ((n node) stream)
  (print-unreadable-object (n stream :type t :identity nil)
    (format stream "(~a, ~a)" (id n) (neighbors n))))

(defun make-node (id neighbors)
  (make-instance 'node :id id :neighbors neighbors))

(defgeneric neighbors (x &key))

(defmethod neighbors ((x node) &key)
  "Returns the neighbors of the node object"
  (slot-value x 'neighbors))

(defmethod neighbors ((arr t) &key row col)
  "Returns the eight neighbors of a 2D as a list."
  (remove-if #'null
             (list (and (valid-array-indexes-p arr (1- row) (1- col))
                        (aref arr (1- row) (1- col)))
                   (and (valid-array-indexes-p arr (1- row) col)
                        (aref arr (1- row) col))
                   (and (valid-array-indexes-p arr (1- row) (1+ col))
                        (aref arr (1- row) (1+ col)))
                   (and (valid-array-indexes-p arr row (1+ col))
                        (aref arr row (1+ col)))
                   (and (valid-array-indexes-p arr (1+ row) (1+ col))
                        (aref arr (1+ row) (1+ col)))
                   (and (valid-array-indexes-p arr (1+ row) col)
                        (aref arr (1+ row) col))
                   (and (valid-array-indexes-p arr (1+ row) (1- col))
                        (aref arr (1+ row) (1- col)))
                   (and (valid-array-indexes-p arr row (1- col))
                        (aref arr row (1- col))))))

;;; Stack

(defun process-stack (&key initial-elements process-element-fn)
  (bind ((stack (copy-list initial-elements)))
    (loop until (null stack)
          do (bind ((es (funcall process-element-fn (pop stack ))))
               (mapc (lambda (e)
                       (push e stack))
                     es)))))

;;; Parsing

(defun csv-line-to-2d-point (line)
  "Parse a line of the form 'X,Y' into a 2D point structure."
  (cl-ppcre:register-groups-bind ((#'parse-integer x)
                                  (#'parse-integer y))
      ("(\\d+),(\\d+)" line)
    (point :x x :y y )))

(defun csv-lines-to-2d-points (lines)
  "Parse multiple CSV lines into a list of 2D points."
  (mapcar #'csv-line-to-2d-point lines))

(defun make-grid (row-count col-count &key initial-element)
  "Create a 2D grid array with ROW-COUNT rows and COL-COUNT columns."
  (make-array (list row-count col-count) :initial-element initial-element))

;;; Search

(defun bfs (&key init-item done? next)
  "Generic breadth-first search.

INIT-ITEM: starting state.
DONE?: predicate function to check if goal reached. If true, return result.
NEXT: function that returns a list of items to enqueue. Receives the current item."
  (bind ((q (fset2:seq init-item :default nil)))
    (loop (bind ((item (fset2:pop-first q))
                 (result (and item (funcall done? item))))
            (when (or (not item) result)
              (return-from bfs result))
            (mapc (lambda (n) (fset2:push-last q n))
                  (funcall next item))))))

(defun dfs (&key item done? next)
  "Generic depth-first search.

ITEM: starting state.
DONE?: predicate function to check if goal reached. If true, return result.
NEXT: function that returns a list of items to check next. Receives the current item.

LIMITATIONS:
- This implementation uses simple recursion and does NOT track visited states.
- May cause stack overflow on graphs with cycles or very deep searches.
- Intended for tree structures or directed acyclic graphs (DAGs) only.
- Callers are responsible for cycle detection if needed.

Returns NIL if search exhausts all possibilities without finding a solution."
  (or (funcall done? item)
      (some (curry #'dfs :done? done? :next next :item)
            (funcall next item))))

;;; Package management

(defun export-all-symbols (package-designator)
  "Programmatically exports all symbols whose home package is PACKAGE-DESIGNATOR."
  (let ((package (or (find-package package-designator)
                     (error "package not found: ~A" package-designator))))
    (do-external-symbols (sym package)
      ;; Only export the symbol if its home package matches (skips inherited
      ;; symbols)
      (when (eq (symbol-package sym) package)
        (export sym)))))
