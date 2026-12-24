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
     (mapcar (lambda (node)
               (make-node node (fset:set light)))
             connected-lights)
     (make-node light (fset:convert 'fset:set connected-lights)))))

(defun make-graph (nodes)
  (bind ((set (fset:empty-set)))
    (mapc (lambda (node)
            (bind (((:values exists? matching-node)
                    (fset:lookup set node)))
              (when exists?
                (fset:excludef set matching-node))
              (fset:includef set (make-node (id node)
                                            (fset:set (fset:$ (neighbors node))
                                                      (fset:$ (if exists?
                                                                  (neighbors matching-node)
                                                                  (fset:empty-set))))))))
          nodes)
    set))

(defun find-center (graph)
  (if (= 1 (fset:size graph))
      (id (fset:arb graph))
      (find-center (remove-borders graph))))

(defun remove-borders (graph)
  (bind ((border-nodes (fset:filter (lambda (node)
                                      (<= (fset:size (neighbors node))
                                          2))
                                    graph))
         (border-ids (fset:image #'id border-nodes)))
    (fset:set-difference (fset:image (lambda (node)
                                       (make-node (id node)
                                                  (fset:set-difference (neighbors node)
                                                                       border-ids)))
                                     graph)
                         border-nodes)))

(defun merge-lights (graph neighbor light))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 6 part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-6-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-6-part-1"))
       process-part-2))

(defun process-part-2 (_)
  (declare (ignore _))
  0)
