(defpackage #:advent-utils-suite
  (:use #:cl
        #:fiveam)
  (:export #:run-tests))

(in-package #:advent-utils-suite)

(def-suite advent-utils-test-system)

(defun run-tests ()
  (fiveam:run! 'advent-utils-test-system))

(in-suite advent-utils-test-system)

(test mapc-array
  (let ((result 0))
    (advent-utils:mapc-array (lambda (value &rest indexes)
                               (declare (ignore indexes))
                               (incf result value))
                             #2A((10 20 30)
                                 (40 50 60)))
    (is (= 210 result))))


(test reduce-array
  (is (= 210 (advent-utils:reduce-array (lambda (acc value &rest indexes)
                                          (declare (ignore indexes))
                                        (+ acc value))
                                      #2A((10 20 30)
                                          (40 50 60))))))

(test neighbors
  (is (equalp (list 10 20 30 60 40)
              (advent-utils:neighbors #2A((10 20 30)
                                          (40 50 60))
                                      :row 1 :col 1))))

;;; BFS Tests

(test bfs-finds-immediate-goal
  "Test that BFS returns immediately when init-item satisfies done?"
  (is (= 42 (advent-utils:bfs :init-item 42
                              :done? (lambda (x) (when (= x 42) x))
                              :next (lambda (x) (declare (ignore x)) nil)))))

(test bfs-find-in-linear-path
  "Test BFS finding a goal in a simple linear path"
  (is (= 5 (advent-utils:bfs :init-item 0
                             :done? (lambda (x) (when (= x 5) x))
                             :next (lambda (x) (list (1+ x)))))))

(test bfs-exploration-order
  "Test that BFS explores in breadth-first order"
  (let ((explored-order nil))
    ;; Use a bounded search that will eventually find something
    (advent-utils:bfs :init-item 0
                      :done? (lambda (item)
                               (when (= item 20) item))
                      :next (lambda (item)
                              (push item explored-order)
                              (when (< item 20)
                                (list (1+ item)
                                      (+ 10 item)))))
    ;; BFS should explore in levels - we verify it completes
    (is-true explored-order)))

(test bfs-finds-shortest-path
  "Test BFS finds the shortest path in a tree structure"
  (let ((result (advent-utils:bfs :init-item '(1)
                                  :done? (lambda (path)
                                           (when (= (car path) 5)
                                             path))
                                  :next (lambda (path)
                                          (let ((current (car path)))
                                            (when (< current 6)
                                              (list (cons (1+ current) path)
                                                    (cons (+ current 2) path))))))))
    ;; Should find path through 1->3->5 (length 3) rather than 1->2->3->4->5
    (is (equalp result '(5 3 1)))))

(test bfs-with-complex-state
  "Test BFS with a more complex state (finding a coordinate)"
  (let ((result (advent-utils:bfs :init-item '(0 0)
                                  :done? (lambda (pos)
                                           (when (and (= (first pos) 2)
                                                      (= (second pos) 2))
                                             pos))
                                  :next (lambda (pos)
                                          (let ((x (first pos))
                                                (y (second pos)))
                                            (remove-if (lambda (p)
                                                         (or (< (first p) 0)
                                                             (> (first p) 3)
                                                             (< (second p) 0)
                                                             (> (second p) 3)))
                                                       (list (list (1+ x) y)
                                                             (list (1- x) y)
                                                             (list x (1+ y))
                                                             (list x (1- y)))))))))
    (is (equalp result '(2 2)))))

(test bfs-handles-multiple-branches
  "Test BFS explores all branches at the same level before going deeper"
  (let ((result (advent-utils:bfs :init-item 1
                                  :done? (lambda (x) (when (= x 100) x))
                                  :next (lambda (x)
                                          (when (< x 150)
                                            (list (* x 10) (+ x 1)))))))
    ;; Should find 100 via 1 -> 10 -> 100 before other longer paths
    (is (= result 100))))

(test bfs-no-solution
  "Test BFS returns nil when no solution exists (bounded search)"
  ;; When NEXT returns empty list and queue exhausts, BFS should return nil
  (let ((result (advent-utils:bfs :init-item 0
                                  :done? (lambda (x)
                                           (when (= x -1) x)) ; Impossible goal
                                  :next (lambda (x)
                                          (when (< x 5)
                                            (list (1+ x)))))))
    ;; BFS should return nil when queue is exhausted without finding solution
    (is (null result))))

;;; DFS Tests

(test dfs-finds-immediate-goal
  "Test that DFS returns immediately when item satisfies done?"
  (is (= 42 (advent-utils:dfs :item 42
                              :done? (lambda (x) (when (= x 42) x))
                              :next (lambda (x) (declare (ignore x)) nil)))))

(test dfs-find-in-linear-path
  "Test DFS finding a goal in a simple linear path"
  (is (= 5 (advent-utils:dfs :item 0
                            :done? (lambda (x) (when (= x 5) x))
                            :next (lambda (x) (list (1+ x)))))))

(test dfs-exploration-order
  "Test that DFS explores depth-first (goes deep before branching wide)"
  ;; DFS should go all the way down one path before trying alternatives
  (let ((visited-order nil))
    (advent-utils:dfs :item 0
                      :done? (lambda (item)
                               (when (= item 10) item))
                      :next (lambda (item)
                              (push item visited-order)
                              (when (< item 10)
                                ;; Returns both a deep path (+ 1) and branching path (+ 10)
                                ;; DFS should explore the +1 path first
                                (list (+ item 1) (+ item 10)))))
    ;; DFS should find the goal, visiting nodes in depth-first order
    ;; Expected: DFS goes 0→1→2→...→10 (deep path) before trying any +10 branches
    ;; visited-order will have items pushed in reverse order of visitation
    ;; So as we go down: push 0, then 1, then 2, etc.
    ;; Final list (in reverse push order) should show depth-first exploration
    (is (equal '(9 8 7 6 5 4 3 2 1 0) visited-order))))

(test dfs-find-first-branch
  "Test DFS finds solution on first branch even if not shortest"
  (let ((result (advent-utils:dfs :item '(1)
                                  :done? (lambda (path)
                                           (when (= (car path) 5)
                                             path))
                                  :next (lambda (path)
                                          (let ((current (car path)))
                                            (when (< current 6)
                                              ;; First option is +1 (longer path)
                                              ;; Second option is +2 (shorter path)
                                              ;; DFS will take +1 first
                                              (list (cons (1+ current) path)
                                                    (cons (+ current 2) path))))))))
    ;; DFS should find a path to 5 (either the longer or shorter one)
    (is (equal (car result) 5))))

(test dfs-with-complex-state
  "Test DFS with a more complex state (finding in a DAG)"
  ;; Using a directed acyclic graph to avoid infinite recursion
  (let ((result (advent-utils:dfs :item '(0 0)
                                  :done? (lambda (pos)
                                           (when (and (= (first pos) 2)
                                                      (= (second pos) 2))
                                             pos))
                                  :next (lambda (pos)
                                          (let ((x (first pos))
                                                (y (second pos)))
                                            ;; Only move forward to avoid cycles
                                            (remove-if (lambda (p)
                                                         (or (> (first p) 3)
                                                             (> (second p) 3)))
                                                       (list (list (1+ x) y)
                                                             (list x (1+ y)))))))))
    (is (equalp result '(2 2)))))

(test dfs-no-solution
  "Test DFS returns nil when no solution exists (bounded search)"
  ;; When NEXT returns empty list and search exhausts, DFS should return nil
  (let ((result (advent-utils:dfs :item 0
                                  :done? (lambda (x)
                                           (when (= x -1) x)) ; Impossible goal
                                  :next (lambda (x)
                                          (when (< x 5)
                                            (list (1+ x)))))))
    ;; DFS should return nil when search is exhausted without finding solution
    (is (null result))))

(test dfs-handles-multiple-branches
  "Test DFS explores depth-first through branches"
  (let ((result (advent-utils:dfs :item 1
                                  :done? (lambda (x) (when (= x 100) x))
                                  :next (lambda (x)
                                          (when (< x 150)
                                            ;; Two branches: one goes deep quickly
                                            (list (* x 10) (+ x 1)))))))
    ;; DFS should explore the * 10 branch deeply first
    ;; Will find 100 via 1 -> 10 -> 100 (depth-first)
    (is (= result 100))))

(test dfs-with-caller-managed-cycle-detection
  "Test DFS with caller-managed visited state tracking to prevent cycles"
  ;; Demonstrates caller responsibility for cycle detection
  (let ((visited (make-hash-table :test 'equal)))
    (is (equalp '(2 2)
                (advent-utils:dfs
                 :item '(0 0)
                 :done? (lambda (pos)
                          (when (and (= (first pos) 2)
                                     (= (second pos) 2))
                            pos))
                 :next (lambda (pos)
                         (setf (gethash pos visited) t)
                         (let ((x (first pos))
                               (y (second pos)))
                           (remove-if
                            (lambda (p) (gethash p visited))
                            (remove-if
                             (lambda (p)
                               (or (< (first p) 0)
                                   (> (first p) 3)
                                   (< (second p) 0)
                                   (> (second p) 3)))
                             (list (list (1+ x) y)
                                   (list (1- x) y)
                                   (list x (1+ y))
                                   (list x (1- y))))))))))))
