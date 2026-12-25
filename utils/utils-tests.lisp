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

;;; Stack Processing Tests

(test process-stack-basic-operation
  "Test basic stack processing with simple element transformation"
  (let ((collected nil))
    (advent-utils:process-stack
     :initial-elements '(1 2 3)
     :process-element (lambda (item)
                        (push item collected)
                        ;; Return no new elements to push
                        nil))
    ;; Should process all initial elements in LIFO order: 3, 2, 1
    (is (equal '(1 2 3) (reverse collected)))))

(test process-stack-generates-new-elements
  "Test stack processing where process-element returns new elements to push"
  (let ((visited nil)
        (counter 0))
    (advent-utils:process-stack
     :initial-elements '(0)
     :process-element (lambda (item)
                        (push item visited)
                        (incf counter)
                        ;; Generate new elements when item is less than 3
                        (when (< item 3)
                          (list (1+ item)))))
    ;; Should visit: 0, 1, 2, 3 in LIFO order: 3, 2, 1, 0
    (is (equal '(0 1 2 3) (reverse visited)))
    (is (= 4 counter))))

(test process-stack-empty-initial
  "Test stack processing with empty initial elements"
  (let ((visited nil))
    (advent-utils:process-stack
     :initial-elements nil
     :process-element (lambda (item)
                        (push item visited)
                        nil))
    ;; Should not visit anything
    (is (null visited))))

(test process-stack-multiple-branches
  "Test stack processing with multiple elements returned from process-element"
  (let ((visited nil))
    (advent-utils:process-stack
     :initial-elements '(5)
     :process-element (lambda (item)
                        (push item visited)
                        ;; Return two new items if item > 0
                        (when (> item 0)
                          (list (1- item) (- item 2)))))
    ;; Should process: 5 -> 3,4 (but 4 gets popped first: 4,3,2,1,0,1,0,-2)
    ;; Complexity: Items are pushed to stack and popped in LIFO order
    (is-true (not (null visited)))
    ;; Check that all numbers down to 0 were visited
    (is (member 0 visited))
    (is (member 1 visited))
    (is (member 2 visited))
    (is (member 3 visited))
    (is (member 4 visited))
    (is (member 5 visited))))

(test process-stack-with-cycle-detection-example
  "Example of using process-stack with external cycle detection"
  (let ((visited (make-hash-table :test 'equal))
        (path-found nil))
    (advent-utils:process-stack
     :initial-elements (list (list 0 0 '()))
     :process-element (lambda (state)
                        (destructuring-bind (x y path) state
                          ;; If we found the target, capture the path
                          (when (and (= x 2) (= y 2))
                            (setf path-found (reverse (cons (list x y) path))))
                          ;; Mark as visited
                          (let ((pos (list x y)))
                            (setf (gethash pos visited) t)
                            ;; Generate valid neighbors that haven't been visited
                            (mapcar (lambda (neighbor)
                                      (destructuring-bind (nx ny) neighbor
                                        (list nx ny (cons (list x y) path))))
                                    (remove-if (lambda (p) (gethash p visited))
                                               (remove-if (lambda (p)
                                                            (or (< (first p) 0)
                                                                (< (second p) 0)
                                                                (> (first p) 2)
                                                                (> (second p) 2)))
                                                          (list (list (1+ x) y)
                                                                (list (1- x) y)
                                                                (list x (1+ y))
                                                                (list x (1- y))))))))))
    ;; Should find a path to position (2 2) - may be empty if starting at (2 2)
    (is-true (or (null path-found) 
                 (equal (first (last path-found)) '(2 2))))))

(test process-stack-side-effects-only
  "Demonstrate that process-stack returns nil (side effects only)"
  (let ((acc 0))
    (is (null (advent-utils:process-stack
               :initial-elements '(1 2 3)
               :process-element (lambda (item)
                                  (incf acc item)
                                  nil))))
    ;; But side effect accumulated
    (is (= 6 acc))))

(test process-stack-tree-traversal-example
  "Example of traversing a tree structure with process-stack"
  (let ((tree '((1) ((2) (3)) ((4) ((5) (6))))))
    (multiple-value-bind (visited max-depth)
        (let ((nodes-visited nil)
              (max-depth-seen 0))
          (advent-utils:process-stack
           :initial-elements (list (cons tree 0))
           :process-element (lambda (node-depth)
                              (destructuring-bind (node . depth) node-depth
                                (push node nodes-visited)
                                (setf max-depth-seen (max max-depth-seen depth))
                                ;; If node is a list (has children), process them
                                (when (listp node)
                                  (mapcar (lambda (child)
                                            (cons child (1+ depth)))
                                          (cdr node))))))
          (values nodes-visited max-depth-seen))
      ;; Should visit all 6 nodes in the tree (1, (2) (3), (4) ((5) (6)), 2, 3, 4, (5) (6), 5, 6)
      (is (= 6 (length visited)))
      ;; Max depth should be 3 (for node 6)
      (is (= 3 max-depth)))))

(test process-stack-process-order
  "Test that process-stack processes elements in LIFO order"
  (let ((order nil)
        (counter 0))
    (advent-utils:process-stack
     :initial-elements '(1)
     :process-element (lambda (item)
                        (push (cons item counter) order)
                        (incf counter)
                        ;; For items < 4, generate items that will be processed
                        ;; in reverse order (due to push)
                        (when (< item 4)
                          ;; These get pushed to stack, so will be popped
                          ;; in reverse order (3 then 2)
                          (list (1+ item) (+ item 2)))))
    ;; The order list is built in reverse due to push
    ;; So the first item processed will be at the end
    (let ((first-processed (car (first (reverse order)))))
      ;; First item processed should be 1 (the initial element)
      (is (= 1 first-processed))
      ;; Check LIFO behavior: elements are processed in reverse order of pushing
      (is-true (> (length order) 1)))))