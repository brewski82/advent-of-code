(defpackage #:advent-2026-suite
  (:use #:cl
        #:fiveam)
  (:export #:run-tests))

(in-package #:advent-2026-suite)

(def-suite advent-2026-test-system)

(defun run-tests ()
  (run! 'advent-2026-test-system))

(in-suite advent-2026-test-system)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defparameter *day-1-part-1-sample-input* (list "57"
                                                "57"
                                                "55"
                                                "57"
                                                "76"
                                                "78"
                                                "57"
                                                "45"
                                                "43"
                                                "78"
                                                "43"
                                                "76"
                                                "43"
                                                "78"
                                                "57"
                                                "45"
                                                "57"
                                                "76"
                                                "43"
                                                "43"
                                                "76"))

(test day-1-part-1-sample
  (is (= 186276
         (advent-2026/day-1::process-part-1 *day-1-part-1-sample-input*))))

(test day-1-part-1
  (is (= 147517440 (advent-2026/day-1::day-1-part-1))))

(test day-1-part-2-sample
  (is (= 193050
         (advent-2026/day-1::process-part-2 *day-1-part-1-sample-input*))))

(test day-1-part-2
  (is (= 333520242 (advent-2026/day-1::day-1-part-2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test day-2-part-1-sample
  (is (= 16 (advent-2026/day-2::process-part-1 "obbvb"))))

(test day-2-part-1
  (is (= 3769 (advent-2026/day-2::day-2-part-1))))

(test day-2-part-2-sample
  (is (= 32 (advent-2026/day-2::process-part-2 "rybryb"))))

(test day-2-part-2
  (is (= 6175 (advent-2026/day-2::day-2-part-2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 3
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test day-3-part-1-sample
  (is (and (= 2 (advent-2026/day-3::process-part-1 (list "#...#.."
                                                         "......."
                                                         "..#...#"
                                                         "......."
                                                         "#...#.."
                                                         "......."
                                                         "..#...#")))
           (= 5 (advent-2026/day-3::process-part-1 (list "#.#.#"
                                                         "....."
                                                         "#.#.#"
                                                         "....."
                                                         "#.#.#"))))))

(test day-3-part-1
  (is (= 312 (advent-2026/day-3::day-3-part-1))))

(test day-3-part-2-sample
  (is (and (= 1
              (advent-2026/day-3::process-part-2 (list "#...#"
                                                       "....."
                                                       "....."
                                                       "....."
                                                       "#...#"))
              (advent-2026/day-3::process-part-2 (list ".#..."
                                                       "....#"
                                                       "....."
                                                       "#...."
                                                       "...#."))
              (advent-2026/day-3::process-part-2 (list "..#.."
                                                       "....."
                                                       "#...#"
                                                       "....."
                                                       "..#.."))
              (advent-2026/day-3::process-part-2 (list "....#.."
                                                       "......."
                                                       "#......"
                                                       "......."
                                                       "......#"
                                                       "......."
                                                       "..#....")))
           (= 6
              (advent-2026/day-3::process-part-2 (list "#..#..#"
                                                       "......."
                                                       "......."
                                                       "#..#..#"
                                                       "......."
                                                       "......."
                                                       "#..#..#"))
              (advent-2026/day-3::process-part-2 (list "..#...."
                                                       "....#.."
                                                       ".#....#"
                                                       "...#..."
                                                       "#....#."
                                                       "..#...."
                                                       "....#..")))
           (= 5
              (advent-2026/day-3::process-part-2 (list "#.###"
                                                       ".##.#"
                                                       "##.##"
                                                       ".#.#."
                                                       ".##.#")))
           (= 196
              (advent-2026/day-3::process-part-2 (list "#######"
                                                       "#######"
                                                       "#######"
                                                       "#######"
                                                       "#######"
                                                       "#######"
                                                       "#######"))))))

(test day-3-part-2
  (is (= 1417 (advent-2026/day-3::day-3-part-2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 4
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test day-4-part-1-sample
  (is (= 16 (advent-2026/day-4::process-part-1 '("rgbrgbrgbr"
                                                  "?rv"
                                                  "o??v???y"
                                                  "??bg?v??"
                                                  "??b?????"
                                                  "???")))))

(test day-4-part-1
  (is (= 8117 (advent-2026/day-4::day-4-part-1))))

(test day-4-part-2
  (is (= 1898 (advent-2026/day-4::day-4-part-2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 5
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test day-5-part-1-sample
  (is (= 4268 (advent-2026/day-5::process-part-1 "[9] [*9] [/2] [1->9] [oct] [bksp]"))))

(test day-5-part-1
  (is (= 21813 (advent-2026/day-5::day-5-part-1))))

(test day-5-part-2-sample
  (is (= 35332647 (advent-2026/day-5::process-part-2 "[9] [*9] [/2] [1->9] [oct] [bksp]"))))

(test day-5-part-2
  (is (= 41811222 (advent-2026/day-5::day-5-part-2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 6
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test day-6-part-1-sample
  (is (= 6 (advent-2026/day-6::process-part-1 '("7-8"
                                                "6-9,8"
                                                "1-4,6"
                                                "5-7,6,2"
                                                "9-2,4"
                                                "3-1"
                                                "8-3")))))

(test day-6-part-1
  (is (= 1245 (advent-2026/day-6::day-6-part-1))))

(test day-6-part-2-sample
  (is (string-equal "12,22"
                    (advent-2026/day-6::process-part-2  '((1 11 20)
                                                          (2 10 22)
                                                          (3 12 20))
                                                        7
                                                        '("7-8"
                                                          "6-9,8"
                                                          "1-4,6"
                                                          "5-7,6,2"
                                                          "9-2,4"
                                                          "3-1"
                                                          "8-3")))))

(test day-6-part-2
  (is (string-equal "39,40" (advent-2026/day-6::day-6-part-2))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day 7
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(test day-7-part-1-sample
  (is (string-equal "10185,13797" (advent-2026/day-7::process-part-1 '("A is at 10606,13707"
                                                                       "B is +17,-161 from A"
                                                                       "C is -91,+60 from D"
                                                                       "E is at 10379,13888"
                                                                       "G is +0,-0 from H"
                                                                       "SHOVEL is between F and C"
                                                                       "F is at 9960,13817"
                                                                       "D is between E and B")))))

(test day-7-part-1
  (is (string-equal "18890,14567" (advent-2026/day-7::day-7-part-1))))

(test day-7-part-2-sample
  (is (= 0 (advent-2026/day-7::process-part-2 '("")))))

(test day-7-part-2
  (is (= 0 (advent-2026/day-7::day-7-part-2))))
