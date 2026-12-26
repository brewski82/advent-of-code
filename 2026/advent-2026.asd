(asdf:defsystem "advent-2026"
  :description "Advent of Code 2026 solutions"
  :author "William Bruschi"
  :license "MIT"
  :depends-on ("alexandria"
               "transducers"
               "transducers/fset"
               "metabang-bind"
               "serapeum"
               "cl-ppcre"
               "fset"
               "str"
               "fare-memoization"
               "advent-utils")
  :in-order-to ((test-op (test-op "advent-2026/test")))
  :components ((:file "package")
               (:file "advent-2026-day-1")
               (:file "advent-2026-day-2")
               (:file "advent-2026-day-3")
               (:file "advent-2026-day-4")
               (:file "advent-2026-day-5")
               (:file "advent-2026-day-6")
               (:file "advent-2026-day-7")
               (:module "downloads")))

(asdf:defsystem "advent-2026/test"
  :depends-on ("fiveam"
               "advent-2026")
  :components ((:module "tests"
                :serial t
                :components ((:file "suite"))))

  :perform (asdf:test-op (op c)
                         (uiop:symbol-call :advent-2026-suite :run-tests)))