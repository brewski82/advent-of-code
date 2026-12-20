---
name: AoC Day Scaffolding
description: Create scaffolding files for a new Advent of Code day with unit tests
---

## Overview

This skill helps you create scaffolding for a new Advent of Code day. Use it when you need to add a new day to the project with the proper file structure, test cases, and ASDF configuration.

## Usage

When adding a new day (e.g., Day 5 for 2026):

1. Create the implementation file: `2026/advent-2026-day-5.lisp`
2. Add the file to the main system in `2026/advent-2026.asd`
3. Add test cases to `2026/tests/suite.lisp`

## File Template

Use this template for new day files:

```lisp
(defpackage #:advent-2026/day-N
  (:use #:common-lisp #:advent-2026)
  (:local-nicknames (:t :transducers)))

(in-package #:advent-2026/day-N)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day N part 1
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-N-part-1 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-N-part-1"))
       process-part-1))

(defun process-part-1 (_)
  (declare (ignore _))
  0)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;;; Day N part 2
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(defun day-N-part-2 ()
  (~>> (uiop:read-file-lines (downloaded-pathname "day-N-part-1"))
       process-part-2))

(defun process-part-2 (_)
  (declare (ignore _))
  0)
```

## Test Template

Add tests to `tests/suite.lisp`:

```lisp
(test day-N-part-1-sample
  (is (= 0 (|ADVENT-2026/DAY-N|::process-part-1 '("")))))

(test day-N-part-1
  (is (= 0 (|ADVENT-2026/DAY-N|::day-N-part-1))))

(test day-N-part-2-sample
  (is (= 0 (|ADVENT-2026/DAY-N|::process-part-2 '("")))))

(test day-N-part-2
  (is (= 0 (|ADVENT-2026/DAY-N|::day-N-part-2))))
```

## ASDF System Update

Update `2026/advent-2026.asd` to include the new files:

```lisp
:components ((:file "package")
             (:file "advent-2026-day-1")
             (:file "advent-2026-day-2")
             (:file "advent-2026-day-3")
             (:file "advent-2026-day-4")
             (:file "advent-2026-day-5")  ; Add new day
             (:module "downloads"))
```

Note: Use forward slashes in package names (e.g., `advent-2026/day-N`) to match the project convention.
