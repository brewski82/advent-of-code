(defpackage #:advent-2026
  (:use #:common-lisp
        #:advent-utils
        #:alexandria
        #:metabang-bind
        #:serapeum)
  (:export #:compose
           #:curry
           #:lastcar
           #:rcurry
           #:bind
           #:~>>
           #:concat
           #:downloaded-pathname))

(in-package #:advent-2026)

(export-all-symbols :advent-utils)

(defun downloaded-pathname (file-name)
  "Get the full path to FILE-NAME in the downloads directory.

FILE-NAME is a string representing a file in the downloads directory.
Returns a pathname object with the full path."
  (asdf:system-relative-pathname "advent-2026"
                                 (concat "downloads/" file-name)))
