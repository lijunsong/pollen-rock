#lang racket/base

;; Leaves the project before Pollen is loaded. main.rkt requires this before anything else,
;; and goes back to `started-in` when all is loaded.
;;
;; While it is loaded, Pollen looks for a pollen.rkt in the current directory and above it,
;; and takes defaults from there. A mistake in that file would end the program before it can
;; say so, or let anyone correct it. Where there is none, Pollen loads the same way every time.

(provide started-in)

(define started-in (current-directory))
(current-directory (find-system-path 'sys-dir))
