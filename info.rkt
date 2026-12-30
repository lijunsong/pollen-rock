#lang info

(define collection "pollen-rock")

(define deps '(["base" #:version "8.5"]
               "rackunit-lib"
               "web-server-lib"
               "at-exp-lib"
               "pollen"
	       "sugar"))

(define build-deps '("net-doc"
                     "scribble-lib" "racket-doc"))
(define scribblings '(("pollen-rock/scribblings/pollen-rock.scrbl" (multi-page))))
(define pkg-desc "pollen-rock is a Pollen server and an in-browser editor for Pollen publishing system.")
(define version "0.8")
(define pkg-authors '("Junsong Li"))
(define license 'LGPL-3.0-or-later) ; see LICENSE.txt

;; the editor's sources, tests and sample project are not part of the collection
(define compile-omit-paths '("web"))
(define test-omit-paths '("web"))

(define raco-commands
  (list '("pollen-rock" (submod pollen-rock/pollen-rock/main raco) "launch pollen server" #f)))
