#lang racket/base
;; Compiling this module recompiles the libraries that "extra.rkt" loads
;; dynamically, which is needed because they depend on `racket/draw`.
(require (only-in pict) (only-in racket/gui/base))
