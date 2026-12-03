#lang racket/base
(require (for-syntax racket/base
                     version/utils))

(provide declare-unsafe-cross-phase-persistent)

(define-syntax (declare-unsafe-cross-phase-persistent stx)
  (syntax-case stx ()
    [(_)
     (if (version<? (version) "9.4.0.8")
         #'(begin)
         #'(#%declare #:unsafe-cross-phase-persistent))]))

(declare-unsafe-cross-phase-persistent)
