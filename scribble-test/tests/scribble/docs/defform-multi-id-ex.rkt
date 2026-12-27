#lang racket/base

(provide point point? point-x point-y)

(define-syntax-rule (point . _) (void))
(define (point? v) #t)
(define (point-x p) 0)
(define (point-y p) 0)
