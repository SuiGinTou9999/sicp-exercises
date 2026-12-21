#!/bin/guile -s
!#

(define (sq x) (* x x))
(define (even? x) (= (remainder x 2) 0))

(define	(lfe b n)
				(define (hlfe a b n)
				(cond	((= n 0) a)
							((even? n) (hlfe a (sq b) (/ n 2)))
							(else (hlfe (* a b) b (- n 1)))))
				(hlfe 1 b n))
