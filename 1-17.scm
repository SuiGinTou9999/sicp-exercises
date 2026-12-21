(define	(evenp x) (= (remainder x 2) 0))
(define (double x) (* x 2))
(define (halve x) (/ x 2))

(define	(f* a b)
				(cond ((= b 0) 0)
							((evenp b) (f* (double a) (halve b)))
							(else (+ a (f* a (- b 1))))))
