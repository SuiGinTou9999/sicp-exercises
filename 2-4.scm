(define (cons a b) (* (expt 2 a) (expt 3 b)))

(define (car z)
	(define (car-h z n)
		(if (= (remainder z 2) 0)
				(car-h (/ z 2) (+ n 1))
				n))
	(car-h z 0))

(define (cdr z)
	(define (cdr-h z n)
		(if (= (remainder z 3) 0)
				(cdr-h (/ z 3) (+ n 1))
				n))
	(cdr-h z 0))

(define z (cons 4 5))
