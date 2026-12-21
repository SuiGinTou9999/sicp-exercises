(define dx 1e-5)

(define (square x) (* x x))
(define (average a b) (/ (+ a b) 2))

(define (average-damp f)
	(lambda (x) (/ (+ x (f x)) 2)))

(define (compose f g) (lambda (x) (f (g x))))
(define (repeated f n)
				(if	(= n 1)
						f
						(compose (repeated f (- n 1)) f)))

(define (iterative-improve good-enough? improve-guess)
	(define (iterative-improve-h guess)
		(if	(good-enough? guess)
				guess
				(iterative-improve-h (improve-guess guess))))
	(lambda (guess) (iterative-improve-h guess)))

(define (sqrt x) ((iterative-improve	(lambda (y) (< (abs (- (square y) x)) dx))
																			(lambda (y) (average y (/ x y)))) 1.0))

(define (fixed-point f) ((iterative-improve	(lambda (y) (< (abs (- (f y) y)) dx))
																						((repeated average-damp 3) f)) 1.0))
