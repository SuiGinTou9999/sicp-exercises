(define dx 0.5)

(define (square x) (* x x))
(define (cube x) (* x x x))

(define (fixed-point f first-guess)
				(define	(close-enough? a b)
								(let	((tolerance dx))
											(< (abs (- a b)) tolerance)))
				(define	(try guess)
								(let	((next (f guess)))
											(if	(close-enough? guess next)
													next
													(try next))))
				(try first-guess))

(define (deriv g)
				(lambda (x)
								(/ (- (g (+ x dx)) (g x))
								dx)))

(define (newton-transform g)
				(lambda	(x)
								(- x (/ (g x) ((deriv g) x)))))
(define	(newtons-method g guess)
				(fixed-point (newton-transform g) guess))

(define (cubic a b c) (lambda (x) (+	(cube x)
																			(* a (square x))
																			(* b x)
																			c)))

(define (double f) (lambda (x) (f (f x))))
(define (inc x) (+ x 1))

(define (compose f g) (lambda (x) (f (g x))))
(define (repeated f n)
				(if	(= n 1)
						f
						(compose (repeated f (- n 1)) f)))

(define (smooth f)
				(lambda (x) (/ (+ (f (- x dx))
													(f x)
													(f (+ x dx)))
												3)))
