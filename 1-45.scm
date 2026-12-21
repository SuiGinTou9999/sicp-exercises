(define dx 1e-2)

(define (square x) (* x x))
(define (cube x) (* x x x))
(define (even? n) (= (remainder n 2) 0))

(define (fast-expt n k)
	(cond ((= k 0) 1)
				((even? k) (square (fast-expt n (/ k 2))))
				(else (* n (fast-expt n ( - k 1))))))

(define (average a b) (/ (+ a b) 2))

(define (average-damp f)
	(lambda (x) (/ (+ x (f x)) 2)))

(define (fixed-point f first-guess)
				(define	(close-enough? a b)
								(let	((tolerance dx))
											(< (abs (- a b)) tolerance)))
				(define	(try guess)
								(display (+ 0.0 guess))
								(newline)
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

(define (sqrt x) (+ 0.0 (fixed-point (average-damp (lambda (y) (/ x y))) 1)))

(define (root n x)
	(fixed-point	(( repeated	average-damp
														(floor (sqrt n)) )
									(lambda (y) (/ x (expt y (- n 1)))))
								1.0))
