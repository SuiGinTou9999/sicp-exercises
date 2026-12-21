(define (S term a next b)
	(if	(> a b)
			0
			(+	(term a)
					(S term (next a) next b))))

(define dx 1E-6)
(define pi (* 8 (S	(lambda	(x)
														(/ 1.0	(*	x
																				(+ x 2))))
										1
										(lambda (x) (+ x 4))
										1E6)))
														
(define (I a b f)
	(* dx (S f (+ a (/ dx 2)) (lambda (x) (+ x dx)) b)))

(define (J a b f)
	(define n 1E3)
	(define h (/ (- b a) n))
	(define (y k) (f (+ a ( * k h))))
	(*	(/ h 3)
			(+	(y 0) (y n)
					(* 2 (S y 2 (lambda (x) (+ x 2)) (- n 2)))
					(* 4 (S y 1 (lambda (x) (+ x 2)) (- n 1))))))
				
		
(define (sq x) (* x x))
(define (cb x) (* x x x))
(define (f x) ( x))

(display (J 0 1 cb))
(display "\n")

