#!/bin/guile -s
!#
(define (sq x) (* x x))

(define	(abs x)
				(cond	((> x 0) x)
							((= x 0) 0)
							((< x 0) (- x))))

(define (absdif a b) (abs (- a b)))

(define	(good-enough-p cur prev)
				(if	(<	(absdif cur prev)
								(* 1e-12 cur))
						#t
						#f))

(define	(sqrt-iter guess prev-guess target)
				(if	(good-enough-p guess prev-guess)
						guess
						(sqrt-iter	(/	(+ guess (/ target guess))
														2)
												guess
												target)))

(define	(sqrt x)
				(cond	((< x 0) -1)
							((= x 0) 0)
							(else (sqrt-iter 1.0 0 x))))

(define	(cbrt-iter guess prev-guess target)
				(if	(good-enough-p guess prev-guess)
						guess
						(cbrt-iter	(/	(+	(/ target (sq guess))
																(* 2 guess))
														3)
												guess
												target)))

(define	(cbrt x)
				(cond	((= x 0) 0)
							(else (cbrt-iter 1.0 0 x))))
