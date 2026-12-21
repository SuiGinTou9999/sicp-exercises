(define (accumulate op initial sequence)
	(if	(null? sequence)
			initial
			(op (car sequence)
					(accumulate op initial (cdr sequence)))))

(define (count-leaves t)
	(accumulate	(lambda	(x z)
											(if (and (not (null? x)) (not (pair? x)))
													(+ x z)
													(+ (count-leaves x) z)))
							0
							(map	(lambda	(u)
														(if (and (not (null? u)) (not (pair? u)))
																1
																u))
										t)))

