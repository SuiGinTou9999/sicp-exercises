(define (deep-reverse x)
	(if	(pair? x)
			(reverse (cons	(deep-reverse (car x))
											(deep-reverse (cdr x))))
			x))

(define k (list (list 1 2) (list 3 4)))
