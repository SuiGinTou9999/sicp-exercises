(define (count-leaves t)
	(if (pair? t)
			(+ (count-leaves (car t)) (count-leaves (cdr t)))
			(if (null? t)
					0
					1)))
