(define (make-point x y)
	(cons x y))

(define (x-point p)
	(car p))

(define (y-point p)
	(cdr p))

(define (make-segment start end)
	(cons start end))

(define (start-segment s)
	(car s))

(define (end-segment s)
	(cdr s))

(define (midpoint-segment s)
	(make-segment	(/ (+ (x-point (start-segment s)) (x-point (end-segment s))) 2)
	 							(/ (+ (y-point (start-segment s)) (y-point (end-segment s))) 2)))

(define (print-point p)
	(newline)
	(display "(")
	(display (x-point p))
	(display ",")
	(display (y-point p))
	(display ")"))

(define p1 (make-point 1 2))
(define p2 (make-point 9 6))
(define s (make-segment p1 p2))
(print-point (midpoint-segment s))
