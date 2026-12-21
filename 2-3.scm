(define (square x) (* x x))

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

(define (len-segment s)
	(sqrt (+	(square (- (x-point (end-segment s)) (x-point (start-segment s))))
						(square (- (y-point (end-segment s)) (y-point (start-segment s)))))))

(define (print-point p)
	(newline)
	(display "(")
	(display (x-point p))
	(display ",")
	(display (y-point p))
	(display ")"))

(define (make-rect-1 p1 p2)
	(cons (make-segment p1 (make-point (x-point p1) (y-point p2)))
				(make-segment p2 (make-point (x-point p2) (y-point p1)))))

(define (make-rect-2 s)
	(cons	(make-segment (make-point (x-point (start-segment s)) (y-point (start-segment s)))
											(make-point (x-point (end-segment s)) (y-point (start-segment s))))
				(make-segment (make-point (x-point (end-segment s)) (y-point (start-segment s)))
											(make-point (x-point (end-segment s)) (y-point (end-segment s))))))

(define (perimeter r)
	(if (= (len-segment (car r)) (len-segment (cdr r)))
			(* 2 (+ (len-segment (car r)) (len-segment	(make-segment 
																										(start-segment (cdr r))
																										(end-segment (car r)) ))))
			(* 2 (+ (len-segment (car r)) (len-segment (cdr r))))))

(define (area r)
	(if (= (len-segment (car r)) (len-segment (cdr r)))
			(* (len-segment (car r)) (len-segment	(make-segment (start-segment (cdr r))
																													(end-segment (car r)))))
			(* (len-segment (car r)) (len-segment (cdr r)))))

(define r (make-rect-1 (make-point 0 0) (make-point 2 1)))
(define q (make-rect-2 (make-segment (make-point 0 0) (make-point 2 1))))
