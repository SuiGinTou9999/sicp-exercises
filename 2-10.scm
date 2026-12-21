(define (pos x) (> x 0))
(define (neg x) (< x 0))

(define (make-interval a b) (cons a b))
(define (upper-bound i) (cdr i))
(define (lower-bound i) (car i))

(define (add-interval x y)
  (make-interval (+ (lower-bound x) (lower-bound y))
                 (+ (upper-bound x) (upper-bound y))))

(define (sub-interval x y)
	(make-interval	(- (lower-bound x) (upper-bound y))
									(- (upper-bound x) (lower-bound y))))

(define (mul-interval x y)
  (let ((p1 (* (lower-bound x) (lower-bound y)))
        (p2 (* (lower-bound x) (upper-bound y)))
        (p3 (* (upper-bound x) (lower-bound y)))
        (p4 (* (upper-bound x) (upper-bound y))))
		(make-interval	(min p1 p2 p3 p4)
										(max p1 p2 p3 p4))))

(define (div-interval x y)
	(if (or (= (lower-bound y) 0) (= (upper-bound y) 0))
			(error "div-interval: Division by zero")
			(mul-interval	x 
										(make-interval	(/ 1.0 (upper-bound y))
																		(/ 1.0 (lower-bound y))))))

(define x (make-interval 4 14))
(define y (make-interval 0 11))
