(define (pos x) (> x 0))
(define (neg x) (< x 0))
(define (j n k)	
	(if (pos n)
			(expt 2 k)
			0))

(define (make-interval a b) 
	(if (>= b a)
			(cons a b)
			(cons a b)))

(define (upper-bound i) (cdr i))
(define (lower-bound i) (car i))

(define (add-interval x y)
  (make-interval (+ (lower-bound x) (lower-bound y))
                 (+ (upper-bound x) (upper-bound y))))

(define (sub-interval x y)
	(make-interval	(- (lower-bound x) (upper-bound y))
									(- (upper-bound x) (lower-bound y))))

(define (mul-interval x y)
  (define lx (lower-bound x))
	(define ux (upper-bound x))
	(define ly (lower-bound y))
	(define uy (upper-bound y))
	(define s (+ (j lx 3) (j ux 2) (j ly 1) (j uy 0)))
	(cond	((= s 0) (make-interval (* ux uy) (* lx ly)))
				((= s 1) (make-interval (* lx uy) (* lx ly)))
				((= s 3) (make-interval (* lx uy) (* ux ly)))
				((= s 4) (make-interval (* ux ly) (* lx ly)))
				((= s 5) (make-interval	(min (* lx uy) (* ux ly))
																(max (* lx ly) (* ux uy))))
				((= s 7) (make-interval (* lx uy) (* ux uy)))
				((= s 12) (make-interval (* ux ly) (* lx uy)))
				((= s 13) (make-interval (* ux ly) (* ux uy)))
				((= s 15) (make-interval (* lx ly) (* ux uy)))))

(define (div-interval x y)
	(if (or (= (lower-bound y) 0) (= (upper-bound y) 0))
			(error "div-interval: Division by zero")
			(mul-interval	x 
										(make-interval	(/ 1.0 (upper-bound y))
																		(/ 1.0 (lower-bound y))))))
(define (div2-interval x y)
	(if (or (= (lower-bound y) 0) (= (upper-bound y) 0))
			(error "div-interval: Division by zero")
			(mul-interval	x 
										(make-interval	(/ 1.0 (lower-bound y))
																		(/ 1.0 (upper-bound y))))))

(define (make-center-width c w)
  (make-interval (- c w) (+ c w)))
(define (center i)
  (/ (+ (lower-bound i) (upper-bound i)) 2))
(define (width i)
  (/ (- (upper-bound i) (lower-bound i)) 2))

(define (make-center-percent c p)
  (make-center-width c (* c (/ p 100.0))))
(define (percent i)
	(* 100 (/ (width i) (center i))))

(define (par1 r1 r2)
	(div-interval (mul-interval r1 r2)
								(add-interval r1 r2)))

(define (par2 r1 r2)
	(let ((one (make-interval 1 1))) 
		(div-interval one
									(add-interval	(div-interval one r1)
																(div-interval one r2)))))

(define (sq-interval i) (mul-interval i i))

(define zero (make-interval 0 0))
(define one (make-interval 1 1))

(define i1 (make-center-percent 800 3))
(define i2 (make-center-percent 200 2))

(define a (make-interval 3 5))
(define b (make-interval 10 20))
