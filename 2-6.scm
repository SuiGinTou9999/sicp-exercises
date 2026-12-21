(define (compose f g) (lambda (x) (f (g x))))

(define (repeat f n)
	(if (= n 1)
			f
			(compose f (repeat f (- n 1)))))

(define zero (lambda (f) (lambda (x) x)))

(define (add-1 n)
  (lambda (f) (lambda (x) (f ((n f) x)))))

(define one (lambda (f) (lambda (x) (f x))))
(define two (lambda (f) (lambda (x) (f (f x)))))
(define (plus n m)
	(lambda (f) (compose (n f) (m f))))

(define (f x) (+ x 2))
(define (g x) (+ x 3))
(define (inc x) (+ x 1))
