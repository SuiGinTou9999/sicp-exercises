(define (sq x) (* x x))

(define (rproduct term a next b)
	(if (> a b)
			1
			(* (term a) (rproduct term (next a) next b))))

(define (iproduct term a next b)
	(define (iter a result)
		(if (> a b)
			result
			(* (term a) (iter (next a) result))))
	(iter a 1))

(define N 40)
(define pi
	(* 4.0 (/	(iproduct	(lambda (n) (* n (+ n 2.0)))
											2.0
											(lambda (n) (+ n 2.0))
											N)
						(iproduct	(lambda (n) (sq n ))
											3.0
											(lambda (n) (+ n 2.0))
											(+ N 1)))))

(display pi)
(display "\n")
