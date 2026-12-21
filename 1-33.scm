(define (even? n) (= (remainder n 2) 0))
(define (square x) (* x x))

(define (expmod-128 base exp n)
	(cond ((= exp 0) 1)
				(	(even? exp)
				 	(define m (expmod-128 base (/ exp 2) n))
				 	(if (and (= 1 (remainder (square m) n))
									 (not (= m 1))
									 (not (= m (- n 1))))
							0
							(remainder (square m) n)))
				(else 	(remainder	(* base (expmod-128 base (- exp 1) n))
														n))))

(define (mr n)
	(define a (+ 1 (round (random (- n 1)))))
	(= (expmod-128 a (- n 1) n) 1))

(define (p128i n C)
	(define (h-p128i n a C)
		(cond ((= C 0) #t)
					((= (expmod-128 a (- n 1) n) 1) (h-p128i n (round (+ 1 (random (- n 1)))) (- C 1)))
					(else #f)))
	(h-p128i n (round (+ 1 (random (- n 1)))) C))

(define (prime? n) (p128i n 10))



(define (accumulate combiner null-value term a next b)
	(define (iter a result)
		(if	(> a b)
				result
				(iter (next a) (combiner (term a) result))))
		(iter a null-value))

(define (filtered-accumulate filter combiner null-value term a next b)
	(define (iter a result)
		(if	(> a b)
				result
				(if (filter a)
					(iter (next a) (combiner (term a) result))
					(iter (next a) (combiner null-value result)))))
		(iter a null-value))

(define (gcd a b)
  (if (= b 0)
      a
      (gcd b (remainder a b))))

(define	(sum-square-primes a b) 
				(filtered-accumulate prime? + 0 square a (lambda (x) (+ x 1)) b))

(define	(ex-b n)
				(filtered-accumulate	(lambda (i) (= (gcd i n) 1))
															*
															1
															(lambda (x) x)
															1
															(lambda (x) (+ x 1))
															(- n 1)))

