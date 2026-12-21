(define (cont-frac n d k)
	(define (cont-frac-h i)
		(if (= i k)
				(/ (n k) (d k))
				(/ (n i) (+ (d i) (cont-frac-h (+ i 1))))))
	(cont-frac-h 1))


(define (cont-frac-i n d k)
	(define (cont-frac-ih i cur)
		(let	((r (- k i)))
			(if	(= r 0)
					cur
					(cont-frac-ih (+ i 1)	(/ (n r)
																(+ (d r) cur))))))
	(cont-frac-ih 1 (/ (n k)
										(d k))))

(define (n i) 1)
(define	(d i)
				(if	(= (remainder i 3) 2)
						(* 2 (floor (+ 1 (/ i 3))))
						1))
(define e (+ 2.0 (cont-frac-i n d 30)))

