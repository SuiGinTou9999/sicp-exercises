(define (sq x) (* x x))
(define pi 3.14159)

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

(define	(tan-cf x k)
				(let	((x2 (sq x)))
							(/	x	(+	1.0
												(cont-frac (lambda (i) (- x2)) (lambda (i) (+ 1 (* 2 i))) k)))))
