(define nil (list))

(define (accumulate op init seqs)
	(if (null? seqs)
			init
			(op (car seqs)
					(accumulate op init (cdr seqs)))))

(define (accumulate-n op init seqs)
	(if (null? (car seqs))
			nil
			(cons (accumulate op init (map car seqs))
						(accumulate-n op init (map cdr seqs)))))

(define (dot-product v w)
	(accumulate + 0 (map * v w)))

; returns the vector t, where t_i = Σ_j m_ij v_j ;
(define (matrix-*-vector m v)
	(map (lambda (x) (dot-product v x)) m))

; returns the matrix n, where n_ij = m_ji .
(define (transpose m)
	(accumulate-n	(lambda (head tail) (cons head tail))
								nil
								m))

; returns the matrix p, where p_ij = Σ_k m_ik n_kj
(define (matrix-*-matrix m n)
	(let ((cols (transpose n)))
		(map (lambda (x) (matrix-*-vector cols x)) m)))

(define v (list 1 2 3))
(define m (list (list 1 2) (list 3 4) (list 5 6)))
(define n (list (list 1 2 3) (list 4 5 6)))
