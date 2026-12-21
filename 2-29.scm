(define (make-mobile left right)
	(cons left right))
(define (make-branch length structure)
	(cons length structure))

(define (left-branch mobile)
	(car mobile))
(define (right-branch mobile)
	(cdr mobile))
(define (branch-length branch)
	(car branch))
(define (branch-structure branch)
	(cdr branch))

(define (total-weight x)
	(if	(pair? x)
			(if (pair?	(car x))
									(+	(total-weight (left-branch x))
											(total-weight (right-branch x)))
									(total-weight (branch-structure x)))
			x))

(define (balanced-p mobile)
	(=	(*	(branch-length (left-branch mobile))
					(total-weight (branch-structure (left-branch mobile))))
			(*	(branch-length (right-branch mobile))
					(total-weight (branch-structure (right-branch mobile))))))


(define m (make-mobile	(make-branch 1 (make-mobile	(make-branch 1 9)
																										(make-branch 1 4)))
												(make-branch 1 2)))

(define n (make-mobile	(make-branch 2 (make-mobile	(make-branch 1 9)
																										(make-branch 1 4)))
												(make-branch 1 26)))

