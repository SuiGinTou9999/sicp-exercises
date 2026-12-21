(define (square-tree tree)
	(cond	((null? tree) (list))
				((not (pair? tree)) (* tree tree))
				(else (cons	(square-tree (car tree))
										(square-tree (cdr tree))))))

(define (square-tree-2 tree)
	(map	(lambda (subtree)
					(if	(pair? subtree)
							(square-tree-2 subtree)
							(* subtree subtree)))
				tree))

(define t (list 1
       					(list 2 (list 3 4) 5)
			       		(list 6 7)))
