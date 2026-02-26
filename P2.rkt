(define (append2 lis1 lis2)
  (cond
    ((null? lis1) lis2)
    (else
     (cons(car lis1)(append2 (cdr lis1) lis2)))))

(define (strip elem lis)
  (if(= elem (car lis))
     (strip elem (cdr lis))lis)
  )

(define (flatten f)
  (lambda (x)
    (f (car x) (car (cdr x))))
  )

(define (sorted? lis)
  (cond
    ((null? (cdr lis)) #t)
    ((> (car lis) (car (cdr lis))) #f)
    (else (sorted? (cdr lis)))
    )
  )

(define (apply_functions lis x y)
  (if (null? lis) '()
  (cons ((car lis) x y) (apply_functions (cdr lis) x y)))
  )

;P2 scheme
;car, cdr, cons, eq?, null?, list, if, cond, not and let

;various functions 20 pts
(define (countdown int)
  (if (= int -1) '()
  (cons int (countdown (- int 1))))
  )

(define (remove-every-second lis)
  (cond
    ((null? lis) lis)
    ((null? (cdr lis)) lis)
    (else (cons (car lis) (remove-every-second (cdr (cdr lis))))))
  )

(define (insert-at lis int elem)
  (cond
    ((= int 1) (cons elem lis))
    ((null? lis) '())
    (else (cons (car lis) (insert-at (cdr lis) (- int 1) elem)))
    )
  )

(define(sequence_helper int1 int2)
  (if
   (= int1 int2) (list int1)
   (cons int1 (sequence_helper (+ int1 1) int2)))
  )
(define(sequence int)
  (sequence_helper 1 int)
  )

(define (combine fun int lis)
  (if
   (null? (cdr lis)) (fun int (car lis))
   (combine fun (fun int (car lis)) (cdr lis)))
  )

(define (split_helper bool lis ans)
  (cond
    ((null? lis) ans)
    ((bool (car lis))
     (split_helper bool (cdr lis)
                   (list (cons (car lis) (car ans))
                         (cadr ans))))
    (else
     (split_helper bool (cdr lis)
                   (list (car ans)
                         (cons (car lis) (cadr ans)))))
    )
  )
(define (split bool lis)
  (split_helper bool lis (list '() '()))
  )

;Higher-order functions 10 pts
(define (make-linear a b)
  (lambda (x)
    (+ (* a x) b))
  )
(define f (make-linear 2 1))
(define g (make-linear 3 4))

(define (add-linear line1 line2)
  (lambda (x)
    (+ (line1 x) (line2 x)))
  )

(define (make-linear-lis a b)
  (lambda (x)
    (if
     (null? x) '()
     (cons (+ (* a  (car x)) b) ((make-linear-lis a b) (cdr x))))
    )
  )

;Selection sort 10 pts
(define (delete-elem elem lis)
  (if
   (= elem (car lis)) (cdr lis)
   (cons (car lis) (delete-elem elem (cdr lis))))
  )

(define (select-min lis)
  (if
   (null? (cdr lis)) (car lis)
   (let ((min-tail (select-min (cdr lis))))
     (if
      (< (car lis) min-tail)(car lis)
      min-tail)
     )
   )
  )

(define (selection-sort lis)
  (if
   (null? (cdr lis)) lis
   (cons
    (select-min lis)
    (selection-sort (delete-elem (select-min lis) lis))
    )
   )
  )

;Stack 10 pts

; Here is all that i have done with P2:Scheme, have fun with stack