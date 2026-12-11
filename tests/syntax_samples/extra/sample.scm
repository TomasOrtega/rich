;; Factorial in Scheme
(define (fact n)
  (if (<= n 1)
      1
      (* n (fact (- n 1)))))

(let loop ((i 0) (acc '()))
  (when (< i 3)
    (display (list i 2.5 #t "str" #\a))
    (newline)
    (loop (+ i 1) (cons i acc))))
(define-syntax swap! (syntax-rules () ((_ a b) (let ((tmp a)) (set! a b) (set! b tmp)))))
(map car '((1 . 2) (3 . 4)))
