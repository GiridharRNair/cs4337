#lang racket

(define fact-old
  (lambda (n)
    (if (zero? n)
        1
        (if (< n 0)
            #f
            (* n (fact(- n 1)))))))

;non tail call recursive
(define (fact n)
    (cond
      [(zero? n) 1]
      [(< n 0) #f]
      [else (* n (fact(- n 1)))]
     ))

;tail call recursive
(define (fact-tail-rec n)
  (define (helper acc n)
    (cond
      [(zero? n) acc]
      [(< n 0) #f]
      [else (helper (* acc n) (- n 1))]
      ))
  (helper 1 n)
  )

;tail recursive 
(define (member? x lst)
  (cond
    [(null? lst) #f]
    [(equal? x (car lst)) #t]
    [else (member? x (cdr lst))]
    ))

(define (process-input input)
  (if (integer? input) (fact input) #f))

(define (fact-prog)
  (begin
    (display "Enter a number: ")
    (let
        [(n (process-input (with-handlers [(exn:fail? (lambda (e) #f))] (read))))]
        (if n (displayln n) (display "Error Invalid input"))
      )
    ))

(fact-prog)
  

