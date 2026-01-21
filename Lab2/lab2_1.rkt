; Марчук Андрій

; Рекурсивне обчислення ln(1+x) через ряд Тейлора
(define (ln x n term sum eps)
  (if (< (abs term) eps)
      sum
      (ln x
          (+ n 1)
          (/ (* (- term) x n) (+ n 1))
          (+ sum (/ (* (- term) x n) (+ n 1)))
          eps)))

(define (ln-taylor x eps)
  (ln x 1 x x eps))

(define (safe-ln-taylor x eps)
  (if (or (<= x -1) (> x 1))
      'UNDEF
      (ln-taylor x eps)))

; Квадрат числа
(define (square x)
  (* x x))

; Обчислення функції Y(x) згідно з умовами задачі
(define (Y x eps)
  (cond ((and (>= x -2) (<= x 0))
         (if (or (eq? (safe-ln-taylor x eps) 'UNDEF)
                 (eq? (safe-ln-taylor (+ 1 (* 2 x)) eps) 'UNDEF))
             'UNDEF
             (+ (square (safe-ln-taylor x eps))
                (safe-ln-taylor (+ 1 (* 2 x)) eps))))
        ((and (> x 0) (<= x 3))
         (safe-ln-taylor x eps))
        (else 'UNDEF)))


; Стандартне логарифмічне обчислення для порівняння
(define (standard-log x)
  (cond ((<= x -1)
         'UNDEF)
        ((and (>= x -2) (<= x 0))
         (+ (square (log (+ 1 x))) (log (* 2 (+ 1 x)))))
        (else
         (log (+ 1 x)))))

(define (round2 x)
  (* (round (* x 100)) 0.01)) ; округлення до двух знаків

; Табуляція значень функції Y(x) з порівнянням
(define (iter x b step eps)
  (if (<= x b)
      (begin
        (display " | ") (display (round2 x))
        (display " | ") 
        (if (number? (Y x eps)) 
            (display (Y x eps)) 
            (display "undef"))
        (display " | ") 
        (if (number? (standard-log x)) 
            (display (standard-log x)) 
            (display "undef"))
        (display " | ") 
        (if (and (number? (Y x eps)) (number? (standard-log x))) 
            (display (abs (- (Y x eps) (standard-log x)))) 
            (display "undef"))
        (display " |\n")
        (iter (+ x step) b step eps))
      (newline)))


; Ввід параметрів з клавіатури
(display "Enter a\n")
(define a (read))
(display "Enter b\n")
(define b (read))
(display "Enter step\n")
(define step (read))
(display "Enter tolerance (eps)\n")
(define eps (read))
(newline)

;Захист від дурня
(cond
  ((<= step 0)
   (display "Error: Step must be a positive number.\n"))
  ((> a b)
   (display "Error: Start value 'a' must be less than or equal to end value 'b'.\n"))
  ((or (< eps 1e-6) (> eps 1e-2))
   (display "Error: Tolerance (eps) must be between 1e-6 and 1e-2.\n"))
  (else
   (begin
     (display "| x | taylor | standard log | error |\n")
     (iter a b step eps))))
