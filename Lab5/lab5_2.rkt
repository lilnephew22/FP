#lang scheme
; Марчук Андрій


; Prints complete analysis or empty message.
; Handles both empty and non-empty lists
; lst: list of complex numbers (may be empty)
; polar-lst: list in polar form
; moivre-lst: list after De Moivre formula
; num: display results with sections
(define (display-all-results complex-lst polar-lst moivre-lst)
  (cond
    ((null? complex-lst)
     (display "Список порожній! Результатів немає.\n"))
    (else
     (newline)
     (display "Початковий список (алгебраїчна форма):")
     (newline)
     (print-algebraic-list complex-lst 1)
     
     (newline)
     (display "Список у полярній формі:")
     (newline)
     (print-polar-list polar-lst 1)
     
     (newline)
     (display "Результат застосування формули Муавра:")
     (newline)
     (print-moivre-list moivre-lst 1)
     
     (newline)
     (display "Результат в алгебраїчній формі:")
     (newline)
     (print-result-list moivre-lst 1))))

;; ============================================
;; COMPLEX NUMBER - CORE OPERATIONS
;; ============================================

; Computes the modulus (absolute value) of a complex number.
; Formula: |z| = \/(a2 + b2)
; a: real part
; b: imaginary part
; returns: modulus value
(define (modulus a b)
  (sqrt (+ (* a a) (* b b))))

; Computes the argument (angle) of a complex number.
; Formula: arg(z) = atan(b/a) with quadrant adjustment
; a: real part
; b: imaginary part
; returns: argument in radians
(define (argument a b)
  (cond
    ((and (= a 0) (= b 0)) 0)
    ((> a 0) (atan (/ b a)))
    ((and (< a 0) (>= b 0)) (+ (atan (/ b a)) pi))
    ((and (< a 0) (< b 0)) (- (atan (/ b a)) pi))
    ((and (= a 0) (> b 0)) (/ pi 2))
    ((and (= a 0) (< b 0)) (- (/ pi 2)))
    (else 0)))

; Converts complex number from algebraic to polar form.
; Algebraic: a + bi
; Polar: r(cos Ф + i sin Ф)
; complex-num: pair (a b) in algebraic form
; returns: pair (r Ф) in polar form
(define (algebraic->polar complex-num)
  (cons (modulus (car complex-num) (cadr complex-num))
        (cons (argument (car complex-num) (cadr complex-num)) '())))

; Applies De Moivre's formula: (r·e^(iФ))^n = r^n·e^(i·n·Ф)
; polar-num: pair (r Ф) in polar form
; n: integer degree
; returns: result pair (r^n n·Ф) in polar form
(define (moivre polar-num n)
  (cons (expt (car polar-num) n)
        (cons (* n (cadr polar-num)) '())))

;; ============================================
;; UTILITY FUNCTIONS
;; ============================================

; Generates random integer in range [min, max] inclusive.
; min: minimum value
; max: maximum value
; returns: random integer in range
(define (random-range min max)
  (+ min (random (+ 1 (- max min)))))

; Reads and validates count of complex numbers.
; Must be positive integer (>= 1)
; returns: positive integer count
(define (read-valid-count)
  (display "Введіть кількість комплексних чисел для генерації: ")
  (define count (read))
  (cond
    ((not (integer? count))
     (display "Помилка: введіть ціле число!\n")
     (read-valid-count))
    ((< count 1)
     (display "Помилка: кількість має бути >= 1!\n")
     (read-valid-count))
    (else count)))

; Reads and validates range boundaries from user.
; Both values must be numbers, min must be less than max, and neither can be 0
; returns: pair (min . max)
(define (read-valid-range)
  (display "Введіть мінімальне значення діапазону (не 0): ")
  (define min-val (read))
  (display "Введіть максимальне значення діапазону (не 0): ")
  (define max-val (read))
  (cond
    ((not (and (number? min-val) (number? max-val)))
     (display "Помилка: введіть коректні числа!\n")
     (read-valid-range))
    ((or (= min-val 0) (= max-val 0))
     (display "Помилка: діапазон не може містити 0!\n")
     (read-valid-range))
    ((>= min-val max-val)
     (display "Помилка: мінімум має бути < за максимум!\n")
     (read-valid-range))
    (else (cons min-val max-val))))

; Reads and validates degree for De Moivre's formula.
; Must be integer (can be negative or zero)
; returns: integer degree
(define (read-valid-degree)
  (display "Введіть степінь n для піднесення комплексних чисел: ")
  (define n (read))
  (cond
    ((not (integer? n))
     (display "Помилка: введіть ціле число!\n")
     (read-valid-degree))
    (else n)))

; Generates one random complex number in specified range.
; range: pair (min . max) for both real and imaginary parts
; returns: pair (a b) representing a + bi
(define (generate-complex range)
  (let ((min (car range))
        (max (cdr range)))
    (cons (random-range min max)
          (cons (random-range min max) '()))))

; Generates list of random complex numbers in specified range.
; count: number of complex numbers to generate
; range: pair (min . max) for random values
; returns: list of count random complex numbers
(define (generate-complex-list count range)
  (cond
    ((= count 0) '())
    (else (cons (generate-complex range)
                (generate-complex-list (- count 1) range)))))

;; ============================================
;; LIST OPERATIONS
;; ============================================

; Converts all complex numbers in list from algebraic to polar form.
; lst: list of pairs (a b) in algebraic form
; returns: list of pairs (r Ф) in polar form
(define (convert-to-polar-list lst)
  (cond
    ((null? lst) '())
    (else (cons (algebraic->polar (car lst))
                (convert-to-polar-list (cdr lst))))))

; Applies De Moivre's formula to all numbers in list.
; lst: list of pairs (r Ф) in polar form
; n: degree for exponentiation
; returns: list with De Moivre formula applied
(define (apply-moivre-list lst n)
  (cond
    ((null? lst) '())
    (else (cons (moivre (car lst) n)
                (apply-moivre-list (cdr lst) n)))))

; Converts complex number from polar to algebraic form.
; Formula: a = r·cos(Ф), b = r·sin(Ф)
; moivre-num: pair (r Ф) in polar form
; returns: pair (a b) in algebraic form
(define (polar->algebraic moivre-num)
  (cons (* (car moivre-num) (cos (cadr moivre-num)))
        (cons (* (car moivre-num) (sin (cadr moivre-num))) '())))

;; ============================================
;; OUTPUT & FORMATTING
;; ============================================

; Prints a single complex number in algebraic form: a + bi or a - bi
; complex-num: pair (a b) representing a + bi
(define (print-algebraic complex-num)
  (cond
    ((= (cadr complex-num) 0) 
     (display (car complex-num)))
    ((< (cadr complex-num) 0) 
     (display (car complex-num))
     (display " - ")
     (display (abs (cadr complex-num)))
     (display "i"))
    (else 
     (display (car complex-num))
     (display " + ")
     (display (cadr complex-num))
     (display "i"))))

; Prints a single complex number in polar form: r(cos Ф + i sin Ф)
; polar-num: pair (r Ф) representing r(cos Ф + i sin Ф)
(define (print-polar polar-num)
  (display (car polar-num))
  (display "(cos(")
  (display (cadr polar-num))
  (display ") + i·sin(")
  (display (cadr polar-num))
  (display "))"))

; Prints a single complex number after De Moivre formula: r(cos ф + i sin ф)
; moivre-num: pair (r ф) result after De Moivre's formula
(define (print-moivre moivre-num)
  (display (car moivre-num))
  (display "(cos(")
  (display (cadr moivre-num))
  (display ") + i·sin(")
  (display (cadr moivre-num))
  (display "))"))

; Prints numbered list of complex numbers in algebraic form.
; lst: list of pairs (a b)
; num: starting counter (usually 1)
(define (print-algebraic-list lst num)
  (cond
    ((null? lst) (newline))
    (else
     (display num)
     (display ". ")
     (print-algebraic (car lst))
     (newline)
     (print-algebraic-list (cdr lst) (+ num 1)))))

; Prints numbered list of complex numbers in polar form.
; lst: list of pairs (r ф)
; num: starting counter (usually 1)
(define (print-polar-list lst num)
  (cond
    ((null? lst) (newline))
    (else
     (display num)
     (display ". ")
     (print-polar (car lst))
     (newline)
     (print-polar-list (cdr lst) (+ num 1)))))

; Prints numbered list after De Moivre formula application.
; lst: list of pairs (r ф) after De Moivre
; num: starting counter (usually 1)
(define (print-moivre-list lst num)
  (cond
    ((null? lst) (newline))
    (else
     (display num)
     (display ". ")
     (print-moivre (car lst))
     (newline)
     (print-moivre-list (cdr lst) (+ num 1)))))

; Prints numbered list converted back to algebraic form.
; lst: list of pairs (r ф) in polar form
; num: starting counter (usually 1)
(define (print-result-list lst num)
  (cond
    ((null? lst) (newline))
    (else
     (let ((algebraic (polar->algebraic (car lst))))
       (display num)
       (display ". ")
       (display (car algebraic))
       (display " + ")
       (display (cadr algebraic))
       (display "i")
       (newline)
       (print-result-list (cdr lst) (+ num 1))))))

;; ============================================
;; MAIN PROGRAM
;; ============================================

; Main program orchestrator.
; Flow: input count → input range → generate complex numbers → convert to polar →
;       input degree → apply De Moivre → convert back to algebraic →
;       display all steps or empty message
(define (main)
  (display "=== Робота з комплексними числами ===")
  (newline)
  (newline)
  
  ; Input and validate: count of complex numbers
  (define count (read-valid-count))
  
  (newline)
  ; Input and validate: range for random generation
  (define range (read-valid-range))
  
  ; Generate random list of complex numbers
  (define complex-list (generate-complex-list count range))
  
  (newline)
  ; Input and validate: degree for exponentiation
  (define n (read-valid-degree))
  
  ; Convert to polar form
  (define polar-list (convert-to-polar-list complex-list))
  
  ; Apply De Moivre's formula
  (define moivre-list (apply-moivre-list polar-list n))
  
  ; Display results or empty message
  (display-all-results complex-list polar-list moivre-list))

; Program entry point
(main)