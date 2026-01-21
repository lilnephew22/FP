#lang scheme
;Марчук Андрій
;; ===== Функція та її похідна =====
(define (f x) (+ (- (* x x x) (* 3 x)) 1)) ; x^3 - 3x + 1
(define (f-derivative x) (- (* 3 x x) 3)) ; 3x^2 - 3

;; ===== Метод Ньютона (методом дотичних) =====
(define (newton-method x0 eps show? iter max-iter)
  (let ((fx (f x0))
        (dfx (f-derivative x0)))
    (cond
      ((>= iter max-iter)
       (begin
         (if show?
             (begin
               (display "Максимум ітерацій досягнуто") (newline))
             #f)
         x0))
      ((< (abs dfx) 1e-10)
       (begin
         (if show?
             (begin
               (display "Похідна близька до нуля") (newline))
             #f)
         x0))
      (else
       (let ((x1 (- x0 (/ fx dfx))))
         (if show?
             (begin
               (display "Ітерація ") (display iter)
               (display ": x = ") (display x1)
               (display ", f(x) = ") (display (f x1))
               (newline))
             #f)
         (if (< (abs (- x1 x0)) eps)
             x1
             (newton-method x1 eps show? (+ iter 1) max-iter)))))))

;; ===== Метод перебору (Brute Force) =====
;; Знаходить інтервал зі зміною знаку, потім уточнює бісекцією
(define (brute-force a b step eps show? iterations)
  (define (find-interval x end)
    (if (> x end)
        #f
        (let ((fx (f x))
              (fx-next (f (+ x step))))
          (if show?
              (begin
                (display "Перебір: x = ") (display x)
                (display ", f(x) = ") (display fx)
                (newline))
              #f)
          (if (< (* fx fx-next) 0)
              (cons x (+ x step))
              (find-interval (+ x step) end)))))
  
  (define (bisection left right iter)
    (let ((mid (/ (+ left right) 2))
          (fmid (f (/ (+ left right) 2))))
      (if show?
          (begin
            (display "Бісекція ітерація ") (display iter)
            (display ": x = ") (display mid)
            (display ", f(x) = ") (display fmid)
            (newline))
          #f)
      (if (< (abs (- right left)) eps)
          mid
          (let ((fl (f left)))
            (if (< (* fl fmid) 0)
                (bisection left mid (+ iter 1))
                (bisection mid right (+ iter 1)))))))
  
  (let ((interval (find-interval a b)))
    (if interval
        (bisection (car interval) (cdr interval) 1)
        #f)))

;; ===== Перевірка наявності кореня на інтервалі =====
(define (check-root a b)
  (let ((fa (f a))
        (fb (f b)))
    (if (< (* fa fb) 0)
        #t
        #f)))

;; ===== Пошук всіх коренів на інтервалі =====
(define (find-all-roots a b step eps show?)
  (define (scan x end roots)
    (if (> x end)
        roots
        (let ((fx (f x))
              (fx-next (f (+ x step))))
          (if (and (< (* fx fx-next) 0) (not (null? roots)))
              (if (> (abs (- x (car roots))) step)
                  (scan (+ x step) end (cons x roots))
                  (scan (+ x step) end roots))
              (if (< (* fx fx-next) 0)
                  (scan (+ x step) end (cons x roots))
                  (scan (+ x step) end roots))))))
  (reverse (scan a b '())))

;; ===== Основна програма =====
(define (main)
  (display "=== Розв'язування рівняння x3 - 3x + 1 = 0 ===") (newline)
  (newline)
  
  (display "Введіть a (початок інтервалу): ")
  (define a (read))
  
  (display "Введіть b (кінець інтервалу): ")
  (define b (read))
  
  (display "Введіть точність eps (напр. 0.001, 0.0001, 0.000001): ")
  (define eps (read))
  
  (display "Введіть крок перебору для методу brute force (напр. 0.1 або 0.5): ")
  (define step (read))
  
  (display "Показувати проміжні ітерації? (#t або #f): ")
  (define show? (read))
  
  (newline)
  (display "f(a) = ") (display (f a)) (newline)
  (display "f(b) = ") (display (f b)) (newline)
  (newline)
  
  ;; Пошук всіх інтервалів зі зміною знаку
  (define root-intervals (find-all-roots a b step eps #f))
  
  (if (null? root-intervals)
      (begin
        (display "ПОМИЛКА: На заданому інтервалі [") (display a) (display ", ") (display b)
        (display "] немає коренів.") (newline)
        (display "Переконайтеся, що функція змінює знак на цьому інтервалі.") (newline))
      (begin
        (display "Знайдено ") (display (length root-intervals)) (display " інтервал(и) зі зміною знаку.") (newline)
        (newline)
        
        ;; Обробка першого кореня
        (let ((first-interval (car root-intervals)))
          ;; Метод Ньютона
          (display "=== МЕТОД НЬЮТОНА ===") (newline)
          (define start-time-1 (current-milliseconds))
          (define root-newton (newton-method first-interval eps show? 1 1000))
          (define end-time-1 (current-milliseconds))
          (define time-newton (- end-time-1 start-time-1))
          
          (display "Корінь (метод Ньютона): ") (display root-newton) (newline)
          (display "f(корінь) = ") (display (f root-newton)) (newline)
          (display "Абсолютна похибка: ") (display (abs (f root-newton))) (newline)
          (display "Час виконання: ") (display time-newton) (display " мс") (newline)
          (newline)
          
          ;; Метод перебору (Brute Force)
          (display "=== МЕТОД ПЕРЕБОРУ (BRUTE FORCE) ===") (newline)
          (define start-time-2 (current-milliseconds))
          (define root-brute (brute-force a b step eps show? 0))
          (define end-time-2 (current-milliseconds))
          (define time-brute (- end-time-2 start-time-2))
          
          (display "Корінь (метод перебору): ") (display root-brute) (newline)
          (display "f(корінь) = ") (display (f root-brute)) (newline)
          (display "Абсолютна похибка: ") (display (abs (f root-brute))) (newline)
          (display "Час виконання: ") (display time-brute) (display " мс") (newline)
          (newline)
          
          ;; Порівняння результатів
          (display "=== ПОРІВНЯННЯ РЕЗУЛЬТАТІВ ===") (newline)
          (display "Різниця між коренями: ") (display (abs (- root-newton root-brute))) (newline)
          (newline)
          
          (if (< time-newton time-brute)
              (begin
                (display "Швидший метод: Ньютона (на ")
                (display (- time-brute time-newton))
                (display " мс)") (newline))
              (begin
                (display "Швидший метод: перебір (на ")
                (display (- time-newton time-brute))
                (display " мс)") (newline)))
          
          (display "Більш точний: ")
          (if (< (abs (f root-newton)) (abs (f root-brute)))
              (display "метод Ньютона") 
              (display "метод перебору"))
          (newline)
          ))))

;; ===== Запуск програми =====
(main)