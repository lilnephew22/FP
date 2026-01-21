#lang scheme


;Марчук Андрій
;; Генерування псевдовипадкового цілого числа в діапазоні [-range, range]
(define (random-integer range)
  (- (random (+ (* range 2) 1)) range))

;; Перетворення вектора у список
(define (vector->list v)
  (let ((n (vector-length v)))
    (let loop ((i 0) (acc '()))
      (if (< i n)
        (loop (+ i 1) (cons (vector-ref v i) acc))
        (reverse acc)))))

;; Перетворення списку у вектор
(define (list->vector lst)
  (let ((v (make-vector (length lst))))
    (let loop ((lst lst) (i 0))
      (if (null? lst)
        v
        (begin
          (vector-set! v i (car lst))
          (loop (cdr lst) (+ i 1)))))))

;; Генерування вектору з випадковими елементами
(define (generate-random-vector size range)
  (let ((lst (let loop ((i 0) (acc '()))
               (if (< i size)
                 (loop (+ i 1) (cons (random-integer range) acc))
                 (reverse acc)))))
    (list->vector lst)))

;; Фільтрування елементів за предикатом (функціональний підхід)
(define (filter-vector pred v)
  (list->vector 
    (filter pred (vector->list v))))

;; Отримання всіх від'ємних елементів вектору
(define (get-negative-elements v)
  (filter-vector (lambda (x) (< x 0)) v))

;; Отримання всіх додатних елементів вектору
(define (get-positive-elements v)
  (filter-vector (lambda (x) (> x 0)) v))

;; Отримання всіх нульових елементів вектору
(define (get-zero-elements v)
  (filter-vector (lambda (x) (= x 0)) v))

;; Об'єднання векторів (функціональний підхід)
(define (vector-append-list . vectors)
  (list->vector
    (apply append (map vector->list vectors))))

;; Переставлення елементів: від'ємні, додатні, нульові
(define (rearrange-vector v)
  (vector-append-list 
    (get-negative-elements v)
    (get-positive-elements v)
    (get-zero-elements v)))

;; Виведення вектору на екран
(define (print-vector v name)
  (let ((lst (vector->list v)))
    (display name)
    (display ": [")
    (display (if (null? lst)
              ""
              (apply string-append
                (cons (number->string (car lst))
                  (map (lambda (x) (string-append " " (number->string x)))
                       (cdr lst))))))
    (display "]")
    (newline)))

;; Основна програма
(define (main)
  (let* ((size 15)
         (range 20)
         (original-vector (generate-random-vector size range))
         (new-vector (rearrange-vector original-vector)))
    
    (display "=== Обробка векторів ===")
    (newline)
    (newline)
    (print-vector original-vector "Вихідний вектор")
    (print-vector new-vector "Переставлений вектор")
    (newline)
    
    (display "Статистика:")
    (newline)
    (display "Від'ємні елементи: ")
    (display (vector-length (get-negative-elements original-vector)))
    (newline)
    (display "Додатні елементи: ")
    (display (vector-length (get-positive-elements original-vector)))
    (newline)
    (display "Нульові елементи: ")
    (display (vector-length (get-zero-elements original-vector)))
    (newline)))

;; Запуск програми
(main)