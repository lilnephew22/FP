#lang scheme
;Горпинюк Дмитро 9

;; ===== ПРЕДСТАВЛЕННЯ ЧЕРГИ =====
;; Чергу представляємо як пару списків: (front . back)
;; front - передня частина (для вилучення)
;; back - задня частина (для додавання)

;; Функція: make-queue
;; Описання: Створює порожну чергу
;; Аргументи: немає
;; Повертає: (cons '() '()) - нова порожна черга
;; Складність: O(1)
;; Приклад: (make-queue) => (() . ())
(define (make-queue)
  (cons '() '()))

;; Функція: queue-empty?
;; Описання: Перевіряє, чи черга порожна
;; Аргументи:
;;   q (queue) - черга для перевірки
;; Повертає: (boolean) - #t якщо черга порожна, #f в іншому випадку
;; Складність: O(1)
;; Приклад: (queue-empty? (make-queue)) => #t
(define (queue-empty? q)
  (and (null? (car q)) (null? (cdr q))))

;; Функція: enqueue
;; Описання: Додає елемент в кінець черги (ENQUEUE операція FIFO)
;; Аргументи:
;;   q (queue) - вихідна черга
;;   elem (any) - елемент для додавання
;; Повертає: (queue) - нова черга з доданим елементом
;; Складність: O(1)
;; Приклад: (enqueue (make-queue) 'a) => (('a) . ())
(define (enqueue q elem)
  (let ((front (car q))
        (back (cdr q)))
    (let ((new-back (cons elem back)))
      (if (null? front)
        (cons new-back '())
        (cons front new-back)))))

;; Функція: dequeue
;; Описання: Вилучає елемент з голови черги (DEQUEUE операція FIFO)
;; Аргументи:
;;   q (queue) - вихідна черга
;; Повертає: (values elem new-q) де:
;;   elem (any | #f) - вилучений елемент або #f якщо черга порожна
;;   new-q (queue) - черга після вилучення
;; Складність: O(n) в гіршому випадку (при розворотуванні back)
;; Приклад: (dequeue (make-queue)) => (values #f (() . ()))
(define (dequeue q)
  (let ((front (car q))
        (back (cdr q)))
    (if (null? front)
      (if (null? back)
        (values #f q)  ; черга порожна
        (let ((reversed (reverse back)))
          (values (car reversed) (cons (cdr reversed) '()))))
      (values (car front) (cons (cdr front) back)))))

;; Функція: queue->list
;; Описання: Перетворює чергу у список для виведення
;; Аргументи:
;;   q (queue) - черга для перетворення
;; Повертає: (list) - список всіх елементів черги в порядку FIFO
;; Складність: O(n), де n - кількість елементів у черзі
;; Приклад: (queue->list (enqueue (make-queue) 'a)) => ('a)
(define (queue->list q)
  (append (car q) (reverse (cdr q))))

;; ===== ДОПОМІЖНІ ФУНКЦІЇ =====

;; Функція: print-queue
;; Описання: Виводить на екран чергу з назвою для зручності відладки
;; Аргументи:
;;   q (queue) - черга для виведення
;;   name (string) - назва/опис черги
;; Повертає: (boolean) - результат вивода
;; Складність: O(n)
;; Приклад: (print-queue (make-queue) "Моя черга")
;;          Виведе: "Моя черга: ()"
(define (print-queue q name)
  (display name)
  (display ": ")
  (display (queue->list q))
  (newline))

;; Функція: open-paren?
;; Описання: Перевіряє, чи символ є відкриваючою дужкою '('
;; Аргументи:
;;   c (char) - символ для перевірки
;; Повертає: (boolean) - #t якщо c = '(', #f в іншому випадку
;; Складність: O(1)
;; Приклад: (open-paren? #\() => #t
(define (open-paren? c)
  (char=? c #\())

;; Функція: close-paren?
;; Описання: Перевіряє, чи символ є закриваючою дужкою ')'
;; Аргументи:
;;   c (char) - символ для перевірки
;; Повертає: (boolean) - #t якщо c = ')', #f в іншому випадку
;; Складність: O(1)
;; Приклад: (close-paren? #\)) => #t
(define (close-paren? c)
  (char=? c #\)))

;; ===== ГОЛОВНА ЛОГІКА =====

;; Функція: read-symbols-to-queue
;; Описання: Читає символи з клавіатури та додає їх у чергу
;; Аргументи: немає
;; Повертає: (values q count) де:
;;   q (queue) - черга зі введеними символами
;;   count (number) - кількість введених символів
;; Складність: O(n*m), де n - кількість символів, m - час додавання в чергу
;; Приклад: (read-symbols-to-queue)
;;          Користувач вводить: a, b, c, end
;;          Повертає чергу з символами (a b c)
(define (read-symbols-to-queue)
  (display "Введіть символи (введіть 'end' для завершення):")
  (newline)
  (let loop ((q (make-queue)) (count 0))
    (display "Введіть символ (або 'end'): ")
    (let ((input (read-line)))
      (if (string=? input "end")
        (values q count)
        (if (> (string-length input) 0)
          (let ((c (string-ref input 0)))
            (let ((new-q (enqueue q c)))
              (display "Додано: ")
              (display c)
              (newline)
              (print-queue new-q "  Поточна черга")
              (newline)
              (loop new-q (+ count 1))))
          (loop q count))))))

;; Функція: process-queue
;; Описання: Обробляє вхідну чергу символів за правилом дужок:
;;           вилучає символи та додає в результат лише ті, що знаходяться
;;           усередині збалансованих дужок
;; Аргументи:
;;   input-q (queue) - вхідна черга символів
;; Повертає: (values out-q extracted added) де:
;;   out-q (queue) - черга результату (символи усередині дужок)
;;   extracted (number) - кількість вилучених символів з вхідної черги
;;   added (number) - кількість символів додано в результат
;; Складність: O(n), де n - кількість елементів у черзі
;; Алгоритм:
;;   1. Вилучає символ з вхідної черги (DEQUEUE)
;;   2. Якщо '(' - збільшує счетчик глибини вкладеності
;;   3. Якщо ')' - зменшує счетчик глибини вкладеності
;;   4. Якщо інший символ та глибина > 0 - додає в результат (ENQUEUE)
;;   5. Якщо інший символ та глибина = 0 - ігнорує символ
;;   6. Перевіряє на помилку: якщо глибина стала негативною
;;   7. Повторює до порожної черги
;; Приклад: (process-queue (make-queue)) => (values (queue) 0 0)
(define (process-queue input-q)
  (let loop ((in-q input-q)
             (out-q (make-queue))
             (paren-count 0)
             (extracted 0)
             (added 0))
    
    (if (queue-empty? in-q)
      (values out-q extracted added)
      
      (let-values (((elem new-in-q) (dequeue in-q)))
        (if elem
          (begin
            (display "Вилучено: ")
            (display elem)
            (newline)
            
            (cond
              ;; Якщо відкриваюча дужка - збільшуємо лічильник
              ((open-paren? elem)
               (set! paren-count (+ paren-count 1))
               (display "  Знайдена ( - рівень вкладеності: ")
               (display paren-count)
               (newline))
              
              ;; Якщо закриваюча дужка - зменшуємо лічильник
              ((close-paren? elem)
               (set! paren-count (- paren-count 1))
               (display "  Знайдена ) - рівень вкладеності: ")
               (display paren-count)
               (newline))
              
              ;; Якщо інший символ і дужки збалансовані - додаємо в нову чергу
              (else
               (if (> paren-count 0)
                 (let ((new-out-q (enqueue out-q elem)))
                   (display "  Символ ДОДАНО в нову чергу (усередині дужок)")
                   (newline)
                   (set! out-q new-out-q)
                   (set! added (+ added 1)))
                 (begin
                   (display "  Символ НЕ ДОДАНО (поза дужками)")
                   (newline)))))
            
            ;; Перевірка на помилку: незакриті дужки
            (if (< paren-count 0)
              (begin
                (display "  ПОМИЛКА: Більше закриваючих дужок, ніж відкриваючих!")
                (newline)
                (values out-q extracted added))
              (void))
            
            (print-queue new-in-q "  Вихідна черга")
            (print-queue out-q "  Нова черга")
            (newline)
            
            (loop new-in-q out-q paren-count (+ extracted 1) added))
          
          (values out-q extracted added))))))

;; ===== ОСНОВНА ПРОГРАМА =====

;; Функція: main
;; Описання: Головна функція програми для обробки черги символів.
;;           Організує повний цикл роботи: введення -> обробка -> вивід
;; Аргументи: немає
;; Повертає: (any) - результат виконання всіх операцій
;; Складність: O(n*m) залежно від розміру черги та кількості операцій
;; Етапи виконання:
;;   1. Виводить привітання
;;   2. Зчитує символи з клавіатури у чергу (read-symbols-to-queue)
;;   3. Виводить вхідну чергу
;;   4. Обробляє чергу за правилом дужок (process-queue)
;;   5. Виводить результуючу чергу та статистику:
;;      - кількість введених символів
;;      - кількість вилучених символів
;;      - кількість додано в результат
;;      - розмір результуючої черги
;; Приклад: (main) - запускає інтерактивну програму
(define (main)
  (display "=== ОБРОБКА ЧЕРГИ СИМВОЛІВ (FIFO) ===")
  (newline)
  (newline)
  
  ;; Крок 1: Введення символів
  (let-values (((input-q read-count) (read-symbols-to-queue)))
    (newline)
    (display "=== ЗАВЕРШЕНО ВВЕДЕННЯ ===")
    (newline)
    (print-queue input-q "Вихідна черга")
    (newline)
    
    ;; Крок 2: Обробка черги
    (display "=== ОБРОБКА ЧЕРГИ ===")
    (newline)
    (newline)
    
    (let-values (((output-q extracted added) (process-queue input-q)))
      (newline)
      (display "=== ЗАВЕРШЕНО ОБРОБКУ ===")
      (newline)
      (newline)
      
      ;; Крок 3: Вивід результатів
      (print-queue input-q "Остаток вихідної черги (порожня)")
      (print-queue output-q "Нова черга (результат)")
      (newline)
      
      ;; Крок 4: Статистика
      (display "=== СТАТИСТИКА ===")
      (newline)
      (display "Введено символів: ")
      (display read-count)
      (newline)
      (display "Вилучено з вихідної черги: ")
      (display extracted)
      (newline)
      (display "Додано в нову чергу: ")
      (display added)
      (newline)
      (display "Символів у новій черзі: ")
      (display (length (queue->list output-q)))
      (newline))))

;; Запуск програми
(main)