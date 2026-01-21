#lang scheme
;Марчук Андрій
;; ===== ПРЕДСТАВЛЕННЯ ЧЕРГИ =====
;; Чергу представляємо як пару списків: (front . back)
;; front - передня частина (для вилучення)
;; back - задня частина (для додавання)

;; Створення порожної черги
(define (make-queue)
  (cons '() '()))

;; Перевірка, чи черга порожна
(define (queue-empty? q)
  (and (null? (car q)) (null? (cdr q))))

;; Додавання елемента в кінець черги
(define (enqueue q elem)
  (let ((front (car q))
        (back (cdr q)))
    (let ((new-back (cons elem back)))
      (if (null? front)
        (cons new-back '())
        (cons front new-back)))))

;; Вилучення елемента з голови черги
(define (dequeue q)
  (let ((front (car q))
        (back (cdr q)))
    (if (null? front)
      (if (null? back)
        (values #f q)  ; черга порожна
        (let ((reversed (reverse back)))
          (values (car reversed) (cons (cdr reversed) '()))))
      (values (car front) (cons (cdr front) back)))))

;; Перетворення черги у список (для виведення)
(define (queue->list q)
  (append (car q) (reverse (cdr q))))

;; ===== ДОПОМІЖНІ ФУНКЦІЇ =====

;; Виведення черги на екран
(define (print-queue q name)
  (display name)
  (display ": ")
  (display (queue->list q))
  (newline))

;; Перевірка, чи символ є відкриваючою дужкою
(define (open-paren? c)
  (char=? c #\())

;; Перевірка, чи символ є закриваючою дужкою
(define (close-paren? c)
  (char=? c #\)))

;; ===== ГОЛОВНА ЛОГІКА =====

;; Введення символів з клавіатури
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

;; Обробка черги: вилучення символів та додавання в нову чергу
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