;Марчук Андрій

; ============================================================================
; КОНСТАНТИ
; ============================================================================
(define MIN-TWO-DIGIT 10)
(define MAX-TWO-DIGIT 99)
(define MIN-THREE-DIGIT 100)
(define MAX-THREE-DIGIT 999)

; ============================================================================
; ОСНОВНІ ОБЧИСЛЕННЯ
; ============================================================================

; Обчислює куб числа
; n - число для піднесення до третього степеня
; Повертає: n^3
(define (cube n)
  (* n n n))

; Генерує список кубів натуральних чисел від 1 до count
; count - кількість чисел для генерації
; Повертає: список кубів (1^3, 2^3, ..., count^3)
(define (generate-cubes count)
  (define (helper n acc)
    (if (> n count)
        (reverse acc)
        (helper (+ n 1) (cons (cube n) acc))))
  (helper 1 '()))

; ============================================================================
; ПРЕДИКАТИ
; ============================================================================

; Перевіряє, чи знаходиться число в заданому діапазоні
; n - число для перевірки
; min - мінімальне значення
; max - максимальне значення
; Повертає: #t якщо min <= n <= max
(define (in-range? n min max)
  (and (>= n min) (<= n max)))

; Перевіряє, чи є число двозначним (10-99)
(define (two-digit? n)
  (in-range? n MIN-TWO-DIGIT MAX-TWO-DIGIT))

; Перевіряє, чи є число тризначним (100-999)
(define (three-digit? n)
  (in-range? n MIN-THREE-DIGIT MAX-THREE-DIGIT))

; Перевіряє, чи є число двозначним або тризначним
(define (two-or-three-digit? n)
  (or (two-digit? n) (three-digit? n)))

; ============================================================================
; ОПЕРАЦІЇ НАД СПИСКАМИ
; ============================================================================

; Фільтрує список за предикатом
; predicate - функція-умова
; lst - список для фільтрації
; Повертає: новий список з елементами, що задовольняють predicate
(define (filter-by predicate lst)
  (cond
    ((null? lst) '())
    ((predicate (car lst))
     (cons (car lst) (filter-by predicate (cdr lst))))
    (else (filter-by predicate (cdr lst)))))

; Видаляє зі списку елементи, що задовольняють предикат
; predicate - функція-умова
; lst - список для обробки
; Повертає: список без елементів, для яких predicate повертає #t
(define (remove-by predicate lst)
  (filter-by (lambda (x) (not (predicate x))) lst))

; Обчислює суму всіх елементів списку
; lst - список чисел
; Повертає: сума всіх елементів
(define (sum-list lst)
  (if (null? lst)
      0
      (+ (car lst) (sum-list (cdr lst)))))

; ============================================================================
; ВИВЕДЕННЯ
; ============================================================================

; Виводить інформацію про обчислення куба числа (n^3 = результат)
(define (print-generation-step n)
  (begin
    (display n)
    (display "^3 = ")
    (display (cube n))
    (newline)))

; Допоміжна функція для виведення процесу генерації
(define (show-generation-helper n count)
  (if (<= n count)
      (begin
        (print-generation-step n)
        (show-generation-helper (+ n 1) count))
      '()))

; Виводить процес генерації кубів від 1 до count
(define (show-generation count)
  (begin
    (display "\n--- Генерація кубів ---\n")
    (show-generation-helper 1 count)))

; Виводить список з підписом
(define (print-list-with-label label lst)
  (begin
    (display label)
    (display lst)
    (newline)))

; Виводить значення з підписом
(define (print-value-with-label label value)
  (begin
    (display label)
    (display value)
    (newline)))

; Виводить результати обробки списку кубів:
; 1. Повний список кубів
; 2. Двозначні та тризначні числа
; 3. Список після видалення двозначних та тризначних
; 4. Сума чисел, що залишилися
(define (print-results cubes)
  (define (print-with-values filtered remaining total)
    (begin
      (print-list-with-label "\nСписок кубів натуральних чисел:\n" cubes)
      (print-list-with-label "\n1. Двозначні та тризначні числа:\n" filtered)
      (print-list-with-label "\n2. Список після видалення двозначних та тризначних чисел:\n" remaining)
      (print-value-with-label "\n3. Сума чисел, що залишилися: " total)))
  (print-with-values 
    (filter-by two-or-three-digit? cubes)
    (remove-by two-or-three-digit? cubes)
    (sum-list (remove-by two-or-three-digit? cubes))))

; ============================================================================
; ВАЛІДАЦІЯ
; ============================================================================

; Перевіряє, чи є значення натуральним числом (>= 1)
(define (valid-count? count)
  (and (number? count) (integer? count) (>= count 1)))

; Парсить булеве значення з різних форматів
; Приймає: y/n, Y/N, 1/0, #t/#f
; Повертає: #t, #f або 'invalid
(define (parse-boolean-flag flag)
  (cond
    ((or (eq? flag 'y) (eq? flag 'Y) (eq? flag 1) (equal? flag #t)) #t)
    ((or (eq? flag 'n) (eq? flag 'N) (eq? flag 0) (equal? flag #f)) #f)
    (else 'invalid)))

; ============================================================================
; РОБОЧИЙ ПРОЦЕС
; ============================================================================

; Обробляє генерацію та виведення кубів
; count - кількість чисел
; show-generation? - чи показувати процес генерації
(define (process-cubes count show-generation?)
  (if show-generation?
      (begin
        (show-generation count)
        (print-results (generate-cubes count)))
      (print-results (generate-cubes count))))

; Запитує у користувача флаг показу генерації
; Повторює запит при некоректному введенні
(define (get-show-flag)
  (define (check-flag flag)
    (if (eq? flag 'invalid)
        (begin
          (display "Невірний флаг! Використовуйте: y/n, Y/N, 1/0, #t/#f\n")
          (get-show-flag))
        flag))
  (begin
    (display "Показувати процес генерації? (y/n або 1/0): ")
    (check-flag (parse-boolean-flag (read)))))

; Запитує у користувача кількість чисел
; Повторює запит при некоректному введенні
(define (get-count)
  (define (check-count count)
    (if (valid-count? count)
        count
        (begin
          (display "Помилка: введіть натуральне число (>= 1)\n")
          (get-count))))
  (begin
    (display "Введіть кількість чисел: ")
    (check-count (read))))

; Виводить заголовок програми
(define (print-header)
  (display "
Горпинюк Дмитро ІПЗ-43/8 варіант 9
+-------------------------------------------------------------------------------------------------------------------------+
| Завдання 1:                                                                                                             |
| 9.1. Згенерувати  список кубів натуральних чисел (натуральні числа >=1), задавши їх кількість. Вивести створений список.|
| Виконати такі операції:                                                                                                 |
|  - Визначити елементи списку, які є двозначними і тризначними числами;                                                  |
|  - Видалити двозначні та тризначні числа зі списку;                                                                     |
|  - Знайти суму чисел в списку, що залишилися.                                                                           |
+-------------------------------------------------------------------------------------------------------------------------+

"))

; ============================================================================
; ГОЛОВНА ФУНКЦІЯ
; ============================================================================

; Точка входу програми
; Запускає весь процес: введення, обробку та виведення результатів
(define (main)
  (define (run-with-inputs count show-flag)
    (process-cubes count show-flag))
  (begin
    (print-header)
    (run-with-inputs (get-count) (get-show-flag))))

(main)