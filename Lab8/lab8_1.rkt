#lang scheme
;;Марчук Андрій
;; ============================================================================
;; СИМВОЛЬНЕ ДИФЕРЕНЦІЮВАННЯ АЛГЕБРАЇЧНИХ ВИРАЗІВ
;; ============================================================================
;; Програма виконує символьне диференціювання по одній змінній
;; Підтримувані операції: +, -, *, /
;; Підтримувані функції: sinh, cosh, arctg, arcsin, sqrt
;; Результат виводиться у вигляді алгебраїчного виразу
;; ============================================================================

;; ===== ПРЕДИКАТИ =====

;; Перевіряє, чи є вираз числом
;; Параметри:
;;   x - вираз для перевірки
;; Повертає: #t якщо число, #f інакше
(define (num? x) 
  (and (not (pair? x)) (not (symbol? x))))

;; Перевіряє, чи є вираз змінною
;; Параметри:
;;   x - вираз для перевірки
;; Повертає: #t якщо символ (змінна), #f інакше
(define (var? x) 
  (symbol? x))

;; Перевіряє, чи є вираз операцією заданого типу
;; Параметри:
;;   expr - вираз для перевірки
;;   op - символ операції (+, -, *, /)
;; Повертає: #t якщо вираз є списком з оператором op
(define (op? expr op) 
  (and (pair? expr) (eq? (car expr) op)))

;; ===== СПРОЩЕННЯ ВИРАЗІВ =====

;; Виконує алгебраїчне спрощення виразу
;; Застосовує правила:
;;   - Обчислення константних виразів (2+3 -> 5)
;;   - x+0 -> x, 0+x -> x
;;   - x-0 -> x, 0-x -> -x
;;   - x*0 -> 0, 0*x -> 0, x*1 -> x, 1*x -> x
;;   - 0/x -> 0, x/1 -> x
;; Параметри:
;;   expr - вираз для спрощення
;; Повертає: спрощений вираз
(define (simp expr)
  (cond
    ;; Число залишається без змін
    ((num? expr) expr)
    ;; Змінна залишається без змін
    ((var? expr) expr)
    
    ;; Додавання: (+ a b)
    ((op? expr '+)
     (let ((a (simp (cadr expr))) (b (simp (caddr expr))))
       (cond ((and (num? a) (num? b)) (+ a b))  ; 2+3 → 5
             ((equal? a 0) b)                    ; 0+b → b
             ((equal? b 0) a)                    ; a+0 → a
             (else (list '+ a b)))))
    
    ;; Віднімання: (- a b)
    ((op? expr '-)
     (let ((a (simp (cadr expr))) (b (simp (caddr expr))))
       (cond ((and (num? a) (num? b)) (- a b))  ; 5-3 → 2
             ((equal? b 0) a)                    ; a-0 → a
             ((equal? a 0) (list '* -1 b))       ; 0-b → -b
             (else (list '- a b)))))
    
    ;; Множення: (* a b)
    ((op? expr '*)
     (let ((a (simp (cadr expr))) (b (simp (caddr expr))))
       (cond ((and (num? a) (num? b)) (* a b))        ; 2*3 → 6
             ((or (equal? a 0) (equal? b 0)) 0)       ; a*0 → 0
             ((equal? a 1) b)                         ; 1*b → b
             ((equal? b 1) a)                         ; a*1 → a
             (else (list '* a b)))))
    
    ;; Ділення: (/ a b)
    ((op? expr '/)
     (let ((a (simp (cadr expr))) (b (simp (caddr expr))))
       (cond ((and (num? a) (num? b)) (/ a b))  ; 6/2 → 3
             ((equal? a 0) 0)                    ; 0/b → 0
             ((equal? b 1) a)                    ; a/1 → a
             (else (list '/ a b)))))
    
    ;; Квадратний корінь: (sqrt a)
    ((op? expr 'sqrt)
     (let ((a (simp (cadr expr))))
       (if (and (num? a) (>= a 0)) 
           (sqrt a)                  ; sqrt(4) → 2
           (list 'sqrt a))))
    
    ;; Інші функції (sinh, cosh, arctg, arcsin)
    ((pair? expr) (list (car expr) (simp (cadr expr))))
    
    ;; Інші вирази без змін
    (else expr)))

;; ===== ДИФЕРЕНЦІЮВАННЯ =====

;; Виконує символьне диференціювання виразу по змінній
;; Застосовує правила диференціювання:
;;   - d/dx(c) = 0 (константа)
;;   - d/dx(x) = 1 (змінна)
;;   - d/dx(u+v) = du/dx + dv/dx
;;   - d/dx(u-v) = du/dx - dv/dx
;;   - d/dx(u*v) = u*dv/dx + v*du/dx (правило добутку)
;;   - d/dx(u/v) = (v*du/dx - u*dv/dx)/v2 (правило частки)
;;   - d/dx(sinh(u)) = cosh(u)*du/dx
;;   - d/dx(cosh(u)) = sinh(u)*du/dx
;;   - d/dx(arctg(u)) = du/dx/(1+u2)
;;   - d/dx(arcsin(u)) = du/dx/sqrt(1-u2)
;;   - d/dx(sqrt(u)) = du/dx/(2*sqrt(u))
;; Параметри:
;;   expr - вираз для диференціювання
;;   var - змінна диференціювання
;; Повертає: похідна виразу у вигляді алгебраїчного виразу
(define (d expr var)
  (cond
    ;; Похідна константи дорівнює 0
    ((num? expr) 0)
    
    ;; Похідна змінної: d/dx(x)=1, d/dx(y)=0
    ((var? expr) (if (eq? expr var) 1 0))
    
    ;; Похідна суми: d/dx(u+v) = du/dx + dv/dx
    ((op? expr '+)
     (simp (list '+ (d (cadr expr) var) (d (caddr expr) var))))
    
    ;; Похідна різниці: d/dx(u-v) = du/dx - dv/dx
    ((op? expr '-)
     (simp (list '- (d (cadr expr) var) (d (caddr expr) var))))
    
    ;; Похідна добутку: d/dx(u*v) = u*dv/dx + v*du/dx
    ((op? expr '*)
     (let ((u (cadr expr)) (v (caddr expr)))
       (simp (list '+ (list '* u (d v var)) (list '* v (d u var))))))
    
    ;; Похідна частки: d/dx(u/v) = (v*du/dx - u*dv/dx)/v2
    ((op? expr '/)
     (let ((u (cadr expr)) (v (caddr expr)))
       (simp (list '/ (list '- (list '* v (d u var)) (list '* u (d v var)))
                          (list '* v v)))))
    
    ;; Похідна гіперболічного синуса: d/dx(sinh(u)) = cosh(u)*du/dx
    ((op? expr 'sinh)
     (let ((u (cadr expr)))
       (simp (list '* (list 'cosh u) (d u var)))))
    
    ;; Похідна гіперболічного косинуса: d/dx(cosh(u)) = sinh(u)*du/dx
    ((op? expr 'cosh)
     (let ((u (cadr expr)))
       (simp (list '* (list 'sinh u) (d u var)))))
    
    ;; Похідна арктангенса: d/dx(arctg(u)) = du/dx/(1+u2)
    ((op? expr 'arctg)
     (let ((u (cadr expr)))
       (simp (list '/ (d u var) (list '+ 1 (list '* u u))))))
    
    ;; Похідна арксинуса: d/dx(arcsin(u)) = du/dx/sqrt(1-u2)
    ((op? expr 'arcsin)
     (let ((u (cadr expr)))
       (simp (list '/ (d u var) (list 'sqrt (list '- 1 (list '* u u)))))))
    
    ;; Похідна квадратного кореня: d/dx(sqrt(u)) = du/dx/(2*sqrt(u))
    ((op? expr 'sqrt)
     (let ((u (cadr expr)))
       (simp (list '/ (d u var) (list '* 2 (list 'sqrt u))))))
    
    ;; Інші вирази залишаються без змін
    (else expr)))

;; ===== ПЕРЕТВОРЕННЯ У РЯДОК =====

;; Перетворює алгебраїчний вираз у рядкове представлення
;; Параметри:
;;   expr - вираз для перетворення
;; Повертає: рядок з виразом у зручній формі
;; Приклади:
;;   '(+ x 2) → "(x + 2)"
;;   '(sinh x) → "sinh(x)"
(define (->str expr)
  (cond
    ((num? expr) (number->string expr))
    ((var? expr) (symbol->string expr))
    ((op? expr '+) (string-append "(" (->str (cadr expr)) " + " (->str (caddr expr)) ")"))
    ((op? expr '-) (string-append "(" (->str (cadr expr)) " - " (->str (caddr expr)) ")"))
    ((op? expr '*) (string-append "(" (->str (cadr expr)) " * " (->str (caddr expr)) ")"))
    ((op? expr '/) (string-append "(" (->str (cadr expr)) " / " (->str (caddr expr)) ")"))
    ((pair? expr) (string-append (symbol->string (car expr)) "(" (->str (cadr expr)) ")"))
    (else (if (symbol? expr) (symbol->string expr) (number->string expr)))))

;; ===== АРИФМЕТИКА ПОЛІНОМІВ =====

;; Представлення полінома: список коефіцієнтів [c0, c1, c2, ...]
;; що відповідає полінома c0 + c1*x + c2*x2 + ...
;; Приклад: '(1 2 3) → 1 + 2x + 3x2

;; Видаляє незначущі нульові коефіцієнти в кінці полінома
;; Параметри:
;;   p - поліном (список коефіцієнтів)
;; Повертає: поліном без нулів в кінці
;; Приклад: '(1 2 0 0) → '(1 2)
(define (trim p) 
  (let loop ((p (reverse p)))
    (cond ((null? p) '())
          ((= (car p) 0) (loop (cdr p)))
          (else (reverse p)))))

;; Додавання двох поліномів
;; Параметри:
;;   p1, p2 - поліноми для додавання
;; Повертає: сума поліномів
;; Приклад: '(1 2) + '(3 4) → '(4 6)  тобто (1+2x)+(3+4x)=(4+6x)
(define (poly+ p1 p2)
  (trim (cond ((null? p1) p2)
              ((null? p2) p1)
              (else (cons (+ (car p1) (car p2)) (poly+ (cdr p1) (cdr p2)))))))

;; Віднімання поліномів
;; Параметри:
;;   p1, p2 - поліноми (p1 - p2)
;; Повертає: різниця поліномів
(define (poly- p1 p2)
  (trim (cond ((null? p1) (map - p2))
              ((null? p2) p1)
              (else (cons (- (car p1) (car p2)) (poly- (cdr p1) (cdr p2)))))))

;; Множення двох поліномів
;; Параметри:
;;   p1, p2 - поліноми для множення
;; Повертає: добуток поліномів
;; Приклад: '(1 1) * '(1 1) → '(1 2 1)  тобто (1+x)*(1+x)=(1+2x+x2)
(define (poly* p1 p2)
  (trim (if (null? p1) '()
            (poly+ (map (lambda (c) (* (car p1) c)) p2)
                   (cons 0 (poly* (cdr p1) p2))))))

;; Диференціювання полінома
;; Параметри:
;;   p - поліном для диференціювання
;; Повертає: похідна полінома
;; Приклад: '(1 2 3) → '(2 6)  тобто (1+2x+3x2)' = 2+6x
(define (poly-d p)
  (if (or (null? p) (null? (cdr p))) '(0)
      (trim (map * (cdr p) (range 1 (length p))))))

;; Перетворює поліном у рядкове представлення
;; Параметри:
;;   p - поліном для виводу
;; Повертає: рядок з поліномом у математичній нотації
;; Приклад: '(1 2 3) → "1 + 2*x + 3*x^2"
(define (poly->str p)
  (if (or (null? p) (equal? p '(0))) "0"
      (string-join
       (filter-map
        (lambda (c i) 
          (and (not (= c 0))
               (cond ((= i 0) (number->string c))
                     ((= i 1) (if (= c 1) "x" (string-append (number->string c) "*x")))
                     (else (if (= c 1) 
                               (string-append "x^" (number->string i)) 
                               (string-append (number->string c) "*x^" (number->string i)))))))
        p (range (length p)))
       " + ")))

;; ===== РОБОТА З ФАЙЛАМИ =====

;; Зберігає текстовий вміст у файл
;; Параметри:
;;   file - ім'я файлу
;;   content - текст для запису
;; Повертає: void (записує файл на диск)
(define (save! file content)
  (let ((port (open-output-file file #:exists 'replace)))
    (display content port)
    (newline port)
    (close-output-port port)))

;; ===== ГОЛОВНА ПРОГРАМА =====

;; Головна функція програми
;; Виконує:
;;   1. Тестування символьного диференціювання
;;   2. Тестування арифметики поліномів
;;   3. Збереження результатів у текстові файли
(define (main)
  (displayln "=== СИМВОЛЬНЕ ДИФЕРЕНЦІЮВАННЯ ===\n")
  
  ;; ===== ЧАСТИНА 1: ДИФЕРЕНЦІЮВАННЯ ВИРАЗІВ =====
  
  ;; Тестові вирази для диференціювання
  ;; Формат: (вираз "опис для виводу")
  (define tests
    (list
      (list '(+ x y) "x + y")
      (list '(* x x) "x2")
      (list '(* 3 x) "3x")
      (list '(sinh x) "sinh(x)")
      (list '(cosh (* 2 x)) "cosh(2x)")
      (list '(arctg x) "arctg(x)")
      (list '(arcsin (* x x)) "arcsin(x2)")
      (list '(/ 1 (+ 1 x)) "1/(1+x)")
      (list '(sqrt (+ 1 (* x x))) "√(1+x2)")
      (list '(sinh (cosh x)) "sinh(cosh(x))")))
  
  (displayln "--- Диференціювання ---")
  
  ;; Обробка кожного тесту
  (let loop ((tests tests) (i 1))
    (if (null? tests)
        (void)
        (let* ((test (car tests))
               (expr (car test))         ; вираз для диференціювання
               (desc (cadr test))        ; опис для виводу
               (result (d expr 'x)))     ; обчислення похідної
          ;; Вивід на екран
          (display (number->string i))
          (display ". f(x) = ")
          (display desc)
          (newline)
          (display "   f'(x) = ")
          (display (->str result))
          (newline)
          (newline)
          ;; Збереження у файл
          (save! (string-append "derivative" (number->string i) ".txt")
                 (string-append "Вираз: f(x) = " desc "\n"
                                "Похідна: f'(x) = " (->str result)))
          (loop (cdr tests) (+ i 1)))))
  
  ;; ===== ЧАСТИНА 2: АРИФМЕТИКА ПОЛІНОМІВ =====
  
  (displayln "\n=== АРИФМЕТИКА ПОЛІНОМІВ ===\n")
  
  ;; Тестові поліноми
  ;; Формат: (поліном1 поліном2 "опис1" "опис2")
  (define polys
    (list
      (list '(1 2 3) '(2 1) "1+2x+3x2" "2+x")
      (list '(1 0 1) '(3 -2 1) "1+x2" "3-2x+x2")))
  
  (displayln "--- Операції ---")
  
  ;; Обробка кожної пари поліномів
  (let loop ((polys polys) (i 1))
    (if (null? polys)
        (void)
        (let* ((test (car polys))
               (p1 (car test))           ; перший поліном
               (p2 (cadr test))          ; другий поліном
               (d1 (caddr test))         ; опис першого
               (d2 (cadddr test)))       ; опис другого
          ;; Вивід на екран
          (newline)
          (display "Тест ")
          (display (number->string i))
          (display ":\n")
          (display d1)
          (newline)
          (display d2)
          (newline)
          (display "Сума: ")
          (display (poly->str (poly+ p1 p2)))
          (newline)
          (display "Різниця: ")
          (display (poly->str (poly- p1 p2)))
          (newline)
          (display "Добуток: ")
          (display (poly->str (poly* p1 p2)))
          (newline)
          (display "Похідні: ")
          (display (poly->str (poly-d p1)))
          (display ", ")
          (display (poly->str (poly-d p2)))
          (newline)
          ;; Збереження у файл
          (save! (string-append "polynomials" (number->string i) ".txt")
                 (string-append "=== Тест " (number->string i) " ===\n\n"
                                d1 "\n" d2 "\n\n"
                                "Сума: " (poly->str (poly+ p1 p2)) "\n"
                                "Різниця: " (poly->str (poly- p1 p2)) "\n"
                                "Добуток: " (poly->str (poly* p1 p2)) "\n"
                                "Похідна p1: " (poly->str (poly-d p1)) "\n"
                                "Похідна p2: " (poly->str (poly-d p2))))
          (loop (cdr polys) (+ i 1)))))
  
  ;; ===== ЧАСТИНА 3: СКЛАДНИЙ ПРИКЛАД =====
  
  ;; Поліном: 1 - x2 + x4
  (define complex '(1 0 -1 0 1))
  (displayln "\n--- Складний приклад ---")
  (display "p(x) = ")
  (display (poly->str complex))
  (newline)
  (display "p'(x) = ")
  (display (poly->str (poly-d complex)))
  (newline)
  (display "p2(x) = ")
  (display (poly->str (poly* complex complex)))
  (newline)
  ;; Збереження у файл
  (save! "polynomials_complex.txt"
         (string-append "Складний поліном:\n"
                        "p(x) = " (poly->str complex) "\n"
                        "p'(x) = " (poly->str (poly-d complex)) "\n"
                        "p2(x) = " (poly->str (poly* complex complex))))
  
  (displayln "\nГотово! Результати у файлах."))

;; ===== ЗАПУСК ПРОГРАМИ =====
(main)