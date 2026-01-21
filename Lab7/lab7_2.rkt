#lang scheme
;;Марчук Андрій
;; ============================================
;; БАЗОВІ ФУНКЦІЇ РОБОТИ З РЯДКАМИ
;; ============================================

;; Процедура: find-char
;; Призначення: Знаходить позицію першого входження символу в рядку
;; Параметри:
;;   str - рядок для пошуку
;;   char - символ, який шукаємо
;; Повертає: індекс символу або #f, якщо не знайдено
;; Приклад: (find-char "hello" #\l) => 2
(define (find-char str char)
  (let loop ((i 0))
    (cond ((>= i (string-length str)) #f)
          ((char=? (string-ref str i) char) i)
          (else (loop (+ i 1))))))

;; Процедура: split
;; Призначення: Розділяє рядок на список підрядків за розділювачем
;; Параметри:
;;   str - рядок для розділення
;;   delim - символ-розділювач
;; Повертає: список підрядків
;; Приклад: (split "a,b,c" #\,) => ("a" "b" "c")
(define (split str delim)
  (let loop ((s str) (acc '()))
    (let ((pos (find-char s delim)))
      (if pos
          (loop (substring s (+ pos 1) (string-length s))
                (cons (substring s 0 pos) acc))
          (reverse (cons s acc))))))

;; Процедура: join
;; Призначення: Об'єднує список рядків в один рядок з розділювачем
;; Параметри:
;;   lst - список рядків
;;   delim - рядок-розділювач
;; Повертає: об'єднаний рядок
;; Приклад: (join '("a" "b" "c") ", ") => "a, b, c"
(define (join lst delim)
  (if (null? lst) ""
      (let loop ((rest (cdr lst)) (result (car lst)))
        (if (null? rest) result
            (loop (cdr rest) (string-append result delim (car rest)))))))

;; Процедура: trim
;; Призначення: Видаляє пробіли з початку та кінця рядка
;; Параметри:
;;   str - рядок для обробки
;; Повертає: рядок без пробілів на краях
;; Приклад: (trim "  hello  ") => "hello"
(define (trim str)
  (let ((len (string-length str)))
    (let start ((i 0))
      (if (>= i len) ""
          (if (char=? (string-ref str i) #\space)
              (start (+ i 1))
              (let end ((j (- len 1)))
                (if (< j i) ""
                    (if (char=? (string-ref str j) #\space)
                        (end (- j 1))
                        (substring str i (+ j 1))))))))))

;; Процедура: downcase
;; Призначення: Переводить всі літери рядка в нижній регістр
;; Параметри:
;;   str - рядок для переведення
;; Повертає: рядок у нижньому регістрі
;; Приклад: (downcase "Hello World") => "hello world"
(define (downcase str)
  (list->string
   (map (lambda (c)
          (if (and (char>=? c #\A) (char<=? c #\Z))
              (integer->char (+ (char->integer c) 32))
              c))
        (string->list str))))

;; Константа: punct
;; Призначення: Список розділових знаків для видалення
(define punct '(#\. #\, #\! #\? #\; #\: #\" #\( #\) #\- #\'))

;; Процедура: remove-punct
;; Призначення: Видаляє всі розділові знаки з рядка
;; Параметри:
;;   w - рядок для обробки
;; Повертає: рядок без розділових знаків
;; Приклад: (remove-punct "hello!") => "hello"
(define (remove-punct w)
  (list->string (filter (lambda (c) (not (member c punct))) (string->list w))))

;; Константа: stops
;; Призначення: Список стоп-слів (службових слів) для фільтрації
(define stops '("the" "a" "an" "and" "or" "but" "in" "on" "at" "to" "for" 
                "of" "with" "by" "from" "is" "are" "be" "have" "has" "had"
                "та" "і" "або" "у" "на" "з" "до" "від" "як" "що"))

;; ============================================
;; РОБОТА З ФАЙЛАМИ
;; ============================================

;; Процедура: read-file
;; Призначення: Зчитує весь вміст текстового файлу
;; Параметри:
;;   name - ім'я файлу для читання
;; Повертає: рядок з вмістом файлу
;; Приклад: (read-file "input.txt") => "текст з файлу"
(define (read-file name)
  (let ((port (open-input-file name)))
    (let loop ((chars '()))
      (let ((c (read-char port)))
        (if (eof-object? c)
            (begin (close-input-port port) (list->string (reverse chars)))
            (loop (cons c chars)))))))

;; Процедура: write-file
;; Призначення: Записує вміст у текстовий файл (перезаписує, якщо існує)
;; Параметри:
;;   name - ім'я файлу для запису
;;   content - рядок для запису у файл
;; Повертає: void
;; Приклад: (write-file "output.txt" "текст")
(define (write-file name content)
  (let ((port (open-output-file name #:exists 'replace)))
    (display content port)
    (close-output-port port)))

;; ============================================
;; ОБРОБКА ТЕКСТУ (NLP)
;; ============================================

;; Процедура: sentences
;; Призначення: Розбиває текст на окремі речення
;; Параметри:
;;   text - текст для розбиття
;; Повертає: список речень
;; Приклад: (sentences "Hi. How are you?") => ("Hi." "How are you?")
;; Примітка: Розбиття відбувається за символами: . ! ?
(define (sentences text)
  (let loop ((t text) (acc '()) (cur ""))
    (cond ((= (string-length t) 0)
           (if (> (string-length cur) 0)
               (reverse (cons (trim cur) acc))
               (reverse acc)))
          (else
           (let ((c (string-ref t 0)))
             (if (member c '(#\. #\! #\?))
                 (loop (substring t 1 (string-length t))
                       (cons (trim (string-append cur (string c))) acc) "")
                 (loop (substring t 1 (string-length t))
                       acc (string-append cur (string c)))))))))

;; Процедура: has-digits?
;; Призначення: Перевіряє, чи містить рядок цифри
;; Параметри:
;;   str - рядок для перевірки
;; Повертає: #t якщо містить цифри, #f інакше
;; Приклад: (has-digits? "text 123") => #t
(define (has-digits? str)
  (ormap char-numeric? (string->list str)))

;; Процедура: tokenize
;; Призначення: Розбиває речення на токени (слова) з фільтрацією стоп-слів
;; Параметри:
;;   sent - речення для токенізації
;; Повертає: список значущих слів у нижньому регістрі без розділових знаків
;; Приклад: (tokenize "The cat is here!") => ("cat")
;; Примітка: Видаляє стоп-слова та розділові знаки
(define (tokenize sent)
  (let ((words (split (downcase sent) #\space)))
    (filter (lambda (w)
              (and (> (string-length w) 0)
                   (not (member (remove-punct w) stops))))
            (map remove-punct words))))

;; Процедура: word-freq
;; Призначення: Підраховує частоту появи кожного слова у списку речень
;; Параметри:
;;   sents - список речень
;; Повертає: асоціативний список пар (слово . частота)
;; Приклад: (word-freq '("cat dog" "cat")) => (("cat" . 2) ("dog" . 1))
(define (word-freq sents)
  (let ((all-words (apply append (map tokenize sents))))
    (let loop ((ws all-words) (freq '()))
      (if (null? ws) freq
          (let* ((w (car ws))
                 (ex (assoc w freq)))
            (if ex
                (loop (cdr ws)
                      (map (lambda (p)
                             (if (string=? (car p) w)
                                 (cons w (+ (cdr p) 1))
                                 p))
                           freq))
                (loop (cdr ws) (cons (cons w 1) freq))))))))

;; Процедура: score
;; Призначення: Обчислює оцінку важливості речення для анотації
;; Параметри:
;;   sent - речення для оцінки
;;   idx - індекс речення в тексті (починаючи з 0)
;;   total - загальна кількість речень у тексті
;;   freq - асоціативний список частоти слів
;; Повертає: числова оцінка важливості речення
;; Алгоритм оцінки враховує:
;;   - Позицію речення (перші та останні важливіші)
;;   - Наявність ключових слів (з високою частотою)
;;   - Довжину речення (надто довгі отримують штраф)
;;   - Наявність числових даних (отримують бонус)
(define (score sent idx total freq)
  (let* ((words (tokenize sent))
         (len (length (split sent #\space)))
         ;; Перші 2 та останні 3 речення мають підвищену важливість
         (pos-score (cond ((< idx 2) 1.5)
                          ((> idx (- total 3)) 1.3)
                          (else 1.0)))
         ;; Середня частота ключових слів у реченні
         (key-score (if (null? words) 0
                        (/ (apply + (map (lambda (w)
                                           (let ((p (assoc w freq)))
                                             (if p (cdr p) 0)))
                                         words))
                           (length words))))
         ;; Штраф за надто довгі або короткі речення
         (len-score (cond ((> len 30) 0.5) ;;Довге
                          ((< len 5) 0.7) ;;Коротке
                          (else 1.0))) ;;Піде
         ;; Бонус за наявність цифр (факти, дати, статистика)
         (dig-score (if (has-digits? sent) 1.3 1.0)))
    ;; Загальна оцінка - добуток всіх компонентів
    (* pos-score key-score len-score dig-score)))

;; Процедура: take
;; Призначення: Бере перші n елементів списку
;; Параметри:
;;   lst - вхідний список
;;   n - кількість елементів для відбору
;; Повертає: список з перших n елементів
;; Приклад: (take '(1 2 3 4 5) 3) => (1 2 3)
(define (take lst n)
  (if (or (= n 0) (null? lst)) '()
      (cons (car lst) (take (cdr lst) (- n 1)))))

;; ============================================
;; ГЕНЕРАЦІЯ АНОТАЦІЇ
;; ============================================

;; Процедура: generate
;; Призначення: Головна процедура генерації анотації тексту
;; Параметри:
;;   in-file - ім'я вхідного файлу з текстом
;;   out-file - ім'я вихідного файлу для анотації
;;   ratio - коефіцієнт стиснення (0.3 = 30% речень)
(define (generate in-file out-file ratio)
  (display "=== ГЕНЕРАТОР АНОТАЦІЙ ===\n\n")
  (display "Крок 1: Зчитування файлу...\n")
  (let* ((text (read-file in-file))
         (sents (sentences text))
         ;; Видалення зайвих пробілів з кожного речення
         (clean (map (lambda (s) (join (filter (lambda (w) (> (string-length w) 0))
                                               (split s #\space)) " "))
                     sents)))
    (display (string-append "Знайдено " (number->string (length clean)) " речень\n\n"))
    
    ;; Вивід пронумерованих речень
    (display "=== Пронумеровані речення ===\n")
    (let loop ((ss clean) (i 1))
      (when (not (null? ss))
        (display (string-append (number->string i) ". " (car ss) "\n"))
        (loop (cdr ss) (+ i 1))))
    
    ;; Крок 2: Токенізація та підрахунок частоти слів
    (display "\nКрок 2: Токенізація...\n")
    (let ((freq (word-freq clean)))
      (display (string-append "Унікальних слів: " (number->string (length freq)) "\n"))
      (display "Топ-10 слів:\n")
      (let ((sorted (sort freq (lambda (a b) (> (cdr a) (cdr b))))))
        (let loop ((ws (take sorted (min 10 (length sorted)))) (i 1))
          (when (not (null? ws))
            (display (string-append (number->string i) ". " (caar ws) " - " 
                                   (number->string (cdar ws)) " разів\n"))
            (loop (cdr ws) (+ i 1)))))
      
      ;; Крок 3: Обчислення оцінок важливості
      (display "\nКрок 3: Оцінки важливості...\n\n")
      (let* ((total (length clean))
             (scores (let loop ((ss clean) (i 0) (acc '()))
                      (if (null? ss) (reverse acc)
                          (let ((sc (score (car ss) i total freq)))
                            (display (string-append "  Речення " (number->string (+ i 1))
                                                   ": оцінка = " (number->string sc) "\n"))
                            (loop (cdr ss) (+ i 1) (cons (cons (car ss) sc) acc)))))))
        
        ;; Крок 4: Сортування речень за важливістю
        (display "\nКрок 4: Сортування...\n\n")
        (let ((sorted (sort scores (lambda (a b) (> (cdr a) (cdr b))))))
          (display "Відсортовані речення:\n")
          (let loop ((ss sorted) (r 1))
            (when (not (null? ss))
              (display (string-append "  " (number->string r) ". [" 
                                     (number->string (cdar ss)) "]\n     "
                                     (caar ss) "\n"))
              (loop (cdr ss) (+ r 1))))
          
          ;; Крок 5: Відбір найважливіших речень
          (display "\nКрок 5: Відбір речень...\n")
          (let* ((count (max 1 (round (* total ratio))))
                 (selected (take sorted count))
                 (annotation (join (map car selected) " ")))
            (display (string-append "Відібрано " (number->string count) " речень\n\n"))
            (write-file out-file annotation)
            
            ;; Вивід результатів
            (display "=== РЕЗУЛЬТАТИ ===\n")
            (display (string-append "Всього речень: " (number->string total) "\n"))
            (display (string-append "Речень у анотації: " (number->string count) "\n"))
            (display (string-append "Ступінь стиснення: " 
                                   (number->string (/ count total)) " ("
                                   (number->string (* 100 (/ count total))) "%)\n\n"))
            (display "=== АНОТАЦІЯ ===\n")
            (display annotation)
            (display (string-append "\n\nАнотація збережена: " out-file "\n"))))))))

;; ============================================
;; ОСНОВНА ПРОГРАМА
;; ============================================
(define (main)
  (let ((text "Штучний інтелект - це одна з найбільш перспективних областей розвитку сучасної науки. \
Технології машинного навчання змінюють світ. \
Вони застосовуються у медицині, транспорті та фінансах. \
Алгоритми глибокого навчання показали вражаючі результати. \
Компанії інвестують мільярди доларів у розвиток ШІ. \
Однак існують серйозні етичні питання. \
Зокрема, питання приватності та безпеки даних залишаються актуальними. \
Експерти передбачають, що протягом наступного десятиліття ШІ трансформує більшість галузей економіки. \
Але для цього потрібна відповідальна розробка та регулювання. \
Майбутнє залежить від того, як ми будемо використовувати ці потужні технології."))
    (write-file "input_annotation.txt" text)
    (display "Тестовий файл створений.\n\n")
    (generate "input_annotation.txt" "output_annotation.txt" 0.3)))

;; Запуск програми
(main)