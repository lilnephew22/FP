#lang scheme
;; Марчук Андрій
;; ============================================
;; ПРОЦЕДУРИ ДЛЯ РОБОТИ З ТЕКСТОВИМИ ФАЙЛАМИ
;; ============================================

;; Процедура для запису рядків в файл
;; Параметри:
;;   filename - ім'я файлу (string)
;;   lines - список рядків для запису (list of strings)
;; Повертає: undefined (виконує побічний ефект - запис у файл)
;; Приклад: (write-lines-to-file "test.txt" '("рядок1" "рядок2"))
(define (write-lines-to-file filename lines)
  (let ((port (open-output-file filename #:exists 'replace)))
    (map (lambda (line) (display line port) (newline port)) lines)
    (close-output-port port)
    (display (string-append "Файл " filename " створений з "
                           (number->string (length lines)) " рядками\n"))))

;; Процедура для зчитування рядків з файлу
;; Параметри:
;;   filename - ім'я файлу (string)
;; Повертає: список рядків з файлу (list of strings)
;; Приклад: (read-lines-from-file "test.txt") => '("рядок1" "рядок2")
(define (read-lines-from-file filename)
  (let ((port (open-input-file filename)))
    (let loop ((lines '()))
      (let ((line (read-line port)))
        (if (eof-object? line)
          (begin (close-input-port port) (reverse lines))
          (loop (cons line lines)))))))

;; Пошук позиції символу в рядку
;; Параметри:
;;   str - рядок для пошуку (string)
;;   char - символ для пошуку (char)
;; Повертає: індекс першого входження символу або #f якщо не знайдено (number or #f)
;; Приклад: (find-char-position "hello" #\l) => 2
(define (find-char-position str char)
  (let loop ((i 0))
    (cond ((>= i (string-length str)) #f)
          ((char=? (string-ref str i) char) i)
          (else (loop (+ i 1))))))

;; Розділення рядка на слова за роздільником
;; Параметри:
;;   str - рядок для розділення (string)
;;   delimiter - символ-роздільник (char)
;; Повертає: список слів (list of strings)
;; Приклад: (string-split "hello world" #\space) => '("hello" "world")
(define (string-split str delimiter)
  (let loop ((str str) (acc '()))
    (let ((pos (find-char-position str delimiter)))
      (if pos
        (loop (substring str (+ pos 1) (string-length str))
              (cons (substring str 0 pos) acc))
        (reverse (cons str acc))))))

;; Об'єднання слів у рядок з роздільником
;; Параметри:
;;   words - список слів (list of strings)
;;   delimiter - рядок-роздільник (string)
;; Повертає: об'єднаний рядок (string)
;; Приклад: (string-join '("hello" "world") " ") => "hello world"
(define (string-join words delimiter)
  (if (null? words) ""
    (let loop ((rest (cdr words)) (result (car words)))
      (if (null? rest) result
        (loop (cdr rest) (string-append result delimiter (car rest)))))))

;; Обмін першої та останньої літери у слові
;; Параметри:
;;   word - слово для обробки (string)
;; Повертає: слово з обміненими літерами (string)
;; Приклад: (swap-first-last-letters "hello") => "oellh"
;; Примітка: для слів довжиною < 2 повертається оригінальне слово
(define (swap-first-last-letters word)
  (let ((len (string-length word)))
    (cond ((< len 2) word)
          ((= len 2) (string-append (substring word 1 2) (substring word 0 1)))
          (else (string-append (substring word (- len 1) len)
                              (substring word 1 (- len 1))
                              (substring word 0 1))))))

;; Обробка рядка: обмін першої та останньої літери в кожному слові
;; Параметри:
;;   line - рядок для обробки (string)
;; Повертає: оброблений рядок (string)
;; Приклад: (process-line "hello world") => "oellh dorlw"
(define (process-line line)
  (string-join (map swap-first-last-letters (string-split line #\space)) " "))

;; ============================================
;; ПРОЦЕДУРИ ДЛЯ NLP ОБРОБКИ
;; ============================================

;; Підрахунок кількості слів у тексті
;; Параметри:
;;   text - текст для аналізу (string)
;; Повертає: кількість слів (number)
;; Приклад: (count-words "hello world") => 2
(define (count-words text)
  (length (string-split text #\space)))

;; Підрахунок кількості речень (за знаками . ! ?)
;; Параметри:
;;   text - текст для аналізу (string)
;; Повертає: кількість знаків пунктуації (number)
;; Приклад: (count-sentences "Hello! How are you?") => 2
(define (count-sentences text)
  (length (filter (lambda (c) (member c '(#\. #\! #\?))) (string->list text))))

;; Видалення пунктуації з тексту
;; Параметри:
;;   text - текст для обробки (string)
;; Повертає: текст без пунктуації (string)
;; Приклад: (remove-punctuation "Hello, world!") => "Hello world"
(define (remove-punctuation text)
  (list->string (filter (lambda (c) (not (member c '(#\. #\, #\! #\? #\; #\: #\")))) 
                        (string->list text))))

;; Визначення довжини найдовшого слова
;; Параметри:
;;   text - текст для аналізу (string)
;; Повертає: довжина найдовшого слова (number)
;; Приклад: (longest-word-length "hi hello world") => 5
(define (longest-word-length text)
  (apply max (map string-length (string-split text #\space))))

;; Обчислення середньої довжини слова
;; Параметри:
;;   text - текст для аналізу (string)
;; Повертає: середня довжина слова (number)
;; Приклад: (average-word-length "hi hello") => 7/2
(define (average-word-length text)
  (let ((words (string-split text #\space)))
    (/ (apply + (map string-length words)) (length words))))

;; Підрахунок частоти слів у тексті
;; Параметри:
;;   text - текст для аналізу (string)
;; Повертає: асоціативний список (слово . частота) (list of pairs)
;; Приклад: (word-frequency "hello world hello") => '(("hello" . 2) ("world" . 1))
;; Примітка: регістр ігнорується, пунктуація видаляється
(define (word-frequency text)
  (let ((words (map string-downcase (string-split (remove-punctuation text) #\space))))
    (let loop ((words words) (freq '()))
      (if (null? words) freq
        (let* ((word (car words))
               (count (+ 1 (length (filter (lambda (w) (string=? w word)) (cdr words))))))
          (if (assoc word freq)
            (loop (cdr words) freq)
            (loop (cdr words) (cons (cons word count) freq))))))))

;; ============================================
;; ВВЕДЕННЯ ДАНИХ
;; ============================================

;; Зчитування n рядків від користувача
;; Параметри:
;;   n - кількість рядків для зчитування (number)
;; Повертає: список введених рядків (list of strings)
;; Примітка: виводить підказки "Рядок 1: ", "Рядок 2: " тощо
(define (read-n-lines n)
  (let loop ((i 1) (lines '()))
    (if (> i n) (reverse lines)
      (begin
        (display (string-append "Рядок " (number->string i) ": "))
        (loop (+ i 1) (cons (read-line) lines))))))

;; ============================================
;; ОСНОВНА ПРОГРАМА
;; ============================================

(define (main)
  (display "Введіть кількість рядків тексту: ")
  (let ((n (read)))
    (read-line) ; Очищення буфера після read
    (newline)
    (display (string-append "Введіть " (number->string n) " рядків тексту:\n"))
    (let ((input-lines (read-n-lines n)))
      (newline)
      (write-lines-to-file "input.txt" input-lines)
      (newline)
      
      ;; Читання з файлу
      (display "=== Вихідний текст з файлу ===\n")
      (let ((lines (read-lines-from-file "input.txt")))
        (map (lambda (line) (display line) (newline)) lines)
        (newline)
        
        ;; Обробка тексту
        (display "=== Оброблений текст (перша та остання літера обміняні) ===\n")
        (let ((processed-lines (map process-line lines)))
          (map (lambda (line) (display line) (newline)) processed-lines)
          (newline)
          (write-lines-to-file "output.txt" processed-lines)
          (newline)
          
          ;; ПОВНИЙ NLP АНАЛІЗ
          (let ((full-text (string-join lines " ")))
            (display "ПОВНИЙ NLP АНАЛІЗ ТЕКСТУ\n")
            ;; 1. Базова статистика
            (display "БАЗОВА СТАТИСТИКА:\n")
            (display (string-append "Кількість слів: " 
                                   (number->string (count-words full-text)) "\n"))
            (display (string-append "Кількість речень (. ! ?): " 
                                   (number->string (count-sentences full-text)) "\n"))
            (display (string-append "Найдовше слово: " 
                                   (number->string (longest-word-length full-text)) " символів\n"))
            (display (string-append "Середня довжина слова: " 
                                   (number->string (exact->inexact (average-word-length full-text))) 
                                   " символів\n\n"))
            ;; 2. Текст без пунктуації
            (display "ТЕКСТ БЕЗ ПУНКТУАЦІЇ:\n")
            (display (remove-punctuation full-text))
            (newline)
            ;; 3. Нормалізація (lowercase)
            (display "ТЕКСТ У НИЖНЬОМУ РЕГІСТРІ:\n")
            (display (string-downcase full-text))
            (newline)
            ;; 4. Аналіз частоти слів
            (display "ЧАСТОТА СЛІВ (статистика):\n")
            (let ((freq-list (word-frequency full-text)))
              (if (null? freq-list)
                  (display "   (немає слів для аналізу)\n")
                  (map (lambda (pair)
                         (display (string-append "\"" (car pair) "\":" 
                                                (number->string (cdr pair)) 
                                                " разів\n")))
                       freq-list)))
            (newline)
            (display "════════════════════════════════════════════════\n")
            (display " Аналіз завершено!\n")
            ))))))

;; Запуск програми
(main)