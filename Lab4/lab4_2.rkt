#lang scheme

; Система масового обслуговування (СМО)
; Марчук Андрій

; Генератор случайных чисел в диапазоне
(define (random-between min max)
  (+ min (random (+ 1 (- max min)))))

; Создание списка заявок
(define (generate-requests count)
  (define (helper n time acc)
    (if (> n count)
        (reverse acc)
        (helper (+ n 1)
                (+ time (random-between 1 5))
                (cons (list n time (random-between 2 8)) acc))))
  (helper 1 0 '()))

; Создание каналов обслуживания
(define (create-channels n)
  (define (helper i acc)
    (if (> i n) acc
        (helper (+ i 1) (cons (list i 0) acc))))
  (reverse (helper 1 '())))

; Найти свободный канал
(define (find-free-channel channels time)
  (cond
    ((null? channels) #f)
    ((<= (cadar channels) time) (car channels))
    (else (find-free-channel (cdr channels) time))))

; Обновить канал (установить время занятости)
(define (update-channels channels ch-id new-time)
  (map (lambda (ch)
         (if (= (car ch) ch-id)
             (list ch-id new-time)
             ch))
       channels))

; Основной процесс обслуживания
(define (simulate requests channels)
  (define (process req-list queue time chs)
    (cond
      ; Конец симуляции
      ((and (null? req-list) (null? queue))
       (display "\n=== Обслуживание завершено ===\n"))
      
      ; Новая заявка в момент времени
      ((and (not (null? req-list)) (= (cadar req-list) time))
       (let ((req (car req-list)))
         (display "[t=") (display time) (display "] ")
         (display "Заявка #") (display (car req))
         (display " (длительность: ") (display (caddr req)) (display " ед.)\n")
         (process (cdr req-list)
                  (append queue (list req))
                  time
                  chs)))
      
      ; Занять канал заявкой из очереди
      ((and (not (null? queue)) (find-free-channel chs time))
       (let* ((req (car queue))
              (ch (find-free-channel chs time))
              (end-time (+ time (caddr req))))
         (display "[t=") (display time) (display "] ")
         (display "Канал #") (display (car ch))
         (display " обрабатывает заявку #") (display (car req))
         (display " (до t=") (display end-time) (display ")\n")
         (process req-list
                  (cdr queue)
                  time
                  (update-channels chs (car ch) end-time))))
      
      ; Увеличить время
      (else (process req-list queue (+ time 1) chs))))
  
  (display "\n╔═══════════════════════════════════════╗\n")
  (display "║     СИСТЕМА МАССОВОГО ОБСЛУЖИВАНИЯ   ║\n")
  (display "╚═══════════════════════════════════════╝\n\n")
  (display "Каналов: ") (display (length channels))
  (display " | Заявок: ") (display (length requests))
  (display "\n\n--- Начало работы ---\n\n")
  
  (process requests '() 0 channels))

; Главная функция
(define (main)
  (display "Введите количество заявок: ")
  (let ((count (read)))
    (if (and (number? count) (integer? count) (> count 0))
        (begin
          (display "Введите количество каналов: ")
          (let ((channels (read)))
            (if (and (number? channels) (integer? channels) (> channels 0))
                (simulate (generate-requests count) (create-channels channels))
                (display "Ошибка: введите натуральное число\n"))))
        (display "Ошибка: введите натуральное число\n"))))

(main)