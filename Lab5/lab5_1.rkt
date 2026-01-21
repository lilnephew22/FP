#lang scheme
;Марчук Андрій

;; ============================================
;; CONSTANTS & MESSAGES
;; ============================================

(define MSG-INPUT-NUMERATOR "Enter numerator (not 0): ")
(define MSG-INPUT-DENOMINATOR "Enter denominator (not 0): ")
(define MSG-INVALID-INPUT "Error! Enter a valid number.\n")
(define MSG-ZERO-INVALID "Numerator and denominator cannot be 0!\n")
(define MSG-RANGE-INVALID "Range boundaries cannot be 0!\n")
(define MSG-MIN-LESS-THAN-MAX "Min must be less than max!\n")
(define MSG-COUNT-INVALID "Count must be >= 1!\n")
(define MSG-INVALID-CHOICE "Invalid choice! Try again.\n")
(define MSG-RATIONAL-NUM "Rational number ")
(define MSG-YOUR-LIST "Your list of rational numbers: ")
(define MSG-MIN "Minimum fraction: ")
(define MSG-MAX "Maximum fraction: ")
(define MSG-RANGE "Range: ")
(define MSG-COMMON-DENOM "List with common denominator ")
(define MSG-NO-DUPLICATES "No duplicate fractions.\n")
(define MSG-DUPLICATES-COUNT "Number of duplicates: ")
(define MSG-CHOICE-RANDOM "1 - Generate randomly\n")
(define MSG-CHOICE-MANUAL "2 - Enter manually\n")
(define MSG-YOUR-CHOICE "Your choice: ")
(define MSG-INPUT-COUNT "Enter count (>=1): ")
(define MSG-INPUT-MIN "Enter min range value (not 0): ")
(define MSG-INPUT-MAX "Enter max range value (not 0): ")

;; ============================================
;; RATIONAL NUMBER - CORE OPERATIONS
;; ============================================

; Creates a rational number from numerator and denominator.
; Keeps denominator positive by normalizing sign.
; numerator: the numerator value
; denominator: the denominator (auto-adjusted to positive)
; returns: rational pair (num . den)
(define (make-rat numerator denominator)
  (let ((num (if (< denominator 0) (- numerator) numerator))
        (den (if (< denominator 0) (- denominator) denominator)))
    (cons num den)))

; Extracts the numerator from a rational number.
; rat: a rational number
; returns: the numerator value
(define (numerator rat) (car rat))

; Extracts the denominator from a rational number.
; rat: a rational number
; returns: the denominator value
(define (denominator rat) (cdr rat))

; Checks equality of two rationals using cross-multiplication.
; a/b == c/d if a*d == b*c
; a: first rational
; b: second rational
; returns: true if fractions are equal
(define (equal-rat? a b)
  (= (* (numerator a) (denominator b))
     (* (numerator b) (denominator a))))

; Generic comparator for two rational numbers.
; Uses cross-multiplication to compare: (a*d) pred (b*c)
; pred: comparison function (<, >, =, etc.)
; a: first rational number
; b: second rational number
; returns: result of predicate on cross-multiplied values
(define (compare-rat pred a b)
  (pred (* (numerator a) (denominator b))
        (* (numerator b) (denominator a))))

; Subtracts two rational numbers: a/b - c/d = (a*d - c*b) / (b*d)
; a: first fraction (minuend)
; b: second fraction (subtrahend)
; returns: difference as a rational number
(define (subtract-rat a b)
  (make-rat (- (* (numerator a) (denominator b))
               (* (numerator b) (denominator a)))
            (* (denominator a) (denominator b))))

;; ============================================
;; UTILITY MATH FUNCTIONS
;; ============================================

; Greatest Common Divisor using Euclidean algorithm.
; a: first number
; b: second number
; returns: gcd(a, b) where b must be >= 0
(define (gcd a b)
  (if (zero? b) 
      a 
      (gcd b (- a (* b (floor (/ a b)))))))

; Wrapper for GCD that handles negative numbers.
; a: first number
; b: second number
; returns: gcd(|a|, |b|)
(define (my-gcd a b)
  (gcd (if (< a 0) (- a) a) (if (< b 0) (- b) b)))

; Least Common Multiple: lcm(a,b) = |a*b| / gcd(a,b)
; a: first number
; b: second number
; returns: lcm(a, b)
(define (lcm a b)
  (/ (* (if (< a 0) (- a) a) (if (< b 0) (- b) b)) (my-gcd a b)))

; Generates random integer in range [min, max] inclusive, skipping 0.
; min-val: minimum value
; max-val: maximum value
; returns: random integer in range (never 0)
(define (random-in-range min-val max-val)
  (let ((rand (+ min-val (random (+ (- max-val min-val) 1)))))
    (if (zero? rand) (random-in-range min-val max-val) rand)))

;; ============================================
;; INPUT VALIDATION & READING
;; ============================================

; Reads a number from user input with validation.
; Recursively re-prompts if input is invalid.
; prompt: message to display
; returns: valid number from user
(define (read-number prompt)
  (display prompt)
  (let ((input (read)))
    (if (number? input)
        input
        (begin
          (display MSG-INVALID-INPUT)
          (read-number prompt)))))

; Reads and validates element count (must be >= 1).
; returns: positive integer count
(define (read-valid-count)
  (let ((n (read-number MSG-INPUT-COUNT)))
    (if (< n 1)
        (begin (display MSG-COUNT-INVALID) (read-valid-count))
        n)))

; Reads and validates input method choice: 1=random, 2=manual.
; returns: 1 or 2
(define (read-valid-choice)
  (display MSG-CHOICE-RANDOM)
  (display MSG-CHOICE-MANUAL)
  (let ((choice (read-number MSG-YOUR-CHOICE)))
    (if (or (= choice 1) (= choice 2))
        choice
        (begin (display MSG-INVALID-CHOICE) (read-valid-choice)))))

; Reads and validates min/max range with constraints:
; both values must be non-zero and min must be less than max
; returns: pair (min . max)
(define (read-valid-range)
  (let ((min-val (read-number MSG-INPUT-MIN))
        (max-val (read-number MSG-INPUT-MAX)))
    (cond
      ((or (zero? min-val) (zero? max-val))
       (display MSG-RANGE-INVALID) (read-valid-range))
      ((>= min-val max-val)
       (display MSG-MIN-LESS-THAN-MAX) (read-valid-range))
      (else (cons min-val max-val)))))

;; ============================================
;; RATIONAL NUMBER INPUT
;; ============================================

; Prompts user to input a single rational number.
; Validates that numerator and denominator are non-zero.
; returns: valid rational number with positive denominator
(define (input-rat)
  (let ((num (read-number MSG-INPUT-NUMERATOR))
        (den (read-number MSG-INPUT-DENOMINATOR)))
    (if (or (zero? num) (zero? den))
        (begin (display MSG-ZERO-INVALID) (input-rat))
        (make-rat num (if (< den 0) (- den) den)))))

; Generates list of rationals by prompting user for each one.
; count: how many fractions to input
; current: display counter (usually starts at 1)
; returns: list of user-entered rationals
(define (generate-rats-manual count current)
  (if (zero? count)
      '()
      (begin
        (display MSG-RATIONAL-NUM)
        (display current)
        (display ":\n")
        (cons (input-rat)
              (generate-rats-manual (- count 1) (+ current 1))))))

; Generates list of random rationals within specified range.
; count: number of fractions to generate
; range: pair (min . max) for random values
; returns: list of random rationals
(define (generate-rats-random count range)
  (if (zero? count)
      '()
      (let ((min (car range))
            (max (cdr range)))
        (cons (make-rat (random-in-range min max)
                        (random-in-range min max))
              (generate-rats-random (- count 1) range)))))

;; ============================================
;; LIST OPERATIONS
;; ============================================

; Finds minimum or maximum in rational list using comparator.
; Time: O(n). Space: O(n) due to recursion.
; lst: non-empty list of rationals
; comparator: < for min, > for max
; returns: extremum element
(define (find-extremum lst comparator)
  (if (null? lst)
      #f
      (if (null? (cdr lst))
          (car lst)
          (let ((rest-extremum (find-extremum (cdr lst) comparator)))
            (if (compare-rat comparator (car lst) rest-extremum)
                (car lst)
                rest-extremum)))))

; Computes LCM of all denominators in list.
; lst: list of rationals
; returns: common denominator for all fractions
(define (find-lcm-denominators lst)
  (if (null? (cdr lst))
      (denominator (car lst))
      (lcm (denominator (car lst))
           (find-lcm-denominators (cdr lst)))))

; Converts one rational to new denominator (if divisible).
; rat: rational to convert
; new-den: target denominator
; returns: equivalent rational with new-den
(define (convert-rat-to-denominator rat new-den)
  (make-rat (* (numerator rat) (/ new-den (denominator rat)))
            new-den))

; Converts all fractions in list to common denominator.
; lst: list of rationals
; common-den: target denominator for all
; returns: list of equivalent fractions
(define (convert-list-to-common-denom lst common-den)
  (if (null? lst)
      '()
      (cons (convert-rat-to-denominator (car lst) common-den)
            (convert-list-to-common-denom (cdr lst) common-den))))

; Checks if rational exists in list.
; rat: fraction to search for
; lst: list to search in
; returns: true if found
(define (member-rat? rat lst)
  (cond
    ((null? lst) #f)
    ((equal-rat? rat (car lst)) #t)
    (else (member-rat? rat (cdr lst)))))

; Counts occurrences of rational in list.
; rat: fraction to count
; lst: list to search in
; returns: number of matches
(define (count-occurrences rat lst)
  (if (null? lst)
      0
      (+ (if (equal-rat? rat (car lst)) 1 0)
         (count-occurrences rat (cdr lst)))))

; Extracts unique rationals from list.
; Removes duplicate fractions, preserves order.
; lst: possibly has duplicates
; returns: list of unique fractions
(define (find-unique-rats lst)
  (if (null? lst)
      '()
      (if (member-rat? (car lst) (cdr lst))
          (find-unique-rats (cdr lst))
          (cons (car lst) (find-unique-rats (cdr lst))))))

; Counts total duplicate items in list.
; Example: [1/2, 1/2, 1/3, 1/3, 1/3] -> 2 duplicates
; lst: list of rationals
; returns: count - unique count (extra items)
(define (count-duplicates-helper unique-lst original-lst)
  (if (null? unique-lst)
      0
      (+ (- (count-occurrences (car unique-lst) original-lst) 1)
         (count-duplicates-helper (cdr unique-lst) original-lst))))

(define (count-duplicates lst)
  (count-duplicates-helper (find-unique-rats lst) lst))

;; ============================================
;; OUTPUT & FORMATTING
;; ============================================

; Prints a single rational in format: numerator/denominator
; rat: rational to display
(define (print-rat rat)
  (display (numerator rat))
  (display "/")
  (display (denominator rat)))

; Prints all rationals in list, space-separated, with newline.
; lst: list of rationals
(define (print-rat-list lst)
  (if (null? lst)
      (newline)
      (begin
        (print-rat (car lst))
        (display " ")
        (print-rat-list (cdr lst)))))

; Prints complete analysis report of rational list.
; Outputs: original list, min, max, range, common denominator form, duplicate count.
; lst: list to analyze
(define (print-solution lst)
  (if (null? lst)
      (display "List is empty!\n")
      (let ((min-rat (find-extremum lst <))
            (max-rat (find-extremum lst >)))
        (if (or (not min-rat) (not max-rat))
            (display "Cannot process empty list!\n")
            (let ((range-rat (subtract-rat max-rat min-rat))
                  (common-den (find-lcm-denominators lst))
                  (duplicates (count-duplicates lst)))
              
              (display MSG-YOUR-LIST)
              (print-rat-list lst)
              
              (display MSG-MIN) (print-rat min-rat) (newline)
              (display MSG-MAX) (print-rat max-rat) (newline)
              (display MSG-RANGE) (print-rat range-rat) (newline)
              (newline)
              
              (display MSG-COMMON-DENOM)
              (display common-den)
              (display ": ")
              (print-rat-list (convert-list-to-common-denom lst common-den))
              
              (if (zero? duplicates)
                  (display MSG-NO-DUPLICATES)
                  (begin
                    (display MSG-DUPLICATES-COUNT)
                    (display duplicates)
                    (newline))))))))

;; ============================================
;; MAIN PROGRAM FLOW
;; ============================================

; Main orchestrator. Handles flow: input -> generation -> processing.
; count: number of fractions
; choice: 1=random generation, 2=manual input
(define (process-input count choice)
  (let ((rats (if (= choice 1)
                  (generate-rats-random count (read-valid-range))
                  (generate-rats-manual count 1))))
    (print-solution rats)))

; Entry point. Starts user interaction and program flow.
(define (main)
  (let ((count (read-valid-count))
        (choice (read-valid-choice)))
    (process-input count choice)))

(main)