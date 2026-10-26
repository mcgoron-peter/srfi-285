;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT

(define-record-type <moment>
  (make-moment* date second)
  moment?
  (date moment-date)
  (second moment-second-of-day))

(define (make-moment date second)
  (unless (and (date? date)
               (real? second)
               (exact? second)
               (<= 0 second)
               (< second 86400))
    (error "make-moment called with invalid parameters" date second))
  (make-moment* date second))

(define (make-transitive binary-predicate)
  (lambda (x y . rest)
    (let loop ((x x) (y y) (rest rest))
      (and (binary-predicate x y)
           (or (null? rest)
               (loop y (car rest) (cdr rest)))))))

(define (%moment=? m1 m2)
  (unless (and (moment? m1) (moment? m2))
    (error "moment=? called with invalid parameters" m1 m2))
  (and (date=? (moment-date m1) (moment-date m2))
       (= (moment-second-of-day m1) (moment-second-of-day m2))))
(define moment=? (make-transitive %moment=?))

(define (%moment<? m1 m2)
  (unless (and (moment? m1) (moment? m2))
    (error "moment<? called with invalid parameters" m1 m2))
  (or (date<? (moment-date m1) (moment-date m2))
      (and (date=? (moment-date m1) (moment-date m2))
           (< (moment-second-of-day m1) (moment-second-of-day m2)))))
(define moment<? (make-transitive %moment<?))

(define (%moment<=? m1 m2)
  (unless (and (moment? m1) (moment? m2))
    (error "moment<=? called with invalid parameters" m1 m2))
  (or (date<? (moment-date m1) (moment-date m2))
      (and (date=? (moment-date m1) (moment-date m2))
           (<= (moment-second-of-day m1) (moment-second-of-day m2)))))
(define moment<=? (make-transitive %moment<=?))

(define (%moment>? m1 m2)
  (unless (and (moment? m1) (moment? m2))
    (error "moment>? called with invalid parameters" m1 m2))
  (or (date>? (moment-date m1) (moment-date m2))
      (and (date=? (moment-date m1) (moment-date m2))
           (> (moment-second-of-day m1) (moment-second-of-day m2)))))
(define moment>? (make-transitive %moment>?))

(define (%moment>=? m1 m2)
  (unless (and (moment? m1) (moment? m2))
    (error "moment>=? called with invalid parameters" m1 m2))
  (or (date>? (moment-date m1) (moment-date m2))
      (and (date=? (moment-date m1) (moment-date m2))
           (>= (moment-second-of-day m1) (moment-second-of-day m2)))))
(define moment>=? (make-transitive %moment>=?))

(define write-tai64n-bytevector
  (case-lambda
    ((moment) (write-tai64n-bytevector moment (current-output-port)))
    ((moment port)
     (let* ((days-since-epoch (- (date->rata-die (moment-date moment))
                                 (date->rata-die (make-date 1970 1 1))))
            (second (moment-second-of-day moment))
            (frac (- second (truncate second)))
            (second (truncate second)))
       (do ((scratch (make-bytevector 8))
            (tai64 (+ (expt 2 62)
                      (* days-since-epoch 86400)
                      second)
                   (floor-quotient tai64 256))
            (i 7 (- i 1)))
           ((negative? i) (write-bytevector scratch port))
         (bytevector-u8-set! scratch
                             i
                             (floor-remainder tai64 256)))
       (do ((scratch (make-bytevector 4))
            (frac (round (* frac #e1e9))
                  (floor-quotient frac 256))
            (i 3 (- i 1)))
           ((negative? i) (write-bytevector scratch port))
         (bytevector-u8-set! scratch
                             i
                             (floor-remainder frac 256)))))))

(define (moment->tai64n-bytevector moment)
  (call-with-port (open-output-bytevector)
    (lambda (port)
      (write-tai64n-bytevector moment port)
      (get-output-bytevector port))))

(define read-tai64n-bytevector
  (case-lambda
    (() (read-tai64n-bytevector (current-input-port)))
    ((port)
     (let* ((seconds
             (do ((i 0 (+ i 1))
                  (seconds 0 (+ (read-u8 port) (* seconds 256))))
                 ((= i 8) seconds)))
            (nanoseconds
             (do ((i 0 (+ i 1))
                  (j 0 (+ (read-u8 port) (* j 256))))
                 ((= i 4) j)))
            (adjusted (- seconds (expt 2 62))))
       (let*-values (((days whole-seconds)
                      (floor/ adjusted 86400)))
         (make-moment
          (rata-die->date
           (+ days (date->rata-die (make-date 1970 1 1))))
          (+ whole-seconds (/ nanoseconds #e1e9))))))))

(define (tai64n-bytevector->moment bv)
  (unless (and (bytevector? bv)
               (>= (bytevector-length bv) 12))
    (error "Invalid bytevector" bv))
  (call-with-port (open-input-bytevector bv)
    read-tai64n-bytevector))

(define (half->hex n)
  (case n
    ((0) #\0)
    ((1) #\1)
    ((2) #\2)
    ((3) #\3)
    ((4) #\4)
    ((5) #\5)
    ((6) #\6)
    ((7) #\7)
    ((8) #\8)
    ((9) #\9)
    ((#xA) #\a)
    ((#xB) #\b)
    ((#xC) #\c)
    ((#xD) #\d)
    ((#xE) #\e)
    ((#xF) #\f)))

(define write-tai64n-string
  (case-lambda
    ((moment) (write-tai64n-string moment (current-output-port)))
    ((moment port)
     (let ((bv (moment->tai64n-bytevector moment)))
       (do ((i 0 (+ i 1)))
           ((= i (bytevector-length bv)))
         (let-values (((hi lo) (floor/ (bytevector-u8-ref bv i) 16)))
           (write-char (half->hex hi) port)
           (write-char (half->hex lo) port)))))))

(define (moment->tai64n-string moment)
  (call-with-port (open-output-string)
    (lambda (port)
      (write-tai64n-string moment port)
      (get-output-string port))))

(define (hex->half n)
  (case n
    ((#\0) 0)
    ((#\1) 1)
    ((#\2) 2)
    ((#\3) 3)
    ((#\4) 4)
    ((#\5) 5)
    ((#\6) 6)
    ((#\7) 7)
    ((#\8) 8)
    ((#\9) 9)
    ((#\a #\A) #xa)
    ((#\b #\B) #xb)
    ((#\c #\C) #xc)
    ((#\d #\D) #xd)
    ((#\e #\E) #xe)
    ((#\f #\F) #xf)
    (else (error "not a hex char" n))))

(define read-tai64n-string
  (case-lambda
    (() (read-tai64n-string (current-input-port)))
    ((port)
     (let* ((seconds
             (do ((i 0 (+ i 1))
                  (seconds 0 (+ (* seconds 16)
                                (hex->half (read-char port)))))
                 ((= i 16) seconds)))
            (nanoseconds
             (do ((i 0 (+ i 1))
                  (ns 0 (+ (* ns 16)
                           (hex->half (read-char port)))))
                 ((= i 8) ns))))
       (let-values (((days whole-seconds)
                     (floor/ (- seconds (expt 2 62)) 86400)))
         (make-moment
          (rata-die->date
           (+ days (date->rata-die (make-date 1970 1 1))))
          (+ whole-seconds (/ nanoseconds #e1e9))))))))

(define (tai64n-string->moment str)
  (unless (and (string? str)
               (>= (string-length str) (+ 16 8)))
    (error "Invalid string" str))
  (call-with-port (open-input-string str)
    read-tai64n-string))
