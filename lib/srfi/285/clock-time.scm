;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-FileCopyrightText: 2024-2026 Arvydas Silanskas
;;; SPDX-License-Identifier: MIT

(define-record-type <clock-time>
  (make-clock-time* hour minute second nanosecond)
  clock-time?
  (hour clock-time-hour)
  (minute clock-time-minute)
  (second clock-time-second)
  (nanosecond clock-time-nanosecond))

(define make-clock-time
  (case-lambda
    ((hour minute second)
     (make-clock-time hour minute second 0))
    ((hour minute second nanosecond)
     (unless (and (exact-integer? hour)
                  (<= 0 hour 23)
                  (exact-integer? minute)
                  (<= 0 minute 59)
                  (exact-integer? second)
                  (<= 0 second) (< second 61)
                  (rational? nanosecond)
                  (exact? nanosecond)
                  (<= 0 nanosecond)
                  (< nanosecond #e1e9))
       (error "make-clock-time called with invalid parameters" hour minute second nanosecond))
     (make-clock-time* hour minute second nanosecond))))

(define (clock-time-values clock-time)
  (unless (clock-time? clock-time)
    (error "clock-time-hms called with invalid parameters" clock-time))
  (values (clock-time-hour clock-time)
          (clock-time-minute clock-time)
          (clock-time-second clock-time)
          (clock-time-nanosecond clock-time)))

