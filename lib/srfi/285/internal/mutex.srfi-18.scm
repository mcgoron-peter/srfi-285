;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-FileCopyrightText: 2000 Marc Feeley
;;; SPDX-License-Identifier: MIT

(define reader-mutex (make-mutex "tzdb read"))
(define writer-mutex (make-mutex "tzdb write"))
(mutex-specific-set! reader-mutex 0)

;;; From Marc Feeley (SRFI 18)
(define (mutex-lock-recursively! mutex)
  (if (eq? (mutex-state mutex) (current-thread))
      (let ((n (mutex-specific mutex)))
        (mutex-specific-set! mutex (+ n 1)))
      (begin
        (mutex-lock! mutex)
        (mutex-specific-set! mutex 0))))

(define (mutex-unlock-recursively! mutex)
  (let ((n (mutex-specific mutex)))
    (if (= n 0)
        (mutex-unlock! mutex)
        (mutex-specific-set! mutex (- n 1)))))
;;; End

;;; NOTE: This implementation invokes continuations in the before thunk
;;; of a procedure. This is well-defined in SRFI 18. In particular:
;;;
;;; >  During the call to each required dynamic-wind before and after
;;; > thunk, the dynamic environment and the dynamic-wind stack in
;;; > effect when the corresponding dynamic-wind was executed are
;;; > reinstated.
;;;
;;; Hence, the exception handler that catches this `error` object is the
;;; exception handler in place when `reading-tzdb` was installed.

(define (reading-tzdb thunk)
  ;; Acquire a reader mutex for reading the TZDB.
  ;; Reader mutex is recursive.
  (let ((already-entered? #f))
    (dynamic-wind
      (lambda ()
        (when already-entered?
          (error "Already exited reading tzdb"))
        (set! already-entered? #t)
        (mutex-lock! reader-mutex)
        (let ((n (mutex-specific reader-mutex)))
          (mutex-specific-set! reader-mutex (+ n 1))
          (when (= n 0)
            (mutex-lock-recursively! writer-mutex))
          (mutex-unlock! reader-mutex)))
      thunk
      (lambda ()
        (mutex-lock! reader-mutex)
        (let ((n (mutex-specific reader-mutex)))
          (mutex-specific-set! reader-mutex (- n 1))
          (when (= n 1)
            (mutex-unlock-recursively! writer-mutex))
          (mutex-unlock! reader-mutex))))))

(define (writing-tzdb thunk)
  ;; Acquire a writer mutex for reading the TZDB.
  ;; Can be called within a locked reader section, and can be called
  ;; recursively.
  (let ((already-entered? #f))
    (dynamic-wind
     (lambda ()
       (when already-entered?
         (error "Already exited writing tzdb"))
       (set! already-entered? #t)
       (mutex-lock-recursively! writer-mutex))
     thunk
     (lambda ()
       (mutex-unlock-recursively! writer-mutex)))))

(define (maybe-writing-tzdb thunk)
  ;; Like write-tzdb, except that it does nothing when the current thread
  ;; has a read lock.
  (unless (eq? (mutex-state reader-mutex) (current-thread))
    (writing-tzdb thunk)))
