;;; SPDX-FileCopyrightText: 2026 Peter McGoron
;;; SPDX-License-Identifier: MIT

(define-library (srfi 285 moment)
  (import (scheme base) (scheme case-lambda) (srfi 285 date))
  (export make-moment moment?
          moment-date moment-second-of-day moment-nanosecond
          moment=? moment<? moment<=?
          moment>? moment>=?
          write-tai64n-bytevector read-tai64n-bytevector
          write-tai64n-string read-tai64n-string
          moment->tai64n-bytevector tai64n-bytevector->moment
          moment->tai64n-string tai64n-string->moment)
  (include "moment.scm"))