;; The first three lines of this file were inserted by DrRacket. They record metadata
;; about the language level of this file in a form that our tools can easily process.
#reader(lib "htdp-intermediate-lambda-reader.ss" "lang")((modname key_generator) (read-case-sensitive #t) (teachpacks ()) (htdp-settings #(#t constructor repeating-decimal #f #t none #f () #f)))
(require math/number-theory)

(define (string->num s)
  (if (zero? (string-length s)) 0
      (+ (char->integer (string-ref s 0)) (* 197 (string->num (substring s 1))))
      )
  )

;; big prime generator: https://bigprimes.org
(define p 646547096179305009443980642763)
(define q 975236048969455609453332969937)
(define n (* p q))
(define phi (* (- p 1) (- q 1)))
(define keyA (list (string->num "I love CS 145") n))
(define keyB (list (modular-inverse (first keyA) phi) n))