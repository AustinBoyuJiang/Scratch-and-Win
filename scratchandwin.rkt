#lang racket
(require racket/string)
(require math/number-theory)
(provide drawcard scratch)


(define (string->num-helper lst)
  (if (empty? lst) 0
      (+ (char->integer (first lst)) (* 197 (string->num-helper (rest lst))))
      )
  )


;; string->num: Str -> Num
(define (string->num s)
  (string->num-helper (string->list s))
  )


(define (num->string-helper n)
  (if (zero? n) empty
      (cons (integer->char (modulo n 197)) (num->string-helper (quotient n 197)))
      )
  )


;; num->string: Num -> Str
(define (num->string n)
  (list->string (num->string-helper n))
  )


;; encrypt: Str (listof Num) -> Str
(define (encrypt s keyA)
  (num->string (modular-expt (string->num s) (first keyA) (second keyA))))


(define keyA (list 181986213869846384557370993203
                   630536035550580025963541185879060451445837185478289015615931))


;; (drawcard n) produces a new "scratch and win" lottery card which contains a
;;            random secret number between 1 and n.
;; drawcard: Nat -> card
(define (drawcard n)
  (encrypt (string-append
            (number->string (random 100)) " "
            (number->string (add1 (random n))) " "
            (number->string n) " "
            "AJ"
            ) keyA)
  )


;; decrypt Str (listof Num) -> Str
(define (decrypt s keyB)
  (num->string (modular-expt (string->num s) (first keyB) (second keyB))))


(define keyB (list 82306638658616567896615227153823750408102629618416104673563
                   630536035550580025963541185879060451445837185478289015615931))


;; (scratch card) consumes a card that was produced by (drawcard n) for some n.
;;                Produces (list secret n) where secret is the secret number and
;;                n is the value such that (drawcard n) produced card.
;;                Produces 'fraud if card was not produced by drawcard.
;; scratch: Any -> (listof Nat) or 'fraud
(define (scratch card)
  (if (not (string? card)) 'fraud
      (local
        [(define lst (string-split (decrypt card keyB)))]
        (cond
          [(not (equal? (length lst) 4)) 'fraud]
          [(not (equal? (fourth lst) "AJ")) 'fraud]
          [else (list (string->number (second lst)) (string->number (third lst)))]
          )
        )
      )
  )
