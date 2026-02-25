;; ========================
;; CONSTANTS
;; ========================

(define-constant ERR-DIV-BY-ZERO     (err u100))
(define-constant ERR-OVERFLOW        (err u101))
(define-constant ERR-INVALID-INPUT   (err u102))
(define-constant ERR-NEGATIVE-RESULT (err u103))

(define-constant MAX-UINT            u340282366920938463463374607431768211455)
(define-constant BASIS-POINTS-DENOM  u10000)
(define-constant PERCENT-DENOM       u100)

;; ========================
;; BASIC SAFE ARITHMETIC
;; ========================

;; Safe addition with overflow guard
(define-read-only (safe-add (a uint) (b uint))
  (let ((result (+ a b)))
    (asserts! (>= result a) ERR-OVERFLOW)
    (ok result)
  )
)

;; Safe subtraction - returns error if b > a
(define-read-only (safe-sub (a uint) (b uint))
  (begin
    (asserts! (>= a b) ERR-NEGATIVE-RESULT)
    (ok (- a b))
  )
)

;; Safe multiplication with overflow guard
(define-read-only (safe-mul (a uint) (b uint))
  (if (is-eq a u0)
    (ok u0)
    (let ((result (* a b)))
      (asserts! (is-eq (/ result a) b) ERR-OVERFLOW)
      (ok result)
    )
  )
)

;; Safe division with zero guard
(define-read-only (safe-div (a uint) (b uint))
  (begin
    (asserts! (not (is-eq b u0)) ERR-DIV-BY-ZERO)
    (ok (/ a b))
  )
)

;; Safe modulo with zero guard
(define-read-only (safe-mod (a uint) (b uint))
  (begin
    (asserts! (not (is-eq b u0)) ERR-DIV-BY-ZERO)
    (ok (mod a b))
  )
)

;; ========================
;; COMPARISON & CLAMPING
;; ========================

(define-read-only (min-of (a uint) (b uint))
  (if (<= a b) a b)
)

(define-read-only (max-of (a uint) (b uint))
  (if (>= a b) a b)
)

;; Clamp value between lo and hi inclusive
(define-read-only (clamp (val uint) (lo uint) (hi uint))
  (begin
    (asserts! (<= lo hi) ERR-INVALID-INPUT)
    (ok (min-of (max-of val lo) hi))
  )
)

;; Absolute difference between two uints
(define-read-only (abs-diff (a uint) (b uint))
  (if (>= a b) (- a b) (- b a))
)

;; ========================
;; EXPONENTIATION & ROOTS
;; ========================

;; Integer exponentiation: base^exp (iterative, max exp of 20)
(define-read-only (pow-uint (base uint) (exp uint))
  (begin
    (asserts! (<= exp u20) ERR-INVALID-INPUT)
    (ok (get acc (fold mul-step
      (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10
            u11 u12 u13 u14 u15 u16 u17 u18 u19 u20)
      { acc: u1, base: base, remaining: exp }
    )))
  )
)

(define-private (mul-step
    (i uint)
    (state { acc: uint, base: uint, remaining: uint })
  )
  (if (is-eq (get remaining state) u0)
    state
    {
      acc:       (* (get acc state) (get base state)),
      base:      (get base state),
      remaining: (- (get remaining state) u1)
    }
  )
)

;; Integer square root via Babylonian method (5 iterations)
(define-read-only (sqrt-uint (n uint))
  (if (is-eq n u0)
    (ok u0)
    (let (
      (initial (/ n u2))
      (r0 (/ (+ initial (/ n (max-of initial u1))) u2))
      (r1 (/ (+ r0 (/ n (max-of r0 u1))) u2))
      (r2 (/ (+ r1 (/ n (max-of r1 u1))) u2))
      (r3 (/ (+ r2 (/ n (max-of r2 u1))) u2))
      (r4 (/ (+ r3 (/ n (max-of r3 u1))) u2))
    )
      (ok (min-of r4 (/ n (max-of r4 u1))))
    )
  )
)

;; ========================
;; PERCENTAGE & BASIS POINTS
;; ========================

;; Calculate percentage: (amount * pct) / 100
(define-read-only (percent-of (amount uint) (pct uint))
  (begin
    (asserts! (<= pct PERCENT-DENOM) ERR-INVALID-INPUT)
    (ok (/ (* amount pct) PERCENT-DENOM))
  )
)

;; Calculate basis points: (amount * bps) / 10000
(define-read-only (basis-points-of (amount uint) (bps uint))
  (begin
    (asserts! (<= bps BASIS-POINTS-DENOM) ERR-INVALID-INPUT)
    (ok (/ (* amount bps) BASIS-POINTS-DENOM))
  )
)

;; Proportional share: (part * total) / whole
(define-read-only (proportion (part uint) (whole uint) (total uint))
  (begin
    (asserts! (not (is-eq whole u0)) ERR-DIV-BY-ZERO)
    (ok (/ (* part total) whole))
  )
)

;; ========================
;; NUMBER THEORY
;; ========================

;; Greatest Common Divisor (Euclidean algorithm, 10 iterations)
(define-read-only (gcd (a uint) (b uint))
  (begin
    (asserts! (and (> a u0) (> b u0)) ERR-INVALID-INPUT)
    (ok (get a (fold gcd-step
      (list u0 u1 u2 u3 u4 u5 u6 u7 u8 u9)
      { a: a, b: b }
    )))
  )
)

(define-private (gcd-step (i uint) (state { a: uint, b: uint }))
  (if (is-eq (get b state) u0)
    state
    { a: (get b state), b: (mod (get a state) (get b state)) }
  )
)

;; Least Common Multiple: (a * b) / gcd(a, b)
(define-read-only (lcm (a uint) (b uint))
  (begin
    (asserts! (and (> a u0) (> b u0)) ERR-DIV-BY-ZERO)
    (let ((g (unwrap! (gcd a b) ERR-INVALID-INPUT)))
      (ok (/ (* a b) g))
    )
  )
)

;; ========================
;; STATISTICAL HELPERS
;; ========================

;; Average of two values
(define-read-only (average (a uint) (b uint))
  (ok (/ (+ a b) u2))
)

;; Weighted average: (a * wa + b * wb) / (wa + wb)
(define-read-only (weighted-average
    (a uint) (wa uint)
    (b uint) (wb uint)
  )
  (let ((total-weight (+ wa wb)))
    (asserts! (> total-weight u0) ERR-INVALID-INPUT)
    (ok (/ (+ (* a wa) (* b wb)) total-weight))
  )
)

;; ========================
;; PREDICATES
;; ========================

(define-read-only (is-even (n uint))
  (is-eq (mod n u2) u0)
)

(define-read-only (is-odd (n uint))
  (not (is-even n))
)

(define-read-only (is-divisible-by (n uint) (d uint))
  (begin
    (asserts! (> d u0) ERR-DIV-BY-ZERO)
    (ok (is-eq (mod n d) u0))
  )
)

(define-read-only (is-zero (n uint))
  (is-eq n u0)
)

(define-read-only (is-within-range (n uint) (lo uint) (hi uint))
  (and (>= n lo) (<= n hi))
)

;; ========================
;; UTILITY
;; ========================

;; Scale up: multiply by 10^decimals (max 18)
(define-read-only (scale-up (amount uint) (decimals uint))
  (begin
    (asserts! (<= decimals u18) ERR-INVALID-INPUT)
    (let ((factor (get acc (fold mul-step
      (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10
            u11 u12 u13 u14 u15 u16 u17 u18)
      { acc: u1, base: u10, remaining: decimals }
    ))))
      (ok (* amount factor))
    )
  )
)

;; Scale down: divide by 10^decimals (max 18)
(define-read-only (scale-down (amount uint) (decimals uint))
  (begin
    (asserts! (<= decimals u18) ERR-INVALID-INPUT)
    (let ((factor (get acc (fold mul-step
      (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10
            u11 u12 u13 u14 u15 u16 u17 u18)
      { acc: u1, base: u10, remaining: decimals }
    ))))
      (begin
        (asserts! (> factor u0) ERR-DIV-BY-ZERO)
        (ok (/ amount factor))
      )
    )
  )
)