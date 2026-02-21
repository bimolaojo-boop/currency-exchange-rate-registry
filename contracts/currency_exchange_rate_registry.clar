;; title: currency_exchange_rate_registry
;; version: 1.0.0
;; summary: Smart contract for Currency Exchange Rate Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-RATE u400)
(define-constant ERR-PAIR-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-pairs uint u0)
(define-data-var last-update uint burn-block-height)

(define-map exchange-rates
  { from-currency: (string-ascii 3), to-currency: (string-ascii 3) }
  { rate: uint, decimals: uint, updated-at: uint, updated-by: principal }
)

(define-map currency-metadata
  { currency-code: (string-ascii 3) }
  { name: (string-ascii 50), active: bool, created-at: uint }
)

(define-map rate-history
  { pair-id: uint, block-height: uint }
  { rate: uint, decimals: uint, recorded-by: principal }
)

(define-read-only (get-exchange-rate (from (string-ascii 3)) (to (string-ascii 3)))
  (map-get? exchange-rates { from-currency: from, to-currency: to })
)

(define-read-only (get-currency-info (currency-code (string-ascii 3)))
  (map-get? currency-metadata { currency-code: currency-code })
)

(define-read-only (get-total-pairs)
  (ok (var-get total-pairs))
)

(define-public (register-currency (code (string-ascii 3)) (name (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set currency-metadata
      { currency-code: code }
      { name: name, active: true, created-at: burn-block-height }
    )
    (ok true)
  )
)

(define-public (set-exchange-rate (from (string-ascii 3)) (to (string-ascii 3)) (rate uint) (decimals uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (> rate u0) (err ERR-INVALID-RATE))
    (asserts! (<= decimals u18) (err ERR-INVALID-RATE))
    (let
      ((existing (map-get? exchange-rates { from-currency: from, to-currency: to })))
      (if (is-none existing)
        (var-set total-pairs (+ (var-get total-pairs) u1))
        (map-set rate-history
          { pair-id: (var-get total-pairs), block-height: burn-block-height }
          { rate: (get rate (unwrap! existing (err ERR-NOT-FOUND))), decimals: (get decimals (unwrap! existing (err ERR-NOT-FOUND))), recorded-by: tx-sender }
        )
      )
    )
    (map-set exchange-rates
      { from-currency: from, to-currency: to }
      { rate: rate, decimals: decimals, updated-at: burn-block-height, updated-by: tx-sender }
    )
    (var-set last-update burn-block-height)
    (ok true)
  )
)

(define-public (deactivate-currency (code (string-ascii 3)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (let
      ((metadata (map-get? currency-metadata { currency-code: code })))
      (match metadata
        meta
        (begin
          (map-set currency-metadata
            { currency-code: code }
            { name: (get name meta), active: false, created-at: (get created-at meta) }
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (update-multiple-rates (pairs (list 5 { from: (string-ascii 3), to: (string-ascii 3), rate: uint, decimals: uint })))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (fold check-and-set-rate pairs (ok true))
  )
)

(define-private (check-and-set-rate (pair { from: (string-ascii 3), to: (string-ascii 3), rate: uint, decimals: uint }) (result (response bool uint)))
  (match result
    ok-val
    (if (and (> (get rate pair) u0) (<= (get decimals pair) u18))
      (begin
        (map-set exchange-rates
          { from-currency: (get from pair), to-currency: (get to pair) }
          { rate: (get rate pair), decimals: (get decimals pair), updated-at: burn-block-height, updated-by: tx-sender }
        )
        (ok true)
      )
      (err ERR-INVALID-RATE)
    )
    error-val (err error-val)
  )
)
