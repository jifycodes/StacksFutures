;; BTC-USD Perpetuals Funding Rate Engine
;; Periodic funding rate computation and settlement between longs and shorts

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-FUNDING-TOO-SOON (err u300))
(define-constant ERR-NO-OPEN-INTEREST (err u301))
(define-constant ERR-INVALID-RATE (err u302))

;; Configuration
(define-data-var contract-owner principal tx-sender)
(define-data-var funding-interval uint u48) ;; blocks (~8 hours)
(define-data-var last-funding-time uint u0)
(define-data-var max-funding-rate uint u100000) ;; 10% with 6 decimals
(define-data-var funding-rate-coefficient uint u125) ;; 0.0125%

;; Market state
(define-data-var mark-price uint u45000000000)
(define-data-var index-price uint u45000000000)
(define-data-var total-long-size uint u0)
(define-data-var total-short-size uint u0)
(define-data-var current-funding-rate int 0)

;; Funding history
(define-map funding-history
    uint
    {
        rate: int,
        timestamp: uint,
        long-oi: uint,
        short-oi: uint
    }
)

;; User funding debt tracking
(define-map user-funding-debt
    principal
    {
        pending-payment: int,
        last-settlement: uint
    }
)

;; Read-only functions

(define-read-only (get-funding-rate)
    (var-get current-funding-rate)
)

(define-read-only (get-time-until-funding)
    (let ((elapsed (- stacks-block-height (var-get last-funding-time))))
        (if (>= elapsed (var-get funding-interval))
            u0
            (- (var-get funding-interval) elapsed)
        )
    )
)

(define-read-only (get-open-interest)
    {
        long: (var-get total-long-size),
        short: (var-get total-short-size)
    }
)

(define-read-only (get-user-funding-debt (user principal))
    (default-to 
        { pending-payment: 0, last-settlement: u0 }
        (map-get? user-funding-debt user)
    )
)

(define-read-only (get-funding-history (epoch uint))
    (map-get? funding-history epoch)
)

(define-read-only (calculate-funding-payment (position-size uint) (is-long bool))
    (let ((rate (var-get current-funding-rate)))
        (if is-long
            (- (to-int (/ (* position-size (to-uint (if (< rate 0) (- rate) rate))) u1000000)))
            (to-int (/ (* position-size (to-uint (if (< rate 0) (- rate) rate))) u1000000))
        )
    )
)

;; Private functions

(define-private (cap-funding-rate (rate int))
    (let ((max-rate (to-int (var-get max-funding-rate))))
        (if (> rate max-rate)
            max-rate
            (if (< rate (- max-rate))
                (- max-rate)
                rate
            )
        )
    )
)

;; Public functions

(define-public (compute-funding-rate)
    (let (
        (elapsed (- stacks-block-height (var-get last-funding-time)))
        (mark (var-get mark-price))
        (index (var-get index-price))
        (long-oi (var-get total-long-size))
        (short-oi (var-get total-short-size))
    )
        (asserts! (>= elapsed (var-get funding-interval)) ERR-FUNDING-TOO-SOON)
        (asserts! (or (> long-oi u0) (> short-oi u0)) ERR-NO-OPEN-INTEREST)
        
        (let (
            (price-diff (if (> mark index) 
                (to-int (- mark index))
                (- (to-int (- index mark)))
            ))
            (premium-rate (/ (* price-diff (to-int u1000000)) (to-int index)))
            (oi-imbalance (if (> long-oi short-oi)
                (to-int (/ (* (- long-oi short-oi) u1000000) (+ long-oi short-oi)))
                (- (to-int (/ (* (- short-oi long-oi) u1000000) (+ long-oi short-oi))))
            ))
            (raw-rate (+ premium-rate (/ (* oi-imbalance (to-int (var-get funding-rate-coefficient))) 1000)))
            (final-rate (cap-funding-rate raw-rate))
        )
            (var-set current-funding-rate final-rate)
            (var-set last-funding-time stacks-block-height)
            
            (map-set funding-history stacks-block-height {
                rate: final-rate,
                timestamp: stacks-block-height,
                long-oi: long-oi,
                short-oi: short-oi
            })
            
            (ok final-rate)
        )
    )
)

(define-public (settle-user-funding (user principal) (position-size uint) (is-long bool))
    (let (
        (rate (var-get current-funding-rate))
        (payment (if is-long
            (/ (* (to-int position-size) rate) 1000000)
            (- (/ (* (to-int position-size) rate) 1000000))
        ))
        (current-debt (get-user-funding-debt user))
    )
        (map-set user-funding-debt user {
            pending-payment: (+ (get pending-payment current-debt) payment),
            last-settlement: stacks-block-height
        })
        
        (ok payment)
    )
)

(define-public (update-open-interest (long-delta int) (short-delta int))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        
        (let (
            (new-long (if (>= long-delta 0)
                (+ (var-get total-long-size) (to-uint long-delta))
                (- (var-get total-long-size) (to-uint (- long-delta)))
            ))
            (new-short (if (>= short-delta 0)
                (+ (var-get total-short-size) (to-uint short-delta))
                (- (var-get total-short-size) (to-uint (- short-delta)))
            ))
        )
            (var-set total-long-size new-long)
            (var-set total-short-size new-short)
            (ok { long: new-long, short: new-short })
        )
    )
)

(define-public (update-prices (new-mark-price uint) (new-index-price uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (var-set mark-price new-mark-price)
        (var-set index-price new-index-price)
        (ok { mark: new-mark-price, index: new-index-price })
    )
)

(define-public (set-funding-interval (blocks uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (> blocks u0) ERR-INVALID-RATE)
        (var-set funding-interval blocks)
        (ok blocks)
    )
)

(define-public (set-funding-coefficient (coefficient uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (var-set funding-rate-coefficient coefficient)
        (ok coefficient)
    )
)