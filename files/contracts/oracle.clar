;; BTC-USD Perpetuals Oracle Integration
;; Signed oracle feeds for real-time price updates with freshness validation

(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STALE-PRICE (err u200))
(define-constant ERR-INVALID-ORACLE (err u201))
(define-constant ERR-NO-VALID-PRICE (err u202))

;; Configuration
(define-data-var contract-owner principal tx-sender)
(define-data-var max-price-age uint u10)
(define-data-var fallback-price uint u45000000000)

;; Oracle nodes registry
(define-map oracle-nodes principal { is-active: bool, added-at: uint })

;; Latest price feed
(define-map price-feeds
    principal
    {
        btc-price: uint,
        timestamp: uint,
        is-fresh: bool
    }
)

;; Read-only functions

(define-read-only (get-oracle-node (oracle principal))
    (map-get? oracle-nodes oracle)
)

(define-read-only (is-oracle-active (oracle principal))
    (match (map-get? oracle-nodes oracle)
        node-info (get is-active node-info)
        false
    )
)

(define-read-only (get-price-feed (oracle principal))
    (map-get? price-feeds oracle)
)

(define-read-only (is-price-fresh (oracle principal))
    (match (map-get? price-feeds oracle)
        feed (get is-fresh feed)
        false
    )
)

(define-read-only (get-current-price (oracle principal))
    (match (map-get? price-feeds oracle)
        feed 
        (if (get is-fresh feed)
            (ok (get btc-price feed))
            ERR-STALE-PRICE
        )
        ERR-NO-VALID-PRICE
    )
)

(define-read-only (validate-price-freshness (timestamp uint))
    (let ((age (- stacks-block-height timestamp)))
        (< age (var-get max-price-age))
    )
)

;; Public functions

(define-public (register-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (map-set oracle-nodes oracle {
            is-active: true,
            added-at: stacks-block-height
        })
        (ok oracle)
    )
)

(define-public (deactivate-oracle (oracle principal))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (match (map-get? oracle-nodes oracle)
            node-info
            (begin
                (map-set oracle-nodes oracle (merge node-info { is-active: false }))
                (ok oracle)
            )
            ERR-INVALID-ORACLE
        )
    )
)

(define-public (submit-price (btc-price uint) (timestamp uint))
    (let (
        (submitter tx-sender)
        (is-fresh (validate-price-freshness timestamp))
    )
        (asserts! (is-oracle-active submitter) ERR-INVALID-ORACLE)
        
        (map-set price-feeds submitter {
            btc-price: btc-price,
            timestamp: timestamp,
            is-fresh: is-fresh
        })
        
        (ok { price: btc-price, fresh: is-fresh })
    )
)

(define-public (set-max-price-age (age uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (asserts! (> age u0) ERR-NOT-AUTHORIZED)
        (var-set max-price-age age)
        (ok age)
    )
)

(define-public (set-fallback-price (price uint))
    (begin
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
        (var-set fallback-price price)
        (ok price)
    )
)