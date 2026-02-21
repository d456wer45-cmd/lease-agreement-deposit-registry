;; title: lease_agreement_deposit_registry
;; version: 1.0.0
;; summary: Smart contract for Lease Agreement Deposit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-DEPOSIT-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-deposits uint u0)

(define-map deposits
  { lease-id: (string-ascii 64) }
  {
    tenant: principal,
    amount: uint,
    created-at: uint,
    status: (string-ascii 20),
    landlord: principal
  }
)

(define-map tenant-leases
  { tenant: principal }
  { lease-ids: (list 50 (string-ascii 64)) }
)

(define-map dispute-records
  { lease-id: (string-ascii 64) }
  {
    reason: (string-ascii 256),
    filed-by: principal,
    filed-at: uint,
    resolved: bool
  }
)

(define-read-only (get-deposit (lease-id (string-ascii 64)))
  (map-get? deposits { lease-id: lease-id })
)

(define-read-only (get-deposit-status (lease-id (string-ascii 64)))
  (match (map-get? deposits { lease-id: lease-id })
    deposit (ok (get status deposit))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-total-deposits-amount)
  (ok (var-get total-deposits))
)

(define-public (register-deposit (lease-id (string-ascii 64)) (amount uint) (landlord principal))
  (let ((caller tx-sender))
    (if (is-eq amount u0)
      (err ERR-INVALID-AMOUNT)
      (if (is-some (map-get? deposits { lease-id: lease-id }))
        (err ERR-DEPOSIT-EXISTS)
        (begin
          (map-set deposits
            { lease-id: lease-id }
            {
              tenant: caller,
              amount: amount,
              created-at: burn-block-height,
              status: "active",
              landlord: landlord
            }
          )
          (var-set total-deposits (+ (var-get total-deposits) amount))
          (ok true)
        )
      )
    )
  )
)

(define-public (release-deposit (lease-id (string-ascii 64)))
  (match (map-get? deposits { lease-id: lease-id })
    deposit
    (if (is-eq tx-sender (get landlord deposit))
      (begin
        (map-set deposits
          { lease-id: lease-id }
          (merge deposit { status: "released" })
        )
        (var-set total-deposits (- (var-get total-deposits) (get amount deposit)))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (dispute-deposit (lease-id (string-ascii 64)) (reason (string-ascii 256)))
  (match (map-get? deposits { lease-id: lease-id })
    deposit
    (if (or (is-eq tx-sender (get tenant deposit)) (is-eq tx-sender (get landlord deposit)))
      (begin
        (map-set dispute-records
          { lease-id: lease-id }
          {
            reason: reason,
            filed-by: tx-sender,
            filed-at: burn-block-height,
            resolved: false
          }
        )
        (map-set deposits
          { lease-id: lease-id }
          (merge deposit { status: "disputed" })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (resolve-dispute (lease-id (string-ascii 64)) (refund-tenant bool))
  (if (is-eq tx-sender (var-get contract-owner))
    (match (map-get? deposits { lease-id: lease-id })
      deposit
      (begin
        (map-set deposits
          { lease-id: lease-id }
          (merge deposit { status: (if refund-tenant "refunded" "forfeited") })
        )
        (if refund-tenant
          (var-set total-deposits (- (var-get total-deposits) (get amount deposit)))
          true
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
    (err ERR-UNAUTHORIZED)
  )
)
