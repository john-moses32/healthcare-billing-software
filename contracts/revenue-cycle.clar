;; Healthcare Revenue Cycle Management
;; Handles charge capture, claim generation, payment posting, and reporting

(define-map charges
  { charge-id: uint }
  {
    provider: principal,
    patient-id: (string-ascii 50),
    service-code: (string-ascii 20),
    amount: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map claims
  { claim-id: uint }
  {
    charge-id: uint,
    provider: principal,
    payer: (string-ascii 50),
    claim-amount: uint,
    status: (string-ascii 20),
    submitted-at: uint
  }
)

(define-map payments
  { payment-id: uint }
  {
    claim-id: uint,
    amount-paid: uint,
    payment-date: uint,
    adjustment: uint
  }
)

(define-map provider-stats
  { provider: principal }
  {
    total-charges: uint,
    total-claims: uint,
    total-collected: uint,
    pending-amount: uint
  }
)

(define-data-var charge-nonce uint u0)
(define-data-var claim-nonce uint u0)
(define-data-var payment-nonce uint u0)

(define-constant err-not-authorized (err u100))
(define-constant err-charge-not-found (err u101))
(define-constant err-claim-not-found (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-already-claimed (err u104))

(define-public (capture-charge (patient-id (string-ascii 50)) (service-code (string-ascii 20)) (amount uint))
  (let
    (
      (new-charge-id (+ (var-get charge-nonce) u1))
      (stats (default-to 
        { total-charges: u0, total-claims: u0, total-collected: u0, pending-amount: u0 }
        (map-get? provider-stats { provider: tx-sender })))
    )
    (map-set charges
      { charge-id: new-charge-id }
      {
        provider: tx-sender,
        patient-id: patient-id,
        service-code: service-code,
        amount: amount,
        status: "captured",
        created-at: stacks-block-height
      }
    )
    (map-set provider-stats
      { provider: tx-sender }
      (merge stats { 
        total-charges: (+ (get total-charges stats) u1),
        pending-amount: (+ (get pending-amount stats) amount)
      })
    )
    (var-set charge-nonce new-charge-id)
    (ok new-charge-id)
  )
)

(define-public (generate-claim (charge-id uint) (payer (string-ascii 50)))
  (let
    (
      (charge (unwrap! (map-get? charges { charge-id: charge-id }) err-charge-not-found))
      (new-claim-id (+ (var-get claim-nonce) u1))
      (stats (unwrap! (map-get? provider-stats { provider: tx-sender }) err-not-authorized))
    )
    (asserts! (is-eq tx-sender (get provider charge)) err-not-authorized)
    (asserts! (is-eq (get status charge) "captured") err-already-claimed)
    
    (map-set charges
      { charge-id: charge-id }
      (merge charge { status: "claimed" })
    )
    (map-set claims
      { claim-id: new-claim-id }
      {
        charge-id: charge-id,
        provider: tx-sender,
        payer: payer,
        claim-amount: (get amount charge),
        status: "submitted",
        submitted-at: stacks-block-height
      }
    )
    (map-set provider-stats
      { provider: tx-sender }
      (merge stats { total-claims: (+ (get total-claims stats) u1) })
    )
    (var-set claim-nonce new-claim-id)
    (ok new-claim-id)
  )
)

(define-public (post-payment (claim-id uint) (amount-paid uint) (adjustment uint))
  (let
    (
      (claim (unwrap! (map-get? claims { claim-id: claim-id }) err-claim-not-found))
      (new-payment-id (+ (var-get payment-nonce) u1))
      (stats (unwrap! (map-get? provider-stats { provider: (get provider claim) }) err-not-authorized))
    )
    (asserts! (is-eq tx-sender (get provider claim)) err-not-authorized)
    (asserts! (is-eq (get status claim) "submitted") err-invalid-status)
    
    (map-set claims
      { claim-id: claim-id }
      (merge claim { status: "paid" })
    )
    (map-set payments
      { payment-id: new-payment-id }
      {
        claim-id: claim-id,
        amount-paid: amount-paid,
        payment-date: stacks-block-height,
        adjustment: adjustment
      }
    )
    (map-set provider-stats
      { provider: (get provider claim) }
      (merge stats {
        total-collected: (+ (get total-collected stats) amount-paid),
        pending-amount: (- (get pending-amount stats) (get claim-amount claim))
      })
    )
    (var-set payment-nonce new-payment-id)
    (ok new-payment-id)
  )
)

(define-read-only (get-charge (charge-id uint))
  (map-get? charges { charge-id: charge-id })
)

(define-read-only (get-claim (claim-id uint))
  (map-get? claims { claim-id: claim-id })
)

(define-read-only (get-payment (payment-id uint))
  (map-get? payments { payment-id: payment-id })
)

(define-read-only (get-provider-stats (provider principal))
  (map-get? provider-stats { provider: provider })
)

(define-read-only (get-counters)
  (ok {
    charges: (var-get charge-nonce),
    claims: (var-get claim-nonce),
    payments: (var-get payment-nonce)
  })
)

