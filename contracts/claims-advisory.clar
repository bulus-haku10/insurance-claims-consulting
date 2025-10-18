;; Insurance Claims Advisory Smart Contract
;; Claims advisory platform with strategy development, negotiation support,
;; documentation management, and settlement guidance

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_CLAIM (err u101))
(define-constant ERR_CLAIM_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_SETTLED (err u103))
(define-constant ERR_INVALID_STATUS (err u104))

(define-data-var claim-counter uint u0)
(define-data-var total-advisory-fees uint u0)

(define-map claims-registry
  { claim-id: uint }
  {
    claimant: principal,
    advisor: (optional principal),
    claim-type: (string-ascii 50),
    claim-amount: uint,
    settlement-offer: uint,
    advisory-fee: uint,
    status: (string-ascii 20),
    filing-date: uint,
    settlement-date: (optional uint),
    documentation-hash: (string-ascii 64)
  }
)

(define-map advisor-profiles
  { advisor: principal }
  {
    specialization: (string-ascii 100),
    success-rate: uint,
    total-cases: uint,
    total-settlements: uint,
    reputation-score: uint
  }
)

(define-map negotiation-strategies
  { claim-id: uint }
  {
    strategy-type: (string-ascii 50),
    recommended-actions: (string-ascii 200),
    timeline: uint,
    expected-outcome: uint
  }
)

(define-public (register-advisor (specialization (string-ascii 100)))
  (begin
    (map-set advisor-profiles
      { advisor: tx-sender }
      {
        specialization: specialization,
        success-rate: u0,
        total-cases: u0,
        total-settlements: u0,
        reputation-score: u50
      }
    )
    (ok true)
  )
)

(define-public (file-claim (claim-type (string-ascii 50)) (claim-amount uint) (documentation-hash (string-ascii 64)))
  (let ((claim-id (+ (var-get claim-counter) u1)))
    (asserts! (> claim-amount u0) ERR_INVALID_CLAIM)
    (asserts! (> (len claim-type) u0) ERR_INVALID_CLAIM)
    
    (map-set claims-registry
      { claim-id: claim-id }
      {
        claimant: tx-sender,
        advisor: none,
        claim-type: claim-type,
        claim-amount: claim-amount,
        settlement-offer: u0,
        advisory-fee: u0,
        status: "filed",
        filing-date: stacks-block-height,
        settlement-date: none,
        documentation-hash: documentation-hash
      }
    )
    
    (var-set claim-counter claim-id)
    (ok claim-id)
  )
)

(define-public (assign-advisor (claim-id uint))
  (let ((claim (unwrap! (map-get? claims-registry { claim-id: claim-id })
                        ERR_CLAIM_NOT_FOUND)))
    (asserts! (is-eq (get status claim) "filed") ERR_INVALID_STATUS)
    (asserts! (is-some (map-get? advisor-profiles { advisor: tx-sender })) ERR_UNAUTHORIZED)
    
    (map-set claims-registry
      { claim-id: claim-id }
      (merge claim {
        advisor: (some tx-sender),
        status: "under-review",
        advisory-fee: (/ (get claim-amount claim) u20)
      })
    )
    
    (ok true)
  )
)

(define-public (develop-strategy (claim-id uint) (strategy-type (string-ascii 50)) 
                                (recommended-actions (string-ascii 200)) (timeline uint) (expected-outcome uint))
  (let ((claim (unwrap! (map-get? claims-registry { claim-id: claim-id })
                        ERR_CLAIM_NOT_FOUND)))
    (asserts! (is-eq (some tx-sender) (get advisor claim)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status claim) "under-review") ERR_INVALID_STATUS)
    
    (map-set negotiation-strategies
      { claim-id: claim-id }
      {
        strategy-type: strategy-type,
        recommended-actions: recommended-actions,
        timeline: timeline,
        expected-outcome: expected-outcome
      }
    )
    
    (map-set claims-registry
      { claim-id: claim-id }
      (merge claim { status: "strategy-developed" })
    )
    
    (ok true)
  )
)

(define-public (negotiate-settlement (claim-id uint) (settlement-offer uint))
  (let ((claim (unwrap! (map-get? claims-registry { claim-id: claim-id })
                        ERR_CLAIM_NOT_FOUND)))
    (asserts! (is-eq (some tx-sender) (get advisor claim)) ERR_UNAUTHORIZED)
    (asserts! (or (is-eq (get status claim) "strategy-developed")
                 (is-eq (get status claim) "negotiating")) ERR_INVALID_STATUS)
    (asserts! (> settlement-offer u0) ERR_INVALID_CLAIM)
    
    (map-set claims-registry
      { claim-id: claim-id }
      (merge claim {
        settlement-offer: settlement-offer,
        status: "negotiating"
      })
    )
    
    (ok settlement-offer)
  )
)

(define-public (finalize-settlement (claim-id uint))
  (let ((claim (unwrap! (map-get? claims-registry { claim-id: claim-id })
                        ERR_CLAIM_NOT_FOUND))
        (advisor (unwrap! (get advisor claim) ERR_UNAUTHORIZED)))
    (asserts! (is-eq tx-sender (get claimant claim)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status claim) "negotiating") ERR_INVALID_STATUS)
    (asserts! (> (get settlement-offer claim) u0) ERR_INVALID_CLAIM)
    
    (map-set claims-registry
      { claim-id: claim-id }
      (merge claim {
        status: "settled",
        settlement-date: (some stacks-block-height)
      })
    )
    
    (let ((advisor-profile (unwrap! (map-get? advisor-profiles { advisor: advisor })
                                   ERR_UNAUTHORIZED)))
      (map-set advisor-profiles
        { advisor: advisor }
        (merge advisor-profile {
          total-cases: (+ (get total-cases advisor-profile) u1),
          total-settlements: (+ (get total-settlements advisor-profile) 
                               (get settlement-offer claim)),
          success-rate: (/ (* (+ (get total-cases advisor-profile) u1) u100) 
                          (+ (get total-cases advisor-profile) u1))
        })
      )
    )
    
    (var-set total-advisory-fees (+ (var-get total-advisory-fees) (get advisory-fee claim)))
    (ok (get settlement-offer claim))
  )
)

(define-read-only (get-claim-details (claim-id uint))
  (map-get? claims-registry { claim-id: claim-id })
)

(define-read-only (get-advisor-profile (advisor principal))
  (map-get? advisor-profiles { advisor: advisor })
)

(define-read-only (get-negotiation-strategy (claim-id uint))
  (map-get? negotiation-strategies { claim-id: claim-id })
)

(define-read-only (get-total-claims)
  (var-get claim-counter)
)

(define-read-only (get-total-advisory-fees)
  (var-get total-advisory-fees)
)
