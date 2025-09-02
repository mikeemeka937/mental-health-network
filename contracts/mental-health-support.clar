;; Mental Health Support Network Smart Contract
;; A comprehensive therapy and counseling platform with provider matching,
;; session scheduling, insurance processing, and outcome tracking

;; Error constants
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-INSUFFICIENT-BALANCE (err u402))
(define-constant ERR-SESSION-CONFLICT (err u409))
(define-constant ERR-INSURANCE-DENIED (err u403))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var platform-fee-rate uint u250) ;; 2.5% (250/10000)
(define-data-var next-provider-id uint u1)
(define-data-var next-patient-id uint u1)
(define-data-var next-session-id uint u1)
(define-data-var next-claim-id uint u1)

;; Data maps
(define-map providers
  uint
  {
    principal: principal,
    name: (string-ascii 100),
    specialization: (string-ascii 50),
    license-number: (string-ascii 50),
    hourly-rate: uint,
    availability-score: uint,
    total-sessions: uint,
    active: bool,
    verified: bool
  }
)

(define-map patients
  uint
  {
    principal: principal,
    encrypted-profile: (string-ascii 200),
    insurance-id: (optional (string-ascii 50)),
    preferred-providers: (list 10 uint),
    total-sessions: uint,
    active: bool
  }
)

(define-map sessions
  uint
  {
    provider-id: uint,
    patient-id: uint,
    scheduled-time: uint,
    duration: uint,
    session-fee: uint,
    status: (string-ascii 20), ;; "scheduled", "completed", "cancelled"
    encrypted-notes: (optional (string-ascii 500)),
    outcome-score: (optional uint), ;; 1-10 scale
    created-at: uint
  }
)

(define-map insurance-claims
  uint
  {
    session-id: uint,
    patient-id: uint,
    provider-id: uint,
    claim-amount: uint,
    status: (string-ascii 20), ;; "pending", "approved", "denied"
    processed-at: (optional uint),
    coverage-percentage: uint
  }
)

(define-map provider-balances principal uint)
(define-map escrow-balances uint uint) ;; session-id -> amount

;; Provider management functions
(define-public (register-provider 
                (name (string-ascii 100))
                (specialization (string-ascii 50))
                (license-number (string-ascii 50))
                (hourly-rate uint))
  (let ((provider-id (var-get next-provider-id)))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len specialization) u0) ERR-INVALID-INPUT)
    (asserts! (> (len license-number) u0) ERR-INVALID-INPUT)
    (asserts! (> hourly-rate u0) ERR-INVALID-INPUT)
    
    (map-set providers provider-id {
      principal: tx-sender,
      name: name,
      specialization: specialization,
      license-number: license-number,
      hourly-rate: hourly-rate,
      availability-score: u100,
      total-sessions: u0,
      active: true,
      verified: false
    })
    
    (var-set next-provider-id (+ provider-id u1))
    (ok provider-id)
  )
)

(define-public (verify-provider (provider-id uint))
  (let ((provider-data (unwrap! (map-get? providers provider-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    (map-set providers provider-id
      (merge provider-data { verified: true })
    )
    (ok true)
  )
)

;; Patient management functions
(define-public (register-patient 
                (encrypted-profile (string-ascii 200))
                (insurance-id (optional (string-ascii 50))))
  (let ((patient-id (var-get next-patient-id)))
    (asserts! (> (len encrypted-profile) u0) ERR-INVALID-INPUT)
    
    (map-set patients patient-id {
      principal: tx-sender,
      encrypted-profile: encrypted-profile,
      insurance-id: insurance-id,
      preferred-providers: (list),
      total-sessions: u0,
      active: true
    })
    
    (var-set next-patient-id (+ patient-id u1))
    (ok patient-id)
  )
)

(define-public (update-preferred-providers 
                (patient-id uint)
                (provider-ids (list 10 uint)))
  (let ((patient-data (unwrap! (map-get? patients patient-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get principal patient-data)) ERR-NOT-AUTHORIZED)
    
    (map-set patients patient-id
      (merge patient-data { preferred-providers: provider-ids })
    )
    (ok true)
  )
)

;; Session scheduling functions
(define-public (schedule-session 
                (provider-id uint)
                (patient-id uint)
                (scheduled-time uint)
                (duration uint))
  (let (
    (session-id (var-get next-session-id))
    (provider-data (unwrap! (map-get? providers provider-id) ERR-NOT-FOUND))
    (patient-data (unwrap! (map-get? patients patient-id) ERR-NOT-FOUND))
    (session-fee (* (get hourly-rate provider-data) duration))
  )
    (asserts! (is-eq tx-sender (get principal patient-data)) ERR-NOT-AUTHORIZED)
    (asserts! (get active provider-data) ERR-INVALID-INPUT)
    (asserts! (get verified provider-data) ERR-INVALID-INPUT)
    (asserts! (> scheduled-time stacks-block-height) ERR-INVALID-INPUT)
    (asserts! (and (>= duration u1) (<= duration u8)) ERR-INVALID-INPUT)
    
    ;; Transfer payment to escrow
    (try! (stx-transfer? session-fee tx-sender (as-contract tx-sender)))
    
    (map-set sessions session-id {
      provider-id: provider-id,
      patient-id: patient-id,
      scheduled-time: scheduled-time,
      duration: duration,
      session-fee: session-fee,
      status: "scheduled",
      encrypted-notes: none,
      outcome-score: none,
      created-at: stacks-block-height
    })
    
    (map-set escrow-balances session-id session-fee)
    (var-set next-session-id (+ session-id u1))
    (ok session-id)
  )
)

(define-public (complete-session 
                (session-id uint)
                (encrypted-notes (string-ascii 500))
                (outcome-score uint))
  (let (
    (session-data (unwrap! (map-get? sessions session-id) ERR-NOT-FOUND))
    (provider-data (unwrap! (map-get? providers (get provider-id session-data)) ERR-NOT-FOUND))
    (escrow-amount (unwrap! (map-get? escrow-balances session-id) ERR-NOT-FOUND))
    (platform-fee (/ (* escrow-amount (var-get platform-fee-rate)) u10000))
    (provider-payment (- escrow-amount platform-fee))
  )
    (asserts! (is-eq tx-sender (get principal provider-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session-data) "scheduled") ERR-INVALID-INPUT)
    (asserts! (and (>= outcome-score u1) (<= outcome-score u10)) ERR-INVALID-INPUT)
    (asserts! (<= stacks-block-height (get scheduled-time session-data)) ERR-INVALID-INPUT)
    
    ;; Update session
    (map-set sessions session-id
      (merge session-data {
        status: "completed",
        encrypted-notes: (some encrypted-notes),
        outcome-score: (some outcome-score)
      })
    )
    
    ;; Update provider stats
    (map-set providers (get provider-id session-data)
      (merge provider-data {
        total-sessions: (+ (get total-sessions provider-data) u1)
      })
    )
    
    ;; Transfer payment from escrow to provider
    (try! (as-contract (stx-transfer? provider-payment tx-sender (get principal provider-data))))
    
    ;; Update provider balance tracking
    (map-set provider-balances 
      (get principal provider-data)
      (+ (default-to u0 (map-get? provider-balances (get principal provider-data))) provider-payment)
    )
    
    ;; Remove from escrow
    (map-delete escrow-balances session-id)
    (ok true)
  )
)

;; Insurance processing functions
(define-public (submit-insurance-claim 
                (session-id uint)
                (coverage-percentage uint))
  (let (
    (session-data (unwrap! (map-get? sessions session-id) ERR-NOT-FOUND))
    (patient-data (unwrap! (map-get? patients (get patient-id session-data)) ERR-NOT-FOUND))
    (claim-id (var-get next-claim-id))
    (claim-amount (/ (* (get session-fee session-data) coverage-percentage) u100))
  )
    (asserts! (is-eq tx-sender (get principal patient-data)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status session-data) "completed") ERR-INVALID-INPUT)
    (asserts! (is-some (get insurance-id patient-data)) ERR-INVALID-INPUT)
    (asserts! (and (> coverage-percentage u0) (<= coverage-percentage u100)) ERR-INVALID-INPUT)
    
    (map-set insurance-claims claim-id {
      session-id: session-id,
      patient-id: (get patient-id session-data),
      provider-id: (get provider-id session-data),
      claim-amount: claim-amount,
      status: "pending",
      processed-at: none,
      coverage-percentage: coverage-percentage
    })
    
    (var-set next-claim-id (+ claim-id u1))
    (ok claim-id)
  )
)

(define-public (process-insurance-claim 
                (claim-id uint)
                (approved bool))
  (let ((claim-data (unwrap! (map-get? insurance-claims claim-id) ERR-NOT-FOUND)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status claim-data) "pending") ERR-INVALID-INPUT)
    
    (if approved
      (begin
        ;; Approve claim and transfer reimbursement
        (map-set insurance-claims claim-id
          (merge claim-data {
            status: "approved",
            processed-at: (some stacks-block-height)
          })
        )
        (let ((patient-data (unwrap! (map-get? patients (get patient-id claim-data)) ERR-NOT-FOUND)))
          (try! (stx-transfer? (get claim-amount claim-data) tx-sender (get principal patient-data)))
        )
        (ok true)
      )
      (begin
        ;; Deny claim
        (map-set insurance-claims claim-id
          (merge claim-data {
            status: "denied",
            processed-at: (some stacks-block-height)
          })
        )
        (ok false)
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-provider (provider-id uint))
  (map-get? providers provider-id)
)

(define-read-only (get-patient (patient-id uint))
  (map-get? patients patient-id)
)

(define-read-only (get-session (session-id uint))
  (map-get? sessions session-id)
)

(define-read-only (get-insurance-claim (claim-id uint))
  (map-get? insurance-claims claim-id)
)

(define-read-only (get-provider-balance (provider principal))
  (default-to u0 (map-get? provider-balances provider))
)

(define-read-only (get-platform-stats)
  {
    total-providers: (- (var-get next-provider-id) u1),
    total-patients: (- (var-get next-patient-id) u1),
    total-sessions: (- (var-get next-session-id) u1),
    total-claims: (- (var-get next-claim-id) u1),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

;; Admin functions
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-rate u1000) ERR-INVALID-INPUT) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

(define-public (transfer-ownership (new-owner principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set contract-owner new-owner)
    (ok true)
  )
)

