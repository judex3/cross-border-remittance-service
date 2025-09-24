;; Cross-Border Remittance Processing Contract
;; Process international transfers, handle compliance checks, and manage currency conversions

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_INSUFFICIENT_BALANCE (err u103))
(define-constant ERR_COMPLIANCE_FAILED (err u104))
(define-constant ERR_INVALID_CURRENCY (err u105))
(define-constant ERR_TRANSFER_LIMIT_EXCEEDED (err u106))
(define-constant ERR_RECIPIENT_BLOCKED (err u107))
(define-constant ERR_INVALID_COUNTRY (err u108))

;; Transfer Status Constants
(define-constant STATUS_PENDING u1)
(define-constant STATUS_PROCESSING u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)
(define-constant STATUS_FAILED u5)

;; Compliance Status
(define-constant COMPLIANCE_PENDING u1)
(define-constant COMPLIANCE_APPROVED u2)
(define-constant COMPLIANCE_REJECTED u3)
(define-constant COMPLIANCE_FLAGGED u4)

;; Data Variables
(define-data-var next-transfer-id uint u1)
(define-data-var next-user-id uint u1)
(define-data-var admin principal CONTRACT_OWNER)
(define-data-var platform-fee uint u150) ;; 1.5% fee
(define-data-var daily-transfer-limit uint u50000) ;; $50,000 daily limit
(define-data-var total-volume uint u0)
(define-data-var total-transfers uint u0)

;; Data Maps
(define-map remittance-transfers
  { transfer-id: uint }
  {
    sender: principal,
    recipient-info: (string-ascii 200),
    sender-country: (string-ascii 50),
    recipient-country: (string-ascii 50),
    source-currency: (string-ascii 10),
    target-currency: (string-ascii 10),
    source-amount: uint,
    target-amount: uint,
    exchange-rate: uint,
    fee-amount: uint,
    status: uint,
    compliance-status: uint,
    created-at: uint,
    completed-at: (optional uint),
    transaction-reference: (string-ascii 50),
    purpose-code: (string-ascii 20)
  }
)

(define-map user-profiles
  { user: principal }
  {
    full-name: (string-ascii 100),
    country: (string-ascii 50),
    verification-status: bool,
    kyc-level: uint,
    total-sent: uint,
    total-received: uint,
    transfer-count: uint,
    daily-sent-amount: uint,
    last-transfer-date: uint,
    risk-score: uint,
    is-blocked: bool
  }
)

(define-map currency-rates
  { from-currency: (string-ascii 10), to-currency: (string-ascii 10) }
  {
    rate: uint,
    spread: uint,
    last-updated: uint,
    is-active: bool
  }
)

(define-map compliance-checks
  { check-id: uint }
  {
    transfer-id: uint,
    check-type: (string-ascii 50),
    status: uint,
    risk-level: uint,
    automated: bool,
    reviewer: (optional principal),
    notes: (string-ascii 300),
    checked-at: uint
  }
)

(define-map country-corridors
  { from-country: (string-ascii 50), to-country: (string-ascii 50) }
  {
    is-active: bool,
    daily-limit: uint,
    fee-rate: uint,
    processing-time: uint,
    compliance-level: uint
  }
)

(define-map transfer-statistics
  { period: uint }
  {
    total-volume: uint,
    transfer-count: uint,
    average-amount: uint,
    top-corridor: (string-ascii 100),
    compliance-rate: uint
  }
)

;; Private Functions
(define-private (calculate-transfer-fee (amount uint) (corridor-fee uint))
  (let (
    (base-fee (/ (* amount (var-get platform-fee)) u10000))
    (corridor-adjustment (/ (* amount corridor-fee) u10000))
  )
    (+ base-fee corridor-adjustment)
  )
)

(define-private (validate-daily-limit (user principal) (amount uint))
  (let (
    (user-profile (default-to 
      { full-name: "", country: "", verification-status: false, kyc-level: u0, total-sent: u0, total-received: u0, transfer-count: u0, daily-sent-amount: u0, last-transfer-date: u0, risk-score: u0, is-blocked: false }
      (map-get? user-profiles { user: user })
    ))
    (today block-height)
    (daily-amount (if (is-eq (get last-transfer-date user-profile) today) 
                    (get daily-sent-amount user-profile) 
                    u0))
  )
    (<= (+ daily-amount amount) (var-get daily-transfer-limit))
  )
)

(define-private (calculate-exchange-amount (source-amount uint) (exchange-rate uint))
  (/ (* source-amount exchange-rate) u10000)
)

(define-private (update-user-profile-transfer (user principal) (amount uint))
  (let (
    (current-profile (default-to
      { full-name: "", country: "", verification-status: false, kyc-level: u0, total-sent: u0, total-received: u0, transfer-count: u0, daily-sent-amount: u0, last-transfer-date: u0, risk-score: u0, is-blocked: false }
      (map-get? user-profiles { user: user })
    ))
  )
    (map-set user-profiles
      { user: user }
      {
        full-name: (get full-name current-profile),
        country: (get country current-profile),
        verification-status: (get verification-status current-profile),
        kyc-level: (get kyc-level current-profile),
        total-sent: (+ (get total-sent current-profile) amount),
        total-received: (get total-received current-profile),
        transfer-count: (+ (get transfer-count current-profile) u1),
        daily-sent-amount: (+ (get daily-sent-amount current-profile) amount),
        last-transfer-date: block-height,
        risk-score: (get risk-score current-profile),
        is-blocked: (get is-blocked current-profile)
      }
    )
  )
)

;; Public Functions

;; Register user profile
(define-public (register-user
  (full-name (string-ascii 100))
  (country (string-ascii 50))
)
  (begin
    (map-set user-profiles
      { user: tx-sender }
      {
        full-name: full-name,
        country: country,
        verification-status: false,
        kyc-level: u1,
        total-sent: u0,
        total-received: u0,
        transfer-count: u0,
        daily-sent-amount: u0,
        last-transfer-date: u0,
        risk-score: u50,
        is-blocked: false
      }
    )
    (ok true)
  )
)

;; Verify user (admin or compliance officer)
(define-public (verify-user (user principal) (kyc-level uint))
  (let (
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (asserts! (<= kyc-level u3) ERR_INVALID_AMOUNT)
    
    (map-set user-profiles
      { user: user }
      (merge user-profile {
        verification-status: true,
        kyc-level: kyc-level
      })
    )
    
    (ok true)
  )
)

;; Initiate cross-border transfer
(define-public (initiate-transfer
  (recipient-info (string-ascii 200))
  (sender-country (string-ascii 50))
  (recipient-country (string-ascii 50))
  (source-currency (string-ascii 10))
  (target-currency (string-ascii 10))
  (source-amount uint)
  (purpose-code (string-ascii 20))
)
  (let (
    (transfer-id (var-get next-transfer-id))
    (sender-profile (unwrap! (map-get? user-profiles { user: tx-sender }) ERR_NOT_FOUND))
    (corridor (map-get? country-corridors { from-country: sender-country, to-country: recipient-country }))
    (exchange-rate (get rate (unwrap! (map-get? currency-rates { from-currency: source-currency, to-currency: target-currency }) ERR_INVALID_CURRENCY)))
    (target-amount (calculate-exchange-amount source-amount exchange-rate))
    (fee-amount (calculate-transfer-fee source-amount (if (is-some corridor) (get fee-rate (unwrap-panic corridor)) u100)))
  )
    (asserts! (get verification-status sender-profile) ERR_UNAUTHORIZED)
    (asserts! (not (get is-blocked sender-profile)) ERR_RECIPIENT_BLOCKED)
    (asserts! (> source-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (validate-daily-limit tx-sender source-amount) ERR_TRANSFER_LIMIT_EXCEEDED)
    (asserts! (is-some corridor) ERR_INVALID_COUNTRY)
    (asserts! (get is-active (unwrap-panic corridor)) ERR_INVALID_COUNTRY)
    
    ;; Create transfer record
    (map-set remittance-transfers
      { transfer-id: transfer-id }
      {
        sender: tx-sender,
        recipient-info: recipient-info,
        sender-country: sender-country,
        recipient-country: recipient-country,
        source-currency: source-currency,
        target-currency: target-currency,
        source-amount: source-amount,
        target-amount: target-amount,
        exchange-rate: exchange-rate,
        fee-amount: fee-amount,
        status: STATUS_PENDING,
        compliance-status: COMPLIANCE_PENDING,
        created-at: block-height,
        completed-at: none,
        transaction-reference: "TXN",
        purpose-code: purpose-code
      }
    )
    
    ;; Update user profile
    (update-user-profile-transfer tx-sender source-amount)
    
    ;; Update global statistics
    (var-set next-transfer-id (+ transfer-id u1))
    (var-set total-volume (+ (var-get total-volume) source-amount))
    (var-set total-transfers (+ (var-get total-transfers) u1))
    
    (ok transfer-id)
  )
)

;; Process compliance check
(define-public (process-compliance-check
  (transfer-id uint)
  (check-type (string-ascii 50))
  (status uint)
  (risk-level uint)
  (notes (string-ascii 300))
)
  (let (
    (transfer (unwrap! (map-get? remittance-transfers { transfer-id: transfer-id }) ERR_NOT_FOUND))
    (check-id (+ transfer-id block-height))
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (asserts! (<= status COMPLIANCE_FLAGGED) ERR_INVALID_AMOUNT)
    (asserts! (<= risk-level u10) ERR_INVALID_AMOUNT)
    
    ;; Record compliance check
    (map-set compliance-checks
      { check-id: check-id }
      {
        transfer-id: transfer-id,
        check-type: check-type,
        status: status,
        risk-level: risk-level,
        automated: false,
        reviewer: (some tx-sender),
        notes: notes,
        checked-at: block-height
      }
    )
    
    ;; Update transfer compliance status
    (map-set remittance-transfers
      { transfer-id: transfer-id }
      (merge transfer { compliance-status: status })
    )
    
    (ok check-id)
  )
)

;; Complete transfer
(define-public (complete-transfer (transfer-id uint))
  (let (
    (transfer (unwrap! (map-get? remittance-transfers { transfer-id: transfer-id }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get compliance-status transfer) COMPLIANCE_APPROVED) ERR_COMPLIANCE_FAILED)
    (asserts! (is-eq (get status transfer) STATUS_PROCESSING) ERR_INVALID_AMOUNT)
    
    ;; Update transfer status
    (map-set remittance-transfers
      { transfer-id: transfer-id }
      (merge transfer {
        status: STATUS_COMPLETED,
        completed-at: (some block-height)
      })
    )
    
    (ok true)
  )
)

;; Update currency exchange rate
(define-public (update-exchange-rate
  (from-currency (string-ascii 10))
  (to-currency (string-ascii 10))
  (rate uint)
  (spread uint)
)
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (asserts! (> rate u0) ERR_INVALID_AMOUNT)
    
    (map-set currency-rates
      { from-currency: from-currency, to-currency: to-currency }
      {
        rate: rate,
        spread: spread,
        last-updated: block-height,
        is-active: true
      }
    )
    
    (ok true)
  )
)

;; Read-only Functions
(define-read-only (get-transfer (transfer-id uint))
  (map-get? remittance-transfers { transfer-id: transfer-id })
)

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

(define-read-only (get-exchange-rate (from-currency (string-ascii 10)) (to-currency (string-ascii 10)))
  (map-get? currency-rates { from-currency: from-currency, to-currency: to-currency })
)

(define-read-only (get-compliance-check (check-id uint))
  (map-get? compliance-checks { check-id: check-id })
)

(define-read-only (get-platform-statistics)
  {
    total-volume: (var-get total-volume),
    total-transfers: (var-get total-transfers),
    platform-fee: (var-get platform-fee),
    daily-limit: (var-get daily-transfer-limit)
  }
)

;; Admin Functions
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (asserts! (<= new-fee u1000) ERR_INVALID_AMOUNT)
    (var-set platform-fee new-fee)
    (ok true)
  )
)

(define-public (set-daily-limit (new-limit uint))
  (begin
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    (var-set daily-transfer-limit new-limit)
    (ok true)
  )
)

(define-public (block-user (user principal))
  (let (
    (user-profile (unwrap! (map-get? user-profiles { user: user }) ERR_NOT_FOUND))
  )
    (asserts! (is-eq tx-sender (var-get admin)) ERR_UNAUTHORIZED)
    
    (map-set user-profiles
      { user: user }
      (merge user-profile { is-blocked: true })
    )
    
    (ok true)
  )
)
