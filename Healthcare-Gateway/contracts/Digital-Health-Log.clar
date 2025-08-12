;; TELEHEALTH CONSULTATION PAYMENT SYSTEM

;; A decentralized payment platform for secure telemedicine transactions
;; Features: Escrow payments, provider verification, patient ratings, dispute resolution
;; Supports: Multi-specialty providers, consultation scheduling, automated fee distribution


;; ERROR CONSTANTS

(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-RESOURCE-NOT-FOUND (err u101))
(define-constant ERR-INVALID-PAYMENT-AMOUNT (err u102))
(define-constant ERR-CONSULTATION-NOT-PENDING (err u103))
(define-constant ERR-CONSULTATION-NOT-COMPLETED (err u104))
(define-constant ERR-PAYMENT-ALREADY-PROCESSED (err u105))
(define-constant ERR-INSUFFICIENT-ESCROW-BALANCE (err u106))
(define-constant ERR-PROVIDER-NOT-REGISTERED (err u107))
(define-constant ERR-PATIENT-RECORD-NOT-FOUND (err u108))
(define-constant ERR-INVALID-RATING-VALUE (err u109))
(define-constant ERR-PROVIDER-ACCOUNT-INACTIVE (err u110))
(define-constant ERR-CONSULTATION-EXPIRED (err u111))
(define-constant ERR-RATING-ALREADY-SUBMITTED (err u112))
(define-constant ERR-INVALID-INPUT-DATA (err u113))

;; SYSTEM CONSTANTS

(define-constant system-administrator tx-sender)
(define-constant default-platform-fee-rate u5) ;; 5% commission
(define-constant maximum-platform-fee-rate u20) ;; 20% maximum fee
(define-constant minimum-rating-score u1)
(define-constant maximum-rating-score u5)
(define-constant consultation-expiry-blocks u1440) ;; ~24 hours at 1min/block

;; SYSTEM STATE VARIABLES

(define-data-var total-consultation-count uint u0)
(define-data-var current-platform-fee-rate uint default-platform-fee-rate)
(define-data-var total-platform-revenue uint u0)

;; DATA STRUCTURES

;; Healthcare Provider Profile
(define-map medical-provider-registry principal 
  {
    full-name: (string-ascii 60),
    medical-specialty: (string-ascii 40),
    professional-license-id: (string-ascii 25),
    consultation-fee-amount: uint,
    completed-consultation-count: uint,
    provider-average-rating: uint,
    account-status-active: bool,
    registration-block-height: uint
  })

;; Patient Profile and History
(define-map patient-account-registry principal
  {
    patient-full-name: (string-ascii 60),
    total-consultation-sessions: uint,
    cumulative-payment-amount: uint,
    account-creation-block: uint,
    patient-status-active: bool
  })

;; Consultation Session Records
(define-map consultation-session-records uint
  {
    requesting-patient: principal,
    assigned-medical-provider: principal,
    consultation-payment-amount: uint,
    session-current-status: (string-ascii 30),
    scheduled-consultation-block: uint,
    payment-processing-status: (string-ascii 35),
    provider-quality-rating: (optional uint),
    session-completion-notes: (optional (string-ascii 250)),
    session-creation-block: uint
  })

;; Financial Management
(define-map consultation-escrow-holdings uint uint)
(define-map provider-accumulated-earnings principal uint)
(define-map patient-payment-history principal (list 50 uint))

;; VALIDATION FUNCTIONS

(define-private (is-valid-specialty (specialty (string-ascii 40)))
  (and (> (len specialty) u0) (<= (len specialty) u40)))

(define-private (is-valid-license (license (string-ascii 25)))
  (and (> (len license) u0) (<= (len license) u25)))

(define-private (is-valid-name (name (string-ascii 60)))
  (and (> (len name) u0) (<= (len name) u60)))

;; UTILITY AND CALCULATION FUNCTIONS

(define-read-only (calculate-platform-commission-fee (payment-amount uint))
  (/ (* payment-amount (var-get current-platform-fee-rate)) u100))

(define-read-only (calculate-provider-net-payment (gross-amount uint))
  (- gross-amount (calculate-platform-commission-fee gross-amount)))

(define-read-only (verify-consultation-not-expired (scheduled-block uint))
  (< stacks-block-height (+ scheduled-block consultation-expiry-blocks)))

(define-read-only (get-consultation-session-count)
  (var-get total-consultation-count))

(define-read-only (get-current-fee-rate)
  (var-get current-platform-fee-rate))

(define-read-only (get-total-platform-earnings)
  (var-get total-platform-revenue))

;; DATA RETRIEVAL FUNCTIONS

(define-read-only (get-medical-provider-profile (provider-principal principal))
  (map-get? medical-provider-registry provider-principal))

(define-read-only (get-patient-account-details (patient-principal principal))
  (map-get? patient-account-registry patient-principal))

(define-read-only (get-consultation-details (session-id uint))
  (map-get? consultation-session-records session-id))

(define-read-only (get-escrowed-amount (session-id uint))
  (default-to u0 (map-get? consultation-escrow-holdings session-id)))

(define-read-only (get-provider-total-earnings (provider-principal principal))
  (default-to u0 (map-get? provider-accumulated-earnings provider-principal)))

(define-read-only (get-patient-consultation-history (patient-principal principal))
  (default-to (list) (map-get? patient-payment-history patient-principal)))

;; ACCOUNT REGISTRATION AND MANAGEMENT

(define-public (register-healthcare-provider 
    (provider-name (string-ascii 60))
    (specialty-area (string-ascii 40))
    (license-number (string-ascii 25))
    (consultation-rate uint))
  (begin
    (asserts! (> consultation-rate u0) ERR-INVALID-PAYMENT-AMOUNT)
    (asserts! (is-valid-name provider-name) ERR-INVALID-INPUT-DATA)
    (asserts! (is-valid-specialty specialty-area) ERR-INVALID-INPUT-DATA)
    (asserts! (is-valid-license license-number) ERR-INVALID-INPUT-DATA)
    (ok (map-set medical-provider-registry tx-sender
      {
        full-name: provider-name,
        medical-specialty: specialty-area,
        professional-license-id: license-number,
        consultation-fee-amount: consultation-rate,
        completed-consultation-count: u0,
        provider-average-rating: u0,
        account-status-active: true,
        registration-block-height: stacks-block-height
      }))))

(define-public (create-patient-account (patient-name (string-ascii 60)))
  (begin
    (asserts! (is-valid-name patient-name) ERR-INVALID-INPUT-DATA)
    (ok (map-set patient-account-registry tx-sender
      {
        patient-full-name: patient-name,
        total-consultation-sessions: u0,
        cumulative-payment-amount: u0,
        account-creation-block: stacks-block-height,
        patient-status-active: true
      }))))

(define-public (update-provider-account-status)
  (let ((current-provider-profile (unwrap! (map-get? medical-provider-registry tx-sender) ERR-PROVIDER-NOT-REGISTERED)))
    (ok (map-set medical-provider-registry tx-sender
      (merge current-provider-profile { account-status-active: (not (get account-status-active current-provider-profile)) })))))

(define-public (update-consultation-fee-rate (new-consultation-rate uint))
  (let ((existing-provider-profile (unwrap! (map-get? medical-provider-registry tx-sender) ERR-PROVIDER-NOT-REGISTERED)))
    (asserts! (> new-consultation-rate u0) ERR-INVALID-PAYMENT-AMOUNT)
    (ok (map-set medical-provider-registry tx-sender
      (merge existing-provider-profile { consultation-fee-amount: new-consultation-rate })))))

;; CONSULTATION BOOKING AND MANAGEMENT

(define-public (schedule-consultation-session (selected-provider principal) (preferred-consultation-block uint))
  (let (
    (new-session-id (+ (var-get total-consultation-count) u1))
    (provider-profile-data (unwrap! (map-get? medical-provider-registry selected-provider) ERR-PROVIDER-NOT-REGISTERED))
    (required-payment-amount (get consultation-fee-amount provider-profile-data))
  )
    (asserts! (get account-status-active provider-profile-data) ERR-PROVIDER-ACCOUNT-INACTIVE)
    (asserts! (> preferred-consultation-block stacks-block-height) ERR-CONSULTATION-EXPIRED)
    (asserts! (verify-consultation-not-expired preferred-consultation-block) ERR-CONSULTATION-EXPIRED)
    
    ;; Transfer payment to escrow account
    (try! (stx-transfer? required-payment-amount tx-sender (as-contract tx-sender)))
    
    ;; Create new consultation record
    (map-set consultation-session-records new-session-id
      {
        requesting-patient: tx-sender,
        assigned-medical-provider: selected-provider,
        consultation-payment-amount: required-payment-amount,
        session-current-status: "pending",
        scheduled-consultation-block: preferred-consultation-block,
        payment-processing-status: "escrowed",
        provider-quality-rating: none,
        session-completion-notes: none,
        session-creation-block: stacks-block-height
      })
    
    ;; Update escrow balance tracking
    (map-set consultation-escrow-holdings new-session-id required-payment-amount)
    
    ;; Increment session counter
    (var-set total-consultation-count new-session-id)
    
    ;; Update patient account information
    (match (map-get? patient-account-registry tx-sender)
      existing-patient-data (map-set patient-account-registry tx-sender
        (merge existing-patient-data 
          { 
            total-consultation-sessions: (+ (get total-consultation-sessions existing-patient-data) u1),
            cumulative-payment-amount: (+ (get cumulative-payment-amount existing-patient-data) required-payment-amount)
          }))
      (map-set patient-account-registry tx-sender
        {
          patient-full-name: "unregistered-patient",
          total-consultation-sessions: u1,
          cumulative-payment-amount: required-payment-amount,
          account-creation-block: stacks-block-height,
          patient-status-active: true
        }))
    
    ;; Update patient payment history
    (let ((current-history (get-patient-consultation-history tx-sender)))
      (map-set patient-payment-history tx-sender 
        (unwrap-panic (as-max-len? (append current-history new-session-id) u50))))
    
    (ok new-session-id)))

(define-public (confirm-consultation-completion 
    (session-id uint) 
    (completion-notes (optional (string-ascii 250))))
  (let (
    (session-details (unwrap! (map-get? consultation-session-records session-id) ERR-RESOURCE-NOT-FOUND))
    (held-escrow-amount (get-escrowed-amount session-id))
  )
    (asserts! (is-eq (get assigned-medical-provider session-details) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get session-current-status session-details) "pending") ERR-CONSULTATION-NOT-PENDING)
    (asserts! (> held-escrow-amount u0) ERR-INSUFFICIENT-ESCROW-BALANCE)
    
    ;; Update session status to completed
    (map-set consultation-session-records session-id
      (merge session-details 
        { 
          session-current-status: "completed",
          session-completion-notes: completion-notes
        }))
    
    (ok true)))

;; PAYMENT PROCESSING AND SETTLEMENT

(define-public (process-payment-settlement (session-id uint))
  (let (
    (session-details (unwrap! (map-get? consultation-session-records session-id) ERR-RESOURCE-NOT-FOUND))
    (held-escrow-amount (get-escrowed-amount session-id))
    (calculated-platform-fee (calculate-platform-commission-fee held-escrow-amount))
    (provider-net-payment (calculate-provider-net-payment held-escrow-amount))
    (assigned-provider (get assigned-medical-provider session-details))
  )
    (asserts! (is-eq (get requesting-patient session-details) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get session-current-status session-details) "completed") ERR-CONSULTATION-NOT-COMPLETED)
    (asserts! (> held-escrow-amount u0) ERR-INSUFFICIENT-ESCROW-BALANCE)
    
    ;; Transfer net payment to healthcare provider
    (try! (as-contract (stx-transfer? provider-net-payment tx-sender assigned-provider)))
    
    ;; Transfer platform commission to system administrator
    (try! (as-contract (stx-transfer? calculated-platform-fee tx-sender system-administrator)))
    
    ;; Update provider earnings record
    (map-set provider-accumulated-earnings assigned-provider
      (+ (get-provider-total-earnings assigned-provider) provider-net-payment))
    
    ;; Update platform revenue tracking
    (var-set total-platform-revenue (+ (var-get total-platform-revenue) calculated-platform-fee))
    
    ;; Clear escrow holdings
    (map-set consultation-escrow-holdings session-id u0)
    
    ;; Update session payment status
    (map-set consultation-session-records session-id
      (merge session-details { payment-processing-status: "completed" }))
    
    ;; Update provider consultation statistics
    (match (map-get? medical-provider-registry assigned-provider)
      provider-data (map-set medical-provider-registry assigned-provider
        (merge provider-data 
          { completed-consultation-count: (+ (get completed-consultation-count provider-data) u1) }))
      false)
    
    (ok true)))

;; RATING AND FEEDBACK SYSTEM

(define-public (submit-provider-rating (session-id uint) (quality-rating uint))
  (let (
    (session-details (unwrap! (map-get? consultation-session-records session-id) ERR-RESOURCE-NOT-FOUND))
    (assigned-provider (get assigned-medical-provider session-details))
  )
    (asserts! (is-eq (get requesting-patient session-details) tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get session-current-status session-details) "completed") ERR-CONSULTATION-NOT-COMPLETED)
    (asserts! (and (>= quality-rating minimum-rating-score) (<= quality-rating maximum-rating-score)) ERR-INVALID-RATING-VALUE)
    (asserts! (is-none (get provider-quality-rating session-details)) ERR-RATING-ALREADY-SUBMITTED)
    
    ;; Update session with rating
    (map-set consultation-session-records session-id
      (merge session-details { provider-quality-rating: (some quality-rating) }))
    
    ;; Calculate and update provider average rating
    (match (map-get? medical-provider-registry assigned-provider)
      provider-data 
        (let (
          (total-completed-sessions (get completed-consultation-count provider-data))
          (current-average-rating (get provider-average-rating provider-data))
          (updated-average-rating (if (is-eq total-completed-sessions u0)
                     quality-rating
                     (/ (+ (* current-average-rating total-completed-sessions) quality-rating) (+ total-completed-sessions u1))))
        )
          (map-set medical-provider-registry assigned-provider
            (merge provider-data { provider-average-rating: updated-average-rating })))
      false)
    
    (ok true)))

;; CANCELLATION AND REFUND PROCESSING

(define-public (cancel-scheduled-consultation (session-id uint))
  (let (
    (session-details (unwrap! (map-get? consultation-session-records session-id) ERR-RESOURCE-NOT-FOUND))
    (held-escrow-amount (get-escrowed-amount session-id))
    (requesting-patient (get requesting-patient session-details))
  )
    (asserts! (or (is-eq (get requesting-patient session-details) tx-sender) 
                  (is-eq (get assigned-medical-provider session-details) tx-sender)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get session-current-status session-details) "pending") ERR-CONSULTATION-NOT-PENDING)
    (asserts! (> held-escrow-amount u0) ERR-INSUFFICIENT-ESCROW-BALANCE)
    
    ;; Process refund to patient
    (try! (as-contract (stx-transfer? held-escrow-amount tx-sender requesting-patient)))
    
    ;; Update session status
    (map-set consultation-session-records session-id
      (merge session-details 
        { 
          session-current-status: "cancelled",
          payment-processing-status: "refunded"
        }))
    
    ;; Clear escrow holdings
    (map-set consultation-escrow-holdings session-id u0)
    
    (ok true)))

(define-public (execute-emergency-refund (session-id uint))
  (let (
    (session-details (unwrap! (map-get? consultation-session-records session-id) ERR-RESOURCE-NOT-FOUND))
    (held-escrow-amount (get-escrowed-amount session-id))
    (requesting-patient (get requesting-patient session-details))
  )
    (asserts! (is-eq tx-sender system-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> held-escrow-amount u0) ERR-INSUFFICIENT-ESCROW-BALANCE)
    
    ;; Process emergency refund
    (try! (as-contract (stx-transfer? held-escrow-amount tx-sender requesting-patient)))
    
    ;; Update session status
    (map-set consultation-session-records session-id
      (merge session-details 
        { 
          session-current-status: "emergency-refund",
          payment-processing-status: "refunded"
        }))
    
    ;; Clear escrow holdings
    (map-set consultation-escrow-holdings session-id u0)
    
    (ok true)))

;; SYSTEM ADMINISTRATION

(define-public (adjust-platform-fee-rate (new-fee-rate uint))
  (begin
    (asserts! (is-eq tx-sender system-administrator) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (<= new-fee-rate maximum-platform-fee-rate) ERR-INVALID-PAYMENT-AMOUNT)
    (var-set current-platform-fee-rate new-fee-rate)
    (ok true)))

;; ANALYTICS AND REPORTING

(define-read-only (get-provider-performance-metrics (provider-principal principal))
  (match (map-get? medical-provider-registry provider-principal)
    provider-data (some {
      total-earnings: (get-provider-total-earnings provider-principal),
      consultation-count: (get completed-consultation-count provider-data),
      average-rating: (get provider-average-rating provider-data),
      account-active: (get account-status-active provider-data)
    })
    none))

(define-read-only (get-patient-activity-summary (patient-principal principal))
  (match (map-get? patient-account-registry patient-principal)
    patient-data (some {
      total-sessions: (get total-consultation-sessions patient-data),
      total-spent: (get cumulative-payment-amount patient-data),
      recent-consultations: (get-patient-consultation-history patient-principal)
    })
    none))