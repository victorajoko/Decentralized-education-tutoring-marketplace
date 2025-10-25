;; Performance-Based Tutor Payer Contract
;; Manages tutoring sessions with performance-based payments tied to student outcomes

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-invalid-params (err u105))
(define-constant err-already-verified (err u106))
(define-constant err-not-verified (err u107))
(define-constant err-session-exists (err u108))

;; Data Variables
(define-data-var tutor-nonce uint u0)
(define-data-var session-nonce uint u0)
(define-data-var platform-fee-percent uint u5) ;; 5% platform fee

;; Status Constants
(define-constant status-pending u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)
(define-constant status-disputed u5)

;; Performance Tier Constants
(define-constant tier-minimal u1)     ;; 0-10% improvement
(define-constant tier-moderate u2)    ;; 10-20% improvement
(define-constant tier-good u3)        ;; 20-30% improvement
(define-constant tier-excellent u4)   ;; 30%+ improvement

;; Data Maps

;; Tutor Profiles
(define-map tutors
  { tutor-id: uint }
  {
    tutor-address: principal,
    name: (string-ascii 100),
    subjects: (list 10 (string-ascii 50)),
    credentials: (list 10 (string-ascii 100)),
    verified: bool,
    rating: uint,
    total-sessions: uint,
    successful-sessions: uint,
    average-improvement: uint,
    hourly-rate: uint,
    created-at: uint
  }
)

;; Tutor Address to ID mapping
(define-map tutor-addresses
  { tutor-address: principal }
  { tutor-id: uint }
)

;; Tutoring Sessions
(define-map sessions
  { session-id: uint }
  {
    tutor-id: uint,
    student: principal,
    subject: (string-ascii 50),
    total-hours: uint,
    hourly-rate: uint,
    total-payment: uint,
    escrow-amount: uint,
    baseline-score: uint,
    target-score: uint,
    final-score: (optional uint),
    improvement-percent: (optional uint),
    performance-tier: (optional uint),
    status: uint,
    session-start: uint,
    session-end: (optional uint),
    milestones: (list 5 uint),
    completed-milestones: uint
  }
)

;; Performance Outcomes
(define-map outcomes
  { session-id: uint }
  {
    pre-assessment: (optional uint),
    post-assessment: (optional uint),
    improvement-calculation: (optional uint),
    tutor-payment-percent: uint,
    student-refund-percent: uint,
    bonus-amount: uint,
    verified: bool,
    verified-by: (optional principal),
    verification-date: (optional uint)
  }
)

;; User Balances
(define-map user-balances
  { user: principal }
  { balance: uint }
)

;; Session Reviews
(define-map reviews
  { session-id: uint }
  {
    rating: uint,
    comment: (string-ascii 500),
    reviewer: principal,
    created-at: uint
  }
)

;; Read-only functions

(define-read-only (get-tutor (tutor-id uint))
  (map-get? tutors { tutor-id: tutor-id })
)

(define-read-only (get-tutor-by-address (tutor-address principal))
  (match (map-get? tutor-addresses { tutor-address: tutor-address })
    tutor-info (get-tutor (get tutor-id tutor-info))
    none
  )
)

(define-read-only (get-session (session-id uint))
  (map-get? sessions { session-id: session-id })
)

(define-read-only (get-outcome (session-id uint))
  (map-get? outcomes { session-id: session-id })
)

(define-read-only (get-review (session-id uint))
  (map-get? reviews { session-id: session-id })
)

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user })))
)

(define-read-only (calculate-improvement (baseline uint) (final uint))
  (if (> final baseline)
    (/ (* (- final baseline) u100) baseline)
    u0
  )
)

(define-read-only (calculate-payment-distribution (improvement uint) (total-payment uint))
  (let
    (
      (tutor-percent
        (if (< improvement u10)
          u50   ;; 50% to tutor for minimal improvement
          (if (< improvement u20)
            u100  ;; 100% to tutor for moderate improvement
            (if (< improvement u30)
              u110  ;; 110% to tutor for good improvement (10% bonus)
              u120  ;; 120% to tutor for excellent improvement (20% bonus)
            )
          )
        )
      )
      (tutor-payment (/ (* total-payment tutor-percent) u100))
      (student-refund (if (> total-payment tutor-payment)
                        (- total-payment tutor-payment)
                        u0))
    )
    {
      tutor-payment: tutor-payment,
      student-refund: student-refund,
      tutor-percent: tutor-percent
    }
  )
)

;; Public functions

;; Register as a tutor
(define-public (register-tutor
  (name (string-ascii 100))
  (subjects (list 10 (string-ascii 50)))
  (credentials (list 10 (string-ascii 100)))
  (hourly-rate uint)
)
  (let
    (
      (tutor-id (+ (var-get tutor-nonce) u1))
      (tutor-address tx-sender)
    )
    (asserts! (is-none (map-get? tutor-addresses { tutor-address: tutor-address })) err-session-exists)
    (asserts! (> hourly-rate u0) err-invalid-params)
    
    (map-set tutors
      { tutor-id: tutor-id }
      {
        tutor-address: tutor-address,
        name: name,
        subjects: subjects,
        credentials: credentials,
        verified: false,
        rating: u0,
        total-sessions: u0,
        successful-sessions: u0,
        average-improvement: u0,
        hourly-rate: hourly-rate,
        created-at: block-height
      }
    )
    
    (map-set tutor-addresses
      { tutor-address: tutor-address }
      { tutor-id: tutor-id }
    )
    
    (var-set tutor-nonce tutor-id)
    (ok tutor-id)
  )
)

;; Verify tutor credentials (admin only)
(define-public (verify-tutor (tutor-id uint))
  (let
    (
      (tutor (unwrap! (map-get? tutors { tutor-id: tutor-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (get verified tutor)) err-already-verified)
    
    (map-set tutors
      { tutor-id: tutor-id }
      (merge tutor { verified: true })
    )
    (ok true)
  )
)

;; Book a tutoring session
(define-public (book-session
  (tutor-id uint)
  (subject (string-ascii 50))
  (total-hours uint)
  (baseline-score uint)
  (target-score uint)
)
  (let
    (
      (tutor (unwrap! (map-get? tutors { tutor-id: tutor-id }) err-not-found))
      (student tx-sender)
      (session-id (+ (var-get session-nonce) u1))
      (total-payment (* total-hours (get hourly-rate tutor)))
      (student-balance (get-user-balance student))
    )
    (asserts! (get verified tutor) err-not-verified)
    (asserts! (> total-hours u0) err-invalid-params)
    (asserts! (< baseline-score target-score) err-invalid-params)
    (asserts! (<= baseline-score u100) err-invalid-params)
    (asserts! (<= target-score u100) err-invalid-params)
    (asserts! (>= student-balance total-payment) err-insufficient-funds)
    
    ;; Transfer payment to escrow
    (map-set user-balances
      { user: student }
      { balance: (- student-balance total-payment) }
    )
    
    ;; Create session
    (map-set sessions
      { session-id: session-id }
      {
        tutor-id: tutor-id,
        student: student,
        subject: subject,
        total-hours: total-hours,
        hourly-rate: (get hourly-rate tutor),
        total-payment: total-payment,
        escrow-amount: total-payment,
        baseline-score: baseline-score,
        target-score: target-score,
        final-score: none,
        improvement-percent: none,
        performance-tier: none,
        status: status-active,
        session-start: block-height,
        session-end: none,
        milestones: (list),
        completed-milestones: u0
      }
    )
    
    ;; Initialize outcome tracking
    (map-set outcomes
      { session-id: session-id }
      {
        pre-assessment: (some baseline-score),
        post-assessment: none,
        improvement-calculation: none,
        tutor-payment-percent: u0,
        student-refund-percent: u0,
        bonus-amount: u0,
        verified: false,
        verified-by: none,
        verification-date: none
      }
    )
    
    (var-set session-nonce session-id)
    (ok session-id)
  )
)

;; Submit final assessment score
(define-public (submit-final-score (session-id uint) (final-score uint))
  (let
    (
      (session (unwrap! (map-get? sessions { session-id: session-id }) err-not-found))
      (tutor (unwrap! (map-get? tutors { tutor-id: (get tutor-id session) }) err-not-found))
      (outcome (unwrap! (map-get? outcomes { session-id: session-id }) err-not-found))
    )
    (asserts! (or (is-eq tx-sender (get tutor-address tutor))
                  (is-eq tx-sender (get student session))) err-unauthorized)
    (asserts! (is-eq (get status session) status-active) err-invalid-status)
    (asserts! (<= final-score u100) err-invalid-params)
    
    (let
      (
        (improvement (calculate-improvement (get baseline-score session) final-score))
      )
      ;; Update session
      (map-set sessions
        { session-id: session-id }
        (merge session {
          final-score: (some final-score),
          improvement-percent: (some improvement),
          session-end: (some block-height)
        })
      )
      
      ;; Update outcome
      (map-set outcomes
        { session-id: session-id }
        (merge outcome {
          post-assessment: (some final-score),
          improvement-calculation: (some improvement)
        })
      )
      (ok improvement)
    )
  )
)

;; Complete session and distribute payment
(define-public (complete-session (session-id uint))
  (let
    (
      (session (unwrap! (map-get? sessions { session-id: session-id }) err-not-found))
      (tutor (unwrap! (map-get? tutors { tutor-id: (get tutor-id session) }) err-not-found))
      (outcome (unwrap! (map-get? outcomes { session-id: session-id }) err-not-found))
      (improvement (unwrap! (get improvement-percent session) err-invalid-status))
      (payment-calc (calculate-payment-distribution improvement (get total-payment session)))
      (tutor-payment (get tutor-payment payment-calc))
      (student-refund (get student-refund payment-calc))
      (platform-fee (/ (* tutor-payment (var-get platform-fee-percent)) u100))
      (final-tutor-payment (- tutor-payment platform-fee))
      (tutor-balance (get-user-balance (get tutor-address tutor)))
      (student-balance (get-user-balance (get student session)))
      (owner-balance (get-user-balance contract-owner))
    )
    (asserts! (is-eq tx-sender (get student session)) err-unauthorized)
    (asserts! (is-eq (get status session) status-active) err-invalid-status)
    (asserts! (is-some (get final-score session)) err-invalid-status)
    
    ;; Pay tutor
    (map-set user-balances
      { user: (get tutor-address tutor) }
      { balance: (+ tutor-balance final-tutor-payment) }
    )
    
    ;; Refund student if applicable
    (if (> student-refund u0)
      (map-set user-balances
        { user: (get student session) }
        { balance: (+ student-balance student-refund) }
      )
      true
    )
    
    ;; Platform fee
    (map-set user-balances
      { user: contract-owner }
      { balance: (+ owner-balance platform-fee) }
    )
    
    ;; Update session status
    (map-set sessions
      { session-id: session-id }
      (merge session {
        status: status-completed,
        escrow-amount: u0
      })
    )
    
    ;; Update outcome
    (map-set outcomes
      { session-id: session-id }
      (merge outcome {
        tutor-payment-percent: (get tutor-percent payment-calc),
        student-refund-percent: (if (> student-refund u0)
                                  (/ (* student-refund u100) (get total-payment session))
                                  u0),
        verified: true,
        verified-by: (some tx-sender),
        verification-date: (some block-height)
      })
    )
    
    ;; Update tutor stats
    (let
      (
        (is-successful (>= improvement u10))
        (new-total (+ (get total-sessions tutor) u1))
        (new-successful (if is-successful
                          (+ (get successful-sessions tutor) u1)
                          (get successful-sessions tutor)))
        (new-avg-improvement (/ (+ (* (get average-improvement tutor) (get total-sessions tutor)) improvement)
                               new-total))
      )
      (map-set tutors
        { tutor-id: (get tutor-id session) }
        (merge tutor {
          total-sessions: new-total,
          successful-sessions: new-successful,
          average-improvement: new-avg-improvement
        })
      )
    )
    
    (ok {
      tutor-payment: final-tutor-payment,
      student-refund: student-refund,
      improvement: improvement
    })
  )
)

;; Submit review for completed session
(define-public (submit-review
  (session-id uint)
  (rating uint)
  (comment (string-ascii 500))
)
  (let
    (
      (session (unwrap! (map-get? sessions { session-id: session-id }) err-not-found))
      (tutor (unwrap! (map-get? tutors { tutor-id: (get tutor-id session) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get student session)) err-unauthorized)
    (asserts! (is-eq (get status session) status-completed) err-invalid-status)
    (asserts! (and (>= rating u1) (<= rating u5)) err-invalid-params)
    
    (map-set reviews
      { session-id: session-id }
      {
        rating: rating,
        comment: comment,
        reviewer: tx-sender,
        created-at: block-height
      }
    )
    
    ;; Update tutor rating
    (let
      (
        (current-rating (get rating tutor))
        (total-sessions (get total-sessions tutor))
        (new-rating (if (is-eq current-rating u0)
                      rating
                      (/ (+ (* current-rating total-sessions) rating) (+ total-sessions u1))))
      )
      (map-set tutors
        { tutor-id: (get tutor-id session) }
        (merge tutor { rating: new-rating })
      )
    )
    (ok true)
  )
)

;; Cancel session before completion
(define-public (cancel-session (session-id uint))
  (let
    (
      (session (unwrap! (map-get? sessions { session-id: session-id }) err-not-found))
      (student-balance (get-user-balance (get student session)))
    )
    (asserts! (is-eq tx-sender (get student session)) err-unauthorized)
    (asserts! (is-eq (get status session) status-active) err-invalid-status)
    
    ;; Refund student
    (map-set user-balances
      { user: (get student session) }
      { balance: (+ student-balance (get escrow-amount session)) }
    )
    
    ;; Update session
    (map-set sessions
      { session-id: session-id }
      (merge session {
        status: status-cancelled,
        escrow-amount: u0
      })
    )
    (ok true)
  )
)

;; Deposit funds
(define-public (deposit (amount uint))
  (let
    (
      (user tx-sender)
      (current-balance (get-user-balance user))
    )
    (asserts! (> amount u0) err-invalid-params)
    (try! (stx-transfer? amount user (as-contract tx-sender)))
    
    (map-set user-balances
      { user: user }
      { balance: (+ current-balance amount) }
    )
    (ok true)
  )
)

;; Withdraw funds
(define-public (withdraw (amount uint))
  (let
    (
      (user tx-sender)
      (current-balance (get-user-balance user))
    )
    (asserts! (> amount u0) err-invalid-params)
    (asserts! (>= current-balance amount) err-insufficient-funds)
    
    (try! (as-contract (stx-transfer? amount tx-sender user)))
    
    (map-set user-balances
      { user: user }
      { balance: (- current-balance amount) }
    )
    (ok true)
  )
)

;; Update platform fee (admin only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u15) err-invalid-params) ;; Max 15%
    (var-set platform-fee-percent new-fee)
    (ok true)
  )
)


;; title: performance-based-tutor-payer
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

