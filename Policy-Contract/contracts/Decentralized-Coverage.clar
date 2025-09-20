;; DECENTRALIZED INSURANCE PROTOCOL V2.0
;; A comprehensive blockchain-based insurance system featuring:
;; - Dynamic policy creation with customizable coverage and premiums
;; - Automated premium collection and payment tracking
;; - Transparent claims submission and processing workflow
;; - Decentralized policy management with holder autonomy
;; - Real-time balance management and emergency controls
;; - Immutable record-keeping for all insurance transactions

;; CONTRACT OWNERSHIP & GOVERNANCE

(define-constant CONTRACT-OWNER-ADDRESS tx-sender)

;; ERROR HANDLING CONSTANTS
(define-constant ERROR-UNAUTHORIZED-ACCESS-DENIED (err u100))
(define-constant ERROR-POLICY-NOT-EXISTS (err u101))
(define-constant ERROR-POLICY-EXPIRED-INACTIVE (err u102))
(define-constant ERROR-POLICY-ALREADY-CANCELLED (err u103))
(define-constant ERROR-INSUFFICIENT-PREMIUM-PAYMENT (err u104))
(define-constant ERROR-CLAIM-NOT-EXISTS (err u105))
(define-constant ERROR-CLAIM-ALREADY-PROCESSED (err u106))
(define-constant ERROR-INVALID-COVERAGE-AMOUNT (err u107))
(define-constant ERROR-INVALID-PREMIUM-AMOUNT (err u108))
(define-constant ERROR-POLICY-ALREADY-EXISTS (err u109))
(define-constant ERROR-INSUFFICIENT-CONTRACT-BALANCE (err u110))
(define-constant ERROR-INVALID-CLAIM-AMOUNT (err u111))
(define-constant ERROR-POLICY-NOT-ACTIVE (err u112))

;; BUSINESS LOGIC CONSTANTS
;; Policy Status Definitions
(define-constant POLICY-STATUS-ACTIVE u1)
(define-constant POLICY-STATUS-EXPIRED u2)
(define-constant POLICY-STATUS-CANCELLED u3)

;; Claim Status Definitions
(define-constant CLAIM-STATUS-PENDING-REVIEW u1)
(define-constant CLAIM-STATUS-APPROVED-PROCESSED u2)
(define-constant CLAIM-STATUS-REJECTED-DENIED u3)
(define-constant CLAIM-STATUS-PAID-COMPLETED u4)

;; CONTRACT STATE VARIABLES
(define-data-var next-available-policy-id uint u1)
(define-data-var next-available-claim-id uint u1)
(define-data-var total-contract-stx-balance uint u0)
(define-data-var total-created-policies-counter uint u0)
(define-data-var total-submitted-claims-counter uint u0)

;; DATA STORAGE MAPS
;; Primary Insurance Policy Registry
(define-map insurance-policy-storage
  { policy-id: uint }
  {
    policy-holder-address: principal,
    maximum-coverage-amount: uint,
    monthly-premium-required: uint,
    policy-start-block-height: uint,
    policy-end-block-height: uint,
    current-policy-status: uint,
    total-premiums-collected: uint,
    policy-creation-block-height: uint
  }
)

;; Insurance Claims Management Registry
(define-map insurance-claim-storage
  { claim-id: uint }
  {
    related-policy-id: uint,
    claim-submitter-address: principal,
    requested-claim-amount: uint,
    claim-description: (string-ascii 500),
    current-claim-status: uint,
    claim-submission-block-height: uint,
    claim-processing-block-height: (optional uint),
    claim-processor-address: (optional principal)
  }
)

;; Premium Payment Transaction History
(define-map premium-payment-history
  { policy-id: uint, payment-transaction-number: uint }
  {
    payment-amount-stx: uint,
    payment-block-height: uint,
    payment-sender-address: principal,
    payment-timestamp-block: uint
  }
)

;; Payment Transaction Counter Per Policy
(define-map policy-payment-counter
  { policy-id: uint }
  { total-payment-count: uint }
)

;; Policy Holder Quick Lookup Registry
(define-map policy-holder-registry
  { holder-address: principal }
  { owned-policy-ids: (list 100 uint) }
)

;; UTILITY FUNCTIONS
;; Get Current Blockchain Block Height
(define-read-only (get-current-block-height)
  stacks-block-height
)

;; Verify Contract Owner Authorization
(define-private (is-contract-owner (caller-address principal))
  (is-eq caller-address CONTRACT-OWNER-ADDRESS)
)

;; Comprehensive Policy Validation Function
(define-private (validate-policy-active-status (target-policy-id uint))
  (match (map-get? insurance-policy-storage { policy-id: target-policy-id })
    policy-data 
      (if (and 
            (is-eq (get current-policy-status policy-data) POLICY-STATUS-ACTIVE)
            (< stacks-block-height (get policy-end-block-height policy-data)))
        (ok policy-data)
        (if (>= stacks-block-height (get policy-end-block-height policy-data))
          ERROR-POLICY-EXPIRED-INACTIVE
          ERROR-POLICY-NOT-ACTIVE))
    ERROR-POLICY-NOT-EXISTS
  )
)

;; Validate Claim Ownership and Authorization
(define-private (validate-claim-ownership (target-claim-id uint) (caller-address principal))
  (match (map-get? insurance-claim-storage { claim-id: target-claim-id })
    claim-data
      (if (is-eq (get claim-submitter-address claim-data) caller-address)
        (ok claim-data)
        ERROR-UNAUTHORIZED-ACCESS-DENIED)
    ERROR-CLAIM-NOT-EXISTS
  )
)

;; POLICY MANAGEMENT FUNCTIONS
;; Create New Insurance Policy
(define-public (create-insurance-policy 
  (coverage-amount uint) 
  (monthly-premium uint) 
  (duration-in-blocks uint))
  (let (
    (new-policy-id (var-get next-available-policy-id))
    (policy-start-block stacks-block-height)
    (policy-end-block (+ stacks-block-height duration-in-blocks))
    (policy-holder tx-sender)
  )
    ;; Input Validation Checks
    (asserts! (> coverage-amount u0) ERROR-INVALID-COVERAGE-AMOUNT)
    (asserts! (> monthly-premium u0) ERROR-INVALID-PREMIUM-AMOUNT)
    (asserts! (> duration-in-blocks u0) ERROR-INVALID-COVERAGE-AMOUNT)
    
    ;; Ensure No Duplicate Policy IDs
    (asserts! (is-none (map-get? insurance-policy-storage { policy-id: new-policy-id })) 
              ERROR-POLICY-ALREADY-EXISTS)
    
    ;; Create New Policy Record
    (map-set insurance-policy-storage
      { policy-id: new-policy-id }
      {
        policy-holder-address: policy-holder,
        maximum-coverage-amount: coverage-amount,
        monthly-premium-required: monthly-premium,
        policy-start-block-height: policy-start-block,
        policy-end-block-height: policy-end-block,
        current-policy-status: POLICY-STATUS-ACTIVE,
        total-premiums-collected: u0,
        policy-creation-block-height: stacks-block-height
      }
    )
    
    ;; Initialize Payment Counter
    (map-set policy-payment-counter
      { policy-id: new-policy-id }
      { total-payment-count: u0 }
    )
    
    ;; Update Global State Variables
    (var-set next-available-policy-id (+ new-policy-id u1))
    (var-set total-created-policies-counter (+ (var-get total-created-policies-counter) u1))
    
    (ok {
      policy-id-created: new-policy-id,
      coverage-amount-stx: coverage-amount,
      monthly-premium-stx: monthly-premium,
      policy-expiry-block: policy-end-block
    })
  )
)

;; Process Premium Payment Transaction
(define-public (pay-monthly-premium (target-policy-id uint) (payment-amount uint))
  (let (
    ;; Input Validation
    (validated-policy-id (if (> target-policy-id u0) target-policy-id u0))
    (validated-payment-amount (if (> payment-amount u0) payment-amount u0))
    (policy-validation-result (validate-policy-active-status validated-policy-id))
    (current-payment-data (default-to { total-payment-count: u0 } 
      (map-get? policy-payment-counter { policy-id: validated-policy-id })))
    (next-payment-number (+ (get total-payment-count current-payment-data) u1))
  )
    ;; Additional Input Validation
    (asserts! (> target-policy-id u0) ERROR-POLICY-NOT-EXISTS)
    (asserts! (> payment-amount u0) ERROR-INVALID-PREMIUM-AMOUNT)
    
    (match policy-validation-result
      policy-data (begin
        ;; Validate Payment Amount Meets Minimum
        (asserts! (>= validated-payment-amount (get monthly-premium-required policy-data)) 
                  ERROR-INSUFFICIENT-PREMIUM-PAYMENT)
        
        ;; Execute STX Transfer to Contract
        (try! (stx-transfer? validated-payment-amount tx-sender (as-contract tx-sender)))
        
        ;; Record Payment Transaction
        (map-set premium-payment-history
          { policy-id: validated-policy-id, payment-transaction-number: next-payment-number }
          {
            payment-amount-stx: validated-payment-amount,
            payment-block-height: stacks-block-height,
            payment-sender-address: tx-sender,
            payment-timestamp-block: stacks-block-height
          }
        )
        
        ;; Update Payment Counter
        (map-set policy-payment-counter
          { policy-id: validated-policy-id }
          { total-payment-count: next-payment-number }
        )
        
        ;; Update Policy Total Premiums
        (map-set insurance-policy-storage
          { policy-id: validated-policy-id }
          (merge policy-data { 
            total-premiums-collected: (+ (get total-premiums-collected policy-data) validated-payment-amount) 
          })
        )
        
        ;; Update Contract Balance
        (var-set total-contract-stx-balance (+ (var-get total-contract-stx-balance) validated-payment-amount))
        
        (ok {
          payment-transaction-id: next-payment-number,
          processed-amount-stx: validated-payment-amount,
          total-premiums-paid-stx: (+ (get total-premiums-collected policy-data) validated-payment-amount)
        })
      )
      error-result (err error-result)
    )
  )
)

;; Cancel Insurance Policy
(define-public (cancel-policy (target-policy-id uint))
  (let (
    ;; Input Validation
    (validated-policy-id (if (> target-policy-id u0) target-policy-id u0))
    (policy-data-option (map-get? insurance-policy-storage { policy-id: validated-policy-id }))
  )
    ;; Additional Input Validation
    (asserts! (> target-policy-id u0) ERROR-POLICY-NOT-EXISTS)
    
    (match policy-data-option
      policy-data (begin
        ;; Verify Caller Authorization
        (asserts! (is-eq tx-sender (get policy-holder-address policy-data)) 
                  ERROR-UNAUTHORIZED-ACCESS-DENIED)
        ;; Verify Policy Not Already Cancelled
        (asserts! (not (is-eq (get current-policy-status policy-data) POLICY-STATUS-CANCELLED)) 
                  ERROR-POLICY-ALREADY-CANCELLED)
        
        ;; Update Policy Status
        (map-set insurance-policy-storage
          { policy-id: validated-policy-id }
          (merge policy-data { current-policy-status: POLICY-STATUS-CANCELLED })
        )
        
        (ok { 
          cancelled-policy-id: validated-policy-id,
          cancellation-status: "successfully-cancelled",
          cancellation-block-height: stacks-block-height
        })
      )
      ERROR-POLICY-NOT-EXISTS
    )
  )
)

;; CLAIMS MANAGEMENT FUNCTIONS
;; Submit Insurance Claim
(define-public (submit-claim 
  (target-policy-id uint) 
  (claim-amount uint) 
  (description (string-ascii 500)))
  (let (
    ;; Input Validation
    (validated-policy-id (if (> target-policy-id u0) target-policy-id u0))
    (validated-claim-amount (if (> claim-amount u0) claim-amount u0))
    (validated-description (if (> (len description) u0) description ""))
    (policy-validation-result (validate-policy-active-status validated-policy-id))
    (new-claim-id (var-get next-available-claim-id))
  )
    ;; Additional Input Validation
    (asserts! (> target-policy-id u0) ERROR-POLICY-NOT-EXISTS)
    (asserts! (> claim-amount u0) ERROR-INVALID-CLAIM-AMOUNT)
    (asserts! (> (len description) u0) ERROR-INVALID-CLAIM-AMOUNT)
    
    (match policy-validation-result
      policy-data (begin
        ;; Verify Claim Submitter Authorization
        (asserts! (is-eq tx-sender (get policy-holder-address policy-data)) 
                  ERROR-UNAUTHORIZED-ACCESS-DENIED)
        ;; Verify Claim Amount Within Coverage Limit
        (asserts! (<= validated-claim-amount (get maximum-coverage-amount policy-data)) 
                  ERROR-INVALID-CLAIM-AMOUNT)
        
        ;; Create Claim Record
        (map-set insurance-claim-storage
          { claim-id: new-claim-id }
          {
            related-policy-id: validated-policy-id,
            claim-submitter-address: tx-sender,
            requested-claim-amount: validated-claim-amount,
            claim-description: validated-description,
            current-claim-status: CLAIM-STATUS-PENDING-REVIEW,
            claim-submission-block-height: stacks-block-height,
            claim-processing-block-height: none,
            claim-processor-address: none
          }
        )
        
        ;; Update Global State
        (var-set next-available-claim-id (+ new-claim-id u1))
        (var-set total-submitted-claims-counter (+ (var-get total-submitted-claims-counter) u1))
        
        (ok {
          submitted-claim-id: new-claim-id,
          related-policy-id: validated-policy-id,
          requested-amount-stx: validated-claim-amount,
          submission-block-height: stacks-block-height
        })
      )
      error-result (err error-result)
    )
  )
)

;; Process Insurance Claim (Admin Function)
(define-public (process-claim (target-claim-id uint) (approve-claim bool))
  (let (
    ;; Input Validation
    (validated-claim-id (if (> target-claim-id u0) target-claim-id u0))
    (claim-data-option (map-get? insurance-claim-storage { claim-id: validated-claim-id }))
  )
    ;; Additional Input Validation
    (asserts! (> target-claim-id u0) ERROR-CLAIM-NOT-EXISTS)
    ;; Verify Contract Owner Authorization
    (asserts! (is-contract-owner tx-sender) ERROR-UNAUTHORIZED-ACCESS-DENIED)
    
    (match claim-data-option
      claim-data (begin
        ;; Verify Claim Still Pending
        (asserts! (is-eq (get current-claim-status claim-data) CLAIM-STATUS-PENDING-REVIEW) 
                  ERROR-CLAIM-ALREADY-PROCESSED)
        
        (if approve-claim
          ;; CLAIM APPROVAL PROCESS
          (begin
            ;; Verify Contract Has Sufficient Balance
            (asserts! (>= (var-get total-contract-stx-balance) (get requested-claim-amount claim-data)) 
                      ERROR-INSUFFICIENT-CONTRACT-BALANCE)
            
            ;; Execute Payout Transfer
            (try! (as-contract (stx-transfer? 
              (get requested-claim-amount claim-data) 
              tx-sender 
              (get claim-submitter-address claim-data))))
            
            ;; Update Contract Balance
            (var-set total-contract-stx-balance 
              (- (var-get total-contract-stx-balance) (get requested-claim-amount claim-data)))
            
            ;; Update Claim Status to Paid
            (map-set insurance-claim-storage
              { claim-id: validated-claim-id }
              (merge claim-data {
                current-claim-status: CLAIM-STATUS-PAID-COMPLETED,
                claim-processing-block-height: (some stacks-block-height),
                claim-processor-address: (some tx-sender)
              })
            )
            
            (ok {
              processed-claim-id: validated-claim-id,
              processing-result: "claim-approved-and-paid",
              payout-amount-stx: (get requested-claim-amount claim-data),
              processing-block-height: stacks-block-height
            })
          )
          ;; CLAIM REJECTION PROCESS
          (begin
            (map-set insurance-claim-storage
              { claim-id: validated-claim-id }
              (merge claim-data {
                current-claim-status: CLAIM-STATUS-REJECTED-DENIED,
                claim-processing-block-height: (some stacks-block-height),
                claim-processor-address: (some tx-sender)
              })
            )
            
            (ok {
              processed-claim-id: validated-claim-id,
              processing-result: "claim-rejected-denied",
              payout-amount-stx: u0,
              processing-block-height: stacks-block-height
            })
          )
        )
      )
      ERROR-CLAIM-NOT-EXISTS
    )
  )
)

;; ADMINISTRATIVE FUNCTIONS
;; Emergency Contract Fund Withdrawal
(define-public (emergency-withdraw-funds (withdrawal-amount uint))
  (begin
    ;; Verify Contract Owner Authorization
    (asserts! (is-contract-owner tx-sender) ERROR-UNAUTHORIZED-ACCESS-DENIED)
    ;; Verify Sufficient Contract Balance
    (asserts! (<= withdrawal-amount (var-get total-contract-stx-balance)) 
              ERROR-INSUFFICIENT-CONTRACT-BALANCE)
    
    ;; Execute Emergency Withdrawal
    (try! (as-contract (stx-transfer? withdrawal-amount tx-sender CONTRACT-OWNER-ADDRESS)))
    
    ;; Update Contract Balance
    (var-set total-contract-stx-balance (- (var-get total-contract-stx-balance) withdrawal-amount))
    
    (ok {
      withdrawn-amount-stx: withdrawal-amount,
      remaining-balance-stx: (var-get total-contract-stx-balance),
      withdrawal-block-height: stacks-block-height
    })
  )
)

;; READ-ONLY QUERY FUNCTIONS
;; Get Complete Policy Information
(define-read-only (get-policy-details (policy-id uint))
  (map-get? insurance-policy-storage { policy-id: policy-id })
)

;; Get Complete Claim Information
(define-read-only (get-claim-details (claim-id uint))
  (map-get? insurance-claim-storage { claim-id: claim-id })
)

;; Get Contract Financial Overview
(define-read-only (get-contract-overview)
  {
    total-balance-stx: (var-get total-contract-stx-balance),
    total-policies-created: (var-get total-created-policies-counter),
    total-claims-submitted: (var-get total-submitted-claims-counter),
    next-policy-id: (var-get next-available-policy-id),
    next-claim-id: (var-get next-available-claim-id)
  }
)

;; Get Premium Payment Transaction Details
(define-read-only (get-payment-details (policy-id uint) (payment-number uint))
  (map-get? premium-payment-history { 
    policy-id: policy-id, 
    payment-transaction-number: payment-number 
  })
)

;; Get Policy Payment Statistics
(define-read-only (get-payment-statistics (policy-id uint))
  (default-to { total-payment-count: u0 } 
    (map-get? policy-payment-counter { policy-id: policy-id }))
)

;; Check Policy Active Status
(define-read-only (is-policy-active (policy-id uint))
  (match (map-get? insurance-policy-storage { policy-id: policy-id })
    policy-data (and 
      (is-eq (get current-policy-status policy-data) POLICY-STATUS-ACTIVE)
      (< stacks-block-height (get policy-end-block-height policy-data)))
    false
  )
)

;; Get Policy Holder Address
(define-read-only (get-policy-holder (policy-id uint))
  (match (map-get? insurance-policy-storage { policy-id: policy-id })
    policy-data (some (get policy-holder-address policy-data))
    none
  )
)

;; Get Comprehensive Policy Summary
(define-read-only (get-policy-summary (policy-id uint))
  (match (map-get? insurance-policy-storage { policy-id: policy-id })
    policy-data (some {
      policy-id: policy-id,
      holder-address: (get policy-holder-address policy-data),
      coverage-amount-stx: (get maximum-coverage-amount policy-data),
      monthly-premium-stx: (get monthly-premium-required policy-data),
      total-premiums-paid-stx: (get total-premiums-collected policy-data),
      status: (get current-policy-status policy-data),
      is-active: (and 
        (is-eq (get current-policy-status policy-data) POLICY-STATUS-ACTIVE)
        (< stacks-block-height (get policy-end-block-height policy-data))),
      remaining-blocks: (if (> (get policy-end-block-height policy-data) stacks-block-height)
        (- (get policy-end-block-height policy-data) stacks-block-height)
        u0)
    })
    none
  )
)