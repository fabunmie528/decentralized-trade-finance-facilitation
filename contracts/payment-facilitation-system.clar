;; Title: Payment Facilitation System
;; Description: Facilitate cross-border payments and trade settlements, manage currency exchanges,
;;              coordinate with banks, track payment status, and ensure timely transaction completion
;; Written by: Decentralized Trade Finance Facilitation Platform

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u600))
(define-constant ERR-PAYMENT-NOT-FOUND (err u601))
(define-constant ERR-INSUFFICIENT-FUNDS (err u602))
(define-constant ERR-INVALID-CURRENCY (err u603))
(define-constant ERR-PAYMENT-EXPIRED (err u604))
(define-constant ERR-ALREADY-PROCESSED (err u605))

;; Payment Status
(define-constant STATUS-INITIATED u0)
(define-constant STATUS-PROCESSING u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-FAILED u3)
(define-constant STATUS-DISPUTED u4)

;; Payment Types
(define-constant TYPE-LETTER-OF-CREDIT u0)
(define-constant TYPE-DOCUMENTARY-COLLECTION u1)
(define-constant TYPE-OPEN-ACCOUNT u2)
(define-constant TYPE-CASH-ADVANCE u3)

;; Variables
(define-data-var payment-id-nonce uint u0)
(define-data-var total-payments uint u0)
(define-data-var total-volume uint u0)
(define-data-var platform-fee-rate uint u100) ;; 1% in basis points

;; Maps
(define-map payments uint {
    payment-type: uint,
    payer: principal,
    beneficiary: principal,
    amount: uint,
    currency: (string-ascii 3),
    exchange-rate: uint, ;; Rate * 10000
    usd-equivalent: uint,
    status: uint,
    created-at: uint,
    due-date: uint,
    processed-at: (optional uint),
    bank-reference: (optional (string-ascii 32)),
    swift-code: (optional (string-ascii 11)),
    related-documents: (list 5 uint),
    compliance-checked: bool,
    risk-score: uint
})

(define-map letters-of-credit uint {
    payment-id: uint,
    issuing-bank: principal,
    advising-bank: (optional principal),
    applicant: principal,
    beneficiary: principal,
    credit-amount: uint,
    currency: (string-ascii 3),
    expiry-date: uint,
    presentation-period: uint,
    documents-required: (list 5 (string-ascii 64)),
    partial-shipments: bool,
    transhipment: bool,
    confirmation-required: bool,
    status: uint,
    amendment-count: uint
})

(define-map currency-rates (string-ascii 3) {
    usd-rate: uint, ;; Rate * 10000
    last-updated: uint,
    volatility: uint,
    daily-volume: uint
})

(define-map bank-networks principal {
    bank-name: (string-ascii 64),
    swift-code: (string-ascii 11),
    country: (string-ascii 16),
    supported-currencies: (list 10 (string-ascii 3)),
    processing-fee: uint,
    average-processing-time: uint,
    reliability-score: uint,
    active: bool
})

;; Public Functions

;; Initiate cross-border payment
(define-public (initiate-payment
    (payment-type uint)
    (beneficiary principal)
    (amount uint)
    (currency (string-ascii 3))
    (due-date uint)
    (related-documents (list 5 uint)))
    (let (
        (payment-id (+ (var-get payment-id-nonce) u1))
        (current-block burn-block-height)
        (currency-info (unwrap! (map-get? currency-rates currency) ERR-INVALID-CURRENCY))
        (usd-equivalent (/ (* amount (get usd-rate currency-info)) u10000))
    )
    (asserts! (<= payment-type TYPE-CASH-ADVANCE) ERR-INVALID-CURRENCY)
    (asserts! (> due-date current-block) ERR-PAYMENT-EXPIRED)
    (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
    
    (map-set payments payment-id {
        payment-type: payment-type,
        payer: tx-sender,
        beneficiary: beneficiary,
        amount: amount,
        currency: currency,
        exchange-rate: (get usd-rate currency-info),
        usd-equivalent: usd-equivalent,
        status: STATUS-INITIATED,
        created-at: current-block,
        due-date: due-date,
        processed-at: none,
        bank-reference: none,
        swift-code: none,
        related-documents: related-documents,
        compliance-checked: false,
        risk-score: u0
    })
    
    (var-set payment-id-nonce payment-id)
    (var-set total-payments (+ (var-get total-payments) u1))
    (var-set total-volume (+ (var-get total-volume) usd-equivalent))
    (ok payment-id)
))

;; Issue Letter of Credit
(define-public (issue-letter-of-credit
    (payment-id uint)
    (applicant principal)
    (beneficiary principal)
    (credit-amount uint)
    (currency (string-ascii 3))
    (expiry-date uint)
    (documents-required (list 5 (string-ascii 64))))
    (let (
        (payment (unwrap! (map-get? payments payment-id) ERR-PAYMENT-NOT-FOUND))
        (current-block burn-block-height)
    )
    (asserts! (is-eq (get payment-type payment) TYPE-LETTER-OF-CREDIT) ERR-UNAUTHORIZED)
    (asserts! (is-eq tx-sender (get payer payment)) ERR-UNAUTHORIZED)
    
    (map-set letters-of-credit payment-id {
        payment-id: payment-id,
        issuing-bank: tx-sender,
        advising-bank: none,
        applicant: applicant,
        beneficiary: beneficiary,
        credit-amount: credit-amount,
        currency: currency,
        expiry-date: expiry-date,
        presentation-period: u2160, ;; 15 days default
        documents-required: documents-required,
        partial-shipments: true,
        transhipment: true,
        confirmation-required: false,
        status: STATUS-INITIATED,
        amendment-count: u0
    })
    
    (ok true)
))

;; Process payment through banking network
(define-public (process-payment
    (payment-id uint)
    (bank-reference (string-ascii 32))
    (swift-code (string-ascii 11)))
    (let (
        (payment (unwrap! (map-get? payments payment-id) ERR-PAYMENT-NOT-FOUND))
        (bank-info (unwrap! (map-get? bank-networks tx-sender) ERR-UNAUTHORIZED))
        (current-block burn-block-height)
    )
    (asserts! (get active bank-info) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status payment) STATUS-INITIATED) ERR-ALREADY-PROCESSED)
    (asserts! (< current-block (get due-date payment)) ERR-PAYMENT-EXPIRED)
    
    ;; Transfer payment amount (simplified)
    (try! (stx-transfer? (get amount payment) (get payer payment) (get beneficiary payment)))
    
    ;; Update payment status
    (map-set payments payment-id (merge payment {
        status: STATUS-PROCESSING,
        processed-at: (some current-block),
        bank-reference: (some bank-reference),
        swift-code: (some swift-code)
    }))
    
    (ok true)
))

;; Complete payment settlement
(define-public (complete-settlement
    (payment-id uint))
    (let (
        (payment (unwrap! (map-get? payments payment-id) ERR-PAYMENT-NOT-FOUND))
    )
    (asserts! (is-eq (get status payment) STATUS-PROCESSING) ERR-ALREADY-PROCESSED)
    (asserts! (or (is-eq tx-sender (get payer payment))
                  (is-eq tx-sender (get beneficiary payment))) ERR-UNAUTHORIZED)
    
    (map-set payments payment-id (merge payment {
        status: STATUS-COMPLETED
    }))
    
    (ok true)
))

;; Update currency exchange rates
(define-public (update-exchange-rate
    (currency (string-ascii 3))
    (new-rate uint)
    (volatility uint))
    (let (
        (current-rate (default-to {
            usd-rate: u10000,
            last-updated: u0,
            volatility: u0,
            daily-volume: u0
        } (map-get? currency-rates currency)))
    )
    (map-set currency-rates currency (merge current-rate {
        usd-rate: new-rate,
        last-updated: burn-block-height,
        volatility: volatility
    }))
    
    (ok true)
))

;; Register banking network partner
(define-public (register-bank
    (bank-name (string-ascii 64))
    (swift-code (string-ascii 11))
    (country (string-ascii 16))
    (supported-currencies (list 10 (string-ascii 3)))
    (processing-fee uint))
    (begin
    (asserts! (is-none (map-get? bank-networks tx-sender)) ERR-ALREADY-PROCESSED)
    
    (map-set bank-networks tx-sender {
        bank-name: bank-name,
        swift-code: swift-code,
        country: country,
        supported-currencies: supported-currencies,
        processing-fee: processing-fee,
        average-processing-time: u2880, ;; 2 days default
        reliability-score: u8000, ;; 80% default
        active: false ;; Requires approval
    })
    
    (ok true)
))

;; Check payment compliance
(define-public (verify-compliance
    (payment-id uint)
    (aml-check bool)
    (sanctions-check bool)
    (kyc-verified bool))
    (let (
        (payment (unwrap! (map-get? payments payment-id) ERR-PAYMENT-NOT-FOUND))
        (compliance-score (+ (if aml-check u33 u0) (+ (if sanctions-check u33 u0) (if kyc-verified u34 u0))))
    )
    (map-set payments payment-id (merge payment {
        compliance-checked: true,
        risk-score: (- u100 compliance-score)
    }))
    
    (ok compliance-score)
))

;; Read Only Functions

(define-read-only (get-payment (payment-id uint))
    (map-get? payments payment-id)
)

(define-read-only (get-letter-of-credit (payment-id uint))
    (map-get? letters-of-credit payment-id)
)

(define-read-only (get-currency-rate (currency (string-ascii 3)))
    (map-get? currency-rates currency)
)

(define-read-only (get-bank-info (bank-principal principal))
    (map-get? bank-networks bank-principal)
)

(define-read-only (get-platform-metrics)
    {
        total-payments: (var-get total-payments),
        total-volume: (var-get total-volume),
        platform-fee-rate: (var-get platform-fee-rate)
    }
)

;; Private Functions

(define-private (calculate-exchange-amount
    (amount uint)
    (from-rate uint)
    (to-rate uint))
    (/ (* amount to-rate) from-rate)
)

(define-private (assess-payment-risk
    (amount uint)
    (currency (string-ascii 3))
    (beneficiary-history uint))
    ;; Simplified risk assessment
    (if (> amount u100000) ;; High-value transactions
        u30
        u10)
)

