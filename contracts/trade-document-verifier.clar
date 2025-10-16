;; Title: Trade Document Verifier
;; Description: Verify trade documents and shipping papers, validate authenticity, ensure regulatory compliance,
;;              track document flow, and prevent fraud in international transactions
;; Written by: Decentralized Trade Finance Facilitation Platform

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u500))
(define-constant ERR-DOCUMENT-NOT-FOUND (err u501))
(define-constant ERR-INVALID-DOCUMENT (err u502))
(define-constant ERR-ALREADY-VERIFIED (err u503))
(define-constant ERR-COMPLIANCE-FAILED (err u504))
(define-constant ERR-FRAUD-DETECTED (err u505))

;; Document Types
(define-constant DOC-BILL-OF-LADING u0)
(define-constant DOC-INVOICE u1)
(define-constant DOC-PACKING-LIST u2)
(define-constant DOC-CERTIFICATE-ORIGIN u3)
(define-constant DOC-LETTER-OF-CREDIT u4)

;; Status Constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-VERIFIED u1)
(define-constant STATUS-REJECTED u2)
(define-constant STATUS-UNDER-REVIEW u3)

;; Variables
(define-data-var document-id-nonce uint u0)
(define-data-var total-documents uint u0)
(define-data-var total-verified uint u0)

;; Maps
(define-map trade-documents uint {
    document-type: uint,
    issuer: principal,
    beneficiary: principal,
    document-hash: (buff 32),
    content-summary: (string-ascii 256),
    issue-date: uint,
    expiry-date: uint,
    value-amount: uint,
    currency-code: (string-ascii 3),
    status: uint,
    verified-by: (optional principal),
    verification-date: (optional uint),
    compliance-flags: (list 5 bool),
    fraud-score: uint,
    related-transaction: (optional uint)
})

(define-map verification-history uint (list 10 {
    verifier: principal,
    timestamp: uint,
    action: uint, ;; 0=submitted, 1=verified, 2=rejected, 3=flagged
    notes: (string-ascii 256)
}))

(define-map authorized-verifiers principal {
    name: (string-ascii 64),
    license-number: (string-ascii 32),
    jurisdiction: (string-ascii 16),
    verification-count: uint,
    accuracy-rating: uint,
    active: bool
})

;; Public Functions

;; Submit document for verification
(define-public (submit-document
    (document-type uint)
    (beneficiary principal)
    (document-hash (buff 32))
    (content-summary (string-ascii 256))
    (expiry-date uint)
    (value-amount uint)
    (currency-code (string-ascii 3)))
    (let (
        (doc-id (+ (var-get document-id-nonce) u1))
        (current-block burn-block-height)
    )
    (asserts! (<= document-type DOC-LETTER-OF-CREDIT) ERR-INVALID-DOCUMENT)
    (asserts! (> expiry-date current-block) ERR-INVALID-DOCUMENT)
    
    (map-set trade-documents doc-id {
        document-type: document-type,
        issuer: tx-sender,
        beneficiary: beneficiary,
        document-hash: document-hash,
        content-summary: content-summary,
        issue-date: current-block,
        expiry-date: expiry-date,
        value-amount: value-amount,
        currency-code: currency-code,
        status: STATUS-PENDING,
        verified-by: none,
        verification-date: none,
        compliance-flags: (list false false false false false),
        fraud-score: u0,
        related-transaction: none
    })
    
    (var-set document-id-nonce doc-id)
    (var-set total-documents (+ (var-get total-documents) u1))
    (ok doc-id)
))

;; Verify document authenticity
(define-public (verify-document
    (doc-id uint)
    (compliance-flags (list 5 bool))
    (fraud-score uint)
    (verification-notes (string-ascii 256)))
    (let (
        (document (unwrap! (map-get? trade-documents doc-id) ERR-DOCUMENT-NOT-FOUND))
        (verifier-info (unwrap! (map-get? authorized-verifiers tx-sender) ERR-UNAUTHORIZED))
        (current-block burn-block-height)
    )
    (asserts! (get active verifier-info) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status document) STATUS-PENDING) ERR-ALREADY-VERIFIED)
    
    (let (
        (verification-status (if (and (< fraud-score u50) (fold check-compliance compliance-flags true))
            STATUS-VERIFIED
            STATUS-REJECTED))
    )
    
    (map-set trade-documents doc-id (merge document {
        status: verification-status,
        verified-by: (some tx-sender),
        verification-date: (some current-block),
        compliance-flags: compliance-flags,
        fraud-score: fraud-score
    }))
    
    ;; Update verifier stats
    (map-set authorized-verifiers tx-sender (merge verifier-info {
        verification-count: (+ (get verification-count verifier-info) u1)
    }))
    
    ;; Update verification count if verified
    (if (is-eq verification-status STATUS-VERIFIED)
        (var-set total-verified (+ (var-get total-verified) u1))
        true)
    
    (ok verification-status)
    )
))

;; Register as authorized verifier
(define-public (register-verifier
    (name (string-ascii 64))
    (license-number (string-ascii 32))
    (jurisdiction (string-ascii 16)))
    (begin
    (asserts! (is-none (map-get? authorized-verifiers tx-sender)) ERR-ALREADY-VERIFIED)
    
    (map-set authorized-verifiers tx-sender {
        name: name,
        license-number: license-number,
        jurisdiction: jurisdiction,
        verification-count: u0,
        accuracy-rating: u800, ;; Start with 80%
        active: false ;; Requires approval
    })
    
    (ok true)
))

;; Cross-reference documents
(define-public (link-documents
    (primary-doc-id uint)
    (secondary-doc-id uint))
    (let (
        (primary-doc (unwrap! (map-get? trade-documents primary-doc-id) ERR-DOCUMENT-NOT-FOUND))
        (secondary-doc (unwrap! (map-get? trade-documents secondary-doc-id) ERR-DOCUMENT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get issuer primary-doc))
                  (is-eq tx-sender (get beneficiary primary-doc))) ERR-UNAUTHORIZED)
    
    (map-set trade-documents primary-doc-id (merge primary-doc {
        related-transaction: (some secondary-doc-id)
    }))
    
    (ok true)
))

;; Check document compliance
(define-public (check-document-compliance
    (doc-id uint))
    (let (
        (document (unwrap! (map-get? trade-documents doc-id) ERR-DOCUMENT-NOT-FOUND))
    )
    ;; Simplified compliance check
    (let (
        (is-compliant (and (> (get expiry-date document) burn-block-height)
                          (< (get fraud-score document) u30)
                          (is-eq (get status document) STATUS-VERIFIED)))
    )
    (ok is-compliant)
    )
))

;; Read Only Functions

(define-read-only (get-document (doc-id uint))
    (map-get? trade-documents doc-id)
)

(define-read-only (get-verifier (verifier-principal principal))
    (map-get? authorized-verifiers verifier-principal)
)

(define-read-only (get-platform-stats)
    {
        total-documents: (var-get total-documents),
        total-verified: (var-get total-verified),
        verification-rate: (if (> (var-get total-documents) u0)
            (/ (* (var-get total-verified) u10000) (var-get total-documents))
            u0)
    }
)

;; Private Functions

(define-private (check-compliance (flag bool) (accumulator bool))
    (and flag accumulator)
)

(define-private (calculate-fraud-risk
    (document-type uint)
    (value-amount uint)
    (issuer-history uint))
    ;; Simplified risk calculation
    (if (> value-amount u1000000) ;; High value transactions
        u25
        u10)
)

