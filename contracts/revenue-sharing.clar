
;; title: revenue-sharing
;; version: 1.0.0
;; summary: Revenue sharing contract for content creators
;; description: Manages transparent revenue distribution between creators, platforms, and contributors

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-PERCENTAGE (err u101))
(define-constant ERR-CONTENT-NOT-FOUND (err u102))
(define-constant ERR-INSUFFICIENT-FUNDS (err u103))
(define-constant ERR-ALREADY-EXISTS (err u104))
(define-constant MAX-PERCENTAGE u10000) ;; 100% in basis points

;; data vars
(define-data-var content-id-counter uint u0)

;; data maps
(define-map content-revenue
  { content-id: uint }
  {
    creator: principal,
    platform-share: uint,
    contributor-share: uint,
    creator-share: uint,
    total-earned: uint,
    is-active: bool
  }
)

(define-map revenue-withdrawals
  { content-id: uint, recipient: principal }
  { amount-withdrawn: uint }
)

(define-map content-contributors
  { content-id: uint, contributor: principal }
  { contribution-percentage: uint, is-active: bool }
)

;; public functions

;; Register new content with revenue split configuration
(define-public (register-content (creator principal) (platform-share uint) (contributor-share uint) (creator-share uint))
  (let
    (
      (content-id (+ (var-get content-id-counter) u1))
      (total-share (+ (+ platform-share contributor-share) creator-share))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq total-share MAX-PERCENTAGE) ERR-INVALID-PERCENTAGE)
    
    (map-set content-revenue
      { content-id: content-id }
      {
        creator: creator,
        platform-share: platform-share,
        contributor-share: contributor-share,
        creator-share: creator-share,
        total-earned: u0,
        is-active: true
      }
    )
    
    (var-set content-id-counter content-id)
    (ok content-id)
  )
)

;; Add contributor to content
(define-public (add-contributor (content-id uint) (contributor principal) (percentage uint))
  (let
    (
      (content-data (unwrap! (map-get? content-revenue { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get creator content-data)) (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
    (asserts! (<= percentage (get contributor-share content-data)) ERR-INVALID-PERCENTAGE)
    
    (map-set content-contributors
      { content-id: content-id, contributor: contributor }
      { contribution-percentage: percentage, is-active: true }
    )
    
    (ok true)
  )
)

;; Distribute revenue for content
(define-public (distribute-revenue (content-id uint))
  (let
    (
      (content-data (unwrap! (map-get? content-revenue { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
      (revenue-amount (stx-get-balance (as-contract tx-sender)))
      (platform-amount (/ (* revenue-amount (get platform-share content-data)) MAX-PERCENTAGE))
      (contributor-amount (/ (* revenue-amount (get contributor-share content-data)) MAX-PERCENTAGE))
      (creator-amount (/ (* revenue-amount (get creator-share content-data)) MAX-PERCENTAGE))
    )
    (asserts! (get is-active content-data) ERR-NOT-AUTHORIZED)
    (asserts! (> revenue-amount u0) ERR-INSUFFICIENT-FUNDS)
    
    ;; Update total earned
    (map-set content-revenue
      { content-id: content-id }
      (merge content-data { total-earned: (+ (get total-earned content-data) revenue-amount) })
    )
    
    ;; Transfer creator share
    (try! (as-contract (stx-transfer? creator-amount tx-sender (get creator content-data))))
    
    ;; Transfer platform share to contract owner
    (try! (as-contract (stx-transfer? platform-amount tx-sender CONTRACT-OWNER)))
    
    (ok {
      platform-share: platform-amount,
      creator-share: creator-amount,
      contributor-share: contributor-amount,
      total-distributed: revenue-amount
    })
  )
)

;; Withdraw earnings for contributor
(define-public (withdraw-contributor-earnings (content-id uint))
  (let
    (
      (content-data (unwrap! (map-get? content-revenue { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
      (contributor-data (unwrap! (map-get? content-contributors { content-id: content-id, contributor: tx-sender }) ERR-NOT-AUTHORIZED))
      (withdrawal-key { content-id: content-id, recipient: tx-sender })
      (previous-withdrawal (default-to u0 (get amount-withdrawn (map-get? revenue-withdrawals withdrawal-key))))
      (total-earned (get total-earned content-data))
      (contributor-total (/ (* total-earned (get contributor-share content-data)) MAX-PERCENTAGE))
      (contributor-earned (/ (* contributor-total (get contribution-percentage contributor-data)) MAX-PERCENTAGE))
      (available-amount (- contributor-earned previous-withdrawal))
    )
    (asserts! (get is-active contributor-data) ERR-NOT-AUTHORIZED)
    (asserts! (> available-amount u0) ERR-INSUFFICIENT-FUNDS)
    
    ;; Update withdrawal record
    (map-set revenue-withdrawals
      withdrawal-key
      { amount-withdrawn: (+ previous-withdrawal available-amount) }
    )
    
    ;; Transfer funds
    (try! (as-contract (stx-transfer? available-amount tx-sender tx-sender)))
    
    (ok available-amount)
  )
)

;; Toggle content active status
(define-public (toggle-content-status (content-id uint))
  (let
    (
      (content-data (unwrap! (map-get? content-revenue { content-id: content-id }) ERR-CONTENT-NOT-FOUND))
    )
    (asserts! (or (is-eq tx-sender (get creator content-data)) (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
    
    (map-set content-revenue
      { content-id: content-id }
      (merge content-data { is-active: (not (get is-active content-data)) })
    )
    
    (ok (not (get is-active content-data)))
  )
)

;; read only functions

;; Get content revenue information
(define-read-only (get-content-info (content-id uint))
  (map-get? content-revenue { content-id: content-id })
)

;; Get contributor information
(define-read-only (get-contributor-info (content-id uint) (contributor principal))
  (map-get? content-contributors { content-id: content-id, contributor: contributor })
)

;; Get withdrawal history
(define-read-only (get-withdrawal-info (content-id uint) (recipient principal))
  (default-to u0 (get amount-withdrawn (map-get? revenue-withdrawals { content-id: content-id, recipient: recipient })))
)

;; Calculate available earnings for contributor
(define-read-only (get-available-earnings (content-id uint) (contributor principal))
  (match (map-get? content-revenue { content-id: content-id })
    content-data
    (match (map-get? content-contributors { content-id: content-id, contributor: contributor })
      contributor-data
      (let
        (
          (previous-withdrawal (get-withdrawal-info content-id contributor))
          (total-earned (get total-earned content-data))
          (contributor-total (/ (* total-earned (get contributor-share content-data)) MAX-PERCENTAGE))
          (contributor-earned (/ (* contributor-total (get contribution-percentage contributor-data)) MAX-PERCENTAGE))
        )
        (- contributor-earned previous-withdrawal)
      )
      u0
    )
    u0
  )
)

;; Get current content counter
(define-read-only (get-content-counter)
  (var-get content-id-counter)
)

;; private functions
;;

