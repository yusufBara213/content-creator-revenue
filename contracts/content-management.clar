
;; title: content-management
;; version: 1.0.0
;; summary: Content management system for creators
;; description: Manages content metadata, licensing, and creator verification

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-CONTENT-NOT-FOUND (err u201))
(define-constant ERR-CONTENT-EXISTS (err u202))
(define-constant ERR-INVALID-CREATOR (err u203))
(define-constant ERR-CONTENT-INACTIVE (err u204))

;; data vars
(define-data-var content-counter uint u0)
(define-data-var platform-fee uint u500) ;; 5% in basis points

;; data maps
(define-map content-registry
  { content-hash: (buff 32) }
  {
    content-id: uint,
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    license-type: (string-ascii 50),
    created-at: uint,
    is-active: bool,
    total-views: uint,
    verified: bool
  }
)

(define-map creator-profiles
  { creator: principal }
  {
    display-name: (string-ascii 50),
    bio: (string-ascii 200),
    verified: bool,
    total-content: uint,
    joined-at: uint,
    is-active: bool
  }
)

(define-map content-views
  { content-hash: (buff 32), viewer: principal }
  { view-count: uint, last-viewed: uint }
)

(define-map content-licenses
  { content-hash: (buff 32) }
  {
    commercial-use: bool,
    derivative-works: bool,
    attribution-required: bool,
    license-fee: uint
  }
)

;; public functions

;; Register creator profile
(define-public (register-creator (display-name (string-ascii 50)) (bio (string-ascii 200)))
  (let
    (
      (creator tx-sender)
      (current-time u0)
    )
    (asserts! (is-none (map-get? creator-profiles { creator: creator })) ERR-CONTENT-EXISTS)
    
    (map-set creator-profiles
      { creator: creator }
      {
        display-name: display-name,
        bio: bio,
        verified: false,
        total-content: u0,
        joined-at: current-time,
        is-active: true
      }
    )
    
    (ok true)
  )
)

;; Create new content
(define-public (create-content 
    (content-hash (buff 32))
    (title (string-ascii 100))
    (description (string-ascii 500))
    (license-type (string-ascii 50))
    (commercial-use bool)
    (derivative-works bool)
    (attribution-required bool)
    (license-fee uint)
  )
  (let
    (
      (creator tx-sender)
      (content-id (+ (var-get content-counter) u1))
      (current-time u0)
      (creator-profile (unwrap! (map-get? creator-profiles { creator: creator }) ERR-INVALID-CREATOR))
    )
    (asserts! (is-none (map-get? content-registry { content-hash: content-hash })) ERR-CONTENT-EXISTS)
    (asserts! (get is-active creator-profile) ERR-NOT-AUTHORIZED)
    
    ;; Register content
    (map-set content-registry
      { content-hash: content-hash }
      {
        content-id: content-id,
        creator: creator,
        title: title,
        description: description,
        license-type: license-type,
        created-at: current-time,
        is-active: true,
        total-views: u0,
        verified: false
      }
    )
    
    ;; Set license terms
    (map-set content-licenses
      { content-hash: content-hash }
      {
        commercial-use: commercial-use,
        derivative-works: derivative-works,
        attribution-required: attribution-required,
        license-fee: license-fee
      }
    )
    
    ;; Update creator profile
    (map-set creator-profiles
      { creator: creator }
      (merge creator-profile { total-content: (+ (get total-content creator-profile) u1) })
    )
    
    (var-set content-counter content-id)
    (ok content-id)
  )
)

;; Record content view
(define-public (record-view (content-hash (buff 32)))
  (let
    (
      (viewer tx-sender)
      (content-data (unwrap! (map-get? content-registry { content-hash: content-hash }) ERR-CONTENT-NOT-FOUND))
      (view-key { content-hash: content-hash, viewer: viewer })
      (current-views (default-to { view-count: u0, last-viewed: u0 } (map-get? content-views view-key)))
      (current-time u0)
    )
    (asserts! (get is-active content-data) ERR-CONTENT-INACTIVE)
    
    ;; Update view record
    (map-set content-views
      view-key
      {
        view-count: (+ (get view-count current-views) u1),
        last-viewed: current-time
      }
    )
    
    ;; Update content total views
    (map-set content-registry
      { content-hash: content-hash }
      (merge content-data { total-views: (+ (get total-views content-data) u1) })
    )
    
    (ok (+ (get view-count current-views) u1))
  )
)

;; Update content status
(define-public (update-content-status (content-hash (buff 32)) (active bool))
  (let
    (
      (content-data (unwrap! (map-get? content-registry { content-hash: content-hash }) ERR-CONTENT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get creator content-data)) ERR-NOT-AUTHORIZED)
    
    (map-set content-registry
      { content-hash: content-hash }
      (merge content-data { is-active: active })
    )
    
    (ok active)
  )
)

;; Verify content (owner only)
(define-public (verify-content (content-hash (buff 32)))
  (let
    (
      (content-data (unwrap! (map-get? content-registry { content-hash: content-hash }) ERR-CONTENT-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set content-registry
      { content-hash: content-hash }
      (merge content-data { verified: true })
    )
    
    (ok true)
  )
)

;; Verify creator (owner only)
(define-public (verify-creator (creator principal))
  (let
    (
      (creator-data (unwrap! (map-get? creator-profiles { creator: creator }) ERR-INVALID-CREATOR))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    
    (map-set creator-profiles
      { creator: creator }
      (merge creator-data { verified: true })
    )
    
    (ok true)
  )
)

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (var-set platform-fee new-fee)
    (ok new-fee)
  )
)

;; read only functions

;; Get content information
(define-read-only (get-content-info (content-hash (buff 32)))
  (map-get? content-registry { content-hash: content-hash })
)

;; Get content license terms
(define-read-only (get-content-license (content-hash (buff 32)))
  (map-get? content-licenses { content-hash: content-hash })
)

;; Get creator profile
(define-read-only (get-creator-profile (creator principal))
  (map-get? creator-profiles { creator: creator })
)

;; Get content views for user
(define-read-only (get-user-views (content-hash (buff 32)) (viewer principal))
  (default-to { view-count: u0, last-viewed: u0 }
    (map-get? content-views { content-hash: content-hash, viewer: viewer })
  )
)

;; Get current platform fee
(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

;; Get total content count
(define-read-only (get-content-counter)
  (var-get content-counter)
)

;; Check if content exists and is active
(define-read-only (is-content-active (content-hash (buff 32)))
  (match (map-get? content-registry { content-hash: content-hash })
    content-data (get is-active content-data)
    false
  )
)

;; Check if creator is verified
(define-read-only (is-creator-verified (creator principal))
  (match (map-get? creator-profiles { creator: creator })
    creator-data (get verified creator-data)
    false
  )
)

;; private functions
;;

