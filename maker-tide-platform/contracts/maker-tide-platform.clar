;; MakerTide - Decentralized Creative Economy Platform
;; Tidal Royalty System Smart Contract

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-insufficient-balance (err u104))
(define-constant err-creator-exists (err u105))

;; Data Variables
(define-data-var platform-fee uint u5) ;; 5% platform fee
(define-data-var next-creator-id uint u1)
(define-data-var next-content-id uint u1)

;; Data Maps

;; Creator profiles
(define-map creators
  { creator-id: uint }
  {
    address: principal,
    total-earnings: uint,
    engagement-score: uint,
    royalty-rate: uint, ;; starts at 70, can reach 95
    content-count: uint,
    created-at: uint
  }
)

;; Creator address to ID mapping
(define-map creator-addresses
  { address: principal }
  { creator-id: uint }
)

;; Content registry
(define-map content-registry
  { content-id: uint }
  {
    creator-id: uint,
    content-hash: (string-ascii 64),
    price: uint,
    total-sales: uint,
    timestamp: uint,
    active: bool
  }
)

;; Creator tokens (SIP-010 compatible structure)
(define-map token-balances
  { creator-id: uint, holder: principal }
  { balance: uint }
)

(define-map creator-token-supply
  { creator-id: uint }
  { total-supply: uint }
)

;; Supporter stakes
(define-map community-stakes
  { creator-id: uint, supporter: principal }
  {
    amount-staked: uint,
    tokens-owned: uint,
    stake-timestamp: uint
  }
)

;; Revenue tracking
(define-map creator-revenue
  { creator-id: uint }
  {
    total-revenue: uint,
    pending-rewards: uint,
    last-payout: uint
  }
)

;; Read-only functions

(define-read-only (get-creator (creator-id uint))
  (map-get? creators { creator-id: creator-id })
)

(define-read-only (get-creator-by-address (address principal))
  (match (map-get? creator-addresses { address: address })
    creator-record (map-get? creators { creator-id: (get creator-id creator-record) })
    none
  )
)

(define-read-only (get-content (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

(define-read-only (get-token-balance (creator-id uint) (holder principal))
  (default-to u0 
    (get balance (map-get? token-balances { creator-id: creator-id, holder: holder }))
  )
)

(define-read-only (get-creator-token-supply (creator-id uint))
  (default-to u0
    (get total-supply (map-get? creator-token-supply { creator-id: creator-id }))
  )
)

(define-read-only (calculate-royalty-rate (engagement-score uint))
  ;; Dynamic royalty calculation: 70% + (engagement-score / 100) up to 95%
  (let ((bonus-rate (/ engagement-score u100)))
    (if (> (+ u70 bonus-rate) u95)
      u95
      (+ u70 bonus-rate)
    )
  )
)

(define-read-only (get-platform-fee)
  (var-get platform-fee)
)

;; Private functions

(define-private (mint-creator-tokens (creator-id uint) (amount uint) (recipient principal))
  (let (
    (current-supply (get-creator-token-supply creator-id))
    (current-balance (get-token-balance creator-id recipient))
  )
    (map-set creator-token-supply 
      { creator-id: creator-id }
      { total-supply: (+ current-supply amount) }
    )
    (map-set token-balances
      { creator-id: creator-id, holder: recipient }
      { balance: (+ current-balance amount) }
    )
    (ok amount)
  )
)

(define-private (update-engagement-score (creator-id uint) (points uint))
  (match (map-get? creators { creator-id: creator-id })
    creator
    (let ((new-engagement (+ (get engagement-score creator) points)))
      (map-set creators
        { creator-id: creator-id }
        (merge creator { 
          engagement-score: new-engagement,
          royalty-rate: (calculate-royalty-rate new-engagement)
        })
      )
      (ok new-engagement)
    )
    (err err-not-found)
  )
)

;; Public functions

(define-public (register-creator)
  (let (
    (creator-id (var-get next-creator-id))
    (existing-creator (map-get? creator-addresses { address: tx-sender }))
  )
    (asserts! (is-none existing-creator) err-creator-exists)
    
    ;; Create creator profile
    (map-set creators
      { creator-id: creator-id }
      {
        address: tx-sender,
        total-earnings: u0,
        engagement-score: u0,
        royalty-rate: u70, ;; starting royalty rate
        content-count: u0,
        created-at: block-height
      }
    )
    
    ;; Map address to creator ID
    (map-set creator-addresses
      { address: tx-sender }
      { creator-id: creator-id }
    )
    
    ;; Initialize revenue tracking
    (map-set creator-revenue
      { creator-id: creator-id }
      {
        total-revenue: u0,
        pending-rewards: u0,
        last-payout: block-height
      }
    )
    
    ;; Mint initial creator tokens to the creator
    (unwrap! (mint-creator-tokens creator-id u1000000 tx-sender) err-invalid-amount) ;; 1M initial tokens
    
    ;; Increment next creator ID
    (var-set next-creator-id (+ creator-id u1))
    
    (ok creator-id)
  )
)

(define-public (register-content (content-hash (string-ascii 64)) (price uint))
  (let (
    (content-id (var-get next-content-id))
    (creator-record (unwrap! (map-get? creator-addresses { address: tx-sender }) err-unauthorized))
    (creator-id (get creator-id creator-record))
  )
    (asserts! (> price u0) err-invalid-amount)
    
    ;; Register content
    (map-set content-registry
      { content-id: content-id }
      {
        creator-id: creator-id,
        content-hash: content-hash,
        price: price,
        total-sales: u0,
        timestamp: block-height,
        active: true
      }
    )
    
    ;; Update creator's content count
    (match (map-get? creators { creator-id: creator-id })
      creator
      (map-set creators
        { creator-id: creator-id }
        (merge creator { content-count: (+ (get content-count creator) u1) })
      )
      false
    )
    
    ;; Increment next content ID
    (var-set next-content-id (+ content-id u1))
    
    (ok content-id)
  )
)

(define-public (purchase-content (content-id uint))
  (let (
    (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
    (creator-id (get creator-id content))
    (price (get price content))
    (creator (unwrap! (map-get? creators { creator-id: creator-id }) err-not-found))
    (royalty-rate (get royalty-rate creator))
    (platform-fee-rate (var-get platform-fee))
    (creator-share (/ (* price royalty-rate) u100))
    (platform-share (/ (* price platform-fee-rate) u100))
  )
    (asserts! (get active content) err-not-found)
    
    ;; Transfer STX from buyer to contract (simplified - in production use STX transfer)
    ;; This would typically involve stx-transfer? calls
    
    ;; Update content sales
    (map-set content-registry
      { content-id: content-id }
      (merge content { total-sales: (+ (get total-sales content) u1) })
    )
    
    ;; Update creator earnings
    (map-set creators
      { creator-id: creator-id }
      (merge creator { total-earnings: (+ (get total-earnings creator) creator-share) })
    )
    
    ;; Update revenue tracking
    (match (map-get? creator-revenue { creator-id: creator-id })
      revenue
      (map-set creator-revenue
        { creator-id: creator-id }
        (merge revenue { 
          total-revenue: (+ (get total-revenue revenue) creator-share),
          pending-rewards: (+ (get pending-rewards revenue) creator-share)
        })
      )
      false
    )
    
    ;; Increase engagement score for the creator
    (unwrap! (update-engagement-score creator-id u10) err-invalid-amount) ;; 10 points per sale
    
    (ok { creator-share: creator-share, platform-share: platform-share })
  )
)

(define-public (stake-on-creator (creator-id uint) (amount uint))
  (let (
    (creator (unwrap! (map-get? creators { creator-id: creator-id }) err-not-found))
    (tokens-to-mint (/ amount u10)) ;; 1 token per 10 STX staked
    (existing-stake (map-get? community-stakes { creator-id: creator-id, supporter: tx-sender }))
  )
    (asserts! (> amount u0) err-invalid-amount)
    
    ;; Update or create stake
    (match existing-stake
      stake
      (map-set community-stakes
        { creator-id: creator-id, supporter: tx-sender }
        {
          amount-staked: (+ (get amount-staked stake) amount),
          tokens-owned: (+ (get tokens-owned stake) tokens-to-mint),
          stake-timestamp: block-height
        }
      )
      (map-set community-stakes
        { creator-id: creator-id, supporter: tx-sender }
        {
          amount-staked: amount,
          tokens-owned: tokens-to-mint,
          stake-timestamp: block-height
        }
      )
    )
    
    ;; Mint creator tokens to supporter
    (unwrap! (mint-creator-tokens creator-id tokens-to-mint tx-sender) err-invalid-amount)
    
    ;; Increase creator engagement score
    (unwrap! (update-engagement-score creator-id (/ amount u100)) err-invalid-amount) ;; 1 point per 100 STX staked
    
    (ok tokens-to-mint)
  )
)

(define-public (claim-creator-rewards)
  (let (
    (creator-record (unwrap! (map-get? creator-addresses { address: tx-sender }) err-unauthorized))
    (creator-id (get creator-id creator-record))
    (revenue (unwrap! (map-get? creator-revenue { creator-id: creator-id }) err-not-found))
    (pending-amount (get pending-rewards revenue))
  )
    (asserts! (> pending-amount u0) err-invalid-amount)
    
    ;; Update revenue tracking (clear pending rewards)
    (map-set creator-revenue
      { creator-id: creator-id }
      (merge revenue { 
        pending-rewards: u0,
        last-payout: block-height
      })
    )
    
    ;; In production, transfer STX to creator here
    ;; (try! (stx-transfer? pending-amount (as-contract tx-sender) tx-sender))
    
    (ok pending-amount)
  )
)

;; Admin functions

(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u20) err-invalid-amount) ;; Max 20% fee
    (var-set platform-fee new-fee)
    (ok true)
  )
)

(define-public (deactivate-content (content-id uint))
  (let (
    (content (unwrap! (map-get? content-registry { content-id: content-id }) err-not-found))
    (creator-id (get creator-id content))
    (creator (unwrap! (map-get? creators { creator-id: creator-id }) err-not-found))
  )
    ;; Only creator or contract owner can deactivate
    (asserts! (or (is-eq tx-sender (get address creator)) (is-eq tx-sender contract-owner)) err-unauthorized)
    
    (map-set content-registry
      { content-id: content-id }
      (merge content { active: false })
    )
    
    (ok true)
  )
)