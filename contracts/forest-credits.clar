;; Forest Conservation Credits Smart Contract
;; A system for tokenizing and trading forest preservation credits

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-area-already-registered (err u105))
(define-constant err-invalid-area-size (err u106))
(define-constant err-area-not-verified (err u107))
(define-constant err-listing-not-found (err u108))
(define-constant err-invalid-price (err u109))
(define-constant err-cannot-buy-own-listing (err u110))
(define-constant err-verification-too-soon (err u111))
(define-constant err-area-not-active (err u112))

;; Data Variables
(define-data-var total-credits-minted uint u0)
(define-data-var total-forest-area uint u0)
(define-data-var next-area-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var credits-per-hectare uint u100)
(define-data-var verification-interval uint u144) ;; ~24 hours in blocks
(define-data-var biodiversity-bonus uint u50) ;; 50% bonus

;; Data Maps
(define-map credit-balances principal uint)
(define-map forest-areas
  uint
  {
    owner: principal,
    location-lat: int,
    location-long: int,
    area-hectares: uint,
    registration-height: uint,
    last-verification: uint,
    total-verifications: uint,
    is-biodiversity-zone: bool,
    is-active: bool,
    total-credits-earned: uint
  }
)

(define-map community-stats
  principal
  {
    total-areas: uint,
    total-hectares: uint,
    total-credits-earned: uint,
    reputation-score: uint,
    registration-date: uint
  }
)

(define-map marketplace-listings
  uint
  {
    seller: principal,
    credit-amount: uint,
    price-per-credit: uint,
    total-price: uint,
    listed-at: uint,
    is-active: bool
  }
)

(define-map verification-history
  { area-id: uint, verification-number: uint }
  {
    verified-at: uint,
    verified-by: principal,
    credits-minted: uint,
    area-condition: (string-ascii 50)
  }
)

;; Read-only functions
(define-read-only (get-credit-balance (account principal))
  (default-to u0 (map-get? credit-balances account))
)

(define-read-only (get-forest-area (area-id uint))
  (map-get? forest-areas area-id)
)

(define-read-only (get-community-stats (community principal))
  (map-get? community-stats community)
)

(define-read-only (get-marketplace-listing (listing-id uint))
  (map-get? marketplace-listings listing-id)
)

(define-read-only (get-verification-record (area-id uint) (verification-num uint))
  (map-get? verification-history { area-id: area-id, verification-number: verification-num })
)

(define-read-only (get-total-credits-minted)
  (var-get total-credits-minted)
)

(define-read-only (get-total-forest-area)
  (var-get total-forest-area)
)

(define-read-only (get-credits-per-hectare)
  (var-get credits-per-hectare)
)

(define-read-only (calculate-credit-amount (hectares uint) (is-biodiversity bool))
  (let
    (
      (base-credits (* hectares (var-get credits-per-hectare)))
      (bonus (if is-biodiversity (var-get biodiversity-bonus) u0))
      (bonus-amount (/ (* base-credits bonus) u100))
    )
    (+ base-credits bonus-amount)
  )
)

(define-read-only (get-area-active-status (area-id uint))
  (match (map-get? forest-areas area-id)
    area-data
    (get is-active area-data)
    false
  )
)

;; Public functions
(define-public (register-forest-area (lat int) (long int) (hectares uint) (is-biodiversity bool))
  (let
    (
      (area-id (var-get next-area-id))
      (sender tx-sender)
      (current-height stacks-block-height)
    )
    (asserts! (> hectares u0) err-invalid-area-size)
    (asserts! (<= hectares u1000000) err-invalid-area-size)
    
    ;; Create forest area record
    (map-set forest-areas area-id
      {
        owner: sender,
        location-lat: lat,
        location-long: long,
        area-hectares: hectares,
        registration-height: current-height,
        last-verification: current-height,
        total-verifications: u0,
        is-biodiversity-zone: is-biodiversity,
        is-active: true,
        total-credits-earned: u0
      }
    )
    
    ;; Update community stats
    (match (map-get? community-stats sender)
      existing-stats
      (map-set community-stats sender
        (merge existing-stats
          {
            total-areas: (+ (get total-areas existing-stats) u1),
            total-hectares: (+ (get total-hectares existing-stats) hectares)
          }
        )
      )
      (map-set community-stats sender
        {
          total-areas: u1,
          total-hectares: hectares,
          total-credits-earned: u0,
          reputation-score: u0,
          registration-date: current-height
        }
      )
    )
    
    ;; Update global counters
    (var-set next-area-id (+ area-id u1))
    (var-set total-forest-area (+ (var-get total-forest-area) hectares))
    
    (ok area-id)
  )
)

(define-public (verify-and-mint-credits (area-id uint) (condition (string-ascii 50)))
  (let
    (
      (area-data (unwrap! (map-get? forest-areas area-id) err-not-found))
      (sender tx-sender)
      (current-height stacks-block-height)
    )
    ;; Verify ownership
    (asserts! (is-eq sender (get owner area-data)) err-unauthorized)
    
    ;; Verify area is active
    (asserts! (get is-active area-data) err-area-not-active)
    
    ;; Check verification interval
    (asserts! (>= (- current-height (get last-verification area-data)) (var-get verification-interval)) err-verification-too-soon)
    
    (let
      (
        (credits-to-mint (calculate-credit-amount
          (get area-hectares area-data)
          (get is-biodiversity-zone area-data)
        ))
        (new-verification-count (+ (get total-verifications area-data) u1))
        (current-balance (get-credit-balance sender))
      )
      
      ;; Mint credits to area owner
      (map-set credit-balances sender (+ current-balance credits-to-mint))
      
      ;; Update area data
      (map-set forest-areas area-id
        (merge area-data
          {
            last-verification: current-height,
            total-verifications: new-verification-count,
            total-credits-earned: (+ (get total-credits-earned area-data) credits-to-mint)
          }
        )
      )
      
      ;; Record verification history
      (map-set verification-history
        { area-id: area-id, verification-number: new-verification-count }
        {
          verified-at: current-height,
          verified-by: sender,
          credits-minted: credits-to-mint,
          area-condition: condition
        }
      )
      
      ;; Update community stats
      (match (map-get? community-stats sender)
        stats
        (map-set community-stats sender
          (merge stats
            {
              total-credits-earned: (+ (get total-credits-earned stats) credits-to-mint),
              reputation-score: (+ (get reputation-score stats) u10)
            }
          )
        )
        false
      )
      
      ;; Update global minted total
      (var-set total-credits-minted (+ (var-get total-credits-minted) credits-to-mint))
      
      (ok credits-to-mint)
    )
  )
)

(define-public (transfer-credits (amount uint) (recipient principal))
  (let
    (
      (sender tx-sender)
      (sender-balance (get-credit-balance sender))
      (recipient-balance (get-credit-balance recipient))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set credit-balances sender (- sender-balance amount))
    (map-set credit-balances recipient (+ recipient-balance amount))
    
    (ok true)
  )
)

(define-public (list-credits-for-sale (amount uint) (price-per-credit uint))
  (let
    (
      (listing-id (var-get next-listing-id))
      (sender tx-sender)
      (sender-balance (get-credit-balance sender))
      (total-price (* amount price-per-credit))
      (current-height stacks-block-height)
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (> price-per-credit u0) err-invalid-price)
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    ;; Lock credits by reducing balance
    (map-set credit-balances sender (- sender-balance amount))
    
    ;; Create listing
    (map-set marketplace-listings listing-id
      {
        seller: sender,
        credit-amount: amount,
        price-per-credit: price-per-credit,
        total-price: total-price,
        listed-at: current-height,
        is-active: true
      }
    )
    
    (var-set next-listing-id (+ listing-id u1))
    
    (ok listing-id)
  )
)

(define-public (buy-credits (listing-id uint))
  (let
    (
      (listing (unwrap! (map-get? marketplace-listings listing-id) err-listing-not-found))
      (buyer tx-sender)
      (seller (get seller listing))
      (amount (get credit-amount listing))
      (buyer-balance (get-credit-balance buyer))
    )
    (asserts! (get is-active listing) err-listing-not-found)
    (asserts! (not (is-eq buyer seller)) err-cannot-buy-own-listing)
    
    ;; Transfer credits to buyer
    (map-set credit-balances buyer (+ buyer-balance amount))
    
    ;; Mark listing as inactive
    (map-set marketplace-listings listing-id
      (merge listing { is-active: false })
    )
    
    (ok amount)
  )
)

(define-public (cancel-listing (listing-id uint))
  (let
    (
      (listing (unwrap! (map-get? marketplace-listings listing-id) err-listing-not-found))
      (sender tx-sender)
      (seller (get seller listing))
      (amount (get credit-amount listing))
      (seller-balance (get-credit-balance seller))
    )
    (asserts! (is-eq sender seller) err-unauthorized)
    (asserts! (get is-active listing) err-listing-not-found)
    
    ;; Return credits to seller
    (map-set credit-balances seller (+ seller-balance amount))
    
    ;; Mark listing as inactive
    (map-set marketplace-listings listing-id
      (merge listing { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (burn-credits-for-offset (amount uint))
  (let
    (
      (sender tx-sender)
      (sender-balance (get-credit-balance sender))
    )
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    ;; Burn credits by reducing balance
    (map-set credit-balances sender (- sender-balance amount))
    
    (ok amount)
  )
)

(define-public (deactivate-forest-area (area-id uint))
  (let
    (
      (area-data (unwrap! (map-get? forest-areas area-id) err-not-found))
      (sender tx-sender)
    )
    (asserts! (is-eq sender (get owner area-data)) err-unauthorized)
    
    (map-set forest-areas area-id
      (merge area-data { is-active: false })
    )
    
    (ok true)
  )
)

(define-public (reactivate-forest-area (area-id uint))
  (let
    (
      (area-data (unwrap! (map-get? forest-areas area-id) err-not-found))
      (sender tx-sender)
    )
    (asserts! (is-eq sender (get owner area-data)) err-unauthorized)
    
    (map-set forest-areas area-id
      (merge area-data { is-active: true })
    )
    
    (ok true)
  )
)

;; Admin functions
(define-public (set-credits-per-hectare (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-rate u0) err-invalid-amount)
    (var-set credits-per-hectare new-rate)
    (ok true)
  )
)

(define-public (set-verification-interval (new-interval uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-interval u0) err-invalid-amount)
    (var-set verification-interval new-interval)
    (ok true)
  )
)

(define-public (set-biodiversity-bonus (new-bonus uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-bonus u200) err-invalid-amount)
    (var-set biodiversity-bonus new-bonus)
    (ok true)
  )
)

;; title: forest-credits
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

