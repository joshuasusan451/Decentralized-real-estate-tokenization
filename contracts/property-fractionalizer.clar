;; property-fractionalizer.clar
;; Tokenized real estate platform with fractional ownership and income distribution

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-already-exists (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-insufficient-balance (err u106))
(define-constant err-invalid-price (err u107))
(define-constant err-transfer-failed (err u108))
(define-constant err-already-claimed (err u109))
(define-constant err-no-shares (err u110))
(define-constant err-invalid-shares (err u111))

;; Data Variables
(define-data-var property-nonce uint u0)
(define-data-var listing-nonce uint u0)
(define-data-var distribution-nonce uint u0)
(define-data-var platform-fee-rate uint u250) ;; 2.5% (basis points)
(define-data-var min-share-price uint u1000000) ;; 1 STX minimum

;; Data Maps
(define-map Properties
    { property-id: uint }
    {
        owner: principal,
        property-address: (string-ascii 200),
        total-shares: uint,
        share-price: uint,
        total-value: uint,
        status: (string-ascii 20),
        creation-block: uint,
        verified: bool,
        metadata: (string-ascii 256)
    }
)

(define-map ShareBalances
    { property-id: uint, holder: principal }
    { shares: uint }
)

(define-map PropertyListings
    { listing-id: uint }
    {
        property-id: uint,
        seller: principal,
        shares-offered: uint,
        price-per-share: uint,
        status: (string-ascii 20),
        created-block: uint,
        metadata: (string-ascii 256)
    }
)

(define-map IncomeDistributions
    { distribution-id: uint }
    {
        property-id: uint,
        total-amount: uint,
        amount-per-share: uint,
        distribution-block: uint,
        distributor: principal,
        metadata: (string-ascii 256)
    }
)

(define-map DistributionClaims
    { distribution-id: uint, holder: principal }
    { claimed: bool, amount: uint }
)

(define-map UserProperties
    { user: principal }
    { property-ids: (list 100 uint) }
)

(define-map PropertyHolders
    { property-id: uint }
    { holders: (list 100 principal) }
)

(define-map PropertyStats
    { property-id: uint }
    {
        total-trades: uint,
        total-volume: uint,
        total-distributions: uint,
        total-distributed: uint,
        holder-count: uint
    }
)

(define-map GovernanceProposals
    { proposal-id: uint }
    {
        property-id: uint,
        proposer: principal,
        proposal-type: (string-ascii 50),
        description: (string-ascii 500),
        votes-for: uint,
        votes-against: uint,
        status: (string-ascii 20),
        created-block: uint,
        voting-deadline: uint
    }
)

(define-map ProposalVotes
    { proposal-id: uint, voter: principal }
    { voted: bool, vote-weight: uint, vote-for: bool }
)

;; Private Functions
(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-private (add-property-to-user (user principal) (property-id uint))
    (let
        (
            (current-properties (default-to { property-ids: (list ) }
                (map-get? UserProperties { user: user })))
            (updated-list (unwrap-panic (as-max-len? 
                (append (get property-ids current-properties) property-id) u100)))
        )
        (map-set UserProperties { user: user } { property-ids: updated-list })
    )
)

(define-private (add-holder-to-property (property-id uint) (holder principal))
    (let
        (
            (current-holders (default-to { holders: (list ) }
                (map-get? PropertyHolders { property-id: property-id })))
        )
        (if (is-none (index-of (get holders current-holders) holder))
            (let
                (
                    (updated-list (unwrap-panic (as-max-len? 
                        (append (get holders current-holders) holder) u100)))
                )
                (map-set PropertyHolders { property-id: property-id } { holders: updated-list })
                true
            )
            false
        )
    )
)

(define-private (update-property-stats-trade (property-id uint) (volume uint))
    (let
        (
            (current-stats (default-to
                { total-trades: u0, total-volume: u0, total-distributions: u0, total-distributed: u0, holder-count: u0 }
                (map-get? PropertyStats { property-id: property-id })))
        )
        (map-set PropertyStats
            { property-id: property-id }
            {
                total-trades: (+ (get total-trades current-stats) u1),
                total-volume: (+ (get total-volume current-stats) volume),
                total-distributions: (get total-distributions current-stats),
                total-distributed: (get total-distributed current-stats),
                holder-count: (get holder-count current-stats)
            }
        )
    )
)

(define-private (update-property-stats-distribution (property-id uint) (amount uint))
    (let
        (
            (current-stats (default-to
                { total-trades: u0, total-volume: u0, total-distributions: u0, total-distributed: u0, holder-count: u0 }
                (map-get? PropertyStats { property-id: property-id })))
        )
        (map-set PropertyStats
            { property-id: property-id }
            {
                total-trades: (get total-trades current-stats),
                total-volume: (get total-volume current-stats),
                total-distributions: (+ (get total-distributions current-stats) u1),
                total-distributed: (+ (get total-distributed current-stats) amount),
                holder-count: (get holder-count current-stats)
            }
        )
    )
)

;; Public Functions

;; Tokenize Property
(define-public (tokenize-property
    (property-address (string-ascii 200))
    (total-shares uint)
    (share-price uint)
    (metadata (string-ascii 256)))
    (let
        (
            (property-id (+ (var-get property-nonce) u1))
            (total-value (* total-shares share-price))
        )
        (asserts! (> total-shares u0) err-invalid-shares)
        (asserts! (>= share-price (var-get min-share-price)) err-invalid-price)
        
        (map-set Properties
            { property-id: property-id }
            {
                owner: tx-sender,
                property-address: property-address,
                total-shares: total-shares,
                share-price: share-price,
                total-value: total-value,
                status: "active",
                creation-block: block-height,
                verified: false,
                metadata: metadata
            }
        )
        
        (map-set ShareBalances
            { property-id: property-id, holder: tx-sender }
            { shares: total-shares }
        )
        
        (add-property-to-user tx-sender property-id)
        (add-holder-to-property property-id tx-sender)
        (map-set PropertyStats { property-id: property-id }
            { total-trades: u0, total-volume: u0, total-distributions: u0, total-distributed: u0, holder-count: u1 })
        (var-set property-nonce property-id)
        (ok property-id)
    )
)

;; Create Listing
(define-public (create-listing
    (property-id uint)
    (shares-offered uint)
    (price-per-share uint)
    (metadata (string-ascii 256)))
    (let
        (
            (listing-id (+ (var-get listing-nonce) u1))
            (property (unwrap! (map-get? Properties { property-id: property-id }) err-not-found))
            (seller-balance (default-to { shares: u0 }
                (map-get? ShareBalances { property-id: property-id, holder: tx-sender })))
        )
        (asserts! (is-eq (get status property) "active") err-invalid-status)
        (asserts! (> shares-offered u0) err-invalid-shares)
        (asserts! (>= (get shares seller-balance) shares-offered) err-insufficient-balance)
        (asserts! (> price-per-share u0) err-invalid-price)
        
        (map-set PropertyListings
            { listing-id: listing-id }
            {
                property-id: property-id,
                seller: tx-sender,
                shares-offered: shares-offered,
                price-per-share: price-per-share,
                status: "active",
                created-block: block-height,
                metadata: metadata
            }
        )
        
        (var-set listing-nonce listing-id)
        (ok listing-id)
    )
)

;; Purchase Shares
(define-public (purchase-shares (listing-id uint) (shares-to-buy uint))
    (let
        (
            (listing (unwrap! (map-get? PropertyListings { listing-id: listing-id }) err-not-found))
            (property-id (get property-id listing))
            (seller (get seller listing))
            (price-per-share (get price-per-share listing))
            (total-price (* shares-to-buy price-per-share))
            (platform-fee (calculate-platform-fee total-price))
            (seller-proceeds (- total-price platform-fee))
            (seller-balance (default-to { shares: u0 }
                (map-get? ShareBalances { property-id: property-id, holder: seller })))
            (buyer-balance (default-to { shares: u0 }
                (map-get? ShareBalances { property-id: property-id, holder: tx-sender })))
        )
        (asserts! (is-eq (get status listing) "active") err-invalid-status)
        (asserts! (> shares-to-buy u0) err-invalid-shares)
        (asserts! (<= shares-to-buy (get shares-offered listing)) err-insufficient-balance)
        (asserts! (>= (get shares seller-balance) shares-to-buy) err-insufficient-balance)
        
        (try! (stx-transfer? total-price tx-sender (as-contract tx-sender)))
        (try! (as-contract (stx-transfer? seller-proceeds tx-sender seller)))
        
        (map-set ShareBalances
            { property-id: property-id, holder: seller }
            { shares: (- (get shares seller-balance) shares-to-buy) }
        )
        
        (map-set ShareBalances
            { property-id: property-id, holder: tx-sender }
            { shares: (+ (get shares buyer-balance) shares-to-buy) }
        )
        
        (if (is-eq shares-to-buy (get shares-offered listing))
            (map-set PropertyListings
                { listing-id: listing-id }
                (merge listing { status: "completed" })
            )
            (map-set PropertyListings
                { listing-id: listing-id }
                (merge listing { shares-offered: (- (get shares-offered listing) shares-to-buy) })
            )
        )
        
        (add-property-to-user tx-sender property-id)
        (add-holder-to-property property-id tx-sender)
        (update-property-stats-trade property-id total-price)
        (ok shares-to-buy)
    )
)

;; Distribute Income
(define-public (distribute-income
    (property-id uint)
    (total-amount uint)
    (metadata (string-ascii 256)))
    (let
        (
            (distribution-id (+ (var-get distribution-nonce) u1))
            (property (unwrap! (map-get? Properties { property-id: property-id }) err-not-found))
            (total-shares (get total-shares property))
            (amount-per-share (/ total-amount total-shares))
        )
        (asserts! (or (is-eq tx-sender (get owner property)) (is-eq tx-sender contract-owner)) err-unauthorized)
        (asserts! (> total-amount u0) err-invalid-amount)
        
        (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))
        
        (map-set IncomeDistributions
            { distribution-id: distribution-id }
            {
                property-id: property-id,
                total-amount: total-amount,
                amount-per-share: amount-per-share,
                distribution-block: block-height,
                distributor: tx-sender,
                metadata: metadata
            }
        )
        
        (update-property-stats-distribution property-id total-amount)
        (var-set distribution-nonce distribution-id)
        (ok distribution-id)
    )
)

;; Claim Income
(define-public (claim-income (distribution-id uint))
    (let
        (
            (distribution (unwrap! (map-get? IncomeDistributions { distribution-id: distribution-id }) err-not-found))
            (property-id (get property-id distribution))
            (holder-shares (default-to { shares: u0 }
                (map-get? ShareBalances { property-id: property-id, holder: tx-sender })))
            (claim-record (default-to { claimed: false, amount: u0 }
                (map-get? DistributionClaims { distribution-id: distribution-id, holder: tx-sender })))
            (amount-per-share (get amount-per-share distribution))
            (claimable-amount (* (get shares holder-shares) amount-per-share))
        )
        (asserts! (> (get shares holder-shares) u0) err-no-shares)
        (asserts! (not (get claimed claim-record)) err-already-claimed)
        (asserts! (> claimable-amount u0) err-invalid-amount)
        
        (try! (as-contract (stx-transfer? claimable-amount tx-sender tx-sender)))
        
        (map-set DistributionClaims
            { distribution-id: distribution-id, holder: tx-sender }
            { claimed: true, amount: claimable-amount }
        )
        
        (ok claimable-amount)
    )
)

;; Transfer Shares
(define-public (transfer-shares
    (property-id uint)
    (recipient principal)
    (shares uint))
    (let
        (
            (sender-balance (default-to { shares: u0 }
                (map-get? ShareBalances { property-id: property-id, holder: tx-sender })))
            (recipient-balance (default-to { shares: u0 }
                (map-get? ShareBalances { property-id: property-id, holder: recipient })))
        )
        (asserts! (> shares u0) err-invalid-shares)
        (asserts! (>= (get shares sender-balance) shares) err-insufficient-balance)
        
        (map-set ShareBalances
            { property-id: property-id, holder: tx-sender }
            { shares: (- (get shares sender-balance) shares) }
        )
        
        (map-set ShareBalances
            { property-id: property-id, holder: recipient }
            { shares: (+ (get shares recipient-balance) shares) }
        )
        
        (add-property-to-user recipient property-id)
        (add-holder-to-property property-id recipient)
        (ok true)
    )
)

;; Cancel Listing
(define-public (cancel-listing (listing-id uint))
    (let
        (
            (listing (unwrap! (map-get? PropertyListings { listing-id: listing-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get seller listing)) err-unauthorized)
        (asserts! (is-eq (get status listing) "active") err-invalid-status)
        
        (map-set PropertyListings
            { listing-id: listing-id }
            (merge listing { status: "cancelled" })
        )
        (ok true)
    )
)

;; Verify Property
(define-public (verify-property (property-id uint))
    (let
        (
            (property (unwrap! (map-get? Properties { property-id: property-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set Properties
            { property-id: property-id }
            (merge property { verified: true })
        )
        (ok true)
    )
)

;; Update Property Status
(define-public (update-property-status (property-id uint) (new-status (string-ascii 20)))
    (let
        (
            (property (unwrap! (map-get? Properties { property-id: property-id }) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get owner property)) (is-eq tx-sender contract-owner)) err-unauthorized)
        
        (map-set Properties
            { property-id: property-id }
            (merge property { status: new-status })
        )
        (ok true)
    )
)

;; Update Platform Fee
(define-public (set-platform-fee-rate (new-rate uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-rate u1000) err-invalid-amount)
        (var-set platform-fee-rate new-rate)
        (ok true)
    )
)

;; Read-only Functions

(define-read-only (get-property (property-id uint))
    (map-get? Properties { property-id: property-id })
)

(define-read-only (get-share-balance (property-id uint) (holder principal))
    (map-get? ShareBalances { property-id: property-id, holder: holder })
)

(define-read-only (get-listing (listing-id uint))
    (map-get? PropertyListings { listing-id: listing-id })
)

(define-read-only (get-distribution (distribution-id uint))
    (map-get? IncomeDistributions { distribution-id: distribution-id })
)

(define-read-only (get-distribution-claim (distribution-id uint) (holder principal))
    (map-get? DistributionClaims { distribution-id: distribution-id, holder: holder })
)

(define-read-only (get-user-properties (user principal))
    (map-get? UserProperties { user: user })
)

(define-read-only (get-property-holders (property-id uint))
    (map-get? PropertyHolders { property-id: property-id })
)

(define-read-only (get-property-stats (property-id uint))
    (map-get? PropertyStats { property-id: property-id })
)

(define-read-only (get-property-count)
    (var-get property-nonce)
)

(define-read-only (get-listing-count)
    (var-get listing-nonce)
)

(define-read-only (get-distribution-count)
    (var-get distribution-nonce)
)

(define-read-only (get-platform-fee-rate)
    (var-get platform-fee-rate)
)

(define-read-only (get-min-share-price)
    (var-get min-share-price)
)


;; title: property-fractionalizer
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

