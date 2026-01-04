;; GameDev Studio - Video Game IP & Asset Marketplace
;; A decentralized marketplace for trading game assets, IP rights, and digital content

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-listed (err u103))
(define-constant err-not-listed (err u104))
(define-constant err-insufficient-funds (err u105))
(define-constant err-invalid-price (err u106))
(define-constant err-self-purchase (err u107))
(define-constant err-already-exists (err u108))
(define-constant err-invalid-royalty (err u109))
(define-constant err-not-approved (err u110))
(define-constant err-expired (err u111))
(define-constant err-invalid-license (err u112))

;; Platform fee (2.5% = 250 basis points)
(define-constant platform-fee-basis-points u250)
(define-constant basis-points-divisor u10000)

;; Data Variables
(define-data-var next-asset-id uint u1)
(define-data-var next-listing-id uint u1)
(define-data-var next-offer-id uint u1)
(define-data-var platform-wallet principal contract-owner)
(define-data-var marketplace-paused bool false)

;; Asset Types
(define-constant asset-type-3d-model u1)
(define-constant asset-type-texture u2)
(define-constant asset-type-audio u3)
(define-constant asset-type-script u4)
(define-constant asset-type-animation u5)
(define-constant asset-type-full-game u6)
(define-constant asset-type-game-ip u7)
(define-constant asset-type-character u8)

;; License Types
(define-constant license-exclusive u1)
(define-constant license-non-exclusive u2)
(define-constant license-commercial u3)
(define-constant license-personal u4)

;; Data Maps

;; Asset Registry
(define-map assets
    { asset-id: uint }
    {
        creator: principal,
        owner: principal,
        asset-type: uint,
        name: (string-ascii 100),
        description: (string-utf8 500),
        metadata-uri: (string-ascii 256),
        royalty-percent: uint,
        license-type: uint,
        created-at: uint,
        is-verified: bool,
        total-sales: uint
    }
)

;; Marketplace Listings
(define-map listings
    { listing-id: uint }
    {
        asset-id: uint,
        seller: principal,
        price: uint,
        listed-at: uint,
        expires-at: uint,
        is-active: bool,
        license-terms: (string-utf8 200)
    }
)

;; Direct Offers
(define-map offers
    { offer-id: uint }
    {
        asset-id: uint,
        buyer: principal,
        seller: principal,
        amount: uint,
        created-at: uint,
        expires-at: uint,
        status: (string-ascii 20) ;; "pending", "accepted", "rejected", "cancelled"
    }
)

;; Asset ownership tracking
(define-map asset-ownership
    { asset-id: uint, owner: principal }
    { owned: bool }
)

;; User verification
(define-map verified-creators
    { creator: principal }
    { verified: bool, verification-date: uint }
)

;; Asset collections (for bundled assets)
(define-map collections
    { collection-id: uint }
    {
        name: (string-ascii 100),
        creator: principal,
        asset-ids: (list 50 uint),
        created-at: uint
    }
)

;; Sales history
(define-map sales-history
    { sale-id: uint }
    {
        asset-id: uint,
        seller: principal,
        buyer: principal,
        price: uint,
        sale-date: uint
    }
)

(define-data-var next-sale-id uint u1)
(define-data-var next-collection-id uint u1)

;; Read-only functions

(define-read-only (get-asset (asset-id uint))
    (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-listing (listing-id uint))
    (map-get? listings { listing-id: listing-id })
)

(define-read-only (get-offer (offer-id uint))
    (map-get? offers { offer-id: offer-id })
)

(define-read-only (is-asset-owner (asset-id uint) (user principal))
    (match (map-get? assets { asset-id: asset-id })
        asset (is-eq (get owner asset) user)
        false
    )
)

(define-read-only (get-platform-fee (price uint))
    (/ (* price platform-fee-basis-points) basis-points-divisor)
)

(define-read-only (calculate-royalty (price uint) (royalty-percent uint))
    (/ (* price royalty-percent) u100)
)

(define-read-only (is-verified-creator (creator principal))
    (default-to false 
        (get verified (map-get? verified-creators { creator: creator }))
    )
)

(define-read-only (get-next-asset-id)
    (var-get next-asset-id)
)

(define-read-only (is-marketplace-paused)
    (var-get marketplace-paused)
)

;; Private functions

(define-private (is-valid-asset-type (asset-type uint))
    (or 
        (is-eq asset-type asset-type-3d-model)
        (is-eq asset-type asset-type-texture)
        (is-eq asset-type asset-type-audio)
        (is-eq asset-type asset-type-script)
        (is-eq asset-type asset-type-animation)
        (is-eq asset-type asset-type-full-game)
        (is-eq asset-type asset-type-game-ip)
        (is-eq asset-type asset-type-character)
    )
)

(define-private (is-valid-license-type (license-type uint))
    (or
        (is-eq license-type license-exclusive)
        (is-eq license-type license-non-exclusive)
        (is-eq license-type license-commercial)
        (is-eq license-type license-personal)
    )
)

;; Public functions

;; Create a new asset
(define-public (create-asset 
    (asset-type uint)
    (name (string-ascii 100))
    (description (string-utf8 500))
    (metadata-uri (string-ascii 256))
    (royalty-percent uint)
    (license-type uint)
)
    (let
        (
            (asset-id (var-get next-asset-id))
            (timestamp (unwrap! (get-stacks-block-info u0) err-not-found))
        )
        (asserts! (is-valid-asset-type asset-type) err-invalid-license)
        (asserts! (is-valid-license-type license-type) err-invalid-license)
        (asserts! (<= royalty-percent u25) err-invalid-royalty) ;; Max 25% royalty
        
        (map-set assets
            { asset-id: asset-id }
            {
                creator: tx-sender,
                owner: tx-sender,
                asset-type: asset-type,
                name: name,
                description: description,
                metadata-uri: metadata-uri,
                royalty-percent: royalty-percent,
                license-type: license-type,
                created-at: timestamp,
                is-verified: false,
                total-sales: u0
            }
        )
        
        (map-set asset-ownership
            { asset-id: asset-id, owner: tx-sender }
            { owned: true }
        )
        
        (var-set next-asset-id (+ asset-id u1))
        (ok asset-id)
    )
)

;; List asset for sale
(define-public (list-asset 
    (asset-id uint)
    (price uint)
    (duration uint) ;; Duration in arbitrary time units
    (license-terms (string-utf8 200))
)
    (let
        (
            (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
            (listing-id (var-get next-listing-id))
            (timestamp (unwrap! (get-stacks-block-info u0) err-not-found))
        )
        (asserts! (not (var-get marketplace-paused)) err-not-approved)
        (asserts! (is-eq (get owner asset) tx-sender) err-unauthorized)
        (asserts! (> price u0) err-invalid-price)
        
        (map-set listings
            { listing-id: listing-id }
            {
                asset-id: asset-id,
                seller: tx-sender,
                price: price,
                listed-at: timestamp,
                expires-at: (+ timestamp duration),
                is-active: true,
                license-terms: license-terms
            }
        )
        
        (var-set next-listing-id (+ listing-id u1))
        (ok listing-id)
    )
)

;; Cancel listing
(define-public (cancel-listing (listing-id uint))
    (let
        (
            (listing (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
        )
        (asserts! (is-eq (get seller listing) tx-sender) err-unauthorized)
        (asserts! (get is-active listing) err-not-listed)
        
        (map-set listings
            { listing-id: listing-id }
            (merge listing { is-active: false })
        )
        (ok true)
    )
)

;; Purchase asset
(define-public (purchase-asset (listing-id uint))
    (let
        (
            (listing (unwrap! (map-get? listings { listing-id: listing-id }) err-not-found))
            (asset (unwrap! (map-get? assets { asset-id: (get asset-id listing) }) err-not-found))
            (price (get price listing))
            (platform-fee (get-platform-fee price))
            (royalty (calculate-royalty price (get royalty-percent asset)))
            (seller-amount (- (- price platform-fee) royalty))
            (sale-id (var-get next-sale-id))
            (timestamp (unwrap! (get-stacks-block-info u0) err-not-found))
        )
        (asserts! (not (var-get marketplace-paused)) err-not-approved)
        (asserts! (get is-active listing) err-not-listed)
        (asserts! (not (is-eq tx-sender (get seller listing))) err-self-purchase)
        (asserts! (<= timestamp (get expires-at listing)) err-expired)
        
        ;; Transfer payment to seller
        (try! (stx-transfer? seller-amount tx-sender (get seller listing)))
        
        ;; Transfer platform fee
        (try! (stx-transfer? platform-fee tx-sender (var-get platform-wallet)))
        
        ;; Transfer royalty to creator
        (if (> royalty u0)
            (try! (stx-transfer? royalty tx-sender (get creator asset)))
            true
        )
        
        ;; Update asset ownership
        (map-set assets
            { asset-id: (get asset-id listing) }
            (merge asset {
                owner: tx-sender,
                total-sales: (+ (get total-sales asset) u1)
            })
        )
        
        ;; Remove old ownership
        (map-delete asset-ownership
            { asset-id: (get asset-id listing), owner: (get seller listing) }
        )
        
        ;; Set new ownership
        (map-set asset-ownership
            { asset-id: (get asset-id listing), owner: tx-sender }
            { owned: true }
        )
        
        ;; Deactivate listing
        (map-set listings
            { listing-id: listing-id }
            (merge listing { is-active: false })
        )
        
        ;; Record sale
        (map-set sales-history
            { sale-id: sale-id }
            {
                asset-id: (get asset-id listing),
                seller: (get seller listing),
                buyer: tx-sender,
                price: price,
                sale-date: timestamp
            }
        )
        
        (var-set next-sale-id (+ sale-id u1))
        (ok true)
    )
)

;; Make an offer
(define-public (make-offer 
    (asset-id uint)
    (amount uint)
    (duration uint)
)
    (let
        (
            (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
            (offer-id (var-get next-offer-id))
            (timestamp (unwrap! (get-stacks-block-info u0) err-not-found))
        )
        (asserts! (not (var-get marketplace-paused)) err-not-approved)
        (asserts! (> amount u0) err-invalid-price)
        (asserts! (not (is-eq tx-sender (get owner asset))) err-self-purchase)
        
        (map-set offers
            { offer-id: offer-id }
            {
                asset-id: asset-id,
                buyer: tx-sender,
                seller: (get owner asset),
                amount: amount,
                created-at: timestamp,
                expires-at: (+ timestamp duration),
                status: "pending"
            }
        )
        
        (var-set next-offer-id (+ offer-id u1))
        (ok offer-id)
    )
)

;; Accept offer
(define-public (accept-offer (offer-id uint))
    (let
        (
            (offer (unwrap! (map-get? offers { offer-id: offer-id }) err-not-found))
            (asset (unwrap! (map-get? assets { asset-id: (get asset-id offer) }) err-not-found))
            (amount (get amount offer))
            (platform-fee (get-platform-fee amount))
            (royalty (calculate-royalty amount (get royalty-percent asset)))
            (seller-amount (- (- amount platform-fee) royalty))
            (timestamp (unwrap! (get-stacks-block-info u0) err-not-found))
        )
        (asserts! (is-eq tx-sender (get seller offer)) err-unauthorized)
        (asserts! (is-eq (get status offer) "pending") err-not-approved)
        (asserts! (<= timestamp (get expires-at offer)) err-expired)
        
        ;; Transfer payment
        (try! (stx-transfer? seller-amount (get buyer offer) tx-sender))
        (try! (stx-transfer? platform-fee (get buyer offer) (var-get platform-wallet)))
        
        (if (> royalty u0)
            (try! (stx-transfer? royalty (get buyer offer) (get creator asset)))
            true
        )
        
        ;; Update ownership
        (map-set assets
            { asset-id: (get asset-id offer) }
            (merge asset {
                owner: (get buyer offer),
                total-sales: (+ (get total-sales asset) u1)
            })
        )
        
        (map-delete asset-ownership
            { asset-id: (get asset-id offer), owner: tx-sender }
        )
        
        (map-set asset-ownership
            { asset-id: (get asset-id offer), owner: (get buyer offer) }
            { owned: true }
        )
        
        ;; Update offer status
        (map-set offers
            { offer-id: offer-id }
            (merge offer { status: "accepted" })
        )
        
        (ok true)
    )
)

;; Reject offer
(define-public (reject-offer (offer-id uint))
    (let
        (
            (offer (unwrap! (map-get? offers { offer-id: offer-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get seller offer)) err-unauthorized)
        (asserts! (is-eq (get status offer) "pending") err-not-approved)
        
        (map-set offers
            { offer-id: offer-id }
            (merge offer { status: "rejected" })
        )
        (ok true)
    )
)

;; Cancel offer
(define-public (cancel-offer (offer-id uint))
    (let
        (
            (offer (unwrap! (map-get? offers { offer-id: offer-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender (get buyer offer)) err-unauthorized)
        (asserts! (is-eq (get status offer) "pending") err-not-approved)
        
        (map-set offers
            { offer-id: offer-id }
            (merge offer { status: "cancelled" })
        )
        (ok true)
    )
)

;; Transfer asset directly (gift)
(define-public (transfer-asset (asset-id uint) (recipient principal))
    (let
        (
            (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
        )
        (asserts! (is-eq (get owner asset) tx-sender) err-unauthorized)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset { owner: recipient })
        )
        
        (map-delete asset-ownership
            { asset-id: asset-id, owner: tx-sender }
        )
        
        (map-set asset-ownership
            { asset-id: asset-id, owner: recipient }
            { owned: true }
        )
        
        (ok true)
    )
)

;; Admin functions

;; Verify creator
(define-public (verify-creator (creator principal))
    (let
        (
            (timestamp (unwrap! (get-stacks-block-info u0) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set verified-creators
            { creator: creator }
            { verified: true, verification-date: timestamp }
        )
        (ok true)
    )
)

;; Verify asset
(define-public (verify-asset (asset-id uint))
    (let
        (
            (asset (unwrap! (map-get? assets { asset-id: asset-id }) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set assets
            { asset-id: asset-id }
            (merge asset { is-verified: true })
        )
        (ok true)
    )
)

;; Update platform wallet
(define-public (update-platform-wallet (new-wallet principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set platform-wallet new-wallet)
        (ok true)
    )
)

;; Pause/unpause marketplace
(define-public (toggle-marketplace-pause)
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set marketplace-paused (not (var-get marketplace-paused)))
        (ok (var-get marketplace-paused))
    )
)

;; Helper function to get block info (simulated timestamp)
(define-private (get-stacks-block-info (offset uint))
    (ok (+ u1000000 offset)) ;; Simulated timestamp
)
