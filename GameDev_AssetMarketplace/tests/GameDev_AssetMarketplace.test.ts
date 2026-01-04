;; GameDev Marketplace Test Suite

;; Test Constants
(define-constant wallet-1 'ST1PQHQKV0RJXZFY1DGX8MNSNYVE3VGZJSRTPGZGM)
(define-constant wallet-2 'ST1SJ3DTE5DN7X54YDH5D64R3BCB6A2AG2ZQ8YPD5)
(define-constant wallet-3 'ST2CY5V39NHDPWSXMW9QDT3HC3GD6Q6XX4CFRK9AG)

;; Test 1: Create Asset
(define-public (test-create-asset)
    (let
        (
            (result (contract-call? .gamedev-marketplace create-asset
                u1 ;; 3D Model
                "Spaceship Model"
                u"High-quality 3D spaceship model with textures"
                "ipfs://QmXyz123..."
                u10 ;; 10% royalty
                u2 ;; Non-exclusive license
            ))
        )
        (print { test: "create-asset", result: result })
        result
    )
)

;; Test 2: List Asset
(define-public (test-list-asset)
    (let
        (
            (create-result (try! (test-create-asset)))
            (list-result (contract-call? .gamedev-marketplace list-asset
                create-result
                u1000000 ;; 1 STX
                u100000 ;; Duration
                u"Non-exclusive commercial use allowed"
            ))
        )
        (print { test: "list-asset", result: list-result })
        list-result
    )
)

;; Test 3: Make Offer
(define-public (test-make-offer)
    (let
        (
            (asset-id (try! (test-create-asset)))
            (offer-result (contract-call? .gamedev-marketplace make-offer
                asset-id
                u800000 ;; 0.8 STX offer
                u50000 ;; Duration
            ))
        )
        (print { test: "make-offer", result: offer-result })
        offer-result
    )
)

;; Test 4: Purchase Asset
(define-public (test-purchase-asset)
    (let
        (
            (listing-id (try! (test-list-asset)))
            (purchase-result (contract-call? .gamedev-marketplace purchase-asset listing-id))
        )
        (print { test: "purchase-asset", result: purchase-result })
        purchase-result
    )
)

;; Test 5: Cancel Listing
(define-public (test-cancel-listing)
    (let
        (
            (listing-id (try! (test-list-asset)))
            (cancel-result (contract-call? .gamedev-marketplace cancel-listing listing-id))
        )
        (print { test: "cancel-listing", result: cancel-result })
        cancel-result
    )
)

;; Test 6: Transfer Asset
(define-public (test-transfer-asset)
    (let
        (
            (asset-id (try! (test-create-asset)))
            (transfer-result (contract-call? .gamedev-marketplace transfer-asset
                asset-id
                wallet-2
            ))
        )
        (print { test: "transfer-asset", result: transfer-result })
        transfer-result
    )
)

;; Test 7: Multiple Asset Types
(define-public (test-multiple-asset-types)
    (begin
        (try! (contract-call? .gamedev-marketplace create-asset
            u2 "Texture Pack" u"HD texture collection" "ipfs://..." u5 u2))
        (try! (contract-call? .gamedev-marketplace create-asset
            u3 "Background Music" u"Ambient game music" "ipfs://..." u15 u3))
        (try! (contract-call? .gamedev-marketplace create-asset
            u6 "Complete Game" u"Full indie game project" "ipfs://..." u20 u1))
        (ok true)
    )
)

;; Test 8: Verify Creator (Admin only)
(define-public (test-verify-creator)
    (let
        (
            (verify-result (contract-call? .gamedev-marketplace verify-creator wallet-1))
        )
        (print { test: "verify-creator", result: verify-result })
        verify-result
    )
)

;; Test 9: Get Asset Info
(define-public (test-get-asset-info)
    (let
        (
            (asset-id (try! (test-create-asset)))
            (asset-info (contract-call? .gamedev-marketplace get-asset asset-id))
        )
        (print { test: "get-asset-info", asset-id: asset-id, info: asset-info })
        (ok asset-info)
    )
)

;; Test 10: Calculate Fees
(define-public (test-calculate-fees)
    (let
        (
            (price u1000000)
            (platform-fee (contract-call? .gamedev-marketplace get-platform-fee price))
            (royalty (contract-call? .gamedev-marketplace calculate-royalty price u10))
        )
        (print {
            test: "calculate-fees",
            price: price,
            platform-fee: platform-fee,
            royalty: royalty
        })
        (ok true)
    )
)

;; Run all tests
(define-public (run-all-tests)
    (begin
        (print "=== Running GameDev Marketplace Tests ===")
        (try! (test-create-asset))
        (try! (test-list-asset))
        (try! (test-make-offer))
        (try! (test-cancel-listing))
        (try! (test-transfer-asset))
        (try! (test-multiple-asset-types))
        (try! (test-get-asset-info))
        (try! (test-calculate-fees))
        (print "=== All Tests Completed ===")
        (ok true)
    )
)
