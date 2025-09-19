;; Virtual Real Estate Market
;; Marketplace for trading virtual land and property NFTs

(define-constant MARKET_OPERATOR tx-sender)
(define-constant ERR_ACCESS_RESTRICTED (err u800))
(define-constant ERR_PROPERTY_NOT_FOUND (err u801))
(define-constant ERR_LISTING_CONFLICT (err u802))
(define-constant ERR_PAYMENT_ERROR (err u803))
(define-constant ERR_PRICE_VALIDATION (err u804))
(define-constant ERR_SELF_TRANSACTION_BLOCKED (err u805))
(define-constant ERR_OWNERSHIP_VERIFICATION (err u806))
(define-constant ERR_DATA_VALIDATION (err u807))
(define-constant ERR_OFFER_TIMEOUT (err u808))

;; Virtual property listings
(define-map property-market uint {
    land-contract: principal,
    property-id: uint,
    landowner: principal,
    sale-price: uint,
    available: bool,
    listing-time: uint
})

;; Investor offers on properties
(define-map investor-offers { property-listing: uint, investor: principal } {
    offer-price: uint,
    deadline: uint,
    valid: bool
})

;; Landowner and investor metrics
(define-map real-estate-metrics principal {
    properties-traded: uint,
    investment-volume: uint,
    active-properties: uint
})

;; Market configuration
(define-data-var transaction-fee uint u300) ;; 3% in basis points
(define-data-var next-property-listing uint u1)
(define-data-var market-volume uint u0)

;; List virtual property
(define-public (list-virtual-property (land-contract <virtual-land-trait>) (property-id uint) (sale-price uint))
    (let ((listing-id (var-get next-property-listing))
          (landowner tx-sender)
          (contract-address (contract-of land-contract)))
        
        ;; Input validation
        (asserts! (> sale-price u0) ERR_PRICE_VALIDATION)
        (asserts! (<= sale-price u3000000000) ERR_PRICE_VALIDATION)
        (asserts! (<= property-id u4294967295) ERR_DATA_VALIDATION)
        
        ;; Verify property ownership
        (asserts! (is-some (unwrap-panic (contract-call? land-contract get-owner property-id))) ERR_OWNERSHIP_VERIFICATION)
        
        ;; Create property listing
        (map-set property-market listing-id {
            land-contract: contract-address,
            property-id: property-id,
            landowner: landowner,
            sale-price: sale-price,
            available: true,
            listing-time: stacks-block-height
        })
        
        ;; Update landowner metrics
        (let ((owner-metrics (default-to { properties-traded: u0, investment-volume: u0, active-properties: u0 }
                                         (map-get? real-estate-metrics landowner))))
            (map-set real-estate-metrics landowner
                (merge owner-metrics { active-properties: (+ (get active-properties owner-metrics) u1) }))
        )
        
        (var-set next-property-listing (+ listing-id u1))
        (ok listing-id)
    ))

;; Purchase virtual property
(define-public (buy-virtual-property (listing-id uint))
    (let ((listing (unwrap! (map-get? property-market listing-id) ERR_PROPERTY_NOT_FOUND))
          (investor tx-sender)
          (price (get sale-price listing))
          (seller (get landowner listing))
          (fee (/ (* price (var-get transaction-fee)) u10000))
          (seller-proceeds (- price fee)))
        
        (asserts! (get available listing) ERR_PROPERTY_NOT_FOUND)
        (asserts! (not (is-eq investor seller)) ERR_SELF_TRANSACTION_BLOCKED)
        
        ;; Process transaction
        (try! (stx-transfer? seller-proceeds investor seller))
        (try! (stx-transfer? fee investor MARKET_OPERATOR))
        
        ;; Update listing status
        (map-set property-market listing-id (merge listing { available: false }))
        
        ;; Update metrics
        (let ((seller-metrics (default-to { properties-traded: u0, investment-volume: u0, active-properties: u0 }
                                          (map-get? real-estate-metrics seller)))
              (investor-metrics (default-to { properties-traded: u0, investment-volume: u0, active-properties: u0 }
                                            (map-get? real-estate-metrics investor))))
            (map-set real-estate-metrics seller
                (merge seller-metrics {
                    properties-traded: (+ (get properties-traded seller-metrics) u1),
                    investment-volume: (+ (get investment-volume seller-metrics) price),
                    active-properties: (- (get active-properties seller-metrics) u1)
                }))
            (map-set real-estate-metrics investor
                (merge investor-metrics {
                    investment-volume: (+ (get investment-volume investor-metrics) price)
                }))
        )
        
        (var-set market-volume (+ (var-get market-volume) price))
        (ok true)
    ))

;; Make offer on property
(define-public (make-property-offer (listing-id uint) (offer-price uint) (offer-duration uint))
    (let ((listing (unwrap! (map-get? property-market listing-id) ERR_PROPERTY_NOT_FOUND))
          (investor tx-sender))
        
        (asserts! (> offer-price u0) ERR_PRICE_VALIDATION)
        (asserts! (<= offer-price u3000000000) ERR_PRICE_VALIDATION)
        (asserts! (> offer-duration u0) ERR_DATA_VALIDATION)
        (asserts! (<= offer-duration u144000) ERR_DATA_VALIDATION)
        
        (let ((deadline (+ stacks-block-height offer-duration)))
            (asserts! (get available listing) ERR_PROPERTY_NOT_FOUND)
            (asserts! (not (is-eq investor (get landowner listing))) ERR_SELF_TRANSACTION_BLOCKED)
            
            ;; Escrow offer amount
            (try! (stx-transfer? offer-price investor (as-contract tx-sender)))
            
            ;; Record offer
            (map-set investor-offers { property-listing: listing-id, investor: investor } {
                offer-price: offer-price,
                deadline: deadline,
                valid: true
            })
            
            (ok true)
        )
    ))

;; Accept investor offer
(define-public (accept-investor-offer (listing-id uint) (investor principal))
    (let ((listing (unwrap! (map-get? property-market listing-id) ERR_PROPERTY_NOT_FOUND))
          (landowner tx-sender)
          (offer-key { property-listing: listing-id, investor: investor }))
        
        (asserts! (> listing-id u0) ERR_DATA_VALIDATION)
        (asserts! (<= listing-id (var-get next-property-listing)) ERR_DATA_VALIDATION)
        
        (let ((offer (unwrap! (map-get? investor-offers offer-key) ERR_PROPERTY_NOT_FOUND))
              (amount (get offer-price offer))
              (fee (/ (* amount (var-get transaction-fee)) u10000))
              (seller-proceeds (- amount fee)))
            
            (asserts! (is-eq landowner (get landowner listing)) ERR_ACCESS_RESTRICTED)
            (asserts! (get available listing) ERR_PROPERTY_NOT_FOUND)
            (asserts! (get valid offer) ERR_PROPERTY_NOT_FOUND)
            (asserts! (<= stacks-block-height (get deadline offer)) ERR_OFFER_TIMEOUT)
            
            ;; Transfer from escrow
            (try! (as-contract (stx-transfer? seller-proceeds tx-sender landowner)))
            (try! (as-contract (stx-transfer? fee tx-sender MARKET_OPERATOR)))
            
            ;; Update listing and offer
            (map-set property-market listing-id (merge listing { available: false }))
            (map-set investor-offers offer-key (merge offer { valid: false }))
            
            (var-set market-volume (+ (var-get market-volume) amount))
            (ok true)
        )
    ))

;; Cancel property listing
(define-public (cancel-property-listing (listing-id uint))
    (let ((listing (unwrap! (map-get? property-market listing-id) ERR_PROPERTY_NOT_FOUND)))
        (asserts! (is-eq tx-sender (get landowner listing)) ERR_ACCESS_RESTRICTED)
        (asserts! (get available listing) ERR_PROPERTY_NOT_FOUND)
        
        (map-set property-market listing-id (merge listing { available: false }))
        (ok true)
    ))

;; Withdraw expired offer
(define-public (withdraw_expired_offer (listing-id uint))
    (let ((offer-key { property-listing: listing-id, investor: tx-sender }))
        (asserts! (> listing-id u0) ERR_DATA_VALIDATION)
        (asserts! (<= listing-id (var-get next-property-listing)) ERR_DATA_VALIDATION)
        
        (let ((offer (unwrap! (map-get? investor-offers offer-key) ERR_PROPERTY_NOT_FOUND)))
            (asserts! (get valid offer) ERR_PROPERTY_NOT_FOUND)
            (asserts! (> stacks-block-height (get deadline offer)) ERR_ACCESS_RESTRICTED)
            
            (try! (as-contract (stx-transfer? (get offer-price offer) tx-sender tx-sender)))
            (map-set investor-offers offer-key (merge offer { valid: false }))
            (ok (get offer-price offer))
        )
    ))

;; Update transaction fee (operator only)
(define-public (set-transaction-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender MARKET_OPERATOR) ERR_ACCESS_RESTRICTED)
        (asserts! (<= new-fee u1000) ERR_PRICE_VALIDATION)
        (var-set transaction-fee new-fee)
        (ok new-fee)
    ))

;; Read-only functions
(define-read-only (get-property-listing (listing-id uint))
    (map-get? property-market listing-id))

(define-read-only (get-investor-offer (listing-id uint) (investor principal))
    (map-get? investor-offers { property-listing: listing-id, investor: investor }))

(define-read-only (get-real-estate-stats (user principal))
    (map-get? real-estate-metrics user))

(define-read-only (get-transaction-fee)
    (var-get transaction-fee))

(define-read-only (get-market-volume)
    (var-get market-volume))

(define-read-only (calculate-transaction-fees (price uint))
    (let ((fee (/ (* price (var-get transaction-fee)) u10000)))
        {
            transaction-fee: fee,
            seller-proceeds: (- price fee)
        }
    ))

;; Virtual land trait definition
(define-trait virtual-land-trait
    (
        (get-owner (uint) (response (optional principal) uint))
        (transfer (uint principal principal) (response bool uint))
    ))
