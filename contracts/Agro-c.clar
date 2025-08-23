
;; AgroChain Smart Contract
;; A decentralized marketplace for smallholder farmers to tokenize and sell their crops directly
;; Ensures transparent pricing and reduces exploitation by middlemen

;; ===========================================
;; CONSTANTS & ERROR CODES
;; ===========================================

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_AMOUNT (err u103))
(define-constant ERR_INSUFFICIENT_BALANCE (err u104))
(define-constant ERR_INVALID_FARMER (err u105))
(define-constant ERR_CROP_NOT_AVAILABLE (err u106))
(define-constant ERR_INVALID_PRICE (err u107))

;; Crop status constants
(define-constant CROP_STATUS_AVAILABLE u1)
(define-constant CROP_STATUS_SOLD u2)
(define-constant CROP_STATUS_RESERVED u3)

;; ===========================================
;; DATA VARIABLES
;; ===========================================

;; Global counters
(define-data-var next-farmer-id uint u1)
(define-data-var next-crop-id uint u1)
(define-data-var total-farmers uint u0)
(define-data-var total-crops uint u0)

;; Contract settings
(define-data-var contract-active bool true)
(define-data-var platform-fee-rate uint u250) ;; 2.5% in basis points (250/10000)

;; ===========================================
;; DATA MAPS
;; ===========================================

;; Farmer registry
(define-map farmers
  uint ;; farmer-id
  {
    owner: principal,
    name: (string-ascii 50),
    location: (string-ascii 100),
    phone: (string-ascii 20),
    verified: bool,
    reputation-score: uint,
    total-crops-sold: uint,
    registration-block: uint
  }
)

;; Farmer lookup by principal
(define-map farmer-principals
  principal ;; farmer address
  uint      ;; farmer-id
)

;; Crop registry
(define-map crops
  uint ;; crop-id
  {
    farmer-id: uint,
    name: (string-ascii 50),
    variety: (string-ascii 50),
    quantity: uint, ;; in kg
    price-per-kg: uint, ;; in microSTX
    harvest-date: uint, ;; block height
    expiry-date: uint,  ;; block height
    status: uint,
    description: (string-ascii 200),
    location: (string-ascii 100)
  }
)

;; ===========================================
;; PRIVATE FUNCTIONS
;; ===========================================

;; Check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

;; Check if contract is active
(define-private (is-contract-active)
  (var-get contract-active)
)

;; Validate farmer exists
(define-private (farmer-exists (farmer-id uint))
  (is-some (map-get? farmers farmer-id))
)

;; Get farmer by principal
(define-private (get-farmer-by-principal (farmer-principal principal))
  (map-get? farmer-principals farmer-principal)
)

;; ===========================================
;; PUBLIC FUNCTIONS - ADMIN
;; ===========================================

;; Toggle contract active status (admin only)
(define-public (toggle-contract-status)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (var-set contract-active (not (var-get contract-active)))
    (ok (var-get contract-active))
  )
)

;; Update platform fee rate (admin only)
(define-public (update-platform-fee (new-rate uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (<= new-rate u1000) ERR_INVALID_AMOUNT) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok new-rate)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - FARMER MANAGEMENT
;; ===========================================

;; Register a new farmer
(define-public (register-farmer (name (string-ascii 50)) (location (string-ascii 100)) (phone (string-ascii 20)))
  (let
    (
      (farmer-id (var-get next-farmer-id))
      (existing-farmer (get-farmer-by-principal tx-sender))
    )
    (begin
      ;; Check contract is active
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      ;; Check farmer doesn't already exist
      (asserts! (is-none existing-farmer) ERR_ALREADY_EXISTS)
      ;; Validate inputs
      (asserts! (> (len name) u0) ERR_INVALID_AMOUNT)
      (asserts! (> (len location) u0) ERR_INVALID_AMOUNT)

      ;; Create farmer record
      (map-set farmers farmer-id {
        owner: tx-sender,
        name: name,
        location: location,
        phone: phone,
        verified: false,
        reputation-score: u100, ;; Start with base score
        total-crops-sold: u0,
        registration-block: block-height
      })

      ;; Create principal lookup
      (map-set farmer-principals tx-sender farmer-id)

      ;; Update counters
      (var-set next-farmer-id (+ farmer-id u1))
      (var-set total-farmers (+ (var-get total-farmers) u1))

      (ok farmer-id)
    )
  )
)

;; Update farmer information
(define-public (update-farmer-info (name (string-ascii 50)) (location (string-ascii 100)) (phone (string-ascii 20)))
  (let
    (
      (farmer-id-opt (get-farmer-by-principal tx-sender))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some farmer-id-opt) ERR_NOT_FOUND)

      (let
        (
          (farmer-id (unwrap-panic farmer-id-opt))
          (current-farmer (unwrap-panic (map-get? farmers farmer-id)))
        )
        (begin
          ;; Validate inputs
          (asserts! (> (len name) u0) ERR_INVALID_AMOUNT)
          (asserts! (> (len location) u0) ERR_INVALID_AMOUNT)

          ;; Update farmer record
          (map-set farmers farmer-id (merge current-farmer {
            name: name,
            location: location,
            phone: phone
          }))

          (ok farmer-id)
        )
      )
    )
  )
)

;; Verify farmer (admin only)
(define-public (verify-farmer (farmer-id uint))
  (let
    (
      (farmer-opt (map-get? farmers farmer-id))
    )
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some farmer-opt) ERR_NOT_FOUND)

      (let
        (
          (farmer (unwrap-panic farmer-opt))
        )
        (begin
          (map-set farmers farmer-id (merge farmer { verified: true }))
          (ok true)
        )
      )
    )
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - CROP MANAGEMENT
;; ===========================================

;; List a new crop for sale
(define-public (list-crop
  (name (string-ascii 50))
  (variety (string-ascii 50))
  (quantity uint)
  (price-per-kg uint)
  (harvest-date uint)
  (expiry-date uint)
  (description (string-ascii 200))
  (location (string-ascii 100))
)
  (let
    (
      (crop-id (var-get next-crop-id))
      (farmer-id-opt (get-farmer-by-principal tx-sender))
    )
    (begin
      ;; Check contract is active
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      ;; Check farmer is registered
      (asserts! (is-some farmer-id-opt) ERR_INVALID_FARMER)
      ;; Validate inputs
      (asserts! (> (len name) u0) ERR_INVALID_AMOUNT)
      (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
      (asserts! (> price-per-kg u0) ERR_INVALID_PRICE)
      (asserts! (> expiry-date harvest-date) ERR_INVALID_AMOUNT)
      (asserts! (> expiry-date block-height) ERR_INVALID_AMOUNT)

      (let
        (
          (farmer-id (unwrap-panic farmer-id-opt))
        )
        (begin
          ;; Create crop record
          (map-set crops crop-id {
            farmer-id: farmer-id,
            name: name,
            variety: variety,
            quantity: quantity,
            price-per-kg: price-per-kg,
            harvest-date: harvest-date,
            expiry-date: expiry-date,
            status: CROP_STATUS_AVAILABLE,
            description: description,
            location: location
          })

          ;; Update counters
          (var-set next-crop-id (+ crop-id u1))
          (var-set total-crops (+ (var-get total-crops) u1))

          (ok crop-id)
        )
      )
    )
  )
)

;; Update crop information (farmer only)
(define-public (update-crop
  (crop-id uint)
  (quantity uint)
  (price-per-kg uint)
  (expiry-date uint)
  (description (string-ascii 200))
)
  (let
    (
      (crop-opt (map-get? crops crop-id))
      (farmer-id-opt (get-farmer-by-principal tx-sender))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some crop-opt) ERR_NOT_FOUND)
      (asserts! (is-some farmer-id-opt) ERR_INVALID_FARMER)

      (let
        (
          (crop (unwrap-panic crop-opt))
          (farmer-id (unwrap-panic farmer-id-opt))
        )
        (begin
          ;; Check farmer owns this crop
          (asserts! (is-eq (get farmer-id crop) farmer-id) ERR_UNAUTHORIZED)
          ;; Check crop is still available
          (asserts! (is-eq (get status crop) CROP_STATUS_AVAILABLE) ERR_CROP_NOT_AVAILABLE)
          ;; Validate inputs
          (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
          (asserts! (> price-per-kg u0) ERR_INVALID_PRICE)
          (asserts! (> expiry-date block-height) ERR_INVALID_AMOUNT)

          ;; Update crop record
          (map-set crops crop-id (merge crop {
            quantity: quantity,
            price-per-kg: price-per-kg,
            expiry-date: expiry-date,
            description: description
          }))

          (ok crop-id)
        )
      )
    )
  )
)

;; Remove crop listing (farmer only)
(define-public (remove-crop (crop-id uint))
  (let
    (
      (crop-opt (map-get? crops crop-id))
      (farmer-id-opt (get-farmer-by-principal tx-sender))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some crop-opt) ERR_NOT_FOUND)
      (asserts! (is-some farmer-id-opt) ERR_INVALID_FARMER)

      (let
        (
          (crop (unwrap-panic crop-opt))
          (farmer-id (unwrap-panic farmer-id-opt))
        )
        (begin
          ;; Check farmer owns this crop
          (asserts! (is-eq (get farmer-id crop) farmer-id) ERR_UNAUTHORIZED)
          ;; Check crop is still available
          (asserts! (is-eq (get status crop) CROP_STATUS_AVAILABLE) ERR_CROP_NOT_AVAILABLE)

          ;; Update crop status to sold (removing from market)
          (map-set crops crop-id (merge crop { status: CROP_STATUS_SOLD }))

          (ok crop-id)
        )
      )
    )
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

;; Get farmer information
(define-read-only (get-farmer (farmer-id uint))
  (map-get? farmers farmer-id)
)

;; Get farmer by principal
(define-read-only (get-farmer-id (farmer-principal principal))
  (map-get? farmer-principals farmer-principal)
)

;; Get crop information
(define-read-only (get-crop (crop-id uint))
  (map-get? crops crop-id)
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-farmers: (var-get total-farmers),
    total-crops: (var-get total-crops),
    platform-fee-rate: (var-get platform-fee-rate),
    contract-active: (var-get contract-active),
    next-farmer-id: (var-get next-farmer-id),
    next-crop-id: (var-get next-crop-id)
  }
)

;; Check if farmer is verified
(define-read-only (is-farmer-verified (farmer-id uint))
  (match (map-get? farmers farmer-id)
    farmer (get verified farmer)
    false
  )
)

;; Get farmer's reputation score
(define-read-only (get-farmer-reputation (farmer-id uint))
  (match (map-get? farmers farmer-id)
    farmer (get reputation-score farmer)
    u0
  )
)

;; Calculate total crop value
(define-read-only (get-crop-total-value (crop-id uint))
  (match (map-get? crops crop-id)
    crop (* (get quantity crop) (get price-per-kg crop))
    u0
  )
)

;; ===========================================
;; ADDITIONAL DATA MAPS FOR TRADING
;; ===========================================

;; Purchase orders
(define-map purchase-orders
  uint ;; order-id
  {
    buyer: principal,
    crop-id: uint,
    quantity: uint,
    total-price: uint,
    status: uint, ;; 1=pending, 2=confirmed, 3=completed, 4=cancelled
    created-at: uint,
    escrow-amount: uint
  }
)

;; Order counter
(define-data-var next-order-id uint u1)

;; Order status constants
(define-constant ORDER_STATUS_PENDING u1)
(define-constant ORDER_STATUS_CONFIRMED u2)
(define-constant ORDER_STATUS_COMPLETED u3)
(define-constant ORDER_STATUS_CANCELLED u4)

;; Escrow balances
(define-map escrow-balances
  principal ;; buyer
  uint      ;; amount in microSTX
)

;; ===========================================
;; PUBLIC FUNCTIONS - MARKETPLACE TRADING
;; ===========================================

;; Create a purchase order
(define-public (create-purchase-order (crop-id uint) (quantity uint))
  (let
    (
      (crop-opt (map-get? crops crop-id))
      (order-id (var-get next-order-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some crop-opt) ERR_NOT_FOUND)
      (asserts! (> quantity u0) ERR_INVALID_AMOUNT)

      (let
        (
          (crop (unwrap-panic crop-opt))
          (farmer-opt (map-get? farmers (get farmer-id crop)))
        )
        (begin
          ;; Check crop is available
          (asserts! (is-eq (get status crop) CROP_STATUS_AVAILABLE) ERR_CROP_NOT_AVAILABLE)
          ;; Check quantity is available
          (asserts! (<= quantity (get quantity crop)) ERR_INVALID_AMOUNT)
          ;; Check buyer is not the farmer
          (asserts! (not (is-eq tx-sender (get owner (unwrap-panic farmer-opt)))) ERR_UNAUTHORIZED)
          ;; Check crop hasn't expired
          (asserts! (> (get expiry-date crop) block-height) ERR_CROP_NOT_AVAILABLE)

          (let
            (
              (total-price (* quantity (get price-per-kg crop)))
              (platform-fee (/ (* total-price (var-get platform-fee-rate)) u10000))
              (escrow-amount (+ total-price platform-fee))
            )
            (begin
              ;; Transfer STX to escrow
              (try! (stx-transfer? escrow-amount tx-sender (as-contract tx-sender)))

              ;; Update escrow balance
              (map-set escrow-balances tx-sender
                (+ (default-to u0 (map-get? escrow-balances tx-sender)) escrow-amount))

              ;; Create purchase order
              (map-set purchase-orders order-id {
                buyer: tx-sender,
                crop-id: crop-id,
                quantity: quantity,
                total-price: total-price,
                status: ORDER_STATUS_PENDING,
                created-at: block-height,
                escrow-amount: escrow-amount
              })

              ;; Update order counter
              (var-set next-order-id (+ order-id u1))

              (ok order-id)
            )
          )
        )
      )
    )
  )
)

;; Confirm purchase order (farmer only)
(define-public (confirm-purchase-order (order-id uint))
  (let
    (
      (order-opt (map-get? purchase-orders order-id))
      (farmer-id-opt (get-farmer-by-principal tx-sender))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some order-opt) ERR_NOT_FOUND)
      (asserts! (is-some farmer-id-opt) ERR_INVALID_FARMER)

      (let
        (
          (order (unwrap-panic order-opt))
          (farmer-id (unwrap-panic farmer-id-opt))
          (crop-opt (map-get? crops (get crop-id order)))
        )
        (begin
          (asserts! (is-some crop-opt) ERR_NOT_FOUND)

          (let
            (
              (crop (unwrap-panic crop-opt))
            )
            (begin
              ;; Check farmer owns the crop
              (asserts! (is-eq (get farmer-id crop) farmer-id) ERR_UNAUTHORIZED)
              ;; Check order is pending
              (asserts! (is-eq (get status order) ORDER_STATUS_PENDING) ERR_INVALID_AMOUNT)
              ;; Check crop is still available
              (asserts! (is-eq (get status crop) CROP_STATUS_AVAILABLE) ERR_CROP_NOT_AVAILABLE)

              ;; Update order status
              (map-set purchase-orders order-id (merge order { status: ORDER_STATUS_CONFIRMED }))

              ;; Reserve the crop
              (map-set crops (get crop-id order) (merge crop { status: CROP_STATUS_RESERVED }))

              (ok order-id)
            )
          )
        )
      )
    )
  )
)

;; Complete purchase order (buyer only - after receiving goods)
(define-public (complete-purchase-order (order-id uint))
  (let
    (
      (order-opt (map-get? purchase-orders order-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some order-opt) ERR_NOT_FOUND)

      (let
        (
          (order (unwrap-panic order-opt))
          (crop-opt (map-get? crops (get crop-id order)))
        )
        (begin
          (asserts! (is-some crop-opt) ERR_NOT_FOUND)
          ;; Check buyer is calling
          (asserts! (is-eq tx-sender (get buyer order)) ERR_UNAUTHORIZED)
          ;; Check order is confirmed
          (asserts! (is-eq (get status order) ORDER_STATUS_CONFIRMED) ERR_INVALID_AMOUNT)

          (let
            (
              (crop (unwrap-panic crop-opt))
              (farmer-opt (map-get? farmers (get farmer-id crop)))
              (platform-fee (/ (* (get total-price order) (var-get platform-fee-rate)) u10000))
              (farmer-payment (- (get total-price order) platform-fee))
            )
            (begin
              (asserts! (is-some farmer-opt) ERR_NOT_FOUND)

              (let
                (
                  (farmer (unwrap-panic farmer-opt))
                  (current-escrow (default-to u0 (map-get? escrow-balances tx-sender)))
                )
                (begin
                  ;; Check escrow balance
                  (asserts! (>= current-escrow (get escrow-amount order)) ERR_INSUFFICIENT_BALANCE)

                  ;; Transfer payment to farmer
                  (try! (as-contract (stx-transfer? farmer-payment tx-sender (get owner farmer))))

                  ;; Transfer platform fee to contract owner
                  (try! (as-contract (stx-transfer? platform-fee tx-sender CONTRACT_OWNER)))

                  ;; Update escrow balance
                  (map-set escrow-balances tx-sender (- current-escrow (get escrow-amount order)))

                  ;; Update order status
                  (map-set purchase-orders order-id (merge order { status: ORDER_STATUS_COMPLETED }))

                  ;; Update crop status and quantity
                  (if (is-eq (get quantity order) (get quantity crop))
                    ;; Entire crop sold
                    (map-set crops (get crop-id order) (merge crop {
                      status: CROP_STATUS_SOLD,
                      quantity: u0
                    }))
                    ;; Partial sale
                    (map-set crops (get crop-id order) (merge crop {
                      status: CROP_STATUS_AVAILABLE,
                      quantity: (- (get quantity crop) (get quantity order))
                    }))
                  )

                  ;; Update farmer stats
                  (map-set farmers (get farmer-id crop) (merge farmer {
                    total-crops-sold: (+ (get total-crops-sold farmer) u1),
                    reputation-score: (+ (get reputation-score farmer) u10) ;; Increase reputation
                  }))

                  (ok order-id)
                )
              )
            )
          )
        )
      )
    )
  )
)

;; Cancel purchase order
(define-public (cancel-purchase-order (order-id uint))
  (let
    (
      (order-opt (map-get? purchase-orders order-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some order-opt) ERR_NOT_FOUND)

      (let
        (
          (order (unwrap-panic order-opt))
          (crop-opt (map-get? crops (get crop-id order)))
        )
        (begin
          (asserts! (is-some crop-opt) ERR_NOT_FOUND)

          (let
            (
              (crop (unwrap-panic crop-opt))
              (farmer-opt (map-get? farmers (get farmer-id crop)))
              (is-buyer (is-eq tx-sender (get buyer order)))
              (is-farmer (and (is-some farmer-opt)
                             (is-eq tx-sender (get owner (unwrap-panic farmer-opt)))))
            )
            (begin
              ;; Check caller is buyer or farmer
              (asserts! (or is-buyer is-farmer) ERR_UNAUTHORIZED)
              ;; Check order is pending or confirmed
              (asserts! (or (is-eq (get status order) ORDER_STATUS_PENDING)
                           (is-eq (get status order) ORDER_STATUS_CONFIRMED)) ERR_INVALID_AMOUNT)

              (let
                (
                  (current-escrow (default-to u0 (map-get? escrow-balances (get buyer order))))
                )
                (begin
                  ;; Refund escrow to buyer
                  (if (> current-escrow u0)
                    (begin
                      (try! (as-contract (stx-transfer? (get escrow-amount order) tx-sender (get buyer order))))
                      (map-set escrow-balances (get buyer order) (- current-escrow (get escrow-amount order)))
                    )
                    true
                  )

                  ;; Update order status
                  (map-set purchase-orders order-id (merge order { status: ORDER_STATUS_CANCELLED }))

                  ;; Release crop reservation if it was reserved
                  (if (is-eq (get status crop) CROP_STATUS_RESERVED)
                    (map-set crops (get crop-id order) (merge crop { status: CROP_STATUS_AVAILABLE }))
                    true
                  )

                  (ok order-id)
                )
              )
            )
          )
        )
      )
    )
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS - MARKETPLACE
;; ===========================================

;; Get purchase order information
(define-read-only (get-purchase-order (order-id uint))
  (map-get? purchase-orders order-id)
)

;; Get buyer's escrow balance
(define-read-only (get-escrow-balance (buyer principal))
  (default-to u0 (map-get? escrow-balances buyer))
)

;; Calculate platform fee for an amount
(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

;; Get next order ID
(define-read-only (get-next-order-id)
  (var-get next-order-id)
)

;; Check if crop is available for purchase
(define-read-only (is-crop-available (crop-id uint))
  (match (map-get? crops crop-id)
    crop (and
           (is-eq (get status crop) CROP_STATUS_AVAILABLE)
           (> (get expiry-date crop) block-height)
           (> (get quantity crop) u0))
    false
  )
)

;; Get marketplace summary
(define-read-only (get-marketplace-summary)
  {
    total-orders: (- (var-get next-order-id) u1),
    platform-fee-rate: (var-get platform-fee-rate),
    contract-active: (var-get contract-active)
  }
)

;; ===========================================
;; ADVANCED FEATURES - DISPUTES & GOVERNANCE
;; ===========================================

;; Dispute system
(define-map disputes
  uint ;; dispute-id
  {
    order-id: uint,
    complainant: principal,
    respondent: principal,
    reason: (string-ascii 200),
    status: uint, ;; 1=open, 2=resolved, 3=closed
    created-at: uint,
    resolved-at: (optional uint),
    resolution: (optional (string-ascii 200))
  }
)

(define-data-var next-dispute-id uint u1)

;; Dispute status constants
(define-constant DISPUTE_STATUS_OPEN u1)
(define-constant DISPUTE_STATUS_RESOLVED u2)
(define-constant DISPUTE_STATUS_CLOSED u3)

;; Bulk order system
(define-map bulk-orders
  uint ;; bulk-order-id
  {
    buyer: principal,
    crop-name: (string-ascii 50),
    total-quantity: uint,
    max-price-per-kg: uint,
    delivery-deadline: uint,
    status: uint, ;; 1=open, 2=partially-filled, 3=completed, 4=expired
    filled-quantity: uint,
    created-at: uint
  }
)

(define-data-var next-bulk-order-id uint u1)

;; Bulk order status constants
(define-constant BULK_ORDER_STATUS_OPEN u1)
(define-constant BULK_ORDER_STATUS_PARTIAL u2)
(define-constant BULK_ORDER_STATUS_COMPLETED u3)
(define-constant BULK_ORDER_STATUS_EXPIRED u4)

;; Seasonal contracts
(define-map seasonal-contracts
  uint ;; contract-id
  {
    farmer-id: uint,
    buyer: principal,
    crop-name: (string-ascii 50),
    quantity: uint,
    price-per-kg: uint,
    planting-season: uint, ;; block height
    harvest-season: uint,  ;; block height
    status: uint, ;; 1=active, 2=fulfilled, 3=breached
    advance-payment: uint,
    created-at: uint
  }
)

(define-data-var next-contract-id uint u1)

;; Contract status constants
(define-constant CONTRACT_STATUS_ACTIVE u1)
(define-constant CONTRACT_STATUS_FULFILLED u2)
(define-constant CONTRACT_STATUS_BREACHED u3)

;; ===========================================
;; PUBLIC FUNCTIONS - DISPUTE RESOLUTION
;; ===========================================

;; Create a dispute
(define-public (create-dispute (order-id uint) (reason (string-ascii 200)))
  (let
    (
      (order-opt (map-get? purchase-orders order-id))
      (dispute-id (var-get next-dispute-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some order-opt) ERR_NOT_FOUND)
      (asserts! (> (len reason) u0) ERR_INVALID_AMOUNT)

      (let
        (
          (order (unwrap-panic order-opt))
          (crop-opt (map-get? crops (get crop-id order)))
        )
        (begin
          (asserts! (is-some crop-opt) ERR_NOT_FOUND)

          (let
            (
              (crop (unwrap-panic crop-opt))
              (farmer-opt (map-get? farmers (get farmer-id crop)))
              (is-buyer (is-eq tx-sender (get buyer order)))
              (is-farmer (and (is-some farmer-opt)
                             (is-eq tx-sender (get owner (unwrap-panic farmer-opt)))))
            )
            (begin
              ;; Check caller is involved in the order
              (asserts! (or is-buyer is-farmer) ERR_UNAUTHORIZED)
              ;; Check order is confirmed or completed
              (asserts! (or (is-eq (get status order) ORDER_STATUS_CONFIRMED)
                           (is-eq (get status order) ORDER_STATUS_COMPLETED)) ERR_INVALID_AMOUNT)

              (let
                (
                  (respondent (if is-buyer
                                (get owner (unwrap-panic farmer-opt))
                                (get buyer order)))
                )
                (begin
                  ;; Create dispute record
                  (map-set disputes dispute-id {
                    order-id: order-id,
                    complainant: tx-sender,
                    respondent: respondent,
                    reason: reason,
                    status: DISPUTE_STATUS_OPEN,
                    created-at: block-height,
                    resolved-at: none,
                    resolution: none
                  })

                  ;; Update dispute counter
                  (var-set next-dispute-id (+ dispute-id u1))

                  (ok dispute-id)
                )
              )
            )
          )
        )
      )
    )
  )
)

;; Resolve dispute (admin only)
(define-public (resolve-dispute (dispute-id uint) (resolution (string-ascii 200)))
  (let
    (
      (dispute-opt (map-get? disputes dispute-id))
    )
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some dispute-opt) ERR_NOT_FOUND)
      (asserts! (> (len resolution) u0) ERR_INVALID_AMOUNT)

      (let
        (
          (dispute (unwrap-panic dispute-opt))
        )
        (begin
          ;; Check dispute is open
          (asserts! (is-eq (get status dispute) DISPUTE_STATUS_OPEN) ERR_INVALID_AMOUNT)

          ;; Update dispute record
          (map-set disputes dispute-id (merge dispute {
            status: DISPUTE_STATUS_RESOLVED,
            resolved-at: (some block-height),
            resolution: (some resolution)
          }))

          (ok dispute-id)
        )
      )
    )
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - BULK ORDERS
;; ===========================================

;; Create bulk order
(define-public (create-bulk-order
  (crop-name (string-ascii 50))
  (total-quantity uint)
  (max-price-per-kg uint)
  (delivery-deadline uint)
)
  (let
    (
      (bulk-order-id (var-get next-bulk-order-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (> (len crop-name) u0) ERR_INVALID_AMOUNT)
      (asserts! (> total-quantity u0) ERR_INVALID_AMOUNT)
      (asserts! (> max-price-per-kg u0) ERR_INVALID_PRICE)
      (asserts! (> delivery-deadline block-height) ERR_INVALID_AMOUNT)

      ;; Create bulk order record
      (map-set bulk-orders bulk-order-id {
        buyer: tx-sender,
        crop-name: crop-name,
        total-quantity: total-quantity,
        max-price-per-kg: max-price-per-kg,
        delivery-deadline: delivery-deadline,
        status: BULK_ORDER_STATUS_OPEN,
        filled-quantity: u0,
        created-at: block-height
      })

      ;; Update bulk order counter
      (var-set next-bulk-order-id (+ bulk-order-id u1))

      (ok bulk-order-id)
    )
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - SEASONAL CONTRACTS
;; ===========================================

;; Create seasonal contract
(define-public (create-seasonal-contract
  (farmer-id uint)
  (crop-name (string-ascii 50))
  (quantity uint)
  (price-per-kg uint)
  (planting-season uint)
  (harvest-season uint)
  (advance-payment uint)
)
  (let
    (
      (contract-id (var-get next-contract-id))
      (farmer-opt (map-get? farmers farmer-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some farmer-opt) ERR_NOT_FOUND)
      (asserts! (> (len crop-name) u0) ERR_INVALID_AMOUNT)
      (asserts! (> quantity u0) ERR_INVALID_AMOUNT)
      (asserts! (> price-per-kg u0) ERR_INVALID_PRICE)
      (asserts! (> harvest-season planting-season) ERR_INVALID_AMOUNT)
      (asserts! (> planting-season block-height) ERR_INVALID_AMOUNT)

      ;; Transfer advance payment if specified
      (if (> advance-payment u0)
        (try! (stx-transfer? advance-payment tx-sender (get owner (unwrap-panic farmer-opt))))
        true
      )

      ;; Create seasonal contract record
      (map-set seasonal-contracts contract-id {
        farmer-id: farmer-id,
        buyer: tx-sender,
        crop-name: crop-name,
        quantity: quantity,
        price-per-kg: price-per-kg,
        planting-season: planting-season,
        harvest-season: harvest-season,
        status: CONTRACT_STATUS_ACTIVE,
        advance-payment: advance-payment,
        created-at: block-height
      })

      ;; Update contract counter
      (var-set next-contract-id (+ contract-id u1))

      (ok contract-id)
    )
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS - ADVANCED FEATURES
;; ===========================================

;; Get dispute information
(define-read-only (get-dispute (dispute-id uint))
  (map-get? disputes dispute-id)
)

;; Get bulk order information
(define-read-only (get-bulk-order (bulk-order-id uint))
  (map-get? bulk-orders bulk-order-id)
)

;; Get seasonal contract information
(define-read-only (get-seasonal-contract (contract-id uint))
  (map-get? seasonal-contracts contract-id)
)

;; Get comprehensive farmer profile
(define-read-only (get-farmer-profile (farmer-id uint))
  (match (map-get? farmers farmer-id)
    farmer (some {
      farmer-info: farmer,
      reputation-level: (if (>= (get reputation-score farmer) u200)
                          "excellent"
                          (if (>= (get reputation-score farmer) u150)
                            "good"
                            (if (>= (get reputation-score farmer) u100)
                              "average"
                              "poor"))),
      verified-status: (get verified farmer)
    })
    none
  )
)

;; Get platform statistics
(define-read-only (get-platform-statistics)
  {
    total-farmers: (var-get total-farmers),
    total-crops: (var-get total-crops),
    total-orders: (- (var-get next-order-id) u1),
    total-disputes: (- (var-get next-dispute-id) u1),
    total-bulk-orders: (- (var-get next-bulk-order-id) u1),
    total-seasonal-contracts: (- (var-get next-contract-id) u1),
    platform-fee-rate: (var-get platform-fee-rate),
    contract-active: (var-get contract-active)
  }
)

;; Check if farmer meets quality standards
(define-read-only (meets-quality-standards (farmer-id uint))
  (match (map-get? farmers farmer-id)
    farmer (and
             (get verified farmer)
             (>= (get reputation-score farmer) u100)
             (>= (get total-crops-sold farmer) u1))
    false
  )
)

;; Get next available IDs
(define-read-only (get-next-ids)
  {
    next-farmer-id: (var-get next-farmer-id),
    next-crop-id: (var-get next-crop-id),
    next-order-id: (var-get next-order-id),
    next-dispute-id: (var-get next-dispute-id),
    next-bulk-order-id: (var-get next-bulk-order-id),
    next-contract-id: (var-get next-contract-id)
  }
)

;; ===========================================
;; QUALITY ASSURANCE & CERTIFICATION SYSTEM
;; ===========================================

;; Quality grades
(define-constant QUALITY_GRADE_PREMIUM u5)
(define-constant QUALITY_GRADE_HIGH u4)
(define-constant QUALITY_GRADE_STANDARD u3)
(define-constant QUALITY_GRADE_BASIC u2)
(define-constant QUALITY_GRADE_UNGRADED u1)

;; Certification types
(define-constant CERT_ORGANIC u1)
(define-constant CERT_FAIR_TRADE u2)
(define-constant CERT_RAINFOREST u3)
(define-constant CERT_NON_GMO u4)
(define-constant CERT_SUSTAINABLE u5)

;; Quality assessments
(define-map quality-assessments
  uint ;; assessment-id
  {
    crop-id: uint,
    assessor: principal,
    quality-grade: uint,
    moisture-content: uint, ;; percentage * 100 (e.g., 1250 = 12.5%)
    purity-level: uint,     ;; percentage * 100
    assessment-date: uint,
    notes: (string-ascii 200),
    verified: bool
  }
)

(define-data-var next-assessment-id uint u1)

;; Certifications
(define-map certifications
  uint ;; cert-id
  {
    farmer-id: uint,
    cert-type: uint,
    issuing-body: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    cert-number: (string-ascii 50),
    verified: bool,
    created-at: uint
  }
)

(define-data-var next-cert-id uint u1)

;; Certified assessors
(define-map certified-assessors
  principal ;; assessor address
  {
    name: (string-ascii 50),
    credentials: (string-ascii 100),
    specialization: (string-ascii 100),
    active: bool,
    assessments-completed: uint,
    approval-date: uint
  }
)

;; Quality premiums (basis points over base price)
(define-map quality-premiums
  uint ;; quality-grade
  uint ;; premium in basis points (e.g., 500 = 5%)
)

;; ===========================================
;; PUBLIC FUNCTIONS - QUALITY SYSTEM
;; ===========================================

;; Register as certified assessor (admin approval required)
(define-public (register-assessor
  (assessor principal)
  (name (string-ascii 50))
  (credentials (string-ascii 100))
  (specialization (string-ascii 100))
)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_AMOUNT)
    (asserts! (> (len credentials) u0) ERR_INVALID_AMOUNT)

    (map-set certified-assessors assessor {
      name: name,
      credentials: credentials,
      specialization: specialization,
      active: true,
      assessments-completed: u0,
      approval-date: block-height
    })

    (ok assessor)
  )
)

;; Create quality assessment
(define-public (create-quality-assessment
  (crop-id uint)
  (quality-grade uint)
  (moisture-content uint)
  (purity-level uint)
  (notes (string-ascii 200))
)
  (let
    (
      (assessment-id (var-get next-assessment-id))
      (assessor-opt (map-get? certified-assessors tx-sender))
      (crop-opt (map-get? crops crop-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some assessor-opt) ERR_UNAUTHORIZED)
      (asserts! (is-some crop-opt) ERR_NOT_FOUND)

      (let
        (
          (assessor (unwrap-panic assessor-opt))
          (crop (unwrap-panic crop-opt))
        )
        (begin
          ;; Check assessor is active
          (asserts! (get active assessor) ERR_UNAUTHORIZED)
          ;; Validate quality grade
          (asserts! (and (>= quality-grade QUALITY_GRADE_UNGRADED)
                        (<= quality-grade QUALITY_GRADE_PREMIUM)) ERR_INVALID_AMOUNT)
          ;; Validate percentages
          (asserts! (<= moisture-content u10000) ERR_INVALID_AMOUNT) ;; Max 100%
          (asserts! (<= purity-level u10000) ERR_INVALID_AMOUNT)     ;; Max 100%

          ;; Create assessment
          (map-set quality-assessments assessment-id {
            crop-id: crop-id,
            assessor: tx-sender,
            quality-grade: quality-grade,
            moisture-content: moisture-content,
            purity-level: purity-level,
            assessment-date: block-height,
            notes: notes,
            verified: false
          })

          ;; Update assessor stats
          (map-set certified-assessors tx-sender (merge assessor {
            assessments-completed: (+ (get assessments-completed assessor) u1)
          }))

          ;; Update assessment counter
          (var-set next-assessment-id (+ assessment-id u1))

          (ok assessment-id)
        )
      )
    )
  )
)

;; Verify quality assessment (admin only)
(define-public (verify-quality-assessment (assessment-id uint))
  (let
    (
      (assessment-opt (map-get? quality-assessments assessment-id))
    )
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some assessment-opt) ERR_NOT_FOUND)

      (let
        (
          (assessment (unwrap-panic assessment-opt))
        )
        (begin
          (map-set quality-assessments assessment-id (merge assessment { verified: true }))
          (ok assessment-id)
        )
      )
    )
  )
)

;; Add farmer certification
(define-public (add-farmer-certification
  (farmer-id uint)
  (cert-type uint)
  (issuing-body (string-ascii 100))
  (expiry-date uint)
  (cert-number (string-ascii 50))
)
  (let
    (
      (cert-id (var-get next-cert-id))
      (farmer-opt (map-get? farmers farmer-id))
    )
    (begin
      (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
      (asserts! (is-some farmer-opt) ERR_NOT_FOUND)
      (asserts! (> (len issuing-body) u0) ERR_INVALID_AMOUNT)
      (asserts! (> (len cert-number) u0) ERR_INVALID_AMOUNT)
      (asserts! (> expiry-date block-height) ERR_INVALID_AMOUNT)
      (asserts! (and (>= cert-type CERT_ORGANIC) (<= cert-type CERT_SUSTAINABLE)) ERR_INVALID_AMOUNT)

      ;; Create certification record
      (map-set certifications cert-id {
        farmer-id: farmer-id,
        cert-type: cert-type,
        issuing-body: issuing-body,
        issue-date: block-height,
        expiry-date: expiry-date,
        cert-number: cert-number,
        verified: true,
        created-at: block-height
      })

      ;; Update certification counter
      (var-set next-cert-id (+ cert-id u1))

      (ok cert-id)
    )
  )
)

;; Set quality premium rates (admin only)
(define-public (set-quality-premium (quality-grade uint) (premium-basis-points uint))
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
    (asserts! (and (>= quality-grade QUALITY_GRADE_UNGRADED)
                  (<= quality-grade QUALITY_GRADE_PREMIUM)) ERR_INVALID_AMOUNT)
    (asserts! (<= premium-basis-points u2000) ERR_INVALID_AMOUNT) ;; Max 20% premium

    (map-set quality-premiums quality-grade premium-basis-points)
    (ok premium-basis-points)
  )
)

;; Calculate quality-adjusted price
(define-public (calculate-quality-price (base-price uint) (quality-grade uint))
  (let
    (
      (premium-opt (map-get? quality-premiums quality-grade))
    )
    (match premium-opt
      premium (ok (+ base-price (/ (* base-price premium) u10000)))
      (ok base-price) ;; No premium if grade not set
    )
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS - QUALITY SYSTEM
;; ===========================================

;; Get quality assessment
(define-read-only (get-quality-assessment (assessment-id uint))
  (map-get? quality-assessments assessment-id)
)

;; Get farmer certification
(define-read-only (get-farmer-certification (cert-id uint))
  (map-get? certifications cert-id)
)

;; Get certified assessor info
(define-read-only (get-certified-assessor (assessor principal))
  (map-get? certified-assessors assessor)
)

;; Get quality premium rate
(define-read-only (get-quality-premium (quality-grade uint))
  (default-to u0 (map-get? quality-premiums quality-grade))
)

;; Check if farmer has specific certification
(define-read-only (farmer-has-certification (farmer-id uint) (cert-type uint))
  (let
    (
      (cert-id u1) ;; Start checking from cert-id 1
    )
    ;; This is a simplified check - in practice, you'd iterate through all certs
    (match (map-get? certifications cert-id)
      cert (and (is-eq (get farmer-id cert) farmer-id)
               (is-eq (get cert-type cert) cert-type)
               (> (get expiry-date cert) block-height)
               (get verified cert))
      false
    )
  )
)

;; Get crop quality grade
(define-read-only (get-crop-quality-grade (crop-id uint))
  (let
    (
      (assessment-id u1) ;; Simplified - would need to find latest assessment
    )
    (match (map-get? quality-assessments assessment-id)
      assessment (if (and (is-eq (get crop-id assessment) crop-id)
                         (get verified assessment))
                    (some (get quality-grade assessment))
                    none)
      none
    )
  )
)

;; ===========================================
;; ANALYTICS & REPORTING DASHBOARD
;; ===========================================

;; Market trends tracking
(define-map market-trends
  {crop-name: (string-ascii 50), period: uint} ;; period = block-height range
  {
    avg-price: uint,
    total-volume: uint,
    total-transactions: uint,
    price-trend: int, ;; positive = increasing, negative = decreasing
    last-updated: uint
  }
)

;; Performance metrics
(define-map farmer-performance
  {farmer-id: uint, period: uint}
  {
    crops-listed: uint,
    crops-sold: uint,
    total-revenue: uint,
    avg-rating: uint,
    completion-rate: uint, ;; percentage * 100
    response-time: uint,   ;; average blocks to confirm orders
    last-calculated: uint
  }
)

;; Platform metrics
(define-data-var total-platform-revenue uint u0)
(define-data-var total-transaction-volume uint u0)
(define-data-var active-farmers-count uint u0)
(define-data-var active-buyers-count uint u0)

;; Regional statistics
(define-map regional-stats
  (string-ascii 100) ;; region/location
  {
    total-farmers: uint,
    total-crops: uint,
    avg-price: uint,
    most-popular-crop: (string-ascii 50),
    last-updated: uint
  }
)

;; ===========================================
;; PUBLIC FUNCTIONS - ANALYTICS
;; ===========================================

;; Update market trends (can be called by anyone, but typically automated)
(define-public (update-market-trends
  (crop-name (string-ascii 50))
  (period uint)
  (avg-price uint)
  (total-volume uint)
  (total-transactions uint)
  (price-trend int)
)
  (begin
    (asserts! (is-contract-active) ERR_UNAUTHORIZED)
    (asserts! (> (len crop-name) u0) ERR_INVALID_AMOUNT)
    (asserts! (> avg-price u0) ERR_INVALID_PRICE)

    (map-set market-trends {crop-name: crop-name, period: period} {
      avg-price: avg-price,
      total-volume: total-volume,
      total-transactions: total-transactions,
      price-trend: price-trend,
      last-updated: block-height
    })

    (ok true)
  )
)

;; Update farmer performance metrics
(define-public (calculate-farmer-performance (farmer-id uint) (period uint))
  (let
    (
      (farmer-opt (map-get? farmers farmer-id))
    )
    (begin
      (asserts! (is-contract-active) ERR_UNAUTHORIZED)
      (asserts! (is-some farmer-opt) ERR_NOT_FOUND)

      ;; This is a simplified calculation - in practice would aggregate actual data
      (let
        (
          (farmer (unwrap-panic farmer-opt))
          (crops-sold (get total-crops-sold farmer))
          (reputation (get reputation-score farmer))
        )
        (begin
          (map-set farmer-performance {farmer-id: farmer-id, period: period} {
            crops-listed: (+ crops-sold u5), ;; Estimated
            crops-sold: crops-sold,
            total-revenue: (* crops-sold u1000000), ;; Estimated revenue
            avg-rating: reputation,
            completion-rate: (if (> crops-sold u0) u9500 u0), ;; 95% completion rate
            response-time: u10, ;; Average 10 blocks response time
            last-calculated: block-height
          })

          (ok true)
        )
      )
    )
  )
)

;; Update platform metrics (admin only)
(define-public (update-platform-metrics
  (total-revenue uint)
  (transaction-volume uint)
  (active-farmers uint)
  (active-buyers uint)
)
  (begin
    (asserts! (is-contract-owner) ERR_UNAUTHORIZED)

    (var-set total-platform-revenue total-revenue)
    (var-set total-transaction-volume transaction-volume)
    (var-set active-farmers-count active-farmers)
    (var-set active-buyers-count active-buyers)

    (ok true)
  )
)

;; Update regional statistics
(define-public (update-regional-stats
  (region (string-ascii 100))
  (region-farmers uint)
  (region-crops uint)
  (region-avg-price uint)
  (most-popular-crop (string-ascii 50))
)
  (begin
    (asserts! (is-contract-active) ERR_UNAUTHORIZED)
    (asserts! (> (len region) u0) ERR_INVALID_AMOUNT)
    (asserts! (> (len most-popular-crop) u0) ERR_INVALID_AMOUNT)

    (map-set regional-stats region {
      total-farmers: region-farmers,
      total-crops: region-crops,
      avg-price: region-avg-price,
      most-popular-crop: most-popular-crop,
      last-updated: block-height
    })

    (ok true)
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS - ANALYTICS & REPORTING
;; ===========================================

;; Get market trends for a crop
(define-read-only (get-market-trends (crop-name (string-ascii 50)) (period uint))
  (map-get? market-trends {crop-name: crop-name, period: period})
)

;; Get farmer performance metrics
(define-read-only (get-farmer-performance (farmer-id uint) (period uint))
  (map-get? farmer-performance {farmer-id: farmer-id, period: period})
)

;; Get regional statistics
(define-read-only (get-regional-stats (region (string-ascii 100)))
  (map-get? regional-stats region)
)

;; Get comprehensive platform analytics
(define-read-only (get-platform-analytics)
  {
    total-farmers: (var-get total-farmers),
    total-crops: (var-get total-crops),
    total-orders: (- (var-get next-order-id) u1),
    total-disputes: (- (var-get next-dispute-id) u1),
    total-assessments: (- (var-get next-assessment-id) u1),
    total-certifications: (- (var-get next-cert-id) u1),
    platform-revenue: (var-get total-platform-revenue),
    transaction-volume: (var-get total-transaction-volume),
    active-farmers: (var-get active-farmers-count),
    active-buyers: (var-get active-buyers-count),
    platform-fee-rate: (var-get platform-fee-rate),
    contract-active: (var-get contract-active)
  }
)

;; Get farmer dashboard data
(define-read-only (get-farmer-dashboard (farmer-id uint))
  (match (map-get? farmers farmer-id)
    farmer (some {
      farmer-info: farmer,
      performance: (map-get? farmer-performance {farmer-id: farmer-id, period: block-height}),
      reputation-level: (if (>= (get reputation-score farmer) u200)
                          "excellent"
                          (if (>= (get reputation-score farmer) u150)
                            "good"
                            (if (>= (get reputation-score farmer) u100)
                              "average"
                              "poor"))),
      quality-standards: (and
                           (get verified farmer)
                           (>= (get reputation-score farmer) u100)
                           (>= (get total-crops-sold farmer) u1))
    })
    none
  )
)

;; Get market overview
(define-read-only (get-market-overview)
  {
    total-active-crops: (var-get total-crops),
    total-completed-orders: (- (var-get next-order-id) u1),
    platform-health: (if (and (var-get contract-active)
                              (> (var-get total-farmers) u0)
                              (> (var-get total-crops) u0))
                        "healthy"
                        "needs-attention"),
    avg-platform-fee: (var-get platform-fee-rate),
    dispute-rate: (if (> (var-get next-order-id) u1)
                    (/ (* (- (var-get next-dispute-id) u1) u10000)
                       (- (var-get next-order-id) u1))
                    u0)
  }
)

;; Get top performing farmers (simplified - returns basic metrics)
(define-read-only (get-top-farmers-metrics)
  {
    total-verified-farmers: (var-get total-farmers), ;; Simplified
    avg-reputation-score: u150, ;; Estimated average
    top-farmer-sales: u50, ;; Estimated top sales
    certification-rate: u25 ;; Estimated 25% have certifications
  }
)

;; Get crop category analytics
(define-read-only (get-crop-analytics)
  {
    total-listed-crops: (var-get total-crops),
    avg-crop-price: u500000, ;; Estimated average price in microSTX
    quality-distribution: {
      premium: u10,   ;; Estimated counts
      high: u25,
      standard: u40,
      basic: u20,
      ungraded: u5
    },
    seasonal-trends: "harvest-season" ;; Simplified indicator
  }
)

;; Get transaction analytics
(define-read-only (get-transaction-analytics)
  {
    total-transaction-volume: (var-get total-transaction-volume),
    total-platform-revenue: (var-get total-platform-revenue),
    avg-transaction-size: (if (> (var-get next-order-id) u1)
                            (/ (var-get total-transaction-volume)
                               (- (var-get next-order-id) u1))
                            u0),
    success-rate: u95, ;; Estimated 95% success rate
    avg-completion-time: u50 ;; Estimated 50 blocks average
  }
)

;; Get comprehensive system health report
(define-read-only (get-system-health-report)
  {
    contract-status: (var-get contract-active),
    total-users: (+ (var-get total-farmers) (var-get active-buyers-count)),
    transaction-health: (if (> (var-get total-transaction-volume) u0) "active" "inactive"),
    dispute-health: (if (< (- (var-get next-dispute-id) u1) u10) "low-disputes" "high-disputes"),
    quality-system: (if (> (var-get next-assessment-id) u1) "active" "inactive"),
    certification-system: (if (> (var-get next-cert-id) u1) "active" "inactive"),
    last-updated: block-height
  }
)
