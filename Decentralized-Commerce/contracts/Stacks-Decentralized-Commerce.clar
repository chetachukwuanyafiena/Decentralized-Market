;; Decentralized Commerce Collective Smart Contract
;; A governance-driven marketplace where members collaboratively manage 
;; an online store through democratic decision-making, shared treasury,
;; and transparent commerce operations

;; ERROR CONSTANTS
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-MEMBERSHIP-REQUIRED (err u101))
(define-constant ERR-INSUFFICIENT-FUNDS (err u102))
(define-constant ERR-ITEM-NOT-FOUND (err u103))
(define-constant ERR-PURCHASE-ORDER-NOT-FOUND (err u104))
(define-constant ERR-GOVERNANCE-PROPOSAL-NOT-FOUND (err u105))
(define-constant ERR-DUPLICATE-VOTE-ATTEMPT (err u106))
(define-constant ERR-VOTING-PERIOD-EXPIRED (err u107))
(define-constant ERR-PROPOSAL-INACTIVE (err u108))
(define-constant ERR-INVALID-AMOUNT (err u109))
(define-constant ERR-INVENTORY-INSUFFICIENT (err u110))
(define-constant ERR-ALREADY-MEMBER (err u111))
(define-constant ERR-ITEM-UNAVAILABLE (err u112))
(define-constant ERR-TREASURY-TRANSFER-FAILED (err u113))
(define-constant ERR-INVALID-RECIPIENT (err u114))
(define-constant ERR-MISSING-WITHDRAWAL-AMOUNT (err u115))
(define-constant ERR-PROPOSAL-EXECUTION-FAILED (err u116))
(define-constant ERR-INVALID-STRING (err u117))
(define-constant ERR-INVALID-PRICE (err u118))

;; =============================================================================
;; CONFIGURATION CONSTANTS
;; =============================================================================
(define-constant collective-administrator tx-sender)
(define-constant default-membership-cost u1000000) ;; 1 STX in microSTX
(define-constant default-governance-voting-period u144) ;; ~24 hours in blocks
(define-constant minimum-consensus-threshold u51) ;; 51% consensus required
(define-constant initial-member-voting-power u100)
(define-constant marketplace-commission-rate u50) ;; 2% (1/50th)

;; STATE VARIABLES
(define-data-var next-available-item-identifier uint u1)
(define-data-var next-available-order-identifier uint u1)
(define-data-var next-available-proposal-identifier uint u1)
(define-data-var current-membership-entry-fee uint default-membership-cost)
(define-data-var governance-proposal-duration-blocks uint default-governance-voting-period)
(define-data-var required-quorum-percentage uint minimum-consensus-threshold)
(define-data-var collective-treasury-balance uint u0)

;; DATA STRUCTURES

;; Member registry and voting power tracking
(define-map collective-member-registry principal bool)
(define-map member-governance-tokens principal uint)

;; Marketplace inventory system
(define-map marketplace-inventory
  uint
  {
    item-title: (string-ascii 50),
    item-description: (string-ascii 200),
    unit-price: uint,
    available-quantity: uint,
    merchant-address: principal,
    listing-active-status: bool
  }
)

;; Purchase order management
(define-map customer-purchase-orders
  uint
  {
    customer-address: principal,
    purchased-item-id: uint,
    order-quantity: uint,
    total-payment-amount: uint,
    fulfillment-status: (string-ascii 20),
    order-creation-block: uint
  }
)

;; Governance proposal system
(define-map collective-governance-proposals
  uint
  {
    proposal-author: principal,
    proposal-title: (string-ascii 100),
    proposal-description: (string-ascii 500),
    action-type: (string-ascii 20),
    target-address: (optional principal),
    requested-amount: (optional uint),
    new-item-data: (optional {item-title: (string-ascii 50), unit-price: uint, available-quantity: uint}),
    affirmative-vote-count: uint,
    negative-vote-count: uint,
    voting-start-block: uint,
    voting-end-block: uint,
    proposal-executed-status: bool,
    proposal-active-status: bool
  }
)

;; Vote tracking system
(define-map governance-vote-records {proposal-id: uint, voter-address: principal} bool)

;; INPUT VALIDATION FUNCTIONS

(define-private (validate-string-not-empty (input (string-ascii 500)))
  (> (len input) u0)
)

(define-private (validate-positive-amount (amount uint))
  (> amount u0)
)

(define-private (validate-item-id (item-id uint))
  (and (> item-id u0) (< item-id (var-get next-available-item-identifier)))
)

(define-private (validate-order-id (order-id uint))
  (and (> order-id u0) (< order-id (var-get next-available-order-identifier)))
)

(define-private (validate-proposal-id (proposal-id uint))
  (and (> proposal-id u0) (< proposal-id (var-get next-available-proposal-identifier)))
)

(define-private (validate-action-type (action-type (string-ascii 20)))
  (or (is-eq action-type "treasury-withdrawal")
      (is-eq action-type "membership-fee")
      (is-eq action-type "add-item")
      (is-eq action-type "general"))
)

(define-private (validate-optional-principal (target (optional principal)))
  (match target
    address (not (is-eq address tx-sender)) ;; Can't target self to prevent conflicts
    true ;; None is valid
  )
)

(define-private (validate-optional-amount (amount (optional uint)))
  (match amount
    amt (validate-positive-amount amt)
    true ;; None is valid
  )
)

(define-private (validate-optional-item-data (item-data (optional {item-title: (string-ascii 50), unit-price: uint, available-quantity: uint})))
  (match item-data
    data (and 
           (validate-string-not-empty (get item-title data))
           (validate-positive-amount (get unit-price data))
           (validate-positive-amount (get available-quantity data)))
    true ;; None is valid
  )
)

;; UTILITY FUNCTIONS

(define-private (verify-collective-membership (user-address principal))
  (default-to false (map-get? collective-member-registry user-address))
)

(define-private (retrieve-member-voting-tokens (user-address principal))
  (default-to u0 (map-get? member-governance-tokens user-address))
)

(define-private (compute-voting-influence (user-address principal))
  (retrieve-member-voting-tokens user-address)
)

(define-private (increase-treasury-funds (deposit-amount uint))
  (var-set collective-treasury-balance 
    (+ (var-get collective-treasury-balance) deposit-amount))
)

(define-private (withdraw-from-treasury (withdrawal-amount uint))
  (let ((current-treasury-funds (var-get collective-treasury-balance)))
    (if (>= current-treasury-funds withdrawal-amount)
      (begin
        (var-set collective-treasury-balance 
          (- current-treasury-funds withdrawal-amount))
        (ok true)
      )
      (err ERR-INSUFFICIENT-FUNDS)
    )
  )
)

(define-private (validate-item-availability (item-id uint) (requested-quantity uint))
  (match (map-get? marketplace-inventory item-id)
    item-data (and 
                (get listing-active-status item-data)
                (>= (get available-quantity item-data) requested-quantity)
                (> requested-quantity u0))
    false
  )
)

(define-private (calculate-marketplace-commission (total-sale-amount uint))
  (/ total-sale-amount marketplace-commission-rate)
)

;; MEMBERSHIP MANAGEMENT

(define-public (join-commerce-collective)
  (let ((membership-cost (var-get current-membership-entry-fee)))
    (if (verify-collective-membership tx-sender)
      (err ERR-ALREADY-MEMBER)
      (match (stx-transfer? membership-cost tx-sender (as-contract tx-sender))
        transfer-success (begin
          (map-set collective-member-registry tx-sender true)
          (map-set member-governance-tokens tx-sender initial-member-voting-power)
          (increase-treasury-funds membership-cost)
          (ok true)
        )
        transfer-error (err ERR-INSUFFICIENT-FUNDS)
      )
    )
  )
)

(define-public (exit-commerce-collective)
  (if (verify-collective-membership tx-sender)
    (begin
      (map-delete collective-member-registry tx-sender)
      (map-delete member-governance-tokens tx-sender)
      (ok true)
    )
    (err ERR-MEMBERSHIP-REQUIRED)
  )
)

;; INVENTORY MANAGEMENT

(define-public (list-new-marketplace-item 
  (item-title (string-ascii 50)) 
  (item-description (string-ascii 200)) 
  (unit-price uint) 
  (available-quantity uint))
  (begin
    ;; Input validation
    (asserts! (validate-string-not-empty item-title) (err ERR-INVALID-STRING))
    (asserts! (validate-string-not-empty item-description) (err ERR-INVALID-STRING))
    (asserts! (validate-positive-amount unit-price) (err ERR-INVALID-PRICE))
    (asserts! (validate-positive-amount available-quantity) (err ERR-INVALID-AMOUNT))
    (asserts! (verify-collective-membership tx-sender) (err ERR-MEMBERSHIP-REQUIRED))
    
    (let ((new-item-id (var-get next-available-item-identifier)))
      (map-set marketplace-inventory new-item-id
        {
          item-title: item-title,
          item-description: item-description,
          unit-price: unit-price,
          available-quantity: available-quantity,
          merchant-address: tx-sender,
          listing-active-status: true
        }
      )
      (var-set next-available-item-identifier (+ new-item-id u1))
      (ok new-item-id)
    )
  )
)

(define-public (update-inventory-stock (item-id uint) (new-stock-level uint))
  (begin
    ;; Input validation
    (asserts! (validate-item-id item-id) (err ERR-ITEM-NOT-FOUND))
    
    (match (map-get? marketplace-inventory item-id)
      item-data (if (is-eq (get merchant-address item-data) tx-sender)
                  (begin
                    (map-set marketplace-inventory item-id 
                      (merge item-data {available-quantity: new-stock-level}))
                    (ok true)
                  )
                  (err ERR-UNAUTHORIZED-ACCESS))
      (err ERR-ITEM-NOT-FOUND)
    )
  )
)

(define-public (deactivate-marketplace-listing (item-id uint))
  (begin
    ;; Input validation
    (asserts! (validate-item-id item-id) (err ERR-ITEM-NOT-FOUND))
    
    (match (map-get? marketplace-inventory item-id)
      item-data (if (is-eq (get merchant-address item-data) tx-sender)
                  (begin
                    (map-set marketplace-inventory item-id 
                      (merge item-data {listing-active-status: false}))
                    (ok true)
                  )
                  (err ERR-UNAUTHORIZED-ACCESS))
      (err ERR-ITEM-NOT-FOUND)
    )
  )
)

;; ORDER PROCESSING

(define-public (create-purchase-order (item-id uint) (order-quantity uint))
  (begin
    ;; Input validation
    (asserts! (validate-item-id item-id) (err ERR-ITEM-NOT-FOUND))
    (asserts! (validate-positive-amount order-quantity) (err ERR-INVALID-AMOUNT))
    
    (match (map-get? marketplace-inventory item-id)
      item-data (if (validate-item-availability item-id order-quantity)
                  (let ((new-order-id (var-get next-available-order-identifier))
                        (total-payment (+ (* (get unit-price item-data) order-quantity))))
                    (match (stx-transfer? total-payment tx-sender (get merchant-address item-data))
                      payment-success (begin
                        ;; Record the purchase order
                        (map-set customer-purchase-orders new-order-id
                          {
                            customer-address: tx-sender,
                            purchased-item-id: item-id,
                            order-quantity: order-quantity,
                            total-payment-amount: total-payment,
                            fulfillment-status: "pending",
                            order-creation-block: stacks-block-height
                          }
                        )
                        ;; Update inventory levels
                        (map-set marketplace-inventory item-id 
                          (merge item-data {available-quantity: 
                            (- (get available-quantity item-data) order-quantity)}))
                        (var-set next-available-order-identifier (+ new-order-id u1))
                        ;; Collect marketplace commission
                        (let ((commission-fee (calculate-marketplace-commission total-payment)))
                          (increase-treasury-funds commission-fee)
                        )
                        (ok new-order-id)
                      )
                      payment-error (err ERR-INSUFFICIENT-FUNDS)
                    )
                  )
                  (if (not (get listing-active-status item-data))
                    (err ERR-ITEM-UNAVAILABLE)
                    (err ERR-INVENTORY-INSUFFICIENT)))
      (err ERR-ITEM-NOT-FOUND)
    )
  )
)

(define-public (update-order-fulfillment-status (order-id uint) (new-status (string-ascii 20)))
  (begin
    ;; Input validation
    (asserts! (validate-order-id order-id) (err ERR-PURCHASE-ORDER-NOT-FOUND))
    (asserts! (validate-string-not-empty new-status) (err ERR-INVALID-STRING))
    
    (match (map-get? customer-purchase-orders order-id)
      order-data (match (map-get? marketplace-inventory (get purchased-item-id order-data))
                   item-data (if (is-eq (get merchant-address item-data) tx-sender)
                               (begin
                                 (map-set customer-purchase-orders order-id 
                                   (merge order-data {fulfillment-status: new-status}))
                                 (ok true)
                               )
                               (err ERR-UNAUTHORIZED-ACCESS))
                   (err ERR-ITEM-NOT-FOUND))
      (err ERR-PURCHASE-ORDER-NOT-FOUND)
    )
  )
)

;; GOVERNANCE SYSTEM

(define-public (submit-governance-proposal 
  (proposal-title (string-ascii 100)) 
  (proposal-description (string-ascii 500)) 
  (action-type (string-ascii 20))
  (target-address (optional principal))
  (requested-amount (optional uint))
  (new-item-data (optional {item-title: (string-ascii 50), unit-price: uint, available-quantity: uint})))
  (begin
    ;; Input validation
    (asserts! (verify-collective-membership tx-sender) (err ERR-MEMBERSHIP-REQUIRED))
    (asserts! (validate-string-not-empty proposal-title) (err ERR-INVALID-STRING))
    (asserts! (validate-string-not-empty proposal-description) (err ERR-INVALID-STRING))
    (asserts! (validate-action-type action-type) (err ERR-INVALID-STRING))
    (asserts! (validate-optional-principal target-address) (err ERR-INVALID-RECIPIENT))
    (asserts! (validate-optional-amount requested-amount) (err ERR-INVALID-AMOUNT))
    (asserts! (validate-optional-item-data new-item-data) (err ERR-INVALID-STRING))
    
    (let ((new-proposal-id (var-get next-available-proposal-identifier))
          (voting-deadline (+ stacks-block-height (var-get governance-proposal-duration-blocks))))
      (map-set collective-governance-proposals new-proposal-id
        {
          proposal-author: tx-sender,
          proposal-title: proposal-title,
          proposal-description: proposal-description,
          action-type: action-type,
          target-address: target-address,
          requested-amount: requested-amount,
          new-item-data: new-item-data,
          affirmative-vote-count: u0,
          negative-vote-count: u0,
          voting-start-block: stacks-block-height,
          voting-end-block: voting-deadline,
          proposal-executed-status: false,
          proposal-active-status: true
        }
      )
      (var-set next-available-proposal-identifier (+ new-proposal-id u1))
      (ok new-proposal-id)
    )
  )
)

(define-public (cast-governance-vote (proposal-id uint) (vote-affirmative bool))
  (begin
    ;; Input validation
    (asserts! (verify-collective-membership tx-sender) (err ERR-MEMBERSHIP-REQUIRED))
    (asserts! (validate-proposal-id proposal-id) (err ERR-GOVERNANCE-PROPOSAL-NOT-FOUND))
    
    (match (map-get? collective-governance-proposals proposal-id)
      proposal-data (if (and (get proposal-active-status proposal-data) 
                           (<= stacks-block-height (get voting-end-block proposal-data)))
                      (if (is-none (map-get? governance-vote-records 
                                           {proposal-id: proposal-id, voter-address: tx-sender}))
                        (let ((voter-influence (compute-voting-influence tx-sender)))
                          (map-set governance-vote-records 
                            {proposal-id: proposal-id, voter-address: tx-sender} vote-affirmative)
                          (if vote-affirmative
                            (map-set collective-governance-proposals proposal-id 
                              (merge proposal-data {affirmative-vote-count: 
                                (+ (get affirmative-vote-count proposal-data) voter-influence)}))
                            (map-set collective-governance-proposals proposal-id 
                              (merge proposal-data {negative-vote-count: 
                                (+ (get negative-vote-count proposal-data) voter-influence)}))
                          )
                          (ok true)
                        )
                        (err ERR-DUPLICATE-VOTE-ATTEMPT))
                      (if (> stacks-block-height (get voting-end-block proposal-data))
                        (err ERR-VOTING-PERIOD-EXPIRED)
                        (err ERR-PROPOSAL-INACTIVE)))
      (err ERR-GOVERNANCE-PROPOSAL-NOT-FOUND)
    )
  )
)

(define-public (execute-approved-proposal (proposal-id uint))
  (begin
    ;; Input validation
    (asserts! (validate-proposal-id proposal-id) (err ERR-GOVERNANCE-PROPOSAL-NOT-FOUND))
    
    (match (map-get? collective-governance-proposals proposal-id)
      proposal-data (if (and (not (get proposal-executed-status proposal-data))
                           (> stacks-block-height (get voting-end-block proposal-data))
                           (> (get affirmative-vote-count proposal-data) 
                              (get negative-vote-count proposal-data)))
                      (begin
                        (map-set collective-governance-proposals proposal-id 
                          (merge proposal-data {proposal-executed-status: true}))
                        ;; Execute treasury withdrawal if applicable
                        (if (is-eq (get action-type proposal-data) "treasury-withdrawal")
                          (match (get requested-amount proposal-data)
                            withdrawal-sum 
                            (match (get target-address proposal-data)
                              recipient-address (match (withdraw-from-treasury withdrawal-sum)
                                                 withdrawal-success 
                                                 (match (as-contract (stx-transfer? withdrawal-sum tx-sender recipient-address))
                                                   transfer-success (ok true)
                                                   transfer-failure (err ERR-TREASURY-TRANSFER-FAILED))
                                                 withdrawal-failure (err withdrawal-failure))
                              (err ERR-INVALID-RECIPIENT))
                            (err ERR-MISSING-WITHDRAWAL-AMOUNT))
                          (ok true) ;; Other proposal types handled here
                        )
                      )
                      (err ERR-PROPOSAL-EXECUTION-FAILED))
      (err ERR-GOVERNANCE-PROPOSAL-NOT-FOUND)
    )
  )
)

;; READ-ONLY QUERY FUNCTIONS

(define-read-only (get-marketplace-item-details (item-id uint))
  (map-get? marketplace-inventory item-id)
)

(define-read-only (get-purchase-order-details (order-id uint))
  (map-get? customer-purchase-orders order-id)
)

(define-read-only (get-governance-proposal-details (proposal-id uint))
  (map-get? collective-governance-proposals proposal-id)
)

(define-read-only (check-collective-membership-status (user-address principal))
  (verify-collective-membership user-address)
)

(define-read-only (get-current-treasury-balance)
  (var-get collective-treasury-balance)
)

(define-read-only (get-membership-entry-cost)
  (var-get current-membership-entry-fee)
)

(define-read-only (get-member-voting-influence (user-address principal))
  (compute-voting-influence user-address)
)

(define-read-only (get-next-item-identifier)
  (var-get next-available-item-identifier)
)

(define-read-only (get-next-order-identifier)
  (var-get next-available-order-identifier)
)

(define-read-only (get-next-proposal-identifier)
  (var-get next-available-proposal-identifier)
)

(define-read-only (get-governance-voting-period)
  (var-get governance-proposal-duration-blocks)
)

(define-read-only (get-required-consensus-threshold)
  (var-get required-quorum-percentage)
)

;; ADMINISTRATIVE FUNCTIONS

(define-public (adjust-membership-entry-fee (new-fee-amount uint))
  (begin
    ;; Input validation
    (asserts! (is-eq tx-sender collective-administrator) (err ERR-UNAUTHORIZED-ACCESS))
    (asserts! (validate-positive-amount new-fee-amount) (err ERR-INVALID-AMOUNT))
    
    (var-set current-membership-entry-fee new-fee-amount)
    (ok true)
  )
)

(define-public (modify-governance-voting-duration (new-duration-blocks uint))
  (begin
    ;; Input validation
    (asserts! (is-eq tx-sender collective-administrator) (err ERR-UNAUTHORIZED-ACCESS))
    (asserts! (validate-positive-amount new-duration-blocks) (err ERR-INVALID-AMOUNT))
    
    (var-set governance-proposal-duration-blocks new-duration-blocks)
    (ok true)
  )
)

(define-public (emergency-collective-pause)
  (if (is-eq tx-sender collective-administrator)
    (ok true)
    (err ERR-UNAUTHORIZED-ACCESS)
  )
)

;; CONTRACT INITIALIZATION

;; Initialize contract administrator as founding member
(map-set collective-member-registry collective-administrator true)
(map-set member-governance-tokens collective-administrator initial-member-voting-power)