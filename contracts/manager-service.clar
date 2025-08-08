;; =============================================================================
;; LUNCH ORDER MANAGER CONTRACT
;; =============================================================================
;; A comprehensive group meal ordering system for offices and friend groups
;; Features: Order collection, restaurant integration, payment splitting
;; Version: 1.0.0
;; =============================================================================

;; =============================================================================
;; CONSTANTS & ERROR CODES
;; =============================================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-INVALID-ORDER (err u101))
(define-constant ERR-ORDER-NOT-FOUND (err u102))
(define-constant ERR-ORDER-ALREADY-CLOSED (err u103))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u104))
(define-constant ERR-RESTAURANT-NOT-FOUND (err u105))
(define-constant ERR-INVALID-RESTAURANT (err u106))
(define-constant ERR-ORDER-ALREADY-EXISTS (err u107))
(define-constant ERR-INVALID-PARTICIPANT (err u108))

;; Order status constants
(define-constant STATUS-OPEN u0)
(define-constant STATUS-CLOSED u1)
(define-constant STATUS-COMPLETED u2)
(define-constant STATUS-CANCELLED u3)

;; =============================================================================
;; DATA STRUCTURES
;; =============================================================================

;; Restaurant data structure
(define-map restaurants
    { restaurant-id: uint }
    {
        name: (string-ascii 100),
        cuisine-type: (string-ascii 50),
        delivery-fee: uint,
        min-order: uint,
        is-active: bool,
        owner: principal
    }
)

;; Group order data structure
(define-map group-orders
    { order-id: uint }
    {
        restaurant-id: uint,
        organizer: principal,
        deadline: uint,
        status: uint,
        total-amount: uint,
        delivery-fee: uint,
        participant-count: uint,
        created-at: uint,
        notes: (string-ascii 500)
    }
)

;; Individual order items within a group order
(define-map individual-orders
    { order-id: uint, participant: principal }
    {
        items: (string-ascii 1000),
        amount: uint,
        paid: bool,
        special-requests: (string-ascii 200)
    }
)

;; Order participants tracking
(define-map order-participants
    { order-id: uint, participant: principal }
    { joined-at: uint }
)

;; Payment tracking
(define-map payments
    { order-id: uint, participant: principal }
    {
        amount: uint,
        paid-at: uint,
        payment-method: (string-ascii 20)
    }
)

;; =============================================================================
;; DATA VARIABLES
;; =============================================================================

(define-data-var next-restaurant-id uint u1)
(define-data-var next-order-id uint u1)

;; =============================================================================
;; RESTAURANT MANAGEMENT FUNCTIONS
;; =============================================================================

;; Add a new restaurant
(define-public (add-restaurant
    (name (string-ascii 100))
    (cuisine-type (string-ascii 50))
    (delivery-fee uint)
    (min-order uint)
)
    (let
        (
            (restaurant-id (var-get next-restaurant-id))
        )
        (asserts! (> (len name) u0) ERR-INVALID-RESTAURANT)
        (asserts! (> (len cuisine-type) u0) ERR-INVALID-RESTAURANT)

        (map-set restaurants
            { restaurant-id: restaurant-id }
            {
                name: name,
                cuisine-type: cuisine-type,
                delivery-fee: delivery-fee,
                min-order: min-order,
                is-active: true,
                owner: tx-sender
            }
        )

        (var-set next-restaurant-id (+ restaurant-id u1))
        (ok restaurant-id)
    )
)

;; Update restaurant status
(define-public (toggle-restaurant-status (restaurant-id uint))
    (let
        (
            (restaurant (unwrap! (map-get? restaurants { restaurant-id: restaurant-id }) ERR-RESTAURANT-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get owner restaurant)) ERR-UNAUTHORIZED)

        (map-set restaurants
            { restaurant-id: restaurant-id }
            (merge restaurant { is-active: (not (get is-active restaurant)) })
        )
        (ok true)
    )
)

;; =============================================================================
;; GROUP ORDER MANAGEMENT FUNCTIONS
;; =============================================================================

;; Create a new group order
(define-public (create-group-order
    (restaurant-id uint)
    (deadline uint)
    (notes (string-ascii 500))
)
    (let
        (
            (order-id (var-get next-order-id))
            (restaurant (unwrap! (map-get? restaurants { restaurant-id: restaurant-id }) ERR-RESTAURANT-NOT-FOUND))
            (current-height (stacks-block-height))
        )
        (asserts! (get is-active restaurant) ERR-INVALID-RESTAURANT)
        (asserts! (> deadline current-height) ERR-INVALID-ORDER)

        ;; Create the group order
        (map-set group-orders
            { order-id: order-id }
            {
                restaurant-id: restaurant-id,
                organizer: tx-sender,
                deadline: deadline,
                status: STATUS-OPEN,
                total-amount: u0,
                delivery-fee: (get delivery-fee restaurant),
                participant-count: u0,
                created-at: current-height,
                notes: notes
            }
        )

        (var-set next-order-id (+ order-id u1))
        (ok order-id)
    )
)

;; Add individual order to group order
(define-public (add-individual-order
    (order-id uint)
    (items (string-ascii 1000))
    (amount uint)
    (special-requests (string-ascii 200))
)
    (let
        (
            (group-order (unwrap! (map-get? group-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
            (current-height (stacks-block-height))
        )
        (asserts! (is-eq (get status group-order) STATUS-OPEN) ERR-ORDER-ALREADY-CLOSED)
        (asserts! (<= current-height (get deadline group-order)) ERR-ORDER-ALREADY-CLOSED)
        (asserts! (> amount u0) ERR-INVALID-ORDER)
        (asserts! (> (len items) u0) ERR-INVALID-ORDER)

        ;; Check if participant already has an order
        (asserts! (is-none (map-get? individual-orders { order-id: order-id, participant: tx-sender })) ERR-ORDER-ALREADY-EXISTS)

        ;; Add individual order
        (map-set individual-orders
            { order-id: order-id, participant: tx-sender }
            {
                items: items,
                amount: amount,
                paid: false,
                special-requests: special-requests
            }
        )

        ;; Add participant if not already added
        (if (is-none (map-get? order-participants { order-id: order-id, participant: tx-sender }))
            (map-set order-participants
                { order-id: order-id, participant: tx-sender }
                { joined-at: current-height }
            )
            true
        )

        ;; Update group order totals
        (map-set group-orders
            { order-id: order-id }
            (merge group-order
                {
                    total-amount: (+ (get total-amount group-order) amount),
                    participant-count: (+ (get participant-count group-order) u1)
                }
            )
        )

        (ok true)
    )
)

;; Close group order (organizer only)
(define-public (close-group-order (order-id uint))
    (let
        (
            (group-order (unwrap! (map-get? group-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
        )
        (asserts! (is-eq tx-sender (get organizer group-order)) ERR-UNAUTHORIZED)
        (asserts! (is-eq (get status group-order) STATUS-OPEN) ERR-ORDER-ALREADY-CLOSED)

        (map-set group-orders
            { order-id: order-id }
            (merge group-order { status: STATUS-CLOSED })
        )
        (ok true)
    )
)

;; =============================================================================
;; PAYMENT FUNCTIONS
;; =============================================================================

;; Process payment for individual order
(define-public (pay-for-order
    (order-id uint)
    (payment-method (string-ascii 20))
)
    (let
        (
            (group-order (unwrap! (map-get? group-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
            (individual-order (unwrap! (map-get? individual-orders { order-id: order-id, participant: tx-sender }) ERR-INVALID-PARTICIPANT))
            (participant-count (get participant-count group-order))
            (delivery-fee-per-person (if (> participant-count u0) (/ (get delivery-fee group-order) participant-count) u0))
            (total-amount (+ (get amount individual-order) delivery-fee-per-person))
            (current-height (stacks-block-height))
        )
        (asserts! (not (get paid individual-order)) ERR-ORDER-ALREADY-EXISTS)

        ;; In a real implementation, this would integrate with payment processors
        ;; For now, we'll simulate payment processing

        ;; Mark individual order as paid
        (map-set individual-orders
            { order-id: order-id, participant: tx-sender }
            (merge individual-order { paid: true })
        )

        ;; Record payment
        (map-set payments
            { order-id: order-id, participant: tx-sender }
            {
                amount: total-amount,
                paid-at: current-height,
                payment-method: payment-method
            }
        )

        (ok total-amount)
    )
)

;; Calculate payment split for an order
(define-read-only (calculate-payment-split (order-id uint))
    (let
        (
            (group-order (unwrap! (map-get? group-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
            (participant-count (get participant-count group-order))
            (delivery-fee-per-person (if (> participant-count u0)
                (/ (get delivery-fee group-order) participant-count)
                u0))
        )
        (ok {
            total-order-amount: (get total-amount group-order),
            delivery-fee: (get delivery-fee group-order),
            delivery-fee-per-person: delivery-fee-per-person,
            participant-count: participant-count
        })
    )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

;; Get restaurant details
(define-read-only (get-restaurant (restaurant-id uint))
    (map-get? restaurants { restaurant-id: restaurant-id })
)

;; Get group order details
(define-read-only (get-group-order (order-id uint))
    (map-get? group-orders { order-id: order-id })
)

;; Get individual order details
(define-read-only (get-individual-order (order-id uint) (participant principal))
    (map-get? individual-orders { order-id: order-id, participant: participant })
)

;; Check if user is participant in order
(define-read-only (is-participant (order-id uint) (participant principal))
    (is-some (map-get? order-participants { order-id: order-id, participant: participant }))
)

;; Get payment details
(define-read-only (get-payment (order-id uint) (participant principal))
    (map-get? payments { order-id: order-id, participant: participant })
)

;; Get order summary for organizer
(define-read-only (get-order-summary (order-id uint))
    (let
        (
            (group-order (unwrap! (map-get? group-orders { order-id: order-id }) ERR-ORDER-NOT-FOUND))
        )
        (ok {
            order-details: group-order,
            payment-split: (unwrap-panic (calculate-payment-split order-id))
        })
    )
)

;; =============================================================================
;; UTILITY FUNCTIONS
;; =============================================================================

;; Get next available restaurant ID
(define-read-only (get-next-restaurant-id)
    (var-get next-restaurant-id)
)

;; Get next available order ID
(define-read-only (get-next-order-id)
    (var-get next-order-id)
)

;; Check if order is still open for new participants
(define-read-only (is-order-open (order-id uint))
    (match (map-get? group-orders { order-id: order-id })
        group-order (and
            (is-eq (get status group-order) STATUS-OPEN)
            (<= (stacks-block-height) (get deadline group-order))
        )
        false
    )
)
