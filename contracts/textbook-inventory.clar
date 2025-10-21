;; Textbook Inventory Management Contract
;; Manages textbook distribution with inventory tracking, school ordering, and buyback processing

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-inventory (err u102))
(define-constant err-invalid-quantity (err u103))
(define-constant err-order-not-pending (err u104))

;; Data Variables
(define-data-var next-book-id uint u1)
(define-data-var next-order-id uint u1)

;; Data Maps
(define-map books
    { book-id: uint }
    {
        title: (string-ascii 100),
        isbn: (string-ascii 20),
        publisher: (string-ascii 50),
        price: uint,
        inventory-count: uint,
        buyback-price: uint
    }
)

(define-map school-orders
    { order-id: uint }
    {
        school-name: (string-ascii 100),
        book-id: uint,
        quantity: uint,
        order-status: (string-ascii 20),
        delivery-address: (string-ascii 200),
        order-principal: principal
    }
)

(define-map buyback-requests
    { request-id: uint }
    {
        book-id: uint,
        quantity: uint,
        condition: (string-ascii 20),
        seller-principal: principal,
        status: (string-ascii 20)
    }
)

(define-data-var next-request-id uint u1)

;; Public Functions

;; Add new textbook to inventory
(define-public (add-textbook (title (string-ascii 100)) (isbn (string-ascii 20)) (publisher (string-ascii 50)) (price uint) (inventory-count uint) (buyback-price uint))
    (let ((book-id (var-get next-book-id)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set books
            { book-id: book-id }
            {
                title: title,
                isbn: isbn,
                publisher: publisher,
                price: price,
                inventory-count: inventory-count,
                buyback-price: buyback-price
            }
        )
        (var-set next-book-id (+ book-id u1))
        (ok book-id)
    )
)

;; Create school order
(define-public (create-school-order (school-name (string-ascii 100)) (book-id uint) (quantity uint) (delivery-address (string-ascii 200)))
    (let ((order-id (var-get next-order-id))
          (book-data (unwrap! (map-get? books { book-id: book-id }) err-not-found)))
        (asserts! (> quantity u0) err-invalid-quantity)
        (asserts! (>= (get inventory-count book-data) quantity) err-insufficient-inventory)
        (map-set school-orders
            { order-id: order-id }
            {
                school-name: school-name,
                book-id: book-id,
                quantity: quantity,
                order-status: "pending",
                delivery-address: delivery-address,
                order-principal: tx-sender
            }
        )
        (var-set next-order-id (+ order-id u1))
        (ok order-id)
    )
)

;; Process school order (fulfill)
(define-public (fulfill-order (order-id uint))
    (let ((order-data (unwrap! (map-get? school-orders { order-id: order-id }) err-not-found))
          (book-data (unwrap! (map-get? books { book-id: (get book-id order-data) }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get order-status order-data) "pending") err-order-not-pending)
        (asserts! (>= (get inventory-count book-data) (get quantity order-data)) err-insufficient-inventory)
        
        ;; Update inventory
        (map-set books
            { book-id: (get book-id order-data) }
            (merge book-data { inventory-count: (- (get inventory-count book-data) (get quantity order-data)) })
        )
        
        ;; Update order status
        (map-set school-orders
            { order-id: order-id }
            (merge order-data { order-status: "fulfilled" })
        )
        (ok true)
    )
)

;; Submit buyback request
(define-public (submit-buyback (book-id uint) (quantity uint) (condition (string-ascii 20)))
    (let ((request-id (var-get next-request-id))
          (book-data (unwrap! (map-get? books { book-id: book-id }) err-not-found)))
        (asserts! (> quantity u0) err-invalid-quantity)
        (map-set buyback-requests
            { request-id: request-id }
            {
                book-id: book-id,
                quantity: quantity,
                condition: condition,
                seller-principal: tx-sender,
                status: "pending"
            }
        )
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
    )
)

;; Process buyback request
(define-public (process-buyback (request-id uint) (approve bool))
    (let ((request-data (unwrap! (map-get? buyback-requests { request-id: request-id }) err-not-found))
          (book-data (unwrap! (map-get? books { book-id: (get book-id request-data) }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (is-eq (get status request-data) "pending") err-order-not-pending)
        
        (if approve
            (begin
                ;; Add books back to inventory
                (map-set books
                    { book-id: (get book-id request-data) }
                    (merge book-data { inventory-count: (+ (get inventory-count book-data) (get quantity request-data)) })
                )
                ;; Update request status
                (map-set buyback-requests
                    { request-id: request-id }
                    (merge request-data { status: "approved" })
                )
            )
            ;; Reject request
            (map-set buyback-requests
                { request-id: request-id }
                (merge request-data { status: "rejected" })
            )
        )
        (ok approve)
    )
)

;; Update inventory count
(define-public (update-inventory (book-id uint) (new-count uint))
    (let ((book-data (unwrap! (map-get? books { book-id: book-id }) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set books
            { book-id: book-id }
            (merge book-data { inventory-count: new-count })
        )
        (ok true)
    )
)

;; Read-only functions

;; Get book details
(define-read-only (get-book (book-id uint))
    (map-get? books { book-id: book-id })
)

;; Get order details
(define-read-only (get-order (order-id uint))
    (map-get? school-orders { order-id: order-id })
)

;; Get buyback request details
(define-read-only (get-buyback-request (request-id uint))
    (map-get? buyback-requests { request-id: request-id })
)

;; Get next book ID
(define-read-only (get-next-book-id)
    (var-get next-book-id)
)

;; Get next order ID
(define-read-only (get-next-order-id)
    (var-get next-order-id)
)

;; Get next request ID
(define-read-only (get-next-request-id)
    (var-get next-request-id)
)


;; title: textbook-inventory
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

