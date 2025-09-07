;; Pop-up Market Coordinator Smart Contract
;; Manages space rental, vendor coordination, and sales tracking for temporary markets

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-market-closed (err u104))
(define-constant err-invalid-amount (err u105))
(define-constant err-space-occupied (err u106))
(define-constant err-insufficient-funds (err u107))

;; Data Variables
(define-data-var next-market-id uint u1)
(define-data-var next-space-id uint u1)
(define-data-var next-vendor-id uint u1)

;; Data Maps
(define-map markets
  { market-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    start-date: uint,
    end-date: uint,
    organizer: principal,
    total-spaces: uint,
    occupied-spaces: uint,
    is-active: bool
  }
)

(define-map market-spaces
  { market-id: uint, space-id: uint }
  {
    size: (string-ascii 50),
    rent-price: uint,
    vendor-id: (optional uint),
    is-occupied: bool,
    utilities: (list 5 (string-ascii 20))
  }
)

(define-map vendors
  { vendor-id: uint }
  {
    name: (string-ascii 100),
    contact: (string-ascii 200),
    business-type: (string-ascii 100),
    owner: principal,
    total-sales: uint,
    markets-participated: (list 10 uint)
  }
)

(define-map vendor-rentals
  { vendor-id: uint, market-id: uint }
  {
    space-id: uint,
    rent-paid: uint,
    sales-reported: uint,
    setup-completed: bool
  }
)

(define-map market-analytics
  { market-id: uint }
  {
    total-revenue: uint,
    customer-traffic: uint,
    vendor-count: uint,
    avg-sales-per-vendor: uint
  }
)

;; Public Functions

;; Create a new pop-up market
(define-public (create-market (name (string-ascii 100)) (location (string-ascii 200)) (start-date uint) (end-date uint) (total-spaces uint))
  (let ((market-id (var-get next-market-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> end-date start-date) err-invalid-amount)
    (map-set markets { market-id: market-id }
      {
        name: name,
        location: location,
        start-date: start-date,
        end-date: end-date,
        organizer: tx-sender,
        total-spaces: total-spaces,
        occupied-spaces: u0,
        is-active: true
      }
    )
    (map-set market-analytics { market-id: market-id }
      {
        total-revenue: u0,
        customer-traffic: u0,
        vendor-count: u0,
        avg-sales-per-vendor: u0
      }
    )
    (var-set next-market-id (+ market-id u1))
    (ok market-id)
  )
)

;; Add spaces to a market
(define-public (add-space (market-id uint) (size (string-ascii 50)) (rent-price uint) (utilities (list 5 (string-ascii 20))))
  (let ((space-id (var-get next-space-id)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-some (map-get? markets { market-id: market-id })) err-not-found)
    (map-set market-spaces { market-id: market-id, space-id: space-id }
      {
        size: size,
        rent-price: rent-price,
        vendor-id: none,
        is-occupied: false,
        utilities: utilities
      }
    )
    (var-set next-space-id (+ space-id u1))
    (ok space-id)
  )
)

;; Register a new vendor
(define-public (register-vendor (name (string-ascii 100)) (contact (string-ascii 200)) (business-type (string-ascii 100)))
  (let ((vendor-id (var-get next-vendor-id)))
    (map-set vendors { vendor-id: vendor-id }
      {
        name: name,
        contact: contact,
        business-type: business-type,
        owner: tx-sender,
        total-sales: u0,
        markets-participated: (list)
      }
    )
    (var-set next-vendor-id (+ vendor-id u1))
    (ok vendor-id)
  )
)

;; Rent a space in a market
(define-public (rent-space (vendor-id uint) (market-id uint) (space-id uint))
  (let (
    (market (unwrap! (map-get? markets { market-id: market-id }) err-not-found))
    (space (unwrap! (map-get? market-spaces { market-id: market-id, space-id: space-id }) err-not-found))
    (vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get owner vendor)) err-unauthorized)
    (asserts! (get is-active market) err-market-closed)
    (asserts! (not (get is-occupied space)) err-space-occupied)
    
    ;; Transfer rent payment (assuming STX payment)
    (try! (stx-transfer? (get rent-price space) tx-sender contract-owner))
    
    ;; Update space as occupied
    (map-set market-spaces { market-id: market-id, space-id: space-id }
      (merge space { vendor-id: (some vendor-id), is-occupied: true })
    )
    
    ;; Update market occupied spaces
    (map-set markets { market-id: market-id }
      (merge market { occupied-spaces: (+ (get occupied-spaces market) u1) })
    )
    
    ;; Record vendor rental
    (map-set vendor-rentals { vendor-id: vendor-id, market-id: market-id }
      {
        space-id: space-id,
        rent-paid: (get rent-price space),
        sales-reported: u0,
        setup-completed: false
      }
    )
    
    (ok true)
  )
)

;; Report sales for analytics
(define-public (report-sales (vendor-id uint) (market-id uint) (sales-amount uint))
  (let (
    (vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) err-not-found))
    (rental (unwrap! (map-get? vendor-rentals { vendor-id: vendor-id, market-id: market-id }) err-not-found))
    (analytics (unwrap! (map-get? market-analytics { market-id: market-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get owner vendor)) err-unauthorized)
    
    ;; Update vendor rental with sales
    (map-set vendor-rentals { vendor-id: vendor-id, market-id: market-id }
      (merge rental { sales-reported: sales-amount })
    )
    
    ;; Update vendor total sales
    (map-set vendors { vendor-id: vendor-id }
      (merge vendor { total-sales: (+ (get total-sales vendor) sales-amount) })
    )
    
    ;; Update market analytics
    (map-set market-analytics { market-id: market-id }
      (merge analytics { total-revenue: (+ (get total-revenue analytics) sales-amount) })
    )
    
    (ok true)
  )
)

;; Update customer traffic
(define-public (update-traffic (market-id uint) (traffic-count uint))
  (let ((analytics (unwrap! (map-get? market-analytics { market-id: market-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set market-analytics { market-id: market-id }
      (merge analytics { customer-traffic: traffic-count })
    )
    (ok true)
  )
)

;; Mark vendor setup as completed
(define-public (complete-setup (vendor-id uint) (market-id uint))
  (let (
    (vendor (unwrap! (map-get? vendors { vendor-id: vendor-id }) err-not-found))
    (rental (unwrap! (map-get? vendor-rentals { vendor-id: vendor-id, market-id: market-id }) err-not-found))
  )
    (asserts! (is-eq tx-sender (get owner vendor)) err-unauthorized)
    (map-set vendor-rentals { vendor-id: vendor-id, market-id: market-id }
      (merge rental { setup-completed: true })
    )
    (ok true)
  )
)

;; Close market
(define-public (close-market (market-id uint))
  (let ((market (unwrap! (map-get? markets { market-id: market-id }) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set markets { market-id: market-id }
      (merge market { is-active: false })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get market information
(define-read-only (get-market (market-id uint))
  (map-get? markets { market-id: market-id })
)

;; Get space information
(define-read-only (get-space (market-id uint) (space-id uint))
  (map-get? market-spaces { market-id: market-id, space-id: space-id })
)

;; Get vendor information
(define-read-only (get-vendor (vendor-id uint))
  (map-get? vendors { vendor-id: vendor-id })
)

;; Get vendor rental information
(define-read-only (get-vendor-rental (vendor-id uint) (market-id uint))
  (map-get? vendor-rentals { vendor-id: vendor-id, market-id: market-id })
)

;; Get market analytics
(define-read-only (get-market-analytics (market-id uint))
  (map-get? market-analytics { market-id: market-id })
)

;; Get current market count
(define-read-only (get-market-count)
  (- (var-get next-market-id) u1)
)

;; Get current vendor count
(define-read-only (get-vendor-count)
  (- (var-get next-vendor-id) u1)
)

;; Check if space is available
(define-read-only (is-space-available (market-id uint) (space-id uint))
  (match (map-get? market-spaces { market-id: market-id, space-id: space-id })
    space (not (get is-occupied space))
    false
  )
)
;; title: market-coordinator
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

