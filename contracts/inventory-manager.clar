;; Retail Inventory Optimization Smart Contract
;; Manages stock levels, demand prediction, supplier coordination, and automated reordering

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u1))
(define-constant ERR_PRODUCT_NOT_FOUND (err u2))
(define-constant ERR_INSUFFICIENT_STOCK (err u3))
(define-constant ERR_SUPPLIER_NOT_FOUND (err u4))
(define-constant ERR_INVALID_QUANTITY (err u5))
(define-constant ERR_INVALID_THRESHOLD (err u6))

;; Data structures
(define-map products
  { product-id: uint }
  {
    name: (string-ascii 50),
    current-stock: uint,
    reorder-threshold: uint,
    optimal-stock: uint,
    unit-cost: uint,
    supplier-id: uint,
    last-reorder: uint,
    demand-trend: uint ;; 1=increasing, 2=stable, 3=decreasing
  }
)

(define-map suppliers
  { supplier-id: uint }
  {
    name: (string-ascii 50),
    reliability-score: uint, ;; 1-100
    lead-time-days: uint,
    is-active: bool
  }
)

(define-map reorder-history
  { order-id: uint }
  {
    product-id: uint,
    quantity: uint,
    supplier-id: uint,
    order-date: uint,
    expected-delivery: uint,
    status: uint ;; 1=pending, 2=delivered, 3=cancelled
  }
)

(define-map demand-predictions
  { product-id: uint }
  {
    weekly-demand: uint,
    seasonal-factor: uint, ;; percentage multiplier
    trend-direction: uint, ;; 1=up, 2=stable, 3=down
    confidence-level: uint ;; 1-100
  }
)

;; Data variables
(define-data-var next-product-id uint u1)
(define-data-var next-supplier-id uint u1)
(define-data-var next-order-id uint u1)
(define-data-var total-products uint u0)
(define-data-var total-suppliers uint u0)

;; Authorization check
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

;; Product management functions
(define-public (add-product (name (string-ascii 50)) (initial-stock uint) (reorder-threshold uint) (optimal-stock uint) (unit-cost uint) (supplier-id uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (> reorder-threshold u0) ERR_INVALID_THRESHOLD)
    (asserts! (> optimal-stock reorder-threshold) ERR_INVALID_THRESHOLD)
    (let
      (
        (product-id (var-get next-product-id))
      )
      (map-set products
        { product-id: product-id }
        {
          name: name,
          current-stock: initial-stock,
          reorder-threshold: reorder-threshold,
          optimal-stock: optimal-stock,
          unit-cost: unit-cost,
          supplier-id: supplier-id,
          last-reorder: u0,
          demand-trend: u2
        }
      )
      (var-set next-product-id (+ product-id u1))
      (var-set total-products (+ (var-get total-products) u1))
      (ok product-id)
    )
  )
)

(define-public (add-supplier (name (string-ascii 50)) (reliability-score uint) (lead-time-days uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= reliability-score u1) (<= reliability-score u100)) ERR_INVALID_QUANTITY)
    (let
      (
        (supplier-id (var-get next-supplier-id))
      )
      (map-set suppliers
        { supplier-id: supplier-id }
        {
          name: name,
          reliability-score: reliability-score,
          lead-time-days: lead-time-days,
          is-active: true
        }
      )
      (var-set next-supplier-id (+ supplier-id u1))
      (var-set total-suppliers (+ (var-get total-suppliers) u1))
      (ok supplier-id)
    )
  )
)

;; Stock management
(define-public (update-stock (product-id uint) (new-stock uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (match (map-get? products { product-id: product-id })
      product
      (begin
        (map-set products
          { product-id: product-id }
          (merge product { current-stock: new-stock })
        )
        (ok true)
      )
      ERR_PRODUCT_NOT_FOUND
    )
  )
)

(define-public (consume-stock (product-id uint) (quantity uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
    (match (map-get? products { product-id: product-id })
      product
      (begin
        (asserts! (>= (get current-stock product) quantity) ERR_INSUFFICIENT_STOCK)
        (let
          (
            (new-stock (- (get current-stock product) quantity))
          )
          (map-set products
            { product-id: product-id }
            (merge product { current-stock: new-stock })
          )
          ;; Check if reorder is needed
          (if (<= new-stock (get reorder-threshold product))
            (auto-reorder product-id)
            (ok false)
          )
        )
      )
      ERR_PRODUCT_NOT_FOUND
    )
  )
)

;; Demand prediction and analysis
(define-public (update-demand-prediction (product-id uint) (weekly-demand uint) (seasonal-factor uint) (trend-direction uint) (confidence-level uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= trend-direction u1) (<= trend-direction u3)) ERR_INVALID_QUANTITY)
    (asserts! (and (>= confidence-level u1) (<= confidence-level u100)) ERR_INVALID_QUANTITY)
    (match (map-get? products { product-id: product-id })
      product
      (begin
        (map-set demand-predictions
          { product-id: product-id }
          {
            weekly-demand: weekly-demand,
            seasonal-factor: seasonal-factor,
            trend-direction: trend-direction,
            confidence-level: confidence-level
          }
        )
        ;; Update product trend
        (map-set products
          { product-id: product-id }
          (merge product { demand-trend: trend-direction })
        )
        (ok true)
      )
      ERR_PRODUCT_NOT_FOUND
    )
  )
)

;; Automated reordering system
(define-private (auto-reorder (product-id uint))
  (match (map-get? products { product-id: product-id })
    product
    (let
      (
        (supplier-id (get supplier-id product))
        (reorder-quantity (- (get optimal-stock product) (get current-stock product)))
        (order-id (var-get next-order-id))
      )
      (match (map-get? suppliers { supplier-id: supplier-id })
        supplier
        (if (get is-active supplier)
          (begin
            (map-set reorder-history
              { order-id: order-id }
              {
                product-id: product-id,
                quantity: reorder-quantity,
                supplier-id: supplier-id,
                order-date: stacks-block-height,
                expected-delivery: (+ stacks-block-height (get lead-time-days supplier)),
                status: u1
              }
            )
            (map-set products
              { product-id: product-id }
              (merge product { last-reorder: stacks-block-height })
            )
            (var-set next-order-id (+ order-id u1))
            (ok true)
          )
          ERR_SUPPLIER_NOT_FOUND
        )
        ERR_SUPPLIER_NOT_FOUND
      )
    )
    ERR_PRODUCT_NOT_FOUND
  )
)

(define-public (manual-reorder (product-id uint) (quantity uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (asserts! (> quantity u0) ERR_INVALID_QUANTITY)
    (match (map-get? products { product-id: product-id })
      product
      (let
        (
          (supplier-id (get supplier-id product))
          (order-id (var-get next-order-id))
        )
        (match (map-get? suppliers { supplier-id: supplier-id })
          supplier
          (begin
            (map-set reorder-history
              { order-id: order-id }
              {
                product-id: product-id,
                quantity: quantity,
                supplier-id: supplier-id,
                order-date: stacks-block-height,
                expected-delivery: (+ stacks-block-height (get lead-time-days supplier)),
                status: u1
              }
            )
            (var-set next-order-id (+ order-id u1))
            (ok order-id)
          )
          ERR_SUPPLIER_NOT_FOUND
        )
      )
      ERR_PRODUCT_NOT_FOUND
    )
  )
)

;; Order fulfillment
(define-public (fulfill-order (order-id uint))
  (begin
    (asserts! (is-contract-owner) ERR_NOT_AUTHORIZED)
    (match (map-get? reorder-history { order-id: order-id })
      order
      (if (is-eq (get status order) u1)
        (let
          (
            (product-id (get product-id order))
            (quantity (get quantity order))
          )
          (match (map-get? products { product-id: product-id })
            product
            (begin
              ;; Update order status
              (map-set reorder-history
                { order-id: order-id }
                (merge order { status: u2 })
              )
              ;; Update product stock
              (map-set products
                { product-id: product-id }
                (merge product { current-stock: (+ (get current-stock product) quantity) })
              )
              (ok true)
            )
            ERR_PRODUCT_NOT_FOUND
          )
        )
        (err u7) ;; Order already processed or cancelled
      )
      (err u8) ;; Order not found
    )
  )
)

;; Read-only functions
(define-read-only (get-product-info (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-supplier-info (supplier-id uint))
  (map-get? suppliers { supplier-id: supplier-id })
)

(define-read-only (get-demand-prediction (product-id uint))
  (map-get? demand-predictions { product-id: product-id })
)

(define-read-only (get-order-info (order-id uint))
  (map-get? reorder-history { order-id: order-id })
)

(define-read-only (get-stats)
  {
    total-products: (var-get total-products),
    total-suppliers: (var-get total-suppliers),
    next-product-id: (var-get next-product-id),
    next-supplier-id: (var-get next-supplier-id),
    next-order-id: (var-get next-order-id)
  }
)

;; Check if product needs reordering
(define-read-only (needs-reorder (product-id uint))
  (match (map-get? products { product-id: product-id })
    product
    (<= (get current-stock product) (get reorder-threshold product))
    false
  )
)

