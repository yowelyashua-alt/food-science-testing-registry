;; title: food_science_testing_registry
;; version: 1.0.0
;; summary: Smart contract for Food Science Testing Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u403))
(define-constant ERR-INVALID-STATUS (err u400))
(define-constant ERR-DUPLICATE-TEST (err u409))
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var test-counter uint u0)
(define-data-var lab-counter uint u0)

(define-map laboratories
  { lab-id: uint }
  { name: (string-ascii 100), owner: principal, registered-at: uint, is-active: bool }
)

(define-map food-tests
  { test-id: uint }
  { 
    lab-id: uint,
    product-name: (string-ascii 100),
    test-type: (string-ascii 50),
    status: (string-ascii 20),
    result: (string-ascii 500),
    created-at: uint,
    completed-at: uint
  }
)

(define-map test-results
  { test-id: uint, result-key: (string-ascii 50) }
  { value: (string-ascii 200) }
)

(define-public (register-laboratory (name (string-ascii 100)))
  (let ((lab-id (var-get lab-counter)))
    (map-set laboratories
      { lab-id: lab-id }
      { name: name, owner: tx-sender, registered-at: burn-block-height, is-active: true }
    )
    (var-set lab-counter (+ lab-id u1))
    (ok lab-id)
  )
)

(define-public (create-food-test (lab-id uint) (product-name (string-ascii 100)) (test-type (string-ascii 50)))
  (let ((test-id (var-get test-counter)))
    (match (map-get? laboratories { lab-id: lab-id })
      lab-data (begin
        (asserts! (is-eq (get owner lab-data) tx-sender) ERR-UNAUTHORIZED)
        (map-set food-tests
          { test-id: test-id }
          { 
            lab-id: lab-id,
            product-name: product-name,
            test-type: test-type,
            status: "pending",
            result: "",
            created-at: burn-block-height,
            completed-at: u0
          }
        )
        (var-set test-counter (+ test-id u1))
        (ok test-id)
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (update-test-status (test-id uint) (new-status (string-ascii 20)) (result (string-ascii 500)))
  (match (map-get? food-tests { test-id: test-id })
    test-data (let ((lab-id (get lab-id test-data)))
      (match (map-get? laboratories { lab-id: lab-id })
        lab-data (begin
          (asserts! (is-eq (get owner lab-data) tx-sender) ERR-UNAUTHORIZED)
          (asserts! (or (is-eq new-status "pending") (or (is-eq new-status "in-progress") (or (is-eq new-status "completed") (is-eq new-status "failed")))) ERR-INVALID-STATUS)
          (map-set food-tests
            { test-id: test-id }
            (merge test-data { status: new-status, result: result, completed-at: (if (is-eq new-status "completed") burn-block-height u0) })
          )
          (ok true)
        )
        ERR-NOT-FOUND
      )
    )
    ERR-NOT-FOUND
  )
)

(define-public (add-test-result (test-id uint) (result-key (string-ascii 50)) (value (string-ascii 200)))
  (match (map-get? food-tests { test-id: test-id })
    test-data (let ((lab-id (get lab-id test-data)))
      (match (map-get? laboratories { lab-id: lab-id })
        lab-data (begin
          (asserts! (is-eq (get owner lab-data) tx-sender) ERR-UNAUTHORIZED)
          (map-set test-results { test-id: test-id, result-key: result-key } { value: value })
          (ok true)
        )
        ERR-NOT-FOUND
      )
    )
    ERR-NOT-FOUND
  )
)

(define-read-only (get-test-details (test-id uint))
  (map-get? food-tests { test-id: test-id })
)

(define-read-only (get-laboratory (lab-id uint))
  (map-get? laboratories { lab-id: lab-id })
)

(define-read-only (get-test-result (test-id uint) (result-key (string-ascii 50)))
  (map-get? test-results { test-id: test-id, result-key: result-key })
)
