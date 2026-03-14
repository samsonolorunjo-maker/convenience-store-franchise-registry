;; title: convenience_store_franchise_registry
;; version: 1.0.0
;; summary: Smart contract for Convenience Store Franchise Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var total-franchises uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map franchises
  { franchise-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    status: (string-ascii 20),
    monthly-revenue: uint,
    created-at: uint,
    updated-at: uint
  }
)

(define-map franchise-by-owner
  { owner: principal }
  { franchise-ids: (list 50 uint) }
)

(define-map compliance-records
  { franchise-id: uint }
  {
    inspection-date: uint,
    score: uint,
    notes: (string-ascii 200),
    inspector: principal
  }
)

(define-read-only (get-franchise (franchise-id uint))
  (map-get? franchises { franchise-id: franchise-id })
)

(define-read-only (get-franchises-by-owner (owner principal))
  (map-get? franchise-by-owner { owner: owner })
)

(define-read-only (get-compliance-record (franchise-id uint))
  (map-get? compliance-records { franchise-id: franchise-id })
)

(define-public (register-franchise (location (string-ascii 100)) (initial-revenue uint))
  (let
    (
      (franchise-id (+ (var-get total-franchises) u1))
      (owner-franchises (default-to { franchise-ids: (list) } (map-get? franchise-by-owner { owner: tx-sender })))
    )
    (if (> (len location) u0)
      (begin
        (map-set franchises
          { franchise-id: franchise-id }
          {
            owner: tx-sender,
            location: location,
            status: "active",
            monthly-revenue: initial-revenue,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set franchise-by-owner
          { owner: tx-sender }
          { franchise-ids: (unwrap! (as-max-len? (append (get franchise-ids owner-franchises) franchise-id) u50) (err ERR-INVALID-INPUT)) }
        )
        (var-set total-franchises franchise-id)
        (ok franchise-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-franchise-status (franchise-id uint) (new-status (string-ascii 20)))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (if (is-eq (get owner (unwrap! franchise (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set franchises
            { franchise-id: franchise-id }
            (merge (unwrap! franchise (err ERR-NOT-FOUND)) { status: new-status, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (update-monthly-revenue (franchise-id uint) (new-revenue uint))
  (let ((franchise (map-get? franchises { franchise-id: franchise-id })))
    (if (is-none franchise)
      (err ERR-NOT-FOUND)
      (if (is-eq (get owner (unwrap! franchise (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set franchises
            { franchise-id: franchise-id }
            (merge (unwrap! franchise (err ERR-NOT-FOUND)) { monthly-revenue: new-revenue, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (submit-compliance-report (franchise-id uint) (score uint) (notes (string-ascii 200)))
  (if (is-none (map-get? franchises { franchise-id: franchise-id }))
    (err ERR-NOT-FOUND)
    (begin
      (map-set compliance-records
        { franchise-id: franchise-id }
        {
          inspection-date: burn-block-height,
          score: score,
          notes: notes,
          inspector: tx-sender
        }
      )
      (ok true)
    )
  )
)
