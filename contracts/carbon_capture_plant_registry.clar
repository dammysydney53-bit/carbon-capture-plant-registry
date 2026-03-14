;; title: carbon_capture_plant_registry
;; version: 1.0.0
;; summary: Smart contract for Carbon Capture Plant Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var total-plants uint u0)
(define-data-var min-capture-capacity uint u1000)

(define-map plants
  { plant-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    capacity-tons-per-year: uint,
    status: (string-ascii 20),
    created-at: uint,
    last-updated: uint
  }
)

(define-map plant-emissions
  { plant-id: uint }
  {
    tons-captured: uint,
    verification-date: uint,
    verified-by: principal
  }
)

(define-map plant-owners
  { owner: principal }
  { plant-count: uint }
)

(define-public (register-plant (location (string-ascii 100)) (capacity uint))
  (let ((plant-id (+ (var-get total-plants) u1)))
    (if (< capacity (var-get min-capture-capacity))
      (err ERR-INVALID-INPUT)
      (begin
        (map-set plants
          { plant-id: plant-id }
          {
            owner: tx-sender,
            location: location,
            capacity-tons-per-year: capacity,
            status: "active",
            created-at: burn-block-height,
            last-updated: burn-block-height
          }
        )
        (map-set plant-owners
          { owner: tx-sender }
          { plant-count: (+ (get-owner-plant-count tx-sender) u1) }
        )
        (var-set total-plants plant-id)
        (ok plant-id)
      )
    )
  )
)

(define-public (update-plant-status (plant-id uint) (new-status (string-ascii 20)))
  (let ((plant (map-get? plants { plant-id: plant-id })))
    (match plant
      plant-data
      (if (is-eq (get owner plant-data) tx-sender)
        (begin
          (map-set plants
            { plant-id: plant-id }
            (merge plant-data { status: new-status, last-updated: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-emission (plant-id uint) (tons-captured uint) (verifier principal))
  (let ((plant (map-get? plants { plant-id: plant-id })))
    (match plant
      plant-data
      (if (is-eq (get owner plant-data) tx-sender)
        (begin
          (map-set plant-emissions
            { plant-id: plant-id }
            {
              tons-captured: tons-captured,
              verification-date: burn-block-height,
              verified-by: verifier
            }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (decommission-plant (plant-id uint))
  (let ((plant (map-get? plants { plant-id: plant-id })))
    (match plant
      plant-data
      (if (is-eq (get owner plant-data) tx-sender)
        (begin
          (map-set plants
            { plant-id: plant-id }
            (merge plant-data { status: "decommissioned", last-updated: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-plant (plant-id uint))
  (map-get? plants { plant-id: plant-id })
)

(define-read-only (get-plant-emission (plant-id uint))
  (map-get? plant-emissions { plant-id: plant-id })
)

(define-read-only (get-owner-plant-count (owner principal))
  (match (map-get? plant-owners { owner: owner })
    owner-data (get plant-count owner-data)
    u0
  )
)
