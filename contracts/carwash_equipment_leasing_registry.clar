;; title: carwash_equipment_leasing_registry
;; version: 1.0.0
;; summary: Smart contract for Carwash Equipment Leasing Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-LEASED u409)
(define-constant ERR-INVALID-DURATION u400)
(define-constant ERR-LEASE-ACTIVE u410)

(define-data-var next-equipment-id uint u0)
(define-data-var next-lease-id uint u0)

(define-map equipment
  { id: uint }
  { name: (string-ascii 100), owner: principal, model: (string-ascii 50), status: (string-ascii 20) }
)

(define-map leases
  { id: uint }
  { equipment-id: uint, lessee: principal, start-block: uint, duration-blocks: uint, daily-rate: uint, active: bool }
)

(define-map lease-history
  { lessee: principal }
  { total-leases: uint, last-lease-id: uint }
)

(define-read-only (get-equipment (equipment-id uint))
  (map-get? equipment { id: equipment-id })
)

(define-read-only (get-lease (lease-id uint))
  (map-get? leases { id: lease-id })
)

(define-read-only (get-lessee-history (lessee principal))
  (map-get? lease-history { lessee: lessee })
)

(define-public (register-equipment (name (string-ascii 100)) (model (string-ascii 50)))
  (let
    ((equipment-id (var-get next-equipment-id)))
    (map-set equipment
      { id: equipment-id }
      { name: name, owner: tx-sender, model: model, status: "available" }
    )
    (var-set next-equipment-id (+ equipment-id u1))
    (ok equipment-id)
  )
)

(define-public (lease-equipment (equipment-id uint) (duration-blocks uint) (daily-rate uint))
  (let
    ((equipment-data (map-get? equipment { id: equipment-id }))
     (lease-id (var-get next-lease-id)))
    (if (is-none equipment-data)
      (err ERR-NOT-FOUND)
      (if (> duration-blocks u0)
        (begin
          (map-set leases
            { id: lease-id }
            { equipment-id: equipment-id, lessee: tx-sender, start-block: burn-block-height, duration-blocks: duration-blocks, daily-rate: daily-rate, active: true }
          )
          (map-set equipment
            { id: equipment-id }
            (merge (unwrap-panic (map-get? equipment { id: equipment-id })) { status: "leased" })
          )
          (var-set next-lease-id (+ lease-id u1))
          (ok lease-id)
        )
        (err ERR-INVALID-DURATION)
      )
    )
  )
)

(define-public (return-equipment (lease-id uint))
  (let
    ((lease (map-get? leases { id: lease-id })))
    (if (is-none lease)
      (err ERR-NOT-FOUND)
      (let
        ((lease-data (unwrap-panic lease)))
        (if (not (is-eq tx-sender (get lessee lease-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set leases
              { id: lease-id }
              (merge lease-data { active: false })
            )
            (map-set equipment
              { id: (get equipment-id lease-data) }
              (merge (unwrap-panic (map-get? equipment { id: (get equipment-id lease-data) })) { status: "available" })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (update-equipment-status (equipment-id uint) (new-status (string-ascii 20)))
  (let
    ((equipment-data (map-get? equipment { id: equipment-id })))
    (if (is-none equipment-data)
      (err ERR-NOT-FOUND)
      (if (is-eq tx-sender (get owner (unwrap-panic equipment-data)))
        (begin
          (map-set equipment
            { id: equipment-id }
            (merge (unwrap-panic equipment-data) { status: new-status })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    )
  )
)

(define-public (record-lease-history (lessee principal))
  (let
    ((history (map-get? lease-history { lessee: lessee }))
     (current-leases (if (is-none history) u0 (get total-leases (unwrap-panic history)))))
    (map-set lease-history
      { lessee: lessee }
      { total-leases: (+ current-leases u1), last-lease-id: (var-get next-lease-id) }
    )
    (ok true)
  )
)
