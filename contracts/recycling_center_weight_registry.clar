;; title: recycling_center_weight_registry
;; version: 1.0.0
;; summary: Smart contract for Recycling Center Weight Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-WEIGHT u400)
(define-constant ERR-CENTER-EXISTS u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-weight-recorded uint u0)

(define-map centers
  { center-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 200),
    owner: principal,
    created-at: uint,
    total-weight: uint,
    is-active: bool
  }
)

(define-map weight-records
  { record-id: uint }
  {
    center-id: uint,
    material-type: (string-ascii 50),
    weight-kg: uint,
    recorded-at: uint,
    recorded-by: principal
  }
)

(define-map center-counter { key: (string-ascii 10) } { count: uint })

(define-map record-counter { key: (string-ascii 10) } { count: uint })

(define-private (get-next-center-id)
  (let ((current (map-get? center-counter { key: "centers" })))
    (match current
      count-obj (+ (get count count-obj) u1)
      u1
    )
  )
)

(define-private (get-next-record-id)
  (let ((current (map-get? record-counter { key: "records" })))
    (match current
      count-obj (+ (get count count-obj) u1)
      u1
    )
  )
)

(define-public (register-center (name (string-ascii 100)) (location (string-ascii 200)))
  (let ((center-id (get-next-center-id)))
    (if (is-eq tx-sender (var-get contract-owner))
      (begin
        (map-set centers
          { center-id: center-id }
          {
            name: name,
            location: location,
            owner: tx-sender,
            created-at: burn-block-height,
            total-weight: u0,
            is-active: true
          }
        )
        (map-set center-counter
          { key: "centers" }
          { count: center-id }
        )
        (ok center-id)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (record-weight (center-id uint) (material-type (string-ascii 50)) (weight-kg uint))
  (let ((center (map-get? centers { center-id: center-id }))
        (record-id (get-next-record-id)))
    (if (is-none center)
      (err ERR-NOT-FOUND)
      (if (is-eq weight-kg u0)
        (err ERR-INVALID-WEIGHT)
        (let ((current-center (unwrap! center (err ERR-NOT-FOUND))))
          (begin
            (map-set weight-records
              { record-id: record-id }
              {
                center-id: center-id,
                material-type: material-type,
                weight-kg: weight-kg,
                recorded-at: burn-block-height,
                recorded-by: tx-sender
              }
            )
            (map-set centers
              { center-id: center-id }
              (merge current-center { total-weight: (+ (get total-weight current-center) weight-kg) })
            )
            (var-set total-weight-recorded (+ (var-get total-weight-recorded) weight-kg))
            (map-set record-counter
              { key: "records" }
              { count: record-id }
            )
            (ok record-id)
          )
        )
      )
    )
  )
)

(define-public (deactivate-center (center-id uint))
  (let ((center (map-get? centers { center-id: center-id })))
    (if (is-none center)
      (err ERR-NOT-FOUND)
      (let ((current-center (unwrap! center (err ERR-NOT-FOUND))))
        (if (is-eq tx-sender (var-get contract-owner))
          (begin
            (map-set centers
              { center-id: center-id }
              (merge current-center { is-active: false })
            )
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      )
    )
  )
)

(define-read-only (get-center-info (center-id uint))
  (map-get? centers { center-id: center-id })
)

(define-read-only (get-weight-record (record-id uint))
  (map-get? weight-records { record-id: record-id })
)

(define-read-only (get-total-weight-recorded)
  (var-get total-weight-recorded)
)
