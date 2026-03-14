;; title: custom_license_plate_registry
;; version: 1.0.0
;; summary: Smart contract for Custom License Plate Registry

(define-constant ERR-ALREADY-REGISTERED u1)
(define-constant ERR-NOT-FOUND u2)
(define-constant ERR-UNAUTHORIZED u3)
(define-constant ERR-INVALID-PLATE u4)
(define-constant ERR-EXPIRED u5)

(define-constant PLATE-EXPIRY-BLOCKS u52560)
(define-constant MIN-PLATE-LENGTH u2)
(define-constant MAX-PLATE-LENGTH u8)

(define-map plates
  { plate: (string-ascii 8) }
  {
    owner: principal,
    vehicle-vin: (string-ascii 20),
    created-at: uint,
    expires-at: uint,
    active: bool
  }
)

(define-map owner-plates
  { owner: principal }
  { plates: (list 20 (string-ascii 8)) }
)

(define-data-var total-registered uint u0)

(define-read-only (get-plate-info (plate (string-ascii 8)))
  (map-get? plates { plate: plate })
)

(define-read-only (get-owner-plates (owner principal))
  (map-get? owner-plates { owner: owner })
)

(define-read-only (get-total-registered)
  (var-get total-registered)
)

(define-private (is-valid-plate (plate (string-ascii 8)))
  (and
    (>= (len plate) MIN-PLATE-LENGTH)
    (<= (len plate) MAX-PLATE-LENGTH)
  )
)

(define-private (plate-is-available (plate (string-ascii 8)))
  (is-none (map-get? plates { plate: plate }))
)

(define-public (register-plate (plate (string-ascii 8)) (vehicle-vin (string-ascii 20)))
  (let
    (
      (current-height burn-block-height)
      (expiry-height (+ current-height PLATE-EXPIRY-BLOCKS))
    )
    (asserts! (is-valid-plate plate) (err ERR-INVALID-PLATE))
    (asserts! (plate-is-available plate) (err ERR-ALREADY-REGISTERED))
    (map-set plates
      { plate: plate }
      {
        owner: tx-sender,
        vehicle-vin: vehicle-vin,
        created-at: current-height,
        expires-at: expiry-height,
        active: true
      }
    )
    (let
      (
        (current-plates (default-to (list) (get plates (map-get? owner-plates { owner: tx-sender }))))
      )
      (map-set owner-plates
        { owner: tx-sender }
        { plates: (unwrap! (as-max-len? (append current-plates plate) u20) (err ERR-INVALID-PLATE)) }
      )
    )
    (var-set total-registered (+ (var-get total-registered) u1))
    (ok true)
  )
)

(define-public (renew-plate (plate (string-ascii 8)))
  (let
    (
      (plate-data (unwrap! (map-get? plates { plate: plate }) (err ERR-NOT-FOUND)))
      (current-height burn-block-height)
      (new-expiry (+ current-height PLATE-EXPIRY-BLOCKS))
    )
    (asserts! (is-eq (get owner plate-data) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set plates
      { plate: plate }
      (merge plate-data { expires-at: new-expiry })
    )
    (ok true)
  )
)

(define-public (deactivate-plate (plate (string-ascii 8)))
  (let
    (
      (plate-data (unwrap! (map-get? plates { plate: plate }) (err ERR-NOT-FOUND)))
    )
    (asserts! (is-eq (get owner plate-data) tx-sender) (err ERR-UNAUTHORIZED))
    (map-set plates
      { plate: plate }
      (merge plate-data { active: false })
    )
    (ok true)
  )
)

(define-public (transfer-plate (plate (string-ascii 8)) (new-owner principal))
  (let
    (
      (plate-data (unwrap! (map-get? plates { plate: plate }) (err ERR-NOT-FOUND)))
    )
    (asserts! (is-eq (get owner plate-data) tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (get active plate-data) (err ERR-EXPIRED))
    (map-set plates
      { plate: plate }
      (merge plate-data { owner: new-owner })
    )
    (ok true)
  )
)
