;; meal-train.clar
;; Basic meal train organizer for coordinating food delivery to families in need

(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_ALREADY_TAKEN (err u409))
(define-constant ERR_INVALID_TIME (err u400))

;; Data structures
(define-map meal-trains
  { train-id: uint }
  {
    family-name: (string-ascii 50),
    organizer: principal,
    dietary-restrictions: (string-ascii 200),
    active: bool,
    created-at: uint
  }
)

(define-map meal-slots
  { train-id: uint, slot-id: uint }
  {
    delivery-date: uint,
    delivery-time: (string-ascii 20),
    volunteer: (optional principal),
    meal-description: (optional (string-ascii 100)),
    confirmed: bool
  }
)

(define-data-var train-counter uint u0)
(define-data-var slot-counter uint u0)

;; Create new meal train
(define-public (create-meal-train (family-name (string-ascii 50)) (dietary-restrictions (string-ascii 200)))
  (let ((train-id (+ (var-get train-counter) u1)))
    (map-set meal-trains
      { train-id: train-id }
      {
        family-name: family-name,
        organizer: tx-sender,
        dietary-restrictions: dietary-restrictions,
        active: true,
        created-at: stacks-block-height
      }
    )
    (var-set train-counter train-id)
    (ok train-id)
  )
)

;; Add meal slot to train
(define-public (add-meal-slot (train-id uint) (delivery-date uint) (delivery-time (string-ascii 20)))
  (let ((train (unwrap! (map-get? meal-trains { train-id: train-id }) ERR_NOT_FOUND))
        (slot-id (+ (var-get slot-counter) u1)))
    (asserts! (is-eq tx-sender (get organizer train)) ERR_UNAUTHORIZED)
    (asserts! (> delivery-date stacks-block-height) ERR_INVALID_TIME)
    (map-set meal-slots
      { train-id: train-id, slot-id: slot-id }
      {
        delivery-date: delivery-date,
        delivery-time: delivery-time,
        volunteer: none,
        meal-description: none,
        confirmed: false
      }
    )
    (var-set slot-counter slot-id)
    (ok slot-id)
  )
)

;; Sign up for meal slot
(define-public (signup-for-meal (train-id uint) (slot-id uint) (meal-description (string-ascii 100)))
  (let ((slot (unwrap! (map-get? meal-slots { train-id: train-id, slot-id: slot-id }) ERR_NOT_FOUND)))
    (asserts! (is-none (get volunteer slot)) ERR_ALREADY_TAKEN)
    (map-set meal-slots
      { train-id: train-id, slot-id: slot-id }
      (merge slot {
        volunteer: (some tx-sender),
        meal-description: (some meal-description),
        confirmed: false
      })
    )
    (ok true)
  )
)

;; Confirm meal delivery
(define-public (confirm-delivery (train-id uint) (slot-id uint))
  (let ((slot (unwrap! (map-get? meal-slots { train-id: train-id, slot-id: slot-id }) ERR_NOT_FOUND)))
    (asserts! (is-eq (some tx-sender) (get volunteer slot)) ERR_UNAUTHORIZED)
    (map-set meal-slots
      { train-id: train-id, slot-id: slot-id }
      (merge slot { confirmed: true })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-meal-train (train-id uint))
  (map-get? meal-trains { train-id: train-id })
)

(define-read-only (get-meal-slot (train-id uint) (slot-id uint))
  (map-get? meal-slots { train-id: train-id, slot-id: slot-id })
)

(define-read-only (get-train-counter)
  (var-get train-counter)
)
