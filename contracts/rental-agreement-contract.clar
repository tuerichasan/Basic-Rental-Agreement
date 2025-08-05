;; Basic Rental Agreement Contract
;; A comprehensive equipment/space rental system with booking, payments, and damage deposits

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ITEM-NOT-FOUND (err u101))
(define-constant ERR-ITEM-NOT-AVAILABLE (err u102))
(define-constant ERR-RENTAL-NOT-FOUND (err u103))
(define-constant ERR-RENTAL-ALREADY-RETURNED (err u104))
(define-constant ERR-INSUFFICIENT-PAYMENT (err u105))
(define-constant ERR-RENTAL-ACTIVE (err u106))
(define-constant ERR-INVALID-DURATION (err u107))
(define-constant ERR-DAMAGE-DEPOSIT-REQUIRED (err u108))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Rental item data structure
(define-map rental-items
  { item-id: uint }
  {
    owner: principal,
    name: (string-ascii 64),
    description: (string-ascii 256),
    daily-rate: uint,
    damage-deposit: uint,
    is-active: bool,
    usage-rules: (string-ascii 512)
  }
)

;; Rental booking data structure
(define-map rental-bookings
  { rental-id: uint }
  {
    item-id: uint,
    renter: principal,
    start-block: uint,
    end-block: uint,
    daily-rate: uint,
    total-payment: uint,
    damage-deposit: uint,
    is-returned: bool,
    damage-fee: uint,
    created-at: uint
  }
)

;; Simple booking tracking - one entry per item with latest booking info
(define-map item-booking-status
  { item-id: uint }
  {
    is-booked: bool,
    current-rental-id: uint,
    booked-until-block: uint
  }
)

;; Auto-incrementing counters
(define-data-var next-item-id uint u1)
(define-data-var next-rental-id uint u1)

;; Private helper functions (no interdependencies)

;; Check if current time is within a range
(define-private (is-block-in-range (current-block uint) (start-block uint) (end-block uint))
  (and (>= current-block start-block) (<= current-block end-block))
)

;; Check if two ranges overlap
(define-private (ranges-overlap (start1 uint) (end1 uint) (start2 uint) (end2 uint))
  (and (<= start1 end2) (<= start2 end1))
)

;; Public functions

;; Add a new rental item (only contract owner)
(define-public (add-rental-item
  (name (string-ascii 64))
  (description (string-ascii 256))
  (daily-rate uint)
  (damage-deposit uint)
  (usage-rules (string-ascii 512))
)
  (let ((item-id (var-get next-item-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)

    (map-set rental-items
      { item-id: item-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        daily-rate: daily-rate,
        damage-deposit: damage-deposit,
        is-active: true,
        usage-rules: usage-rules
      }
    )

    ;; Initialize booking status
    (map-set item-booking-status
      { item-id: item-id }
      {
        is-booked: false,
        current-rental-id: u0,
        booked-until-block: u0
      }
    )

    (var-set next-item-id (+ item-id u1))
    (ok item-id)
  )
)

;; Update rental item (only item owner)
(define-public (update-rental-item
  (item-id uint)
  (daily-rate uint)
  (damage-deposit uint)
  (is-active bool)
  (usage-rules (string-ascii 512))
)
  (let ((item (unwrap! (map-get? rental-items { item-id: item-id }) ERR-ITEM-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner item)) ERR-NOT-AUTHORIZED)

    (map-set rental-items
      { item-id: item-id }
      (merge item {
        daily-rate: daily-rate,
        damage-deposit: damage-deposit,
        is-active: is-active,
        usage-rules: usage-rules
      })
    )
    (ok true)
  )
)

;; Create a rental booking with simplified availability check
(define-public (create-rental-booking
  (item-id uint)
  (start-block uint)
  (duration-blocks uint)
)
  (let (
    (item (unwrap! (map-get? rental-items { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (booking-status (unwrap! (map-get? item-booking-status { item-id: item-id }) ERR-ITEM-NOT-FOUND))
    (end-block (- (+ start-block duration-blocks) u1))
    (total-cost (* (get daily-rate item) duration-blocks))
    (rental-id (var-get next-rental-id))
  )
    ;; Validation checks
    (asserts! (get is-active item) ERR-ITEM-NOT-AVAILABLE)
    (asserts! (> duration-blocks u0) ERR-INVALID-DURATION)
    (asserts! (>= start-block stacks-block-height) ERR-INVALID-DURATION)

    ;; Simple availability check - item must not be currently booked or booking must be expired
    (asserts! (or
      (not (get is-booked booking-status))
      (< (get booked-until-block booking-status) start-block)
    ) ERR-ITEM-NOT-AVAILABLE)

    ;; Transfer payment (rental cost + damage deposit)
    (try! (stx-transfer? (+ total-cost (get damage-deposit item)) tx-sender (get owner item)))

    ;; Create rental booking
    (map-set rental-bookings
      { rental-id: rental-id }
      {
        item-id: item-id,
        renter: tx-sender,
        start-block: start-block,
        end-block: end-block,
        daily-rate: (get daily-rate item),
        total-payment: total-cost,
        damage-deposit: (get damage-deposit item),
        is-returned: false,
        damage-fee: u0,
        created-at: stacks-block-height
      }
    )

    ;; Update booking status
    (map-set item-booking-status
      { item-id: item-id }
      {
        is-booked: true,
        current-rental-id: rental-id,
        booked-until-block: end-block
      }
    )

    (var-set next-rental-id (+ rental-id u1))
    (ok rental-id)
  )
)

;; Return rental item
(define-public (return-rental (rental-id uint) (damage-fee uint))
  (let ((booking (unwrap! (map-get? rental-bookings { rental-id: rental-id }) ERR-RENTAL-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get renter booking)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-returned booking)) ERR-RENTAL-ALREADY-RETURNED)

    ;; Update booking status
    (map-set rental-bookings
      { rental-id: rental-id }
      (merge booking {
        is-returned: true,
        damage-fee: damage-fee
      })
    )

    ;; Clear booking status if this is the current booking
    (let ((booking-status (unwrap! (map-get? item-booking-status { item-id: (get item-id booking) }) ERR-ITEM-NOT-FOUND)))
      (if (is-eq (get current-rental-id booking-status) rental-id)
        (map-set item-booking-status
          { item-id: (get item-id booking) }
          {
            is-booked: false,
            current-rental-id: u0,
            booked-until-block: u0
          }
        )
        true
      )
    )

    ;; Return damage deposit minus damage fee to renter
    (and (> (- (get damage-deposit booking) damage-fee) u0)
         (is-ok (stx-transfer? (- (get damage-deposit booking) damage-fee) (as-contract tx-sender) (get renter booking))))

    (ok true)
  )
)

;; Owner can process return with damage assessment
(define-public (process-return (rental-id uint) (damage-fee uint))
  (let (
    (booking (unwrap! (map-get? rental-bookings { rental-id: rental-id }) ERR-RENTAL-NOT-FOUND))
    (item (unwrap! (map-get? rental-items { item-id: (get item-id booking) }) ERR-ITEM-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner item)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get is-returned booking)) ERR-RENTAL-ALREADY-RETURNED)
    (asserts! (<= damage-fee (get damage-deposit booking)) ERR-INSUFFICIENT-PAYMENT)

    ;; Update booking with damage fee
    (map-set rental-bookings
      { rental-id: rental-id }
      (merge booking {
        is-returned: true,
        damage-fee: damage-fee
      })
    )

    ;; Clear booking status if this is the current booking
    (let ((booking-status (unwrap! (map-get? item-booking-status { item-id: (get item-id booking) }) ERR-ITEM-NOT-FOUND)))
      (if (is-eq (get current-rental-id booking-status) rental-id)
        (map-set item-booking-status
          { item-id: (get item-id booking) }
          {
            is-booked: false,
            current-rental-id: u0,
            booked-until-block: u0
          }
        )
        true
      )
    )

    ;; Return damage deposit minus damage fee to renter
    (and (> (- (get damage-deposit booking) damage-fee) u0)
         (is-ok (stx-transfer? (- (get damage-deposit booking) damage-fee) (as-contract tx-sender) (get renter booking))))

    (ok true)
  )
)

;; Emergency cancel rental booking (contract owner only)
(define-public (emergency-cancel-rental (rental-id uint))
  (let ((booking (unwrap! (map-get? rental-bookings { rental-id: rental-id }) ERR-RENTAL-NOT-FOUND)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)

    ;; Refund renter (total payment + damage deposit)
    (try! (stx-transfer?
      (+ (get total-payment booking) (get damage-deposit booking))
      (as-contract tx-sender)
      (get renter booking)
    ))

    ;; Mark as returned
    (map-set rental-bookings
      { rental-id: rental-id }
      (merge booking { is-returned: true })
    )

    ;; Clear booking status
    (map-set item-booking-status
      { item-id: (get item-id booking) }
      {
        is-booked: false,
        current-rental-id: u0,
        booked-until-block: u0
      }
    )

    (ok true)
  )
)

;; Deactivate rental item
(define-public (deactivate-rental-item (item-id uint))
  (let ((item (unwrap! (map-get? rental-items { item-id: item-id }) ERR-ITEM-NOT-FOUND)))
    (asserts! (is-eq tx-sender (get owner item)) ERR-NOT-AUTHORIZED)

    (map-set rental-items
      { item-id: item-id }
      (merge item { is-active: false })
    )
    (ok true)
  )
)

;; Read-only functions (no interdependencies)

;; Get rental item details
(define-read-only (get-rental-item (item-id uint))
  (map-get? rental-items { item-id: item-id })
)

;; Get rental booking details
(define-read-only (get-rental-booking (rental-id uint))
  (map-get? rental-bookings { rental-id: rental-id })
)

;; Get item booking status
(define-read-only (get-item-booking-status (item-id uint))
  (map-get? item-booking-status { item-id: item-id })
)

;; Calculate rental cost
(define-read-only (calculate-rental-cost (item-id uint) (duration-blocks uint))
  (match (map-get? rental-items { item-id: item-id })
    item-data (ok {
      daily-rate: (get daily-rate item-data),
      total-cost: (* (get daily-rate item-data) duration-blocks),
      damage-deposit: (get damage-deposit item-data)
    })
    ERR-ITEM-NOT-FOUND
  )
)

;; Get current rental status
(define-read-only (get-rental-status (rental-id uint))
  (match (map-get? rental-bookings { rental-id: rental-id })
    booking (ok {
      is-active: (and (>= stacks-block-height (get start-block booking))
                     (<= stacks-block-height (get end-block booking))
                     (not (get is-returned booking))),
      is-overdue: (and (> stacks-block-height (get end-block booking))
                      (not (get is-returned booking))),
      blocks-remaining: (if (<= stacks-block-height (get end-block booking))
                          (- (get end-block booking) stacks-block-height)
                          u0)
    })
    ERR-RENTAL-NOT-FOUND
  )
)

;; Simple availability check - no function dependencies
(define-read-only (check-item-availability (item-id uint) (start-block uint) (end-block uint))
  (match (map-get? rental-items { item-id: item-id })
    item (if (get is-active item)
      (match (map-get? item-booking-status { item-id: item-id })
        booking-status (or
          (not (get is-booked booking-status))
          (< (get booked-until-block booking-status) start-block)
        )
        true
      )
      false
    )
    false
  )
)
