;; title: kindergarten_waitlist_management
;; version: 1.0.0
;; summary: Smart contract for Kindergarten Waitlist Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-REGISTERED (err u409))
(define-constant ERR-CAPACITY-FULL (err u503))

(define-data-var total-capacity uint u100)
(define-data-var enrolled-count uint u0)
(define-data-var waitlist-counter uint u0)

(define-map waitlist-entries
  { waitlist-id: uint }
  { child-name: (string-ascii 100), parent-address: principal, registration-date: uint, status: (string-ascii 20) }
)

(define-map parent-registrations
  { parent: principal }
  { child-name: (string-ascii 100), enrolled: bool, position: uint }
)

(define-map kindergarten-spots
  { spot-id: uint }
  { child-name: (string-ascii 100), parent-address: principal, enrollment-date: uint }
)

(define-read-only (get-waitlist-position (parent principal))
  (let ((entry (map-get? parent-registrations { parent: parent })))
    (if (is-some entry)
      (ok (get position (unwrap-panic entry)))
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-enrollment-status (parent principal))
  (let ((entry (map-get? parent-registrations { parent: parent })))
    (if (is-some entry)
      (ok (get enrolled (unwrap-panic entry)))
      ERR-NOT-FOUND
    )
  )
)

(define-read-only (get-available-spots)
  (ok (- (var-get total-capacity) (var-get enrolled-count)))
)

(define-public (register-child (child-name (string-ascii 100)))
  (let (
    (existing (map-get? parent-registrations { parent: tx-sender }))
    (waitlist-id (+ (var-get waitlist-counter) u1))
    (current-block burn-block-height)
  )
    (if (is-some existing)
      ERR-ALREADY-REGISTERED
      (begin
        (var-set waitlist-counter waitlist-id)
        (map-set waitlist-entries
          { waitlist-id: waitlist-id }
          { child-name: child-name, parent-address: tx-sender, registration-date: current-block, status: "pending" }
        )
        (map-set parent-registrations
          { parent: tx-sender }
          { child-name: child-name, enrolled: false, position: waitlist-id }
        )
        (ok waitlist-id)
      )
    )
  )
)

(define-public (enroll-from-waitlist (waitlist-id uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    ERR-UNAUTHORIZED
    (let (
      (entry (map-get? waitlist-entries { waitlist-id: waitlist-id }))
      (current-capacity (var-get enrolled-count))
      (max-capacity (var-get total-capacity))
    )
      (if (is-none entry)
        ERR-NOT-FOUND
        (if (>= current-capacity max-capacity)
          ERR-CAPACITY-FULL
          (let (
            (waitlist-entry (unwrap-panic entry))
            (child-name (get child-name (unwrap-panic entry)))
            (parent-addr (get parent-address (unwrap-panic entry)))
            (current-block burn-block-height)
          )
            (map-set kindergarten-spots
              { spot-id: (+ current-capacity u1) }
              { child-name: child-name, parent-address: parent-addr, enrollment-date: current-block }
            )
            (map-set parent-registrations
              { parent: parent-addr }
              { child-name: child-name, enrolled: true, position: u0 }
            )
            (map-set waitlist-entries
              { waitlist-id: waitlist-id }
              { child-name: child-name, parent-address: parent-addr, registration-date: (get registration-date waitlist-entry), status: "enrolled" }
            )
            (var-set enrolled-count (+ current-capacity u1))
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (cancel-registration (parent principal))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    ERR-UNAUTHORIZED
    (let ((entry (map-get? parent-registrations { parent: parent })))
      (if (is-none entry)
        ERR-NOT-FOUND
        (begin
          (map-delete parent-registrations { parent: parent })
          (ok true)
        )
      )
    )
  )
)

(define-public (update-total-capacity (new-capacity uint))
  (if (not (is-eq tx-sender CONTRACT-OWNER))
    ERR-UNAUTHORIZED
    (if (< new-capacity (var-get enrolled-count))
      ERR-INVALID-INPUT
      (begin
        (var-set total-capacity new-capacity)
        (ok true)
      )
    )
  )
)
