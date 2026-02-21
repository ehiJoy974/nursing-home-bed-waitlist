;; title: nursing_home_bed_waitlist
;; version: 1.0.0
;; summary: Smart contract for Nursing Home Bed Waitlist

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-waitlist-id uint u1)
(define-data-var total-beds uint u50)
(define-data-var occupied-beds uint u0)

(define-map waitlist-entries
  { resident-id: principal }
  { position: uint, priority: uint, registration-height: uint, status: (string-ascii 20) }
)

(define-map bed-assignments
  { bed-number: uint }
  { resident: principal, assigned-height: uint, room-type: (string-ascii 30) }
)

(define-map facility-admins
  { admin: principal }
  { is-admin: bool }
)

(define-read-only (get-available-beds)
  (- (var-get total-beds) (var-get occupied-beds))
)

(define-read-only (get-waitlist-position (resident principal))
  (match (map-get? waitlist-entries { resident-id: resident })
    entry (ok (get position entry))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-bed-info (bed-num uint))
  (match (map-get? bed-assignments { bed-number: bed-num })
    assignment (ok assignment)
    (err ERR-NOT-FOUND)
  )
)

(define-public (add-to-waitlist (resident principal) (priority uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (is-none (map-get? waitlist-entries { resident-id: resident })) (err ERR-ALREADY-EXISTS))
    (asserts! (<= priority u10) (err ERR-INVALID-INPUT))
    (let ((current-id (var-get next-waitlist-id)))
      (map-set waitlist-entries
        { resident-id: resident }
        { position: current-id, priority: priority, registration-height: burn-block-height, status: "waiting" }
      )
      (var-set next-waitlist-id (+ current-id u1))
      (ok current-id)
    )
  )
)

(define-public (assign-bed (resident principal) (bed-num uint) (room-type (string-ascii 30)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (asserts! (<= bed-num (var-get total-beds)) (err ERR-INVALID-INPUT))
    (asserts! (is-none (map-get? bed-assignments { bed-number: bed-num })) (err ERR-ALREADY-EXISTS))
    (match (map-get? waitlist-entries { resident-id: resident })
      entry (begin
        (map-set bed-assignments
          { bed-number: bed-num }
          { resident: resident, assigned-height: burn-block-height, room-type: room-type }
        )
        (map-set waitlist-entries
          { resident-id: resident }
          { position: (get position entry), priority: (get priority entry), registration-height: (get registration-height entry), status: "assigned" }
        )
        (var-set occupied-beds (+ (var-get occupied-beds) u1))
        (ok bed-num)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (remove-from-waitlist (resident principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (match (map-get? waitlist-entries { resident-id: resident })
      entry (begin
        (map-delete waitlist-entries { resident-id: resident })
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (discharge-resident (bed-num uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (match (map-get? bed-assignments { bed-number: bed-num })
      assignment (begin
        (let ((resident (get resident assignment)))
          (map-delete bed-assignments { bed-number: bed-num })
          (map-delete waitlist-entries { resident-id: resident })
          (var-set occupied-beds (- (var-get occupied-beds) u1))
          (ok true)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)
