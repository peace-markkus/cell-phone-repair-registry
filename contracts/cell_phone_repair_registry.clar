;; title: cell_phone_repair_registry
;; version: 1.0.0
;; summary: Smart contract for Cell Phone Repair Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-map repairs
  { repair-id: uint }
  {
    device-model: (string-ascii 100),
    issue-description: (string-ascii 256),
    owner-address: principal,
    technician-address: principal,
    status: (string-ascii 20),
    cost: uint,
    created-at: uint,
    completed-at: uint
  }
)

(define-map technicians
  { tech-address: principal }
  {
    name: (string-ascii 100),
    certification: (string-ascii 100),
    reputation-score: uint,
    registered-at: uint
  }
)

(define-data-var next-repair-id uint u1)
(define-data-var total-repairs-completed uint u0)

(define-public (register-technician (name (string-ascii 100)) (cert (string-ascii 100)))
  (let ((caller tx-sender))
    (if (is-some (map-get? technicians { tech-address: caller }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set technicians
          { tech-address: caller }
          {
            name: name,
            certification: cert,
            reputation-score: u100,
            registered-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (submit-repair (model (string-ascii 100)) (description (string-ascii 256)) (cost uint))
  (let ((repair-id (var-get next-repair-id)))
    (map-set repairs
      { repair-id: repair-id }
      {
        device-model: model,
        issue-description: description,
        owner-address: tx-sender,
        technician-address: tx-sender,
        status: "pending",
        cost: cost,
        created-at: burn-block-height,
        completed-at: u0
      }
    )
    (var-set next-repair-id (+ repair-id u1))
    (ok repair-id)
  )
)

(define-public (assign-technician (repair-id uint) (tech-address principal))
  (let ((repair (map-get? repairs { repair-id: repair-id })))
    (if (is-none repair)
      (err ERR-NOT-FOUND)
      (if (is-none (map-get? technicians { tech-address: tech-address }))
        (err ERR-INVALID-INPUT)
        (let ((current-repair (unwrap-panic repair)))
          (map-set repairs
            { repair-id: repair-id }
            (merge current-repair { technician-address: tech-address, status: "assigned" })
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (complete-repair (repair-id uint))
  (let ((repair (map-get? repairs { repair-id: repair-id })))
    (if (is-none repair)
      (err ERR-NOT-FOUND)
      (let ((current-repair (unwrap-panic repair)))
        (if (not (is-eq (get technician-address current-repair) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set repairs
              { repair-id: repair-id }
              (merge current-repair { status: "completed", completed-at: burn-block-height })
            )
            (var-set total-repairs-completed (+ (var-get total-repairs-completed) u1))
            (ok true)
          )
        )
      )
    )
  )
)

(define-read-only (get-repair (repair-id uint))
  (map-get? repairs { repair-id: repair-id })
)

(define-read-only (get-technician (tech-address principal))
  (map-get? technicians { tech-address: tech-address })
)

(define-read-only (get-statistics)
  (ok {
    total-repairs: (var-get next-repair-id),
    completed-repairs: (var-get total-repairs-completed)
  })
)
