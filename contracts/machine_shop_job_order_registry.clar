;; title: machine_shop_job_order_registry
;; version: 1.0.0
;; summary: Smart contract for Machine Shop Job Order Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-JOB-EXISTS u409)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var next-job-id uint u1)
(define-data-var total-jobs uint u0)

(define-map jobs
  { job-id: uint }
  {
    customer: principal,
    description: (string-ascii 256),
    status: (string-ascii 20),
    created-at: uint,
    updated-at: uint,
    estimated-cost: uint,
    actual-cost: uint
  }
)

(define-map job-assignments
  { job-id: uint }
  {
    assigned-to: principal,
    assigned-at: uint
  }
)

(define-map customer-jobs
  { customer: principal }
  { job-ids: (list 100 uint) }
)

(define-public (create-job (description (string-ascii 256)) (estimated-cost uint))
  (let ((job-id (var-get next-job-id)))
    (map-set jobs
      { job-id: job-id }
      {
        customer: tx-sender,
        description: description,
        status: "pending",
        created-at: burn-block-height,
        updated-at: burn-block-height,
        estimated-cost: estimated-cost,
        actual-cost: u0
      }
    )
    (var-set next-job-id (+ job-id u1))
    (var-set total-jobs (+ (var-get total-jobs) u1))
    (ok job-id)
  )
)

(define-public (assign-job (job-id uint) (assigned-to principal))
  (let ((job (map-get? jobs { job-id: job-id })))
    (if (is-none job)
      (err ERR-NOT-FOUND)
      (begin
        (map-set job-assignments
          { job-id: job-id }
          {
            assigned-to: assigned-to,
            assigned-at: burn-block-height
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (update-job-status (job-id uint) (new-status (string-ascii 20)))
  (let ((job (map-get? jobs { job-id: job-id })))
    (if (is-none job)
      (err ERR-NOT-FOUND)
      (if (or (is-eq new-status "pending") (or (is-eq new-status "in-progress") (is-eq new-status "completed")))
        (begin
          (map-set jobs
            { job-id: job-id }
            (merge (unwrap-panic job) { status: new-status, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-INVALID-STATUS)
      )
    )
  )
)

(define-public (complete-job (job-id uint) (actual-cost uint))
  (let ((job (map-get? jobs { job-id: job-id })))
    (if (is-none job)
      (err ERR-NOT-FOUND)
      (begin
        (map-set jobs
          { job-id: job-id }
          (merge (unwrap-panic job) { status: "completed", actual-cost: actual-cost, updated-at: burn-block-height })
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-job (job-id uint))
  (map-get? jobs { job-id: job-id })
)

(define-read-only (get-job-assignment (job-id uint))
  (map-get? job-assignments { job-id: job-id })
)

(define-read-only (get-total-jobs)
  (ok (var-get total-jobs))
)
