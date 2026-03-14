;; title: foreign_worker_permit_registry
;; version: 1.0.0
;; summary: Smart contract for Foreign Worker Permit Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-EXPIRED u410)

(define-constant PERMIT-STATUS-ACTIVE "ACTIVE")
(define-constant PERMIT-STATUS-EXPIRED "EXPIRED")
(define-constant PERMIT-STATUS-REVOKED "REVOKED")
(define-constant PERMIT-STATUS-PENDING "PENDING")

(define-data-var contract-owner principal tx-sender)
(define-data-var total-permits uint u0)

(define-map permits
  {worker-id: (string-ascii 50)}
  {
    worker-name: (string-ascii 100),
    nationality: (string-ascii 50),
    permit-type: (string-ascii 30),
    status: (string-ascii 20),
    issued-block: uint,
    expiry-block: uint,
    employer: principal,
    created-at: uint
  }
)

(define-map worker-permits
  {employer: principal, worker-id: (string-ascii 50)}
  {active: bool}
)

(define-read-only (get-permit (worker-id (string-ascii 50)))
  (map-get? permits {worker-id: worker-id})
)

(define-read-only (is-permit-valid (worker-id (string-ascii 50)))
  (let ((permit (map-get? permits {worker-id: worker-id})))
    (if (is-none permit)
      false
      (let ((permit-data (unwrap-panic permit)))
        (and
          (is-eq (get status permit-data) PERMIT-STATUS-ACTIVE)
          (< burn-block-height (get expiry-block permit-data))
        )
      )
    )
  )
)

(define-read-only (get-total-permits)
  (var-get total-permits)
)

(define-public (register-worker
  (worker-id (string-ascii 50))
  (worker-name (string-ascii 100))
  (nationality (string-ascii 50))
  (permit-type (string-ascii 30))
  (duration-blocks uint)
)
  (let ((existing (map-get? permits {worker-id: worker-id})))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set permits
          {worker-id: worker-id}
          {
            worker-name: worker-name,
            nationality: nationality,
            permit-type: permit-type,
            status: PERMIT-STATUS-PENDING,
            issued-block: burn-block-height,
            expiry-block: (+ burn-block-height duration-blocks),
            employer: tx-sender,
            created-at: burn-block-height
          }
        )
        (map-set worker-permits
          {employer: tx-sender, worker-id: worker-id}
          {active: false}
        )
        (var-set total-permits (+ (var-get total-permits) u1))
        (ok worker-id)
      )
    )
  )
)

(define-public (approve-permit (worker-id (string-ascii 50)))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((permit (map-get? permits {worker-id: worker-id})))
      (if (is-none permit)
        (err ERR-NOT-FOUND)
        (begin
          (map-set permits
            {worker-id: worker-id}
            (merge (unwrap-panic permit) {status: PERMIT-STATUS-ACTIVE})
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (revoke-permit (worker-id (string-ascii 50)))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((permit (map-get? permits {worker-id: worker-id})))
      (if (is-none permit)
        (err ERR-NOT-FOUND)
        (begin
          (map-set permits
            {worker-id: worker-id}
            (merge (unwrap-panic permit) {status: PERMIT-STATUS-REVOKED})
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (renew-permit (worker-id (string-ascii 50)) (additional-blocks uint))
  (let ((permit (map-get? permits {worker-id: worker-id})))
    (if (is-none permit)
      (err ERR-NOT-FOUND)
      (let ((permit-data (unwrap-panic permit)))
        (if (not (is-eq tx-sender (get employer permit-data)))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set permits
              {worker-id: worker-id}
              (merge permit-data {expiry-block: (+ (get expiry-block permit-data) additional-blocks)})
            )
            (ok true)
          )
        )
      )
    )
  )
)
