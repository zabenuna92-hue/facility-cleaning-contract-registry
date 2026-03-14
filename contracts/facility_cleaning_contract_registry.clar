;; title: facility_cleaning_contract_registry
;; version: 1.0.0
;; summary: Smart contract for Facility Cleaning Contract Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-CONTRACT-EXISTS u409)
(define-constant CONTRACT-ADMIN tx-sender)

(define-map cleaning-contracts
  { contract-id: uint }
  {
    facility-name: (string-ascii 100),
    contractor: principal,
    status: (string-ascii 20),
    monthly-fee: uint,
    created-at: uint,
    next-service-date: uint,
    approval-count: uint
  }
)

(define-map contractor-approvals
  { contract-id: uint, approver: principal }
  { approved: bool, approved-at: uint }
)

(define-data-var next-contract-id uint u1)
(define-data-var total-active-contracts uint u0)

(define-public (register-cleaning-contract
  (facility-name (string-ascii 100))
  (contractor principal)
  (monthly-fee uint)
  (next-service-date uint)
)
  (let ((contract-id (var-get next-contract-id)))
    (if (> monthly-fee u0)
      (begin
        (map-set cleaning-contracts
          { contract-id: contract-id }
          {
            facility-name: facility-name,
            contractor: contractor,
            status: "pending",
            monthly-fee: monthly-fee,
            created-at: burn-block-height,
            next-service-date: next-service-date,
            approval-count: u0
          }
        )
        (var-set next-contract-id (+ contract-id u1))
        (var-set total-active-contracts (+ (var-get total-active-contracts) u1))
        (ok contract-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (approve-contract (contract-id uint))
  (let ((contract (map-get? cleaning-contracts { contract-id: contract-id })))
    (if (is-some contract)
      (let ((updated-approvals (+ (get approval-count (unwrap! contract (err ERR-NOT-FOUND))) u1)))
        (map-set contractor-approvals
          { contract-id: contract-id, approver: tx-sender }
          { approved: true, approved-at: burn-block-height }
        )
        (map-set cleaning-contracts
          { contract-id: contract-id }
          (merge (unwrap! contract (err ERR-NOT-FOUND)) { approval-count: updated-approvals, status: "active" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-service-date (contract-id uint) (new-date uint))
  (let ((contract (map-get? cleaning-contracts { contract-id: contract-id })))
    (if (is-some contract)
      (if (is-eq (get contractor (unwrap! contract (err ERR-NOT-FOUND))) tx-sender)
        (begin
          (map-set cleaning-contracts
            { contract-id: contract-id }
            (merge (unwrap! contract (err ERR-NOT-FOUND)) { next-service-date: new-date })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (mark-contract-completed (contract-id uint))
  (let ((contract (map-get? cleaning-contracts { contract-id: contract-id })))
    (if (is-some contract)
      (begin
        (map-set cleaning-contracts
          { contract-id: contract-id }
          (merge (unwrap! contract (err ERR-NOT-FOUND)) { status: "completed" })
        )
        (var-set total-active-contracts (- (var-get total-active-contracts) u1))
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-contract (contract-id uint))
  (map-get? cleaning-contracts { contract-id: contract-id })
)

(define-read-only (get-total-active-contracts)
  (var-get total-active-contracts)
)

(define-read-only (is-contract-approved (contract-id uint) (approver principal))
  (map-get? contractor-approvals { contract-id: contract-id, approver: approver })
)
