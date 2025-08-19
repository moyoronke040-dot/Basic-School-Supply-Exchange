;; Basic School Supply Exchange Contract
;; Enables families to list, browse, and exchange school supplies

;; Error constants
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)

;; Supply conditions
(define-constant CONDITION-NEW u1)
(define-constant CONDITION-GOOD u2)
(define-constant CONDITION-FAIR u3)

;; Grade levels
(define-constant GRADE-K u0)
(define-constant GRADE-1-5 u1)
(define-constant GRADE-6-8 u2)
(define-constant GRADE-9-12 u3)

;; Data structures
(define-map supplies
  { supply-id: uint }
  {
    owner: principal,
    item-name: (string-ascii 100),
    description: (string-ascii 500),
    grade-level: uint,
    condition: uint,
    available: bool,
    listed-at: uint
  }
)

(define-data-var next-supply-id uint u1)

;; List a new supply item
(define-public (list-supply (item-name (string-ascii 100))
                           (description (string-ascii 500))
                           (grade-level uint)
                           (condition uint))
  (let ((supply-id (var-get next-supply-id)))
    (asserts! (and (>= grade-level u0) (<= grade-level u3)) (err ERR-INVALID-INPUT))
    (asserts! (and (>= condition u1) (<= condition u3)) (err ERR-INVALID-INPUT))
    (asserts! (> (len item-name) u0) (err ERR-INVALID-INPUT))

    (map-set supplies
      { supply-id: supply-id }
      {
        owner: tx-sender,
        item-name: item-name,
        description: description,
        grade-level: grade-level,
        condition: condition,
        available: true,
        listed-at: stacks-block-height
      }
    )

    (var-set next-supply-id (+ supply-id u1))
    (ok supply-id)
  )
)

;; Update supply availability
(define-public (update-availability (supply-id uint) (available bool))
  (match (map-get? supplies { supply-id: supply-id })
    supply-data
    (if (is-eq (get owner supply-data) tx-sender)
      (begin
        (map-set supplies
          { supply-id: supply-id }
          (merge supply-data { available: available })
        )
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

;; Mark supply as exchanged (unavailable)
(define-public (mark-exchanged (supply-id uint))
  (update-availability supply-id false)
)

;; Read functions
(define-read-only (get-supply (supply-id uint))
  (map-get? supplies { supply-id: supply-id })
)

(define-read-only (get-supply-info (supply-id uint))
  (let ((supply-data (map-get? supplies { supply-id: supply-id })))
    (if (is-some supply-data)
      (some {
        supply-id: supply-id,
        owner: (get owner (unwrap-panic supply-data)),
        item-name: (get item-name (unwrap-panic supply-data)),
        description: (get description (unwrap-panic supply-data)),
        grade-level: (get grade-level (unwrap-panic supply-data)),
        condition: (get condition (unwrap-panic supply-data)),
        available: (get available (unwrap-panic supply-data)),
        listed-at: (get listed-at (unwrap-panic supply-data))
      })
      none
    )
  )
)

(define-read-only (is-supply-available (supply-id uint))
  (match (map-get? supplies { supply-id: supply-id })
    supply-data (get available supply-data)
    false
  )
)

(define-read-only (get-supply-owner (supply-id uint))
  (match (map-get? supplies { supply-id: supply-id })
    supply-data (some (get owner supply-data))
    none
  )
)

(define-read-only (get-total-supplies)
  (- (var-get next-supply-id) u1)
)
