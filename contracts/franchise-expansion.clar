
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-input (err u101))
(define-constant err-franchise-not-found (err u102))
(define-constant err-candidate-not-found (err u103))
(define-constant err-insufficient-funds (err u104))

(define-map franchises
  { id: uint }
  { name: (string-ascii 64), concept: (string-ascii 256), required-capital: uint, locations: uint, status: (string-ascii 16) }
)

(define-map franchise-candidates
  { candidate-id: uint }
  { franchise-id: uint, operator: principal, investment-amount: uint, experience-level: uint, approved: bool }
)

(define-data-var franchise-counter uint u0)
(define-data-var candidate-counter uint u0)
(define-data-var total-franchises uint u0)

(define-public (create-franchise (name (string-ascii 64)) (concept (string-ascii 256)) (capital-required uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> capital-required u0) err-invalid-input)
    (let ((franchise-id (var-get franchise-counter)))
      (map-set franchises
        { id: franchise-id }
        { name: name, concept: concept, required-capital: capital-required, locations: u0, status: "available" }
      )
      (var-set franchise-counter (+ franchise-id u1))
      (var-set total-franchises (+ (var-get total-franchises) u1))
      (ok franchise-id)
    )
  )
)

(define-public (update-franchise-status (franchise-id uint) (new-status (string-ascii 16)))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? franchises { id: franchise-id })
      franchise (begin
        (map-set franchises
          { id: franchise-id }
          { name: (get name franchise), concept: (get concept franchise), required-capital: (get required-capital franchise), locations: (get locations franchise), status: new-status }
        )
        (ok true)
      )
      err-franchise-not-found
    )
  )
)

(define-public (submit-franchise-application (franchise-id uint) (investment-amount uint) (experience-level uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> investment-amount u0) err-invalid-input)
    (asserts! (<= experience-level u5) err-invalid-input)
    (match (map-get? franchises { id: franchise-id })
      franchise (begin
        (asserts! (>= investment-amount (get required-capital franchise)) err-insufficient-funds)
        (let ((candidate-id (var-get candidate-counter)))
          (map-set franchise-candidates
            { candidate-id: candidate-id }
            { franchise-id: franchise-id, operator: tx-sender, investment-amount: investment-amount, experience-level: experience-level, approved: false }
          )
          (var-set candidate-counter (+ candidate-id u1))
          (ok candidate-id)
        )
      )
      err-franchise-not-found
    )
  )
)

(define-public (approve-candidate (candidate-id uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (match (map-get? franchise-candidates { candidate-id: candidate-id })
      candidate (begin
        (map-set franchise-candidates
          { candidate-id: candidate-id }
          { franchise-id: (get franchise-id candidate), operator: (get operator candidate), investment-amount: (get investment-amount candidate), experience-level: (get experience-level candidate), approved: true }
        )
        (ok true)
      )
      err-candidate-not-found
    )
  )
)

(define-read-only (get-franchise (franchise-id uint))
  (match (map-get? franchises { id: franchise-id })
    franchise (ok franchise)
    (err err-franchise-not-found)
  )
)

(define-read-only (get-candidate (candidate-id uint))
  (match (map-get? franchise-candidates { candidate-id: candidate-id })
    candidate (ok candidate)
    (err err-candidate-not-found)
  )
)

(define-read-only (get-franchise-summary)
  (ok {
    total-franchises: (var-get total-franchises),
    total-candidates: (var-get candidate-counter)
  })
)

