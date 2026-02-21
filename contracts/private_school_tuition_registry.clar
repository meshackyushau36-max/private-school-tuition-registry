;; title: private_school_tuition_registry
;; version: 1.0.0
;; summary: Smart contract for Private School Tuition Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-INVALID-AMOUNT u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-map schools { school-id: uint } { name: (string-ascii 100), principal: principal, tuition-amount: uint, created-at: uint })
(define-map students { student-id: uint } { name: (string-ascii 100), school-id: uint, guardian: principal, tuition-paid: uint, created-at: uint })
(define-map tuition-records { record-id: uint } { student-id: uint, school-id: uint, amount-paid: uint, payment-date: uint, payer: principal })

(define-data-var next-school-id uint u1)
(define-data-var next-student-id uint u1)
(define-data-var next-record-id uint u1)

(define-public (register-school (name (string-ascii 100)))
  (let ((school-id (var-get next-school-id)))
    (map-set schools { school-id: school-id } { name: name, principal: tx-sender, tuition-amount: u0, created-at: burn-block-height })
    (var-set next-school-id (+ school-id u1))
    (ok school-id)
  )
)

(define-public (set-tuition-amount (school-id uint) (amount uint))
  (let ((school (map-get? schools { school-id: school-id })))
    (match school
      school-data
        (if (is-eq tx-sender (get principal school-data))
          (begin
            (map-set schools { school-id: school-id } (merge school-data { tuition-amount: amount }))
            (ok true)
          )
          (err ERR-UNAUTHORIZED)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (enroll-student (student-name (string-ascii 100)) (school-id uint) (guardian principal))
  (let ((school (map-get? schools { school-id: school-id })))
    (match school
      school-data
        (let ((student-id (var-get next-student-id)))
          (map-set students { student-id: student-id } { name: student-name, school-id: school-id, guardian: guardian, tuition-paid: u0, created-at: burn-block-height })
          (var-set next-student-id (+ student-id u1))
          (ok student-id)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (record-tuition-payment (student-id uint) (amount uint))
  (let ((student (map-get? students { student-id: student-id })))
    (match student
      student-data
        (if (> amount u0)
          (let ((record-id (var-get next-record-id)))
            (map-set tuition-records { record-id: record-id } { student-id: student-id, school-id: (get school-id student-data), amount-paid: amount, payment-date: burn-block-height, payer: tx-sender })
            (map-set students { student-id: student-id } (merge student-data { tuition-paid: (+ (get tuition-paid student-data) amount) }))
            (var-set next-record-id (+ record-id u1))
            (ok record-id)
          )
          (err ERR-INVALID-AMOUNT)
        )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-school-info (school-id uint))
  (map-get? schools { school-id: school-id })
)

(define-read-only (get-student-info (student-id uint))
  (map-get? students { student-id: student-id })
)

(define-read-only (get-student-balance (student-id uint))
  (let ((student (map-get? students { student-id: student-id })))
    (match student
      student-data
        (let ((school (map-get? schools { school-id: (get school-id student-data) })))
          (match school
            school-info
              (ok (- (get tuition-amount school-info) (get tuition-paid student-data)))
            (err ERR-NOT-FOUND)
          )
        )
      (err ERR-NOT-FOUND)
    )
  )
)
