;; title: charter_school_lottery_registry
;; version: 1.0.0
;; summary: Smart contract for Charter School Lottery Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-DUPLICATE-ENTRY u409)
(define-constant ERR-LOTTERY-CLOSED u423)

(define-constant CONTRACT-OWNER tx-sender)

(define-map students
  { student-id: uint }
  { name: (string-ascii 100), grade: uint, registered-at: uint, status: (string-ascii 20) }
)

(define-map lotteries
  { lottery-id: uint }
  { school-name: (string-ascii 100), capacity: uint, total-entries: uint, created-at: uint, is-active: bool }
)

(define-map lottery-entries
  { lottery-id: uint, student-id: uint }
  { entry-number: uint, enrolled-at: uint }
)

(define-data-var next-student-id uint u1)
(define-data-var next-lottery-id uint u1)
(define-data-var total-registrations uint u0)

(define-public (register-student (name (string-ascii 100)) (grade uint))
  (let ((student-id (var-get next-student-id)))
    (if (> grade u12)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set students
          { student-id: student-id }
          { name: name, grade: grade, registered-at: burn-block-height, status: "active" }
        )
        (var-set next-student-id (+ student-id u1))
        (var-set total-registrations (+ (var-get total-registrations) u1))
        (ok student-id)
      )
    )
  )
)

(define-public (create-lottery (school-name (string-ascii 100)) (capacity uint))
  (let ((lottery-id (var-get next-lottery-id)))
    (if (< capacity u1)
      (err ERR-INVALID-INPUT)
      (begin
        (map-set lotteries
          { lottery-id: lottery-id }
          { school-name: school-name, capacity: capacity, total-entries: u0, created-at: burn-block-height, is-active: true }
        )
        (var-set next-lottery-id (+ lottery-id u1))
        (ok lottery-id)
      )
    )
  )
)

(define-public (enter-lottery (lottery-id uint) (student-id uint))
  (let ((lottery (map-get? lotteries { lottery-id: lottery-id }))
        (student (map-get? students { student-id: student-id })))
    (if (is-none lottery)
      (err ERR-NOT-FOUND)
      (if (is-none student)
        (err ERR-NOT-FOUND)
        (if (not (get is-active (unwrap-panic lottery)))
          (err ERR-LOTTERY-CLOSED)
          (if (is-some (map-get? lottery-entries { lottery-id: lottery-id, student-id: student-id }))
            (err ERR-DUPLICATE-ENTRY)
            (begin
              (map-set lottery-entries
                { lottery-id: lottery-id, student-id: student-id }
                { entry-number: (+ (get total-entries (unwrap-panic lottery)) u1), enrolled-at: burn-block-height }
              )
              (map-set lotteries
                { lottery-id: lottery-id }
                (merge (unwrap-panic lottery) { total-entries: (+ (get total-entries (unwrap-panic lottery)) u1) })
              )
              (ok true)
            )
          )
        )
      )
    )
  )
)

(define-public (close-lottery (lottery-id uint))
  (let ((lottery (map-get? lotteries { lottery-id: lottery-id })))
    (if (is-none lottery)
      (err ERR-NOT-FOUND)
      (begin
        (map-set lotteries
          { lottery-id: lottery-id }
          (merge (unwrap-panic lottery) { is-active: false })
        )
        (ok true)
      )
    )
  )
)

(define-read-only (get-student-info (student-id uint))
  (map-get? students { student-id: student-id })
)

(define-read-only (get-lottery-info (lottery-id uint))
  (map-get? lotteries { lottery-id: lottery-id })
)

(define-read-only (get-entry-status (lottery-id uint) (student-id uint))
  (map-get? lottery-entries { lottery-id: lottery-id, student-id: student-id })
)
