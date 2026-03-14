;; title: adult_education_center_registry
;; version: 1.0.0
;; summary: Smart contract for Adult Education Center Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-NOT-ACCREDITED u403)

(define-data-var center-count uint u0)
(define-data-var contract-owner principal tx-sender)

(define-map centers
  { center-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 100),
    owner: principal,
    accredited: bool,
    programs-offered: uint,
    registration-date: uint,
    contact-email: (string-ascii 100)
  }
)

(define-map center-programs
  { center-id: uint, program-id: uint }
  {
    program-name: (string-ascii 80),
    duration-weeks: uint,
    max-students: uint,
    enrollment-count: uint
  }
)

(define-map center-ratings
  { center-id: uint }
  {
    total-ratings: uint,
    average-score: uint
  }
)

(define-public (register-center (name (string-ascii 100)) (location (string-ascii 100)) (email (string-ascii 100)))
  (let
    ((center-id (+ (var-get center-count) u1)))
    (if (> (len name) u0)
      (begin
        (map-set centers
          { center-id: center-id }
          {
            name: name,
            location: location,
            owner: tx-sender,
            accredited: false,
            programs-offered: u0,
            registration-date: burn-block-height,
            contact-email: email
          }
        )
        (var-set center-count center-id)
        (ok center-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (add-program (center-id uint) (program-name (string-ascii 80)) (duration uint) (max-students uint))
  (let
    ((center (map-get? centers { center-id: center-id })))
    (if (is-some center)
      (if (is-eq tx-sender (get owner (unwrap! center (err ERR-NOT-FOUND))))
        (let
          ((program-id (+ (get programs-offered (unwrap! center (err ERR-NOT-FOUND))) u1)))
          (map-set center-programs
            { center-id: center-id, program-id: program-id }
            {
              program-name: program-name,
              duration-weeks: duration,
              max-students: max-students,
              enrollment-count: u0
            }
          )
          (ok program-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (accredit-center (center-id uint))
  (let
    ((center (map-get? centers { center-id: center-id })))
    (if (is-eq tx-sender (var-get contract-owner))
      (if (is-some center)
        (begin
          (map-set centers
            { center-id: center-id }
            (merge (unwrap! center (err ERR-NOT-FOUND)) { accredited: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
      (err ERR-UNAUTHORIZED)
    )
  )
)

(define-public (enroll-student (center-id uint) (program-id uint))
  (let
    ((program (map-get? center-programs { center-id: center-id, program-id: program-id })))
    (if (is-some program)
      (let
        ((current-program (unwrap! program (err ERR-NOT-FOUND)))
         (current-enrollment (get enrollment-count current-program))
         (max-capacity (get max-students current-program)))
        (if (< current-enrollment max-capacity)
          (begin
            (map-set center-programs
              { center-id: center-id, program-id: program-id }
              (merge current-program { enrollment-count: (+ current-enrollment u1) })
            )
            (ok true)
          )
          (err ERR-INVALID-INPUT)
        )
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (submit-rating (center-id uint) (score uint))
  (let
    ((rating (map-get? center-ratings { center-id: center-id })))
    (if (and (>= score u1) (<= score u5))
      (if (is-some rating)
        (let
          ((current-rating (unwrap! rating (err ERR-NOT-FOUND)))
           (total (get total-ratings current-rating))
           (current-avg (get average-score current-rating)))
          (map-set center-ratings
            { center-id: center-id }
            {
              total-ratings: (+ total u1),
              average-score: (/ (+ (* current-avg total) score) (+ total u1))
            }
          )
          (ok true)
        )
        (begin
          (map-set center-ratings
            { center-id: center-id }
            { total-ratings: u1, average-score: score }
          )
          (ok true)
        )
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-read-only (get-center-info (center-id uint))
  (map-get? centers { center-id: center-id })
)

(define-read-only (get-program-info (center-id uint) (program-id uint))
  (map-get? center-programs { center-id: center-id, program-id: program-id })
)

(define-read-only (get-center-rating (center-id uint))
  (map-get? center-ratings { center-id: center-id })
)
