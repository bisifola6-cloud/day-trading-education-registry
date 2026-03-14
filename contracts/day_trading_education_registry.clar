;; title: day_trading_education_registry
;; version: 1.0.0
;; summary: Smart contract for Day Trading Education Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INSUFFICIENT-BALANCE u402)

(define-data-var contract-owner principal tx-sender)
(define-data-var total-instructors uint u0)
(define-data-var total-courses uint u0)

(define-map instructors
  {instructor-id: uint}
  {address: principal, name: (string-ascii 100), bio: (string-ascii 500), rating: uint, created-at: uint}
)

(define-map courses
  {course-id: uint}
  {instructor-id: uint, title: (string-ascii 150), description: (string-ascii 500), price: uint, students-enrolled: uint, created-at: uint}
)

(define-map enrollments
  {student: principal, course-id: uint}
  {enrolled-at: uint, progress: uint, completed: bool}
)

(define-map instructor-earnings
  {instructor-id: uint}
  {total-earned: uint, withdrawn: uint}
)

(define-read-only (get-instructor (instructor-id uint))
  (ok (map-get? instructors {instructor-id: instructor-id}))
)

(define-read-only (get-course (course-id uint))
  (ok (map-get? courses {course-id: course-id}))
)

(define-read-only (get-enrollment (student principal) (course-id uint))
  (ok (map-get? enrollments {student: student, course-id: course-id}))
)

(define-public (register-instructor (name (string-ascii 100)) (bio (string-ascii 500)))
  (let
    (
      (new-id (+ (var-get total-instructors) u1))
    )
    (map-set instructors
      {instructor-id: new-id}
      {address: tx-sender, name: name, bio: bio, rating: u0, created-at: burn-block-height}
    )
    (var-set total-instructors new-id)
    (ok new-id)
  )
)

(define-public (create-course (instructor-id uint) (title (string-ascii 150)) (description (string-ascii 500)) (price uint))
  (let
    (
      (instructor (map-get? instructors {instructor-id: instructor-id}))
      (new-course-id (+ (var-get total-courses) u1))
    )
    (match instructor
      instructor-data
      (if (is-eq (get address instructor-data) tx-sender)
        (begin
          (map-set courses
            {course-id: new-course-id}
            {instructor-id: instructor-id, title: title, description: description, price: price, students-enrolled: u0, created-at: burn-block-height}
          )
          (var-set total-courses new-course-id)
          (ok new-course-id)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (enroll-in-course (course-id uint))
  (let
    (
      (course (map-get? courses {course-id: course-id}))
    )
    (match course
      course-data
      (begin
        (map-set enrollments
          {student: tx-sender, course-id: course-id}
          {enrolled-at: burn-block-height, progress: u0, completed: false}
        )
        (map-set courses
          {course-id: course-id}
          (merge course-data {students-enrolled: (+ (get students-enrolled course-data) u1)})
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-student-progress (course-id uint) (progress uint))
  (let
    (
      (enrollment (map-get? enrollments {student: tx-sender, course-id: course-id}))
    )
    (match enrollment
      enrollment-data
      (if (and (>= progress u0) (<= progress u100))
        (begin
          (map-set enrollments
            {student: tx-sender, course-id: course-id}
            (merge enrollment-data {progress: progress, completed: (is-eq progress u100)})
          )
          (ok true)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-instructor (instructor-id uint) (rating uint))
  (let
    (
      (instructor (map-get? instructors {instructor-id: instructor-id}))
    )
    (match instructor
      instructor-data
      (if (and (>= rating u1) (<= rating u5))
        (begin
          (map-set instructors
            {instructor-id: instructor-id}
            (merge instructor-data {rating: rating})
          )
          (ok true)
        )
        (err ERR-INVALID-INPUT)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
