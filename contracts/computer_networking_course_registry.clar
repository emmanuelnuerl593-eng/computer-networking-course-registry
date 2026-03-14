;; title: computer_networking_course_registry
;; version: 1.0.0
;; summary: Smart contract for Computer Networking Course Registry

(define-constant contract-owner tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-COURSE-FULL u409)
(define-constant ERR-ALREADY-ENROLLED u422)

(define-data-var course-counter uint u0)
(define-data-var enrollment-counter uint u0)

(define-map courses
  { course-id: uint }
  {
    title: (string-ascii 100),
    instructor: principal,
    max-capacity: uint,
    current-enrollment: uint,
    created-at: uint,
    cost-in-ustx: uint
  }
)

(define-map enrollments
  { enrollment-id: uint }
  {
    student: principal,
    course-id: uint,
    enrolled-at: uint,
    completed: bool
  }
)

(define-map student-courses
  { student: principal, course-id: uint }
  { enrolled: bool }
)

(define-public (create-course (title (string-ascii 100)) (capacity uint) (cost uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) (err ERR-UNAUTHORIZED))
    (asserts! (> capacity u0) (err ERR-INVALID-INPUT))
    (let
      (
        (new-id (+ (var-get course-counter) u1))
      )
      (map-set courses
        { course-id: new-id }
        {
          title: title,
          instructor: tx-sender,
          max-capacity: capacity,
          current-enrollment: u0,
          created-at: burn-block-height,
          cost-in-ustx: cost
        }
      )
      (var-set course-counter new-id)
      (ok new-id)
    )
  )
)

(define-public (enroll-in-course (course-id uint))
  (begin
    (let
      (
        (course (map-get? courses { course-id: course-id }))
      )
      (match course
        course-data
        (begin
          (asserts! (< (get current-enrollment course-data) (get max-capacity course-data)) (err ERR-COURSE-FULL))
          (asserts! (is-none (map-get? student-courses { student: tx-sender, course-id: course-id })) (err ERR-ALREADY-ENROLLED))
          (let
            (
              (new-enrollment-id (+ (var-get enrollment-counter) u1))
              (new-enrollment-count (+ (get current-enrollment course-data) u1))
            )
            (map-set enrollments
              { enrollment-id: new-enrollment-id }
              {
                student: tx-sender,
                course-id: course-id,
                enrolled-at: burn-block-height,
                completed: false
              }
            )
            (map-set student-courses
              { student: tx-sender, course-id: course-id }
              { enrolled: true }
            )
            (map-set courses
              { course-id: course-id }
              (merge course-data { current-enrollment: new-enrollment-count })
            )
            (var-set enrollment-counter new-enrollment-id)
            (ok new-enrollment-id)
          )
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-public (complete-enrollment (enrollment-id uint))
  (begin
    (let
      (
        (enrollment (map-get? enrollments { enrollment-id: enrollment-id }))
      )
      (match enrollment
        enrollment-data
        (begin
          (asserts! (is-eq tx-sender (get student enrollment-data)) (err ERR-UNAUTHORIZED))
          (map-set enrollments
            { enrollment-id: enrollment-id }
            (merge enrollment-data { completed: true })
          )
          (ok true)
        )
        (err ERR-NOT-FOUND)
      )
    )
  )
)

(define-read-only (get-course (course-id uint))
  (map-get? courses { course-id: course-id })
)

(define-read-only (get-enrollment (enrollment-id uint))
  (map-get? enrollments { enrollment-id: enrollment-id })
)

(define-read-only (is-student-enrolled (student principal) (course-id uint))
  (is-some (map-get? student-courses { student: student, course-id: course-id }))
)
