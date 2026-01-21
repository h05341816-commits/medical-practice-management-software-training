
;; title: training-platform
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-ALREADY-CERTIFIED u409)

;; data vars
;;

(define-data-var next-course-id uint u0)
(define-data-var next-user-id uint u0)
(define-data-var next-certification-id uint u0)
(define-data-var total-trained uint u0)

;; data maps
;;

(define-map courses
  { id: uint }
  { course-name: (string-ascii 256), module-count: uint, estimated-hours: uint, difficulty-level: uint }
)

(define-map users
  { id: uint }
  { user-name: (string-ascii 256), role: (string-ascii 128), courses-completed: uint, certification-status: bool }
)

(define-map certifications
  { id: uint }
  { user-id: uint, course-id: uint, completion-date: uint, assessment-score: uint }
)

;; public functions
;;

(define-public (create-course (name (string-ascii 256)) (modules uint) (hours uint) (difficulty uint))
  (let ((new-id (var-get next-course-id)))
    (begin
      (map-set courses { id: new-id }
        { course-name: name, module-count: modules, estimated-hours: hours, difficulty-level: difficulty }
      )
      (var-set next-course-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (register-user (name (string-ascii 256)) (role (string-ascii 128)))
  (let ((new-id (var-get next-user-id)))
    (begin
      (map-set users { id: new-id }
        { user-name: name, role: role, courses-completed: u0, certification-status: false }
      )
      (var-set next-user-id (+ new-id u1))
      (ok new-id)
    )
  )
)

(define-public (issue-certification (user-id uint) (course-id uint) (score uint))
  (match (map-get? users { id: user-id })
    user
      (begin
        (let ((cert-id (var-get next-certification-id)))
          (begin
            (map-set certifications { id: cert-id }
              { user-id: user-id, course-id: course-id, completion-date: burn-block-height, assessment-score: score }
            )
            (var-set next-certification-id (+ cert-id u1))
            (map-set users { id: user-id }
              (merge user { courses-completed: (+ (get courses-completed user) u1), certification-status: true })
            )
            (var-set total-trained (+ (var-get total-trained) u1))
            (ok cert-id)
          )
        )
      )
    (err ERR-NOT-FOUND)
  )
)

;; read only functions
;;

(define-read-only (get-course (id uint))
  (map-get? courses { id: id })
)

(define-read-only (get-user (id uint))
  (map-get? users { id: id })
)

(define-read-only (get-certification (id uint))
  (map-get? certifications { id: id })
)

(define-read-only (get-user-certification-status (user-id uint))
  (match (map-get? users { id: user-id })
    user (ok (get certification-status user))
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-total-trained)
  (ok (var-get total-trained))
)

;; private functions
;;

