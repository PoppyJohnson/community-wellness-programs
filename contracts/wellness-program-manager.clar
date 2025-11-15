;; Wellness Program Manager Contract
;; Manages wellness instructor verification, program scheduling, and participant tracking

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-program-full (err u105))

;; Program types
(define-constant type-fitness u1)
(define-constant type-meditation u2)
(define-constant type-nutrition u3)
(define-constant type-mental-health u4)

;; Data Variables
(define-data-var instructor-counter uint u0)
(define-data-var program-counter uint u0)
(define-data-var participant-counter uint u0)
(define-data-var resource-counter uint u0)

;; Data Maps

;; Instructor profiles
(define-map instructors
  { instructor-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    credentials: (string-ascii 200),
    specialization: uint,
    registered-at: uint,
    is-verified: bool,
    is-active: bool,
    programs-taught: uint,
    rating: uint
  }
)

;; Wellness programs
(define-map programs
  { program-id: uint }
  {
    title: (string-ascii 100),
    program-type: uint,
    instructor-id: uint,
    schedule: (string-ascii 100),
    max-participants: uint,
    current-participants: uint,
    created-at: uint,
    is-active: bool
  }
)

;; Participant registrations
(define-map participants
  { participant-id: uint }
  {
    user: principal,
    program-id: uint,
    registered-at: uint,
    attendance-count: uint,
    progress-score: uint,
    is-active: bool
  }
)

;; Wellness resources
(define-map resources
  { resource-id: uint }
  {
    title: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 200),
    contributed-by: principal,
    access-count: uint,
    created-at: uint
  }
)

;; Health assessments
(define-map assessments
  { assessment-id: uint }
  {
    user: principal,
    wellness-score: uint,
    assessment-date: uint,
    notes: (string-ascii 200)
  }
)

;; Principal to instructor mapping
(define-map principal-to-instructor
  { owner: principal }
  { instructor-id: uint }
)

;; Read-only functions

(define-read-only (get-instructor (instructor-id uint))
  (map-get? instructors { instructor-id: instructor-id })
)

(define-read-only (get-program (program-id uint))
  (map-get? programs { program-id: program-id })
)

(define-read-only (get-participant (participant-id uint))
  (map-get? participants { participant-id: participant-id })
)

(define-read-only (get-resource (resource-id uint))
  (map-get? resources { resource-id: resource-id })
)

(define-read-only (is-program-available (program-id uint))
  (match (map-get? programs { program-id: program-id })
    program (ok (< (get current-participants program) (get max-participants program)))
    (ok false)
  )
)

;; Public functions

;; Register as instructor
(define-public (register-instructor (name (string-ascii 100)) (credentials (string-ascii 200)) (specialization uint))
  (let
    (
      (new-instructor-id (+ (var-get instructor-counter) u1))
    )
    (asserts! (is-none (map-get? principal-to-instructor { owner: tx-sender })) err-already-exists)
    
    (map-set instructors
      { instructor-id: new-instructor-id }
      {
        owner: tx-sender,
        name: name,
        credentials: credentials,
        specialization: specialization,
        registered-at: stacks-block-height,
        is-verified: false,
        is-active: true,
        programs-taught: u0,
        rating: u0
      }
    )
    
    (map-set principal-to-instructor
      { owner: tx-sender }
      { instructor-id: new-instructor-id }
    )
    
    (var-set instructor-counter new-instructor-id)
    (ok new-instructor-id)
  )
)

;; Create wellness program
(define-public (create-program (title (string-ascii 100)) (program-type uint) 
                               (schedule (string-ascii 100)) (max-participants uint))
  (let
    (
      (instructor-mapping (unwrap! (map-get? principal-to-instructor { owner: tx-sender }) err-unauthorized))
      (instructor (unwrap! (map-get? instructors { instructor-id: (get instructor-id instructor-mapping) }) err-not-found))
      (new-program-id (+ (var-get program-counter) u1))
    )
    (asserts! (get is-verified instructor) err-unauthorized)
    
    (map-set programs
      { program-id: new-program-id }
      {
        title: title,
        program-type: program-type,
        instructor-id: (get instructor-id instructor-mapping),
        schedule: schedule,
        max-participants: max-participants,
        current-participants: u0,
        created-at: stacks-block-height,
        is-active: true
      }
    )
    
    (map-set instructors
      { instructor-id: (get instructor-id instructor-mapping) }
      (merge instructor { programs-taught: (+ (get programs-taught instructor) u1) })
    )
    
    (var-set program-counter new-program-id)
    (ok new-program-id)
  )
)

;; Register for program
(define-public (register-for-program (program-id uint))
  (let
    (
      (program (unwrap! (map-get? programs { program-id: program-id }) err-not-found))
      (new-participant-id (+ (var-get participant-counter) u1))
    )
    (asserts! (< (get current-participants program) (get max-participants program)) err-program-full)
    
    (map-set participants
      { participant-id: new-participant-id }
      {
        user: tx-sender,
        program-id: program-id,
        registered-at: stacks-block-height,
        attendance-count: u0,
        progress-score: u0,
        is-active: true
      }
    )
    
    (map-set programs
      { program-id: program-id }
      (merge program { current-participants: (+ (get current-participants program) u1) })
    )
    
    (var-set participant-counter new-participant-id)
    (ok new-participant-id)
  )
)

;; Record attendance
(define-public (record-attendance (participant-id uint))
  (let
    (
      (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-not-found))
      (program (unwrap! (map-get? programs { program-id: (get program-id participant) }) err-not-found))
      (instructor-mapping (unwrap! (map-get? principal-to-instructor { owner: tx-sender }) err-unauthorized))
    )
    (asserts! (is-eq (get instructor-id program) (get instructor-id instructor-mapping)) err-unauthorized)
    
    (map-set participants
      { participant-id: participant-id }
      (merge participant { attendance-count: (+ (get attendance-count participant) u1) })
    )
    
    (ok true)
  )
)

;; Update progress
(define-public (update-progress (participant-id uint) (progress-score uint))
  (let
    (
      (participant (unwrap! (map-get? participants { participant-id: participant-id }) err-not-found))
      (program (unwrap! (map-get? programs { program-id: (get program-id participant) }) err-not-found))
      (instructor-mapping (unwrap! (map-get? principal-to-instructor { owner: tx-sender }) err-unauthorized))
    )
    (asserts! (is-eq (get instructor-id program) (get instructor-id instructor-mapping)) err-unauthorized)
    
    (map-set participants
      { participant-id: participant-id }
      (merge participant { progress-score: progress-score })
    )
    
    (ok true)
  )
)

;; Add wellness resource
(define-public (add-resource (title (string-ascii 100)) (category (string-ascii 50)) (description (string-ascii 200)))
  (let
    (
      (new-resource-id (+ (var-get resource-counter) u1))
    )
    (map-set resources
      { resource-id: new-resource-id }
      {
        title: title,
        category: category,
        description: description,
        contributed-by: tx-sender,
        access-count: u0,
        created-at: stacks-block-height
      }
    )
    
    (var-set resource-counter new-resource-id)
    (ok new-resource-id)
  )
)

;; Access resource
(define-public (access-resource (resource-id uint))
  (let
    (
      (resource (unwrap! (map-get? resources { resource-id: resource-id }) err-not-found))
    )
    (map-set resources
      { resource-id: resource-id }
      (merge resource { access-count: (+ (get access-count resource) u1) })
    )
    (ok true)
  )
)

;; Verify instructor (owner only)
(define-public (verify-instructor (instructor-id uint))
  (let
    (
      (instructor (unwrap! (map-get? instructors { instructor-id: instructor-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set instructors
      { instructor-id: instructor-id }
      (merge instructor { is-verified: true })
    )
    (ok true)
  )
)
