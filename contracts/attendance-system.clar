;; title: attendance-system
;; version: 1.0.0
;; summary: Student attendance tracking and participation management system
;; description: Tracks student participation, attendance records, and engagement metrics for digital classrooms

;; constants
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-input (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-score (err u105))
(define-constant err-class-not-active (err u106))
(define-constant err-student-not-enrolled (err u107))

;; data vars
(define-data-var contract-owner principal tx-sender)
(define-data-var class-id-nonce uint u0)
(define-data-var session-id-nonce uint u0)

;; data maps
(define-map classes
  { class-id: uint }
  {
    name: (string-ascii 100),
    instructor: principal,
    description: (string-ascii 300),
    schedule: (string-ascii 100),
    max-students: uint,
    current-students: uint,
    is-active: bool,
    created-at: uint
  }
)

(define-map class-enrollments
  { class-id: uint, student: principal }
  {
    enrolled-at: uint,
    total-sessions: uint,
    attended-sessions: uint,
    participation-score: uint,
    last-attendance: uint,
    is-active: bool
  }
)

(define-map attendance-sessions
  { session-id: uint }
  {
    class-id: uint,
    session-date: uint,
    session-name: (string-ascii 100),
    duration-minutes: uint,
    instructor: principal,
    total-attendees: uint,
    session-type: (string-ascii 50),
    is-completed: bool
  }
)

(define-map session-attendance
  { session-id: uint, student: principal }
  {
    check-in-time: uint,
    participation-level: uint,
    engagement-score: uint,
    notes: (string-ascii 200),
    was-present: bool
  }
)

(define-map student-analytics
  { student: principal, class-id: uint }
  {
    attendance-rate: uint,
    average-participation: uint,
    total-engagement-points: uint,
    streak-count: uint,
    best-streak: uint,
    missed-sessions: uint,
    performance-trend: (string-ascii 20)
  }
)

(define-map instructor-dashboard
  { instructor: principal, class-id: uint }
  {
    total-sessions: uint,
    average-attendance: uint,
    most-engaged-student: principal,
    class-performance: uint,
    attendance-trends: (list 5 uint)
  }
)

;; public functions
(define-public (create-class 
    (name (string-ascii 100))
    (description (string-ascii 300))
    (schedule (string-ascii 100))
    (max-students uint)
  )
  (let
    (
      (class-id (+ (var-get class-id-nonce) u1))
    )
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> max-students u0) err-invalid-input)
    
    (map-set classes
      { class-id: class-id }
      {
        name: name,
        instructor: tx-sender,
        description: description,
        schedule: schedule,
        max-students: max-students,
        current-students: u0,
        is-active: true,
        created-at: stacks-block-height
      }
    )
    
    (var-set class-id-nonce class-id)
    (ok class-id)
  )
)

(define-public (enroll-student (class-id uint))
  (let
    (
      (class-data (unwrap! (map-get? classes { class-id: class-id }) err-not-found))
      (existing-enrollment (map-get? class-enrollments { class-id: class-id, student: tx-sender }))
    )
    (asserts! (get is-active class-data) err-class-not-active)
    (asserts! (< (get current-students class-data) (get max-students class-data)) err-invalid-input)
    (asserts! (is-none existing-enrollment) err-already-exists)
    
    (map-set class-enrollments
      { class-id: class-id, student: tx-sender }
      {
        enrolled-at: stacks-block-height,
        total-sessions: u0,
        attended-sessions: u0,
        participation-score: u0,
        last-attendance: u0,
        is-active: true
      }
    )
    
    (map-set classes
      { class-id: class-id }
      (merge class-data { current-students: (+ (get current-students class-data) u1) })
    )
    
    (ok true)
  )
)

(define-public (create-attendance-session 
    (class-id uint)
    (session-name (string-ascii 100))
    (duration-minutes uint)
    (session-type (string-ascii 50))
  )
  (let
    (
      (class-data (unwrap! (map-get? classes { class-id: class-id }) err-not-found))
      (session-id (+ (var-get session-id-nonce) u1))
    )
    (asserts! (is-eq (get instructor class-data) tx-sender) err-unauthorized)
    (asserts! (> (len session-name) u0) err-invalid-input)
    
    (map-set attendance-sessions
      { session-id: session-id }
      {
        class-id: class-id,
        session-date: stacks-block-height,
        session-name: session-name,
        duration-minutes: duration-minutes,
        instructor: tx-sender,
        total-attendees: u0,
        session-type: session-type,
        is-completed: false
      }
    )
    
    (var-set session-id-nonce session-id)
    (ok session-id)
  )
)

(define-public (mark-attendance 
    (session-id uint)
    (participation-level uint)
    (engagement-score uint)
    (notes (string-ascii 200))
  )
  (let
    (
      (session-data (unwrap! (map-get? attendance-sessions { session-id: session-id }) err-not-found))
      (enrollment (unwrap! (map-get? class-enrollments { class-id: (get class-id session-data), student: tx-sender }) err-student-not-enrolled))
      (existing-attendance (map-get? session-attendance { session-id: session-id, student: tx-sender }))
    )
    (asserts! (is-none existing-attendance) err-already-exists)
    (asserts! (get is-active enrollment) err-student-not-enrolled)
    (asserts! (<= participation-level u10) err-invalid-score)
    (asserts! (<= engagement-score u10) err-invalid-score)
    
    (map-set session-attendance
      { session-id: session-id, student: tx-sender }
      {
        check-in-time: stacks-block-height,
        participation-level: participation-level,
        engagement-score: engagement-score,
        notes: notes,
        was-present: true
      }
    )
    
    (map-set class-enrollments
      { class-id: (get class-id session-data), student: tx-sender }
      (merge enrollment {
        attended-sessions: (+ (get attended-sessions enrollment) u1),
        last-attendance: stacks-block-height,
        participation-score: (+ (get participation-score enrollment) participation-level)
      })
    )
    
    (map-set attendance-sessions
      { session-id: session-id }
      (merge session-data { total-attendees: (+ (get total-attendees session-data) u1) })
    )
    
    (ok true)
  )
)

(define-public (update-student-analytics (class-id uint))
  (let
    (
      (enrollment (unwrap! (map-get? class-enrollments { class-id: class-id, student: tx-sender }) err-student-not-enrolled))
      (attendance-rate (if (> (get total-sessions enrollment) u0)
                         (/ (* (get attended-sessions enrollment) u100) (get total-sessions enrollment))
                         u0))
      (avg-participation (if (> (get attended-sessions enrollment) u0)
                           (/ (get participation-score enrollment) (get attended-sessions enrollment))
                           u0))
    )
    (map-set student-analytics
      { student: tx-sender, class-id: class-id }
      {
        attendance-rate: attendance-rate,
        average-participation: avg-participation,
        total-engagement-points: (get participation-score enrollment),
        streak-count: u1, ;; Simplified calculation
        best-streak: u1,
        missed-sessions: (- (get total-sessions enrollment) (get attended-sessions enrollment)),
        performance-trend: (if (> attendance-rate u80) "improving" "stable")
      }
    )
    (ok true)
  )
)

(define-public (complete-session (session-id uint))
  (let
    (
      (session-data (unwrap! (map-get? attendance-sessions { session-id: session-id }) err-not-found))
    )
    (asserts! (is-eq (get instructor session-data) tx-sender) err-unauthorized)
    
    (map-set attendance-sessions
      { session-id: session-id }
      (merge session-data { is-completed: true })
    )
    (ok true)
  )
)

(define-public (update-enrollment-session-count (class-id uint))
  (let
    (
      (enrollment (unwrap! (map-get? class-enrollments { class-id: class-id, student: tx-sender }) err-student-not-enrolled))
    )
    (map-set class-enrollments
      { class-id: class-id, student: tx-sender }
      (merge enrollment { total-sessions: (+ (get total-sessions enrollment) u1) })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-class (class-id uint))
  (map-get? classes { class-id: class-id })
)

(define-read-only (get-enrollment (class-id uint) (student principal))
  (map-get? class-enrollments { class-id: class-id, student: student })
)

(define-read-only (get-attendance-session (session-id uint))
  (map-get? attendance-sessions { session-id: session-id })
)

(define-read-only (get-session-attendance (session-id uint) (student principal))
  (map-get? session-attendance { session-id: session-id, student: student })
)

(define-read-only (get-student-analytics (student principal) (class-id uint))
  (default-to { attendance-rate: u0, average-participation: u0, total-engagement-points: u0, streak-count: u0, best-streak: u0, missed-sessions: u0, performance-trend: "stable" }
             (map-get? student-analytics { student: student, class-id: class-id }))
)

(define-read-only (get-current-class-id)
  (var-get class-id-nonce)
)

(define-read-only (get-current-session-id)
  (var-get session-id-nonce)
)

(define-read-only (is-student-enrolled (class-id uint) (student principal))
  (is-some (map-get? class-enrollments { class-id: class-id, student: student }))
)

(define-read-only (calculate-class-attendance-rate (class-id uint))
  (let
    (
      (class-data (unwrap! (map-get? classes { class-id: class-id }) (err u0)))
    )
    (ok (if (> (get current-students class-data) u0)
            u75 ;; Simplified calculation
            u0))
  )
)

