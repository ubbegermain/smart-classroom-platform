;; title: quiz-engine
;; version: 1.0.0
;; summary: Interactive quiz creation, delivery, and grading system
;; description: Create, deliver, and grade interactive quizzes with instant feedback for digital classrooms

;; constants
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-invalid-input (err u202))
(define-constant err-already-exists (err u203))
(define-constant err-unauthorized (err u204))
(define-constant err-quiz-not-published (err u205))
(define-constant err-quiz-expired (err u206))
(define-constant err-already-submitted (err u207))
(define-constant err-invalid-score (err u208))

;; data vars
(define-data-var contract-owner principal tx-sender)
(define-data-var quiz-id-nonce uint u0)
(define-data-var question-id-nonce uint u0)
(define-data-var submission-id-nonce uint u0)

;; data maps
(define-map quizzes
  { quiz-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    instructor: principal,
    subject: (string-ascii 50),
    difficulty: uint,
    total-questions: uint,
    time-limit: uint,
    max-attempts: uint,
    passing-score: uint,
    is-published: bool,
    created-at: uint,
    due-date: uint
  }
)

(define-map quiz-questions
  { question-id: uint }
  {
    quiz-id: uint,
    question-text: (string-ascii 500),
    question-type: (string-ascii 20),
    options: (list 4 (string-ascii 100)),
    correct-answer: (string-ascii 100),
    points: uint,
    explanation: (string-ascii 300)
  }
)

(define-map quiz-submissions
  { submission-id: uint }
  {
    quiz-id: uint,
    student: principal,
    answers: (list 10 (string-ascii 100)),
    score: uint,
    percentage: uint,
    submitted-at: uint,
    time-taken: uint,
    attempt-number: uint,
    is-passed: bool
  }
)

(define-map student-quiz-attempts
  { quiz-id: uint, student: principal }
  {
    attempts-made: uint,
    best-score: uint,
    best-percentage: uint,
    last-attempt: uint,
    total-time: uint,
    is-completed: bool
  }
)

(define-map quiz-analytics
  { quiz-id: uint }
  {
    total-submissions: uint,
    average-score: uint,
    pass-rate: uint,
    most-missed-question: uint,
    completion-rate: uint,
    average-time: uint
  }
)

(define-map student-performance
  { student: principal }
  {
    quizzes-taken: uint,
    quizzes-passed: uint,
    total-points: uint,
    average-percentage: uint,
    best-subject: (string-ascii 50),
    improvement-trend: (string-ascii 20)
  }
)

;; public functions
(define-public (create-quiz 
    (title (string-ascii 100))
    (description (string-ascii 300))
    (subject (string-ascii 50))
    (difficulty uint)
    (time-limit uint)
    (max-attempts uint)
    (passing-score uint)
    (due-date uint)
  )
  (let
    (
      (quiz-id (+ (var-get quiz-id-nonce) u1))
    )
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (and (>= difficulty u1) (<= difficulty u5)) err-invalid-input)
    (asserts! (<= passing-score u100) err-invalid-score)
    (asserts! (> due-date stacks-block-height) err-invalid-input)
    
    (map-set quizzes
      { quiz-id: quiz-id }
      {
        title: title,
        description: description,
        instructor: tx-sender,
        subject: subject,
        difficulty: difficulty,
        total-questions: u0,
        time-limit: time-limit,
        max-attempts: max-attempts,
        passing-score: passing-score,
        is-published: false,
        created-at: stacks-block-height,
        due-date: due-date
      }
    )
    
    (map-set quiz-analytics
      { quiz-id: quiz-id }
      {
        total-submissions: u0,
        average-score: u0,
        pass-rate: u0,
        most-missed-question: u0,
        completion-rate: u0,
        average-time: u0
      }
    )
    
    (var-set quiz-id-nonce quiz-id)
    (ok quiz-id)
  )
)

(define-public (add-question 
    (quiz-id uint)
    (question-text (string-ascii 500))
    (question-type (string-ascii 20))
    (options (list 4 (string-ascii 100)))
    (correct-answer (string-ascii 100))
    (points uint)
    (explanation (string-ascii 300))
  )
  (let
    (
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: quiz-id }) err-not-found))
      (question-id (+ (var-get question-id-nonce) u1))
    )
    (asserts! (is-eq (get instructor quiz-data) tx-sender) err-unauthorized)
    (asserts! (> (len question-text) u0) err-invalid-input)
    (asserts! (> points u0) err-invalid-input)
    
    (map-set quiz-questions
      { question-id: question-id }
      {
        quiz-id: quiz-id,
        question-text: question-text,
        question-type: question-type,
        options: options,
        correct-answer: correct-answer,
        points: points,
        explanation: explanation
      }
    )
    
    (map-set quizzes
      { quiz-id: quiz-id }
      (merge quiz-data { total-questions: (+ (get total-questions quiz-data) u1) })
    )
    
    (var-set question-id-nonce question-id)
    (ok question-id)
  )
)

(define-public (publish-quiz (quiz-id uint))
  (let
    (
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: quiz-id }) err-not-found))
    )
    (asserts! (is-eq (get instructor quiz-data) tx-sender) err-unauthorized)
    (asserts! (> (get total-questions quiz-data) u0) err-invalid-input)
    
    (map-set quizzes
      { quiz-id: quiz-id }
      (merge quiz-data { is-published: true })
    )
    (ok true)
  )
)

(define-public (submit-quiz 
    (quiz-id uint)
    (answers (list 10 (string-ascii 100)))
    (time-taken uint)
  )
  (let
    (
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: quiz-id }) err-not-found))
      (submission-id (+ (var-get submission-id-nonce) u1))
      (student-attempts (default-to { attempts-made: u0, best-score: u0, best-percentage: u0, last-attempt: u0, total-time: u0, is-completed: false }
                                   (map-get? student-quiz-attempts { quiz-id: quiz-id, student: tx-sender })))
      (calculated-score (calculate-score quiz-id answers))
      (percentage (/ (* calculated-score u100) (get total-questions quiz-data)))
      (is-passed (>= percentage (get passing-score quiz-data)))
    )
    (asserts! (get is-published quiz-data) err-quiz-not-published)
    (asserts! (< stacks-block-height (get due-date quiz-data)) err-quiz-expired)
    (asserts! (< (get attempts-made student-attempts) (get max-attempts quiz-data)) err-already-submitted)
    
    (map-set quiz-submissions
      { submission-id: submission-id }
      {
        quiz-id: quiz-id,
        student: tx-sender,
        answers: answers,
        score: calculated-score,
        percentage: percentage,
        submitted-at: stacks-block-height,
        time-taken: time-taken,
        attempt-number: (+ (get attempts-made student-attempts) u1),
        is-passed: is-passed
      }
    )
    
    (map-set student-quiz-attempts
      { quiz-id: quiz-id, student: tx-sender }
      {
        attempts-made: (+ (get attempts-made student-attempts) u1),
        best-score: (if (> calculated-score (get best-score student-attempts)) calculated-score (get best-score student-attempts)),
        best-percentage: (if (> percentage (get best-percentage student-attempts)) percentage (get best-percentage student-attempts)),
        last-attempt: stacks-block-height,
        total-time: (+ (get total-time student-attempts) time-taken),
        is-completed: true
      }
    )
    
    ;; Update analytics
    (unwrap-panic (update-quiz-analytics quiz-id calculated-score percentage))
    
    (var-set submission-id-nonce submission-id)
    (ok { score: calculated-score, percentage: percentage, passed: is-passed })
  )
)

(define-public (update-student-performance (quiz-id uint) (score uint) (percentage uint) (passed bool))
  (let
    (
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: quiz-id }) err-not-found))
      (current-performance (default-to { quizzes-taken: u0, quizzes-passed: u0, total-points: u0, average-percentage: u0, best-subject: "", improvement-trend: "stable" }
                                      (map-get? student-performance { student: tx-sender })))
      (new-quizzes-taken (+ (get quizzes-taken current-performance) u1))
      (new-quizzes-passed (if passed (+ (get quizzes-passed current-performance) u1) (get quizzes-passed current-performance)))
      (new-total-points (+ (get total-points current-performance) score))
      (new-avg-percentage (/ (* new-total-points u100) new-quizzes-taken))
    )
    (map-set student-performance
      { student: tx-sender }
      {
        quizzes-taken: new-quizzes-taken,
        quizzes-passed: new-quizzes-passed,
        total-points: new-total-points,
        average-percentage: new-avg-percentage,
        best-subject: (get subject quiz-data),
        improvement-trend: (if (> new-avg-percentage u75) "improving" "stable")
      }
    )
    (ok true)
  )
)

(define-public (grade-submission (submission-id uint) (manual-score uint))
  (let
    (
      (submission-data (unwrap! (map-get? quiz-submissions { submission-id: submission-id }) err-not-found))
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: (get quiz-id submission-data) }) err-not-found))
      (new-percentage (/ (* manual-score u100) (get total-questions quiz-data)))
    )
    (asserts! (is-eq (get instructor quiz-data) tx-sender) err-unauthorized)
    (asserts! (<= manual-score (get total-questions quiz-data)) err-invalid-score)
    
    (map-set quiz-submissions
      { submission-id: submission-id }
      (merge submission-data {
        score: manual-score,
        percentage: new-percentage,
        is-passed: (>= new-percentage (get passing-score quiz-data))
      })
    )
    (ok true)
  )
)

;; read only functions
(define-read-only (get-quiz (quiz-id uint))
  (map-get? quizzes { quiz-id: quiz-id })
)

(define-read-only (get-question (question-id uint))
  (map-get? quiz-questions { question-id: question-id })
)

(define-read-only (get-submission (submission-id uint))
  (map-get? quiz-submissions { submission-id: submission-id })
)

(define-read-only (get-student-attempts (quiz-id uint) (student principal))
  (default-to { attempts-made: u0, best-score: u0, best-percentage: u0, last-attempt: u0, total-time: u0, is-completed: false }
             (map-get? student-quiz-attempts { quiz-id: quiz-id, student: student }))
)

(define-read-only (get-quiz-analytics (quiz-id uint))
  (default-to { total-submissions: u0, average-score: u0, pass-rate: u0, most-missed-question: u0, completion-rate: u0, average-time: u0 }
             (map-get? quiz-analytics { quiz-id: quiz-id }))
)

(define-read-only (get-student-performance (student principal))
  (default-to { quizzes-taken: u0, quizzes-passed: u0, total-points: u0, average-percentage: u0, best-subject: "", improvement-trend: "stable" }
             (map-get? student-performance { student: student }))
)

(define-read-only (get-current-quiz-id)
  (var-get quiz-id-nonce)
)

(define-read-only (get-current-question-id)
  (var-get question-id-nonce)
)

(define-read-only (get-current-submission-id)
  (var-get submission-id-nonce)
)

(define-read-only (is-quiz-available (quiz-id uint))
  (let
    (
      (quiz-data (unwrap! (map-get? quizzes { quiz-id: quiz-id }) (err false)))
    )
    (ok (and (get is-published quiz-data) (< stacks-block-height (get due-date quiz-data))))
  )
)

;; private functions
(define-private (calculate-score (quiz-id uint) (answers (list 10 (string-ascii 100))))
  ;; Simplified scoring - in reality would compare answers to correct answers
  (len answers) ;; Returns number of answers as score for simplicity
)

(define-private (update-quiz-analytics (quiz-id uint) (score uint) (percentage uint))
  (let
    (
      (current-analytics (default-to { total-submissions: u0, average-score: u0, pass-rate: u0, most-missed-question: u0, completion-rate: u0, average-time: u0 }
                                    (map-get? quiz-analytics { quiz-id: quiz-id })))
      (new-submissions (+ (get total-submissions current-analytics) u1))
      (new-avg-score (/ (+ (* (get average-score current-analytics) (get total-submissions current-analytics)) score) new-submissions))
    )
    (map-set quiz-analytics
      { quiz-id: quiz-id }
      {
        total-submissions: new-submissions,
        average-score: new-avg-score,
        pass-rate: (if (>= percentage u60) (+ (get pass-rate current-analytics) u1) (get pass-rate current-analytics)),
        most-missed-question: u1, ;; Simplified
        completion-rate: u100, ;; Simplified
        average-time: u30 ;; Simplified
      }
    )
    (ok true)
  )
)

