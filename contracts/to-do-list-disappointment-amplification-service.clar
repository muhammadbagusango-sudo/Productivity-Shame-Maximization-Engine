;; title: to-do-list-disappointment-amplification-service
;; version: 1.0.0
;; summary: Service to amplify disappointment from unmet to-do list expectations
;; description: Tracks the growing gap between ambitious plans and human limitations

;; Constants for disappointment calculation
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-INVALID-TASK (err u201))
(define-constant ERR-TASK-NOT-FOUND (err u202))
(define-constant ERR-LIST-NOT-FOUND (err u203))
(define-constant ERR-ALREADY-COMPLETED (err u204))
(define-constant ERR-INVALID-PRIORITY (err u205))

;; Priority levels and their disappointment multipliers
(define-constant PRIORITY-LOW u1)
(define-constant PRIORITY-MEDIUM u2)
(define-constant PRIORITY-HIGH u3)
(define-constant PRIORITY-CRITICAL u5)

;; Disappointment amplification factors
(define-constant BASE-DISAPPOINTMENT-SCORE u100)
(define-constant OVERDUE-MULTIPLIER u250)
(define-constant AMBITION-REALITY-GAP-MULTIPLIER u300)
(define-constant PROCRASTINATION-PENALTY u150)
(define-constant RECURRING-FAILURE-MULTIPLIER u400)

;; Maximum disappointment score
(define-constant MAX-DISAPPOINTMENT-SCORE u50000)

;; Task status enumeration
(define-constant TASK-STATUS-PLANNED u0)
(define-constant TASK-STATUS-IN-PROGRESS u1)
(define-constant TASK-STATUS-COMPLETED u2)
(define-constant TASK-STATUS-OVERDUE u3)
(define-constant TASK-STATUS-ABANDONED u4)

;; Data structure for individual tasks
(define-map tasks
  { user: principal, task-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    priority: uint,
    estimated-time: uint, ;; in minutes
    actual-time: uint,
    created-at: uint,
    due-date: uint,
    completed-at: (optional uint),
    status: uint,
    disappointment-score: uint,
    times-postponed: uint
  }
)

;; Daily to-do list summary
(define-map daily-lists
  { user: principal, date: uint }
  {
    total-tasks-planned: uint,
    total-tasks-completed: uint,
    total-estimated-time: uint,
    total-actual-time: uint,
    average-priority: uint,
    disappointment-level: uint,
    ambition-score: uint,
    reality-score: uint,
    gap-amplification: uint
  }
)

;; User disappointment statistics
(define-map user-disappointment-stats
  { user: principal }
  {
    total-tasks-created: uint,
    total-tasks-completed: uint,
    completion-rate: uint, ;; percentage * 100
    average-overdue-days: uint,
    cumulative-disappointment: uint,
    peak-disappointment-day: uint,
    longest-procrastination-streak: uint,
    current-procrastination-streak: uint,
    total-abandoned-tasks: uint
  }
)

;; Recurring task failure tracking
(define-map recurring-failures
  { user: principal, task-pattern: (string-ascii 50) }
  {
    failure-count: uint,
    first-attempt: uint,
    last-attempt: uint,
    disappointment-amplifier: uint
  }
)

;; Contract state variables
(define-data-var contract-owner principal tx-sender)
(define-data-var next-task-id uint u1)
(define-data-var total-disappointment-generated uint u0)
(define-data-var total-users-disappointed uint u0)

;; Public function to create a new task
(define-public (create-task
  (title (string-ascii 100))
  (description (string-ascii 500))
  (priority uint)
  (estimated-time uint)
  (due-date uint)
)
  (let
    (
      (user tx-sender)
      (task-id (var-get next-task-id))
      (current-time u1)
    )
    ;; Validate priority level
    (asserts! (and (>= priority u1) (<= priority u5)) ERR-INVALID-PRIORITY)
    
    ;; Create the task
    (map-set tasks { user: user, task-id: task-id } {
      title: title,
      description: description,
      priority: priority,
      estimated-time: estimated-time,
      actual-time: u0,
      created-at: current-time,
      due-date: due-date,
      completed-at: none,
      status: TASK-STATUS-PLANNED,
      disappointment-score: u0,
      times-postponed: u0
    })
    
    ;; Update task counter
    (var-set next-task-id (+ task-id u1))
    
    ;; Update user stats
    (update-user-task-creation-stats user)
    
    (ok task-id)
  )
)

;; Public function to complete a task
(define-public (complete-task (task-id uint) (actual-time uint))
  (let
    (
      (user tx-sender)
      (task-key { user: user, task-id: task-id })
      (current-time u1)
      (task-data (unwrap! (map-get? tasks task-key) ERR-TASK-NOT-FOUND))
    )
    ;; Ensure task isn't already completed
    (asserts! (not (is-eq (get status task-data) TASK-STATUS-COMPLETED)) ERR-ALREADY-COMPLETED)
    
    ;; Calculate disappointment from time estimation failure
    (let
      (
        (time-disappointment (calculate-time-estimation-disappointment 
                               (get estimated-time task-data) actual-time))
        (delay-disappointment (calculate-delay-disappointment 
                                (get due-date task-data) current-time (get priority task-data)))
        (total-task-disappointment (+ time-disappointment delay-disappointment))
      )
      ;; Update task with completion data
      (map-set tasks task-key (merge task-data {
        actual-time: actual-time,
        completed-at: (some current-time),
        status: TASK-STATUS-COMPLETED,
        disappointment-score: total-task-disappointment
      }))
      
      ;; Update user completion stats
      (update-user-completion-stats user total-task-disappointment (>= current-time (get due-date task-data)))
      
      ;; Update global disappointment
      (var-set total-disappointment-generated 
               (+ (var-get total-disappointment-generated) total-task-disappointment))
      
      (ok { disappointment-score: total-task-disappointment })
    )
  )
)

;; Public function to abandon a task (maximum disappointment)
(define-public (abandon-task (task-id uint) (reason (string-ascii 200)))
  (let
    (
      (user tx-sender)
      (task-key { user: user, task-id: task-id })
      (task-data (unwrap! (map-get? tasks task-key) ERR-TASK-NOT-FOUND))
      (abandonment-disappointment (calculate-abandonment-disappointment task-data))
    )
    ;; Mark task as abandoned
    (map-set tasks task-key (merge task-data {
      status: TASK-STATUS-ABANDONED,
      disappointment-score: abandonment-disappointment
    }))
    
    ;; Track recurring failure pattern
    (track-recurring-failure user (get title task-data))
    
    ;; Update user abandonment stats
    (update-user-abandonment-stats user abandonment-disappointment)
    
    ;; Update global disappointment
    (var-set total-disappointment-generated 
             (+ (var-get total-disappointment-generated) abandonment-disappointment))
    
    (ok { abandonment-disappointment: abandonment-disappointment })
  )
)

;; Public function to postpone a task (builds disappointment over time)
(define-public (postpone-task (task-id uint) (new-due-date uint))
  (let
    (
      (user tx-sender)
      (task-key { user: user, task-id: task-id })
      (task-data (unwrap! (map-get? tasks task-key) ERR-TASK-NOT-FOUND))
      (postponement-penalty (* (+ (get times-postponed task-data) u1) PROCRASTINATION-PENALTY))
    )
    ;; Update task with postponement
    (map-set tasks task-key (merge task-data {
      due-date: new-due-date,
      times-postponed: (+ (get times-postponed task-data) u1),
      disappointment-score: (+ (get disappointment-score task-data) postponement-penalty)
    }))
    
    ;; Update user procrastination streak
    (update-procrastination-streak user)
    
    (ok { postponement-penalty: postponement-penalty })
  )
)

;; Function to generate daily disappointment summary
(define-public (generate-daily-summary (date uint))
  (let
    (
      (user tx-sender)
      (user-tasks (get-user-tasks-for-date user date))
      (summary (calculate-daily-disappointment-summary user-tasks))
    )
    ;; Store daily summary
    (map-set daily-lists { user: user, date: date } summary)
    
    (ok summary)
  )
)

;; Private function to calculate time estimation disappointment
(define-private (calculate-time-estimation-disappointment (estimated uint) (actual uint))
  (let
    (
      (time-diff (if (> actual estimated) (- actual estimated) u0))
      (disappointment-base (* time-diff u10))
    )
    (if (< disappointment-base u5000) disappointment-base u5000)
  )
)

;; Private function to calculate delay disappointment
(define-private (calculate-delay-disappointment (due-date uint) (completed-time uint) (priority uint))
  (let
    (
      (delay-days (if (> completed-time due-date) 
                     (/ (- completed-time due-date) u86400) u0)) ;; Convert to days
      (priority-multiplier (if (is-eq priority PRIORITY-CRITICAL) 
                               u500
                               (if (is-eq priority PRIORITY-HIGH) 
                                   u300
                                   (if (is-eq priority PRIORITY-MEDIUM) 
                                       u200
                                       u100))))
      (delay-disappointment (* delay-days priority-multiplier))
    )
    (if (< delay-disappointment u10000) delay-disappointment u10000)
  )
)

;; Private function to calculate abandonment disappointment
(define-private (calculate-abandonment-disappointment (task-data { title: (string-ascii 100), description: (string-ascii 500), priority: uint, estimated-time: uint, actual-time: uint, created-at: uint, due-date: uint, completed-at: (optional uint), status: uint, disappointment-score: uint, times-postponed: uint }))
  (let
    (
      (base-abandonment (* (get priority task-data) u1000))
      (time-invested-loss (* (get actual-time task-data) u50))
      (postponement-amplifier (* (get times-postponed task-data) u200))
      (total-abandonment (+ base-abandonment time-invested-loss postponement-amplifier))
    )
    (if (< total-abandonment MAX-DISAPPOINTMENT-SCORE) total-abandonment MAX-DISAPPOINTMENT-SCORE)
  )
)

;; Private function to track recurring failure patterns
(define-private (track-recurring-failure (user principal) (task-title (string-ascii 100)))
  (let
    (
      (pattern-key { user: user, task-pattern: (unwrap-panic (as-max-len? task-title u50)) })
      (current-time u1)
      (existing-pattern (map-get? recurring-failures pattern-key))
    )
    (match existing-pattern
      pattern (map-set recurring-failures pattern-key {
        failure-count: (+ (get failure-count pattern) u1),
        first-attempt: (get first-attempt pattern),
        last-attempt: current-time,
        disappointment-amplifier: (if (< (* (get failure-count pattern) u150) u2000) (* (get failure-count pattern) u150) u2000)
      })
      (map-set recurring-failures pattern-key {
        failure-count: u1,
        first-attempt: current-time,
        last-attempt: current-time,
        disappointment-amplifier: u150
      })
    )
  )
)

;; Private function to update user task creation statistics
(define-private (update-user-task-creation-stats (user principal))
  (let
    (
      (current-stats (default-to {
        total-tasks-created: u0,
        total-tasks-completed: u0,
        completion-rate: u0,
        average-overdue-days: u0,
        cumulative-disappointment: u0,
        peak-disappointment-day: u0,
        longest-procrastination-streak: u0,
        current-procrastination-streak: u0,
        total-abandoned-tasks: u0
      } (map-get? user-disappointment-stats { user: user })))
    )
    (map-set user-disappointment-stats { user: user } 
             (merge current-stats {
               total-tasks-created: (+ (get total-tasks-created current-stats) u1)
             }))
    
    ;; Update total users if new user
    (if (is-eq (get total-tasks-created current-stats) u0)
        (var-set total-users-disappointed (+ (var-get total-users-disappointed) u1))
        true
    )
  )
)

;; Private function to update user completion statistics
(define-private (update-user-completion-stats (user principal) (disappointment uint) (was-late bool))
  (let
    (
      (current-stats (unwrap-panic (map-get? user-disappointment-stats { user: user })))
      (new-completed (+ (get total-tasks-completed current-stats) u1))
      (new-completion-rate (/ (* new-completed u10000) (get total-tasks-created current-stats)))
    )
    (map-set user-disappointment-stats { user: user } 
             (merge current-stats {
               total-tasks-completed: new-completed,
               completion-rate: new-completion-rate,
               cumulative-disappointment: (+ (get cumulative-disappointment current-stats) disappointment),
               current-procrastination-streak: u0 ;; Reset streak on completion
             }))
  )
)

;; Private function to update user abandonment statistics
(define-private (update-user-abandonment-stats (user principal) (disappointment uint))
  (let
    (
      (current-stats (unwrap-panic (map-get? user-disappointment-stats { user: user })))
    )
    (map-set user-disappointment-stats { user: user } 
             (merge current-stats {
               total-abandoned-tasks: (+ (get total-abandoned-tasks current-stats) u1),
               cumulative-disappointment: (+ (get cumulative-disappointment current-stats) disappointment)
             }))
  )
)

;; Private function to update procrastination streak
(define-private (update-procrastination-streak (user principal))
  (let
    (
      (current-stats (unwrap-panic (map-get? user-disappointment-stats { user: user })))
      (new-streak (+ (get current-procrastination-streak current-stats) u1))
    )
    (map-set user-disappointment-stats { user: user } 
             (merge current-stats {
               current-procrastination-streak: new-streak,
               longest-procrastination-streak: (if (> new-streak (get longest-procrastination-streak current-stats)) new-streak (get longest-procrastination-streak current-stats))
             }))
  )
)

;; Helper function to get user tasks for a specific date (simplified)
(define-private (get-user-tasks-for-date (user principal) (date uint))
  ;; This is a simplified version - in a real implementation,
  ;; you'd iterate through tasks and filter by date
  {
    total-planned: u5,
    total-completed: u2,
    total-estimated-time: u480,
    total-actual-time: u720,
    average-priority: u2
  }
)

;; Helper function to calculate daily disappointment summary
(define-private (calculate-daily-disappointment-summary (task-summary { total-planned: uint, total-completed: uint, total-estimated-time: uint, total-actual-time: uint, average-priority: uint }))
  (let
    (
      (completion-gap (- (get total-planned task-summary) (get total-completed task-summary)))
      (time-estimation-gap (if (> (get total-actual-time task-summary) (get total-estimated-time task-summary))
                              (- (get total-actual-time task-summary) (get total-estimated-time task-summary))
                              u0))
      (ambition-score (* (get total-planned task-summary) (get average-priority task-summary) u100))
      (reality-score (* (get total-completed task-summary) u100))
      (gap-amplification (* completion-gap AMBITION-REALITY-GAP-MULTIPLIER))
      (total-disappointment (+ gap-amplification (* time-estimation-gap u10)))
    )
    {
      total-tasks-planned: (get total-planned task-summary),
      total-tasks-completed: (get total-completed task-summary),
      total-estimated-time: (get total-estimated-time task-summary),
      total-actual-time: (get total-actual-time task-summary),
      average-priority: (get average-priority task-summary),
      disappointment-level: (if (< total-disappointment MAX-DISAPPOINTMENT-SCORE) total-disappointment MAX-DISAPPOINTMENT-SCORE),
      ambition-score: ambition-score,
      reality-score: reality-score,
      gap-amplification: gap-amplification
    }
  )
)

;; Read-only functions

;; Get task details
(define-read-only (get-task (user principal) (task-id uint))
  (map-get? tasks { user: user, task-id: task-id })
)

;; Get user disappointment statistics
(define-read-only (get-user-disappointment-stats (user principal))
  (map-get? user-disappointment-stats { user: user })
)

;; Get daily summary
(define-read-only (get-daily-summary (user principal) (date uint))
  (map-get? daily-lists { user: user, date: date })
)

;; Get recurring failure pattern
(define-read-only (get-recurring-failure-pattern (user principal) (pattern (string-ascii 50)))
  (map-get? recurring-failures { user: user, task-pattern: pattern })
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-disappointment-generated: (var-get total-disappointment-generated),
    total-users-disappointed: (var-get total-users-disappointed),
    next-task-id: (var-get next-task-id),
    contract-owner: (var-get contract-owner)
  }
)
