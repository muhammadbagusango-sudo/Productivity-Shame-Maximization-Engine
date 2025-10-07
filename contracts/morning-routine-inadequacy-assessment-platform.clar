;; title: morning-routine-inadequacy-assessment-platform
;; version: 1.0.0
;; summary: Platform to assess morning routine inadequacies against superhuman standards
;; description: This contract compares user's morning activities to impossible entrepreneurial standards

;; Constants for scoring system
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-TIME (err u101))
(define-constant ERR-ALREADY-LOGGED (err u102))
(define-constant ERR-USER-NOT-FOUND (err u103))
(define-constant ERR-INVALID-ACTIVITY (err u104))

;; Maximum shame score possible
(define-constant MAX-SHAME-SCORE u10000)

;; Activity scoring weights
(define-constant MEDITATION-WEIGHT u2000)
(define-constant EXERCISE-WEIGHT u2500)
(define-constant READING-WEIGHT u1500)
(define-constant JOURNALING-WEIGHT u1000)
(define-constant COLD-SHOWER-WEIGHT u3000)

;; Time-based multipliers
(define-constant BEFORE-5AM-MULTIPLIER u300)
(define-constant BEFORE-6AM-MULTIPLIER u200)
(define-constant BEFORE-7AM-MULTIPLIER u150)
(define-constant AFTER-8AM-PENALTY u50)

;; Data structure for morning routine entry
(define-map morning-routines
  { user: principal, date: uint }
  {
    wake-up-time: uint,
    meditation-minutes: uint,
    exercise-minutes: uint,
    reading-minutes: uint,
    journaling-minutes: uint,
    cold-shower: bool,
    inadequacy-score: uint,
    shame-level: uint,
    timestamp: uint
  }
)

;; User statistics and cumulative shame
(define-map user-stats
  { user: principal }
  {
    total-days-logged: uint,
    average-inadequacy: uint,
    cumulative-shame: uint,
    worst-day-score: uint,
    streak-days: uint,
    last-log-date: uint
  }
)

;; Daily activity targets (what entrepreneurs supposedly do)
(define-map entrepreneur-standards
  uint ;; day of year
  {
    target-wake-time: uint, ;; in minutes from midnight
    target-meditation: uint,
    target-exercise: uint,
    target-reading: uint,
    target-journaling: uint,
    requires-cold-shower: bool
  }
)

;; Initialize default entrepreneur standards
(map-set entrepreneur-standards u1 {
  target-wake-time: u300, ;; 5:00 AM
  target-meditation: u60,
  target-exercise: u90,
  target-reading: u120,
  target-journaling: u30,
  requires-cold-shower: true
})

;; Track contract deployment info
(define-data-var contract-owner principal tx-sender)
(define-data-var total-users uint u0)
(define-data-var total-shame-generated uint u0)

;; Public function to log morning routine
(define-public (log-morning-routine
  (wake-time uint)
  (meditation-mins uint)
  (exercise-mins uint)
  (reading-mins uint)
  (journaling-mins uint)
  (had-cold-shower bool)
  (log-date uint)
)
  (let
    (
      (user tx-sender)
      (routine-key { user: user, date: log-date })
      (current-time u1)
      (inadequacy (calculate-inadequacy-score wake-time meditation-mins exercise-mins reading-mins journaling-mins had-cold-shower log-date))
      (shame-score (calculate-shame-level inadequacy))
    )
    ;; Ensure user hasn't already logged for this date
    (asserts! (is-none (map-get? morning-routines routine-key)) ERR-ALREADY-LOGGED)
    
    ;; Validate inputs
    (asserts! (and (< wake-time u1440) (> wake-time u0)) ERR-INVALID-TIME)
    
    ;; Store the routine
    (map-set morning-routines routine-key {
      wake-up-time: wake-time,
      meditation-minutes: meditation-mins,
      exercise-minutes: exercise-mins,
      reading-minutes: reading-mins,
      journaling-minutes: journaling-mins,
      cold-shower: had-cold-shower,
      inadequacy-score: inadequacy,
      shame-level: shame-score,
      timestamp: current-time
    })
    
    ;; Update user statistics
    (update-user-stats user inadequacy shame-score log-date)
    
    ;; Update global statistics
    (var-set total-shame-generated (+ (var-get total-shame-generated) shame-score))
    
    (ok { inadequacy-score: inadequacy, shame-level: shame-score })
  )
)

;; Calculate inadequacy score based on performance vs entrepreneur standards
(define-private (calculate-inadequacy-score
  (wake-time uint)
  (meditation uint)
  (exercise uint)
  (reading uint)
  (journaling uint)
  (cold-shower bool)
  (date uint)
)
  (let
    (
      (standards (default-to {
        target-wake-time: u300,
        target-meditation: u60,
        target-exercise: u90,
        target-reading: u120,
        target-journaling: u30,
        requires-cold-shower: true
      } (map-get? entrepreneur-standards date)))
      
      ;; Calculate individual inadequacies
      (wake-inadequacy (calculate-wake-time-inadequacy wake-time (get target-wake-time standards)))
      (meditation-inadequacy (* (max-inadequacy meditation (get target-meditation standards)) MEDITATION-WEIGHT))
      (exercise-inadequacy (* (max-inadequacy exercise (get target-exercise standards)) EXERCISE-WEIGHT))
      (reading-inadequacy (* (max-inadequacy reading (get target-reading standards)) READING-WEIGHT))
      (journaling-inadequacy (* (max-inadequacy journaling (get target-journaling standards)) JOURNALING-WEIGHT))
      (cold-shower-inadequacy (if (and (get requires-cold-shower standards) (not cold-shower)) COLD-SHOWER-WEIGHT u0))
      
      (total-inadequacy (+ wake-inadequacy meditation-inadequacy exercise-inadequacy 
                          reading-inadequacy journaling-inadequacy cold-shower-inadequacy))
    )
    (if (< total-inadequacy MAX-SHAME-SCORE) total-inadequacy MAX-SHAME-SCORE)
  )
)

;; Calculate wake time inadequacy with time-based multipliers
(define-private (calculate-wake-time-inadequacy (actual-time uint) (target-time uint))
  (let
    (
      (time-diff (if (> actual-time target-time) (- actual-time target-time) u0))
      (base-penalty (* time-diff u100))
      (multiplier (if (> actual-time u480) 
                      AFTER-8AM-PENALTY
                      (if (< actual-time u300) 
                          BEFORE-5AM-MULTIPLIER
                          (if (< actual-time u360) 
                              BEFORE-6AM-MULTIPLIER
                              (if (< actual-time u420) 
                                  BEFORE-7AM-MULTIPLIER
                                  u100)))))
    )
    (/ (* base-penalty multiplier) u100)
  )
)

;; Helper function to calculate inadequacy between actual and target
(define-private (max-inadequacy (actual uint) (target uint))
  (if (>= actual target) u0 (- target actual))
)

;; Calculate shame level based on inadequacy score
(define-private (calculate-shame-level (inadequacy uint))
  (if (> inadequacy u8000) 
      u10 ;; Maximum shame
      (if (> inadequacy u6000) 
          u8
          (if (> inadequacy u4000) 
              u6
              (if (> inadequacy u2000) 
                  u4
                  (if (> inadequacy u1000) 
                      u2
                      u1))))) ;; Minimum shame for any inadequacy
)

;; Update user statistics after logging routine
(define-private (update-user-stats (user principal) (inadequacy uint) (shame uint) (date uint))
  (let
    (
      (current-stats (default-to {
        total-days-logged: u0,
        average-inadequacy: u0,
        cumulative-shame: u0,
        worst-day-score: u0,
        streak-days: u0,
        last-log-date: u0
      } (map-get? user-stats { user: user })))
      
      (new-total-days (+ (get total-days-logged current-stats) u1))
      (new-cumulative-shame (+ (get cumulative-shame current-stats) shame))
      (new-average (/ (+ (* (get average-inadequacy current-stats) (get total-days-logged current-stats)) inadequacy) new-total-days))
      (new-worst (if (> inadequacy (get worst-day-score current-stats)) inadequacy (get worst-day-score current-stats)))
      (new-streak (if (is-eq (+ (get last-log-date current-stats) u1) date) 
                     (+ (get streak-days current-stats) u1) u1))
    )
    
    ;; Update user stats
    (map-set user-stats { user: user } {
      total-days-logged: new-total-days,
      average-inadequacy: new-average,
      cumulative-shame: new-cumulative-shame,
      worst-day-score: new-worst,
      streak-days: new-streak,
      last-log-date: date
    })
    
    ;; Update total users if new user
    (if (is-eq (get total-days-logged current-stats) u0)
        (var-set total-users (+ (var-get total-users) u1))
        true
    )
  )
)

;; Read-only functions

;; Get user's morning routine for specific date
(define-read-only (get-morning-routine (user principal) (date uint))
  (map-get? morning-routines { user: user, date: date })
)

;; Get user statistics
(define-read-only (get-user-stats (user principal))
  (map-get? user-stats { user: user })
)

;; Get entrepreneur standards for date
(define-read-only (get-entrepreneur-standards (date uint))
  (map-get? entrepreneur-standards date)
)

;; Calculate shame rank among all users
(define-read-only (get-shame-rank (user principal))
  (match (map-get? user-stats { user: user })
    stats (ok (get cumulative-shame stats))
    ERR-USER-NOT-FOUND
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-users: (var-get total-users),
    total-shame-generated: (var-get total-shame-generated),
    contract-owner: (var-get contract-owner)
  }
)

;; Admin function to update entrepreneur standards
(define-public (set-entrepreneur-standards
  (date uint)
  (wake-time uint)
  (meditation uint)
  (exercise uint)
  (reading uint)
  (journaling uint)
  (cold-shower bool)
)
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (map-set entrepreneur-standards date {
      target-wake-time: wake-time,
      target-meditation: meditation,
      target-exercise: exercise,
      target-reading: reading,
      target-journaling: journaling,
      requires-cold-shower: cold-shower
    })
    (ok true)
  )
)
