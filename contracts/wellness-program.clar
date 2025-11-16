
(define-map drivers
  { driver-id: uint }
  {
    driver-principal: principal,
    status: (string-ascii 25),
    enrollment-date: uint,
    wellness-score: uint,
    screening-completed: bool,
    fitness-progress: uint,
    mental-health-sessions: uint,
    lifestyle-resources-accessed: uint
  }
)

(define-map wellness-screenings
  { driver-id: uint, screening-date: uint }
  {
    blood-pressure-systolic: uint,
    blood-pressure-diastolic: uint,
    bmi: uint,
    health-risk-level: (string-ascii 20),
    screening-timestamp: uint
  }
)

(define-map fitness-tracking
  { driver-id: uint }
  {
    workouts-completed: uint,
    total-minutes: uint,
    average-weekly-activity: uint,
    fitness-goal-percentage: uint,
    last-workout-date: uint
  }
)

(define-map mental-health-support
  { driver-id: uint }
  {
    counseling-sessions: uint,
    stress-level-baseline: uint,
    current-stress-level: uint,
    coaching-sessions: uint,
    support-resources-used: uint,
    last-session-date: uint
  }
)

(define-data-var next-driver-id uint u0)
(define-data-var wellness-threshold uint u70)
(define-data-var default-fitness-goal uint u150)

(define-public (enroll-driver)
  (let
    (
      (driver-id (var-get next-driver-id))
      (caller tx-sender)
    )
    (begin
      (map-set drivers
        { driver-id: driver-id }
        {
          driver-principal: caller,
          status: "enrolled",
          enrollment-date: burn-block-height,
          wellness-score: u0,
          screening-completed: false,
          fitness-progress: u0,
          mental-health-sessions: u0,
          lifestyle-resources-accessed: u0
        }
      )
      (var-set next-driver-id (+ driver-id u1))
      (ok driver-id)
    )
  )
)

(define-public (complete-wellness-screening
  (driver-id uint)
  (systolic uint)
  (diastolic uint)
  (bmi uint)
  (risk-level (string-ascii 20))
)
  (if (and (> systolic u0) (> diastolic u0) (> bmi u0))
    (match (map-get? drivers { driver-id: driver-id })
      driver-data
        (begin
          (map-set wellness-screenings
            { driver-id: driver-id, screening-date: burn-block-height }
            {
              blood-pressure-systolic: systolic,
              blood-pressure-diastolic: diastolic,
              bmi: bmi,
              health-risk-level: risk-level,
              screening-timestamp: burn-block-height
            }
          )
          (map-set drivers
            { driver-id: driver-id }
            (merge driver-data {
              screening-completed: true
            })
          )
          (ok true)
        )
      (err u1)
    )
    (err u2)
  )
)

(define-public (log-fitness-activity
  (driver-id uint)
  (minutes-completed uint)
  (activity-type (string-ascii 30))
)
  (match (map-get? drivers { driver-id: driver-id })
    driver-data
      (let
        (
          (current-fitness (map-get? fitness-tracking { driver-id: driver-id }))
          (new-minutes (if (is-some current-fitness)
            (+ (get total-minutes (unwrap-panic current-fitness)) minutes-completed)
            minutes-completed
          ))
          (new-workouts (if (is-some current-fitness)
            (+ (get workouts-completed (unwrap-panic current-fitness)) u1)
            u1
          ))
        )
        (begin
          (map-set fitness-tracking
            { driver-id: driver-id }
            {
              workouts-completed: new-workouts,
              total-minutes: new-minutes,
              average-weekly-activity: (/ new-minutes u4),
              fitness-goal-percentage: (/ (* new-minutes u100) (var-get default-fitness-goal)),
              last-workout-date: burn-block-height
            }
          )
          (ok new-workouts)
        )
      )
    (err u1)
  )
)

(define-public (schedule-mental-health-session (driver-id uint) (session-type (string-ascii 30)))
  (match (map-get? drivers { driver-id: driver-id })
    driver-data
      (let
        (
          (current-support (map-get? mental-health-support { driver-id: driver-id }))
          (new-sessions (if (is-some current-support)
            (+ (get counseling-sessions (unwrap-panic current-support)) u1)
            u1
          ))
        )
        (begin
          (map-set mental-health-support
            { driver-id: driver-id }
            {
              counseling-sessions: new-sessions,
              stress-level-baseline: (if (is-some current-support) (get stress-level-baseline (unwrap-panic current-support)) u50),
              current-stress-level: (if (is-some current-support) (get current-stress-level (unwrap-panic current-support)) u50),
              coaching-sessions: (if (is-some current-support) (get coaching-sessions (unwrap-panic current-support)) u0),
              support-resources-used: (if (is-some current-support) (+ (get support-resources-used (unwrap-panic current-support)) u1) u1),
              last-session-date: burn-block-height
            }
          )
          (ok new-sessions)
        )
      )
    (err u1)
  )
)

(define-public (update-stress-assessment (driver-id uint) (current-stress uint))
  (if (<= current-stress u100)
    (match (map-get? mental-health-support { driver-id: driver-id })
      support-data
        (begin
          (map-set mental-health-support
            { driver-id: driver-id }
            (merge support-data {
              current-stress-level: current-stress
            })
          )
          (ok true)
        )
      (err u3)
    )
    (err u2)
  )
)

(define-public (calculate-wellness-score (driver-id uint))
  (match (map-get? drivers { driver-id: driver-id })
    driver-data
      (let
        (
          (fitness-data (map-get? fitness-tracking { driver-id: driver-id }))
          (mental-data (map-get? mental-health-support { driver-id: driver-id }))
          (fitness-score (if (is-some fitness-data) (get fitness-goal-percentage (unwrap-panic fitness-data)) u0))
          (mental-score (if (is-some mental-data) (if (> (get counseling-sessions (unwrap-panic mental-data)) u0) u30 u0) u0))
          (screening-bonus (if (get screening-completed driver-data) u20 u0))
          (total-score (+ fitness-score (+ mental-score screening-bonus)))
        )
        (begin
          (map-set drivers
            { driver-id: driver-id }
            (merge driver-data {
              wellness-score: (if (> total-score u100) u100 total-score)
            })
          )
          (ok (if (> total-score u100) u100 total-score))
        )
      )
    (err u1)
  )
)

(define-read-only (get-driver (driver-id uint))
  (map-get? drivers { driver-id: driver-id })
)

(define-read-only (get-screening (driver-id uint) (screening-date uint))
  (map-get? wellness-screenings { driver-id: driver-id, screening-date: screening-date })
)

(define-read-only (get-fitness-progress (driver-id uint))
  (map-get? fitness-tracking { driver-id: driver-id })
)

(define-read-only (get-mental-health-support (driver-id uint))
  (map-get? mental-health-support { driver-id: driver-id })
)

(define-read-only (get-next-driver-id)
  (var-get next-driver-id)
)

