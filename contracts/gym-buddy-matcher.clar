;; =======================================
;; GYM BUDDY MATCHER - MAIN CONTRACT
;; =======================================
;; A comprehensive workout partner matching system with profile management,
;; schedule alignment, and fitness goal tracking.

;; =======================================
;; CONSTANTS & ERRORS
;; =======================================

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-PROFILE-EXISTS (err u101))
(define-constant ERR-PROFILE-NOT-FOUND (err u102))
(define-constant ERR-INVALID-SCHEDULE (err u103))
(define-constant ERR-INVALID-FITNESS-LEVEL (err u104))
(define-constant ERR-MATCH-NOT-FOUND (err u105))
(define-constant ERR-ALREADY-MATCHED (err u106))
(define-constant ERR-CANNOT-MATCH-SELF (err u107))
(define-constant ERR-INVALID-WORKOUT-TYPE (err u108))
(define-constant ERR-PROGRESS-NOT-FOUND (err u109))
(define-constant ERR-INVALID-METRIC (err u110))

;; Contract constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant MAX-BIO-LENGTH u500)
(define-constant MAX-GOALS-LENGTH u1000)
(define-constant DAYS-PER-WEEK u7)
(define-constant MAX-WORKOUT-TYPES u10)

;; Fitness levels (1-5 scale)
(define-constant FITNESS-BEGINNER u1)
(define-constant FITNESS-INTERMEDIATE u2)
(define-constant FITNESS-ADVANCED u3)
(define-constant FITNESS-EXPERT u4)
(define-constant FITNESS-PROFESSIONAL u5)

;; Workout types bitflags
(define-constant WORKOUT-CARDIO u1)      ;; 2^0
(define-constant WORKOUT-STRENGTH u2)    ;; 2^1
(define-constant WORKOUT-YOGA u4)        ;; 2^2
(define-constant WORKOUT-HIIT u8)        ;; 2^3
(define-constant WORKOUT-PILATES u16)    ;; 2^4
(define-constant WORKOUT-CROSSFIT u32)   ;; 2^5
(define-constant WORKOUT-SWIMMING u64)   ;; 2^6
(define-constant WORKOUT-RUNNING u128)   ;; 2^7

;; =======================================
;; DATA STRUCTURES
;; =======================================

;; User profile structure
(define-map user-profiles principal {
  display-name: (string-ascii 50),
  bio: (string-utf8 500),
  fitness-level: uint,                    ;; 1-5 scale
  preferred-workout-types: uint,          ;; Bitflags for workout preferences
  weekly-schedule: uint,                  ;; Bitflags for available days (0-6 = Mon-Sun)
  preferred-workout-times: uint,          ;; Bitflags for time slots (morning/afternoon/evening)
  fitness-goals: (string-utf8 1000),
  created-at: uint,
  updated-at: uint,
  is-active: bool,
  total-matches: uint
})

;; Match requests and connections
(define-map buddy-matches {requester: principal, target: principal} {
  status: uint,                           ;; 0=pending, 1=accepted, 2=declined, 3=ended
  requested-at: uint,
  responded-at: (optional uint),
  match-score: uint,                      ;; Compatibility score 0-100
  shared-workout-types: uint,
  shared-schedule: uint
})

;; Fitness progress tracking
(define-map user-progress {user: principal, week: uint} {
  workouts-completed: uint,
  total-workout-time: uint,               ;; In minutes
  workout-types-completed: uint,          ;; Bitflags
  goals-achieved: uint,                   ;; Number of goals met
  buddy-workouts: uint,                   ;; Workouts done with matched buddy
  notes: (string-utf8 500)
})

;; Weekly workout sessions with buddies
(define-map workout-sessions {session-id: uint} {
  participant-1: principal,
  participant-2: principal,
  workout-type: uint,
  scheduled-time: uint,
  duration-minutes: uint,
  completed: bool,
  created-at: uint,
  notes: (string-utf8 300)
})

;; =======================================
;; DATA VARIABLES
;; =======================================

(define-data-var next-session-id uint u1)
(define-data-var total-active-users uint u0)
(define-data-var total-successful-matches uint u0)

;; =======================================
;; PRIVATE HELPER FUNCTIONS
;; =======================================

;; Calculate compatibility score between two users
(define-private (calculate-match-score (user1 principal) (user2 principal))
  (let (
    (profile1 (unwrap! (map-get? user-profiles user1) u0))
    (profile2 (unwrap! (map-get? user-profiles user2) u0))
    (fitness-diff (if (>= (get fitness-level profile1) (get fitness-level profile2))
                     (- (get fitness-level profile1) (get fitness-level profile2))
                     (- (get fitness-level profile2) (get fitness-level profile1))))
    (workout-compatibility (bit-and (get preferred-workout-types profile1)
                                   (get preferred-workout-types profile2)))
    (schedule-compatibility (bit-and (get weekly-schedule profile1)
                                   (get weekly-schedule profile2)))
    (time-compatibility (bit-and (get preferred-workout-times profile1)
                                (get preferred-workout-times profile2)))
  )
  (+
    ;; Fitness level compatibility (max 25 points)
    (- u25 (* fitness-diff u5))
    ;; Workout type compatibility (max 30 points)
    (if (> workout-compatibility u0) u30 u0)
    ;; Schedule compatibility (max 30 points)
    (if (> schedule-compatibility u0) u30 u0)
    ;; Time preference compatibility (max 15 points)
    (if (> time-compatibility u0) u15 u0)
  ))
)

;; Validate fitness level
(define-private (is-valid-fitness-level (level uint))
  (and (>= level FITNESS-BEGINNER) (<= level FITNESS-PROFESSIONAL))
)

;; Validate workout types bitflag
(define-private (is-valid-workout-types (types uint))
  (<= types u255) ;; Max 8 workout types
)

;; Validate weekly schedule bitflag
(define-private (is-valid-schedule (schedule uint))
  (<= schedule u127) ;; 7 days max (2^7 - 1)
)

;; Get current week number
(define-private (get-current-week)
  (/ stacks-block-height u1008) ;; ~1 week in blocks
)

;; =======================================
;; PUBLIC PROFILE MANAGEMENT FUNCTIONS
;; =======================================

;; Create or update user profile
(define-public (create-profile
  (display-name (string-ascii 50))
  (bio (string-utf8 500))
  (fitness-level uint)
  (preferred-workout-types uint)
  (weekly-schedule uint)
  (preferred-workout-times uint)
  (fitness-goals (string-utf8 1000))
)
  (let (
    (current-block stacks-block-height)
    (existing-profile (map-get? user-profiles tx-sender))
  )
  (asserts! (is-valid-fitness-level fitness-level) ERR-INVALID-FITNESS-LEVEL)
  (asserts! (is-valid-workout-types preferred-workout-types) ERR-INVALID-WORKOUT-TYPE)
  (asserts! (is-valid-schedule weekly-schedule) ERR-INVALID-SCHEDULE)
  (asserts! (<= (len bio) MAX-BIO-LENGTH) ERR-INVALID-METRIC)
  (asserts! (<= (len fitness-goals) MAX-GOALS-LENGTH) ERR-INVALID-METRIC)

  (map-set user-profiles tx-sender {
    display-name: display-name,
    bio: bio,
    fitness-level: fitness-level,
    preferred-workout-types: preferred-workout-types,
    weekly-schedule: weekly-schedule,
    preferred-workout-times: preferred-workout-times,
    fitness-goals: fitness-goals,
    created-at: (match existing-profile
      profile (get created-at profile)
      current-block),
    updated-at: current-block,
    is-active: true,
    total-matches: (match existing-profile
      profile (get total-matches profile)
      u0)
  })

  ;; Increment active users count if new profile
  (if (is-none existing-profile)
    (var-set total-active-users (+ (var-get total-active-users) u1))
    true)

  (ok true))
)

;; Deactivate profile
(define-public (deactivate-profile)
  (let (
    (profile (unwrap! (map-get? user-profiles tx-sender) ERR-PROFILE-NOT-FOUND))
  )
  (map-set user-profiles tx-sender
    (merge profile {is-active: false, updated-at: stacks-block-height}))
  (var-set total-active-users (- (var-get total-active-users) u1))
  (ok true))
)

;; =======================================
;; BUDDY MATCHING FUNCTIONS
;; =======================================

;; Send match request to another user
(define-public (send-match-request (target principal))
  (let (
    (requester-profile (unwrap! (map-get? user-profiles tx-sender) ERR-PROFILE-NOT-FOUND))
    (target-profile (unwrap! (map-get? user-profiles target) ERR-PROFILE-NOT-FOUND))
    (match-key {requester: tx-sender, target: target})
    (reverse-key {requester: target, target: tx-sender})
    (compatibility-score (calculate-match-score tx-sender target))
  )
  (asserts! (not (is-eq tx-sender target)) ERR-CANNOT-MATCH-SELF)
  (asserts! (get is-active requester-profile) ERR-PROFILE-NOT-FOUND)
  (asserts! (get is-active target-profile) ERR-PROFILE-NOT-FOUND)
  (asserts! (is-none (map-get? buddy-matches match-key)) ERR-ALREADY-MATCHED)
  (asserts! (is-none (map-get? buddy-matches reverse-key)) ERR-ALREADY-MATCHED)

  (map-set buddy-matches match-key {
    status: u0, ;; pending
    requested-at: stacks-block-height,
    responded-at: none,
    match-score: compatibility-score,
    shared-workout-types: (bit-and (get preferred-workout-types requester-profile)
                                  (get preferred-workout-types target-profile)),
    shared-schedule: (bit-and (get weekly-schedule requester-profile)
                             (get weekly-schedule target-profile))
  })

  (ok compatibility-score))
)

;; Respond to match request
(define-public (respond-to-match (requester principal) (accept bool))
  (let (
    (match-key {requester: requester, target: tx-sender})
    (existing-match (unwrap! (map-get? buddy-matches match-key) ERR-MATCH-NOT-FOUND))
    (requester-profile (unwrap! (map-get? user-profiles requester) ERR-PROFILE-NOT-FOUND))
    (target-profile (unwrap! (map-get? user-profiles tx-sender) ERR-PROFILE-NOT-FOUND))
  )
  (asserts! (is-eq (get status existing-match) u0) ERR-MATCH-NOT-FOUND) ;; Must be pending

  ;; Update match status
  (map-set buddy-matches match-key
    (merge existing-match {
      status: (if accept u1 u2), ;; 1=accepted, 2=declined
      responded-at: (some stacks-block-height)
    }))

  ;; If accepted, update both users' match counts
  (if accept
    (begin
      (map-set user-profiles requester
        (merge requester-profile {total-matches: (+ (get total-matches requester-profile) u1)}))
      (map-set user-profiles tx-sender
        (merge target-profile {total-matches: (+ (get total-matches target-profile) u1)}))
      (var-set total-successful-matches (+ (var-get total-successful-matches) u1))
      (ok u1))
    (ok u2)))
)

;; =======================================
;; PROGRESS TRACKING FUNCTIONS
;; =======================================

;; Record weekly progress
(define-public (record-progress
  (workouts-completed uint)
  (total-workout-time uint)
  (workout-types-completed uint)
  (goals-achieved uint)
  (buddy-workouts uint)
  (notes (string-utf8 500))
)
  (let (
    (current-week (get-current-week))
    (progress-key {user: tx-sender, week: current-week})
  )
  (asserts! (is-some (map-get? user-profiles tx-sender)) ERR-PROFILE-NOT-FOUND)
  (asserts! (is-valid-workout-types workout-types-completed) ERR-INVALID-WORKOUT-TYPE)

  (map-set user-progress progress-key {
    workouts-completed: workouts-completed,
    total-workout-time: total-workout-time,
    workout-types-completed: workout-types-completed,
    goals-achieved: goals-achieved,
    buddy-workouts: buddy-workouts,
    notes: notes
  })

  (ok current-week))
)

;; Schedule workout session with buddy
(define-public (schedule-workout-session
  (buddy principal)
  (workout-type uint)
  (scheduled-time uint)
  (duration-minutes uint)
  (notes (string-utf8 300))
)
  (let (
    (session-id (var-get next-session-id))
    (match-key-1 {requester: tx-sender, target: buddy})
    (match-key-2 {requester: buddy, target: tx-sender})
    (match-1 (map-get? buddy-matches match-key-1))
    (match-2 (map-get? buddy-matches match-key-2))
    (is-matched (or
      (match match-1 match-data (is-eq (get status match-data) u1) false)
      (match match-2 match-data (is-eq (get status match-data) u1) false)
    ))
  )
  (asserts! (is-some (map-get? user-profiles tx-sender)) ERR-PROFILE-NOT-FOUND)
  (asserts! (is-some (map-get? user-profiles buddy)) ERR-PROFILE-NOT-FOUND)
  (asserts! (is-valid-workout-types workout-type) ERR-INVALID-WORKOUT-TYPE)
  (asserts! is-matched ERR-MATCH-NOT-FOUND)

  (map-set workout-sessions {session-id: session-id} {
    participant-1: tx-sender,
    participant-2: buddy,
    workout-type: workout-type,
    scheduled-time: scheduled-time,
    duration-minutes: duration-minutes,
    completed: false,
    created-at: stacks-block-height,
    notes: notes
  })

  (var-set next-session-id (+ session-id u1))
  (ok session-id))
)

;; =======================================
;; READ-ONLY FUNCTIONS
;; =======================================

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

;; Get match information
(define-read-only (get-match-info (requester principal) (target principal))
  (map-get? buddy-matches {requester: requester, target: target})
)

;; Get user's weekly progress
(define-read-only (get-user-progress (user principal) (week uint))
  (map-get? user-progress {user: user, week: week})
)

;; Get workout session details
(define-read-only (get-workout-session (session-id uint))
  (map-get? workout-sessions {session-id: session-id})
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-active-users: (var-get total-active-users),
    total-successful-matches: (var-get total-successful-matches),
    current-week: (get-current-week)
  }
)

;; Calculate potential match score between users
(define-read-only (get-potential-match-score (user1 principal) (user2 principal))
  (if (and (is-some (map-get? user-profiles user1))
           (is-some (map-get? user-profiles user2)))
    (ok (calculate-match-score user1 user2))
    ERR-PROFILE-NOT-FOUND)
)

;; Get user's current week progress
(define-read-only (get-current-week-progress (user principal))
  (map-get? user-progress {user: user, week: (get-current-week)})
)
