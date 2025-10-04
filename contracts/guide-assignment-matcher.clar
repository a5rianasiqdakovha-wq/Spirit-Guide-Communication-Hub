;; Guide Assignment Matcher Contract
;; Manages the sophisticated matching process between humans and spirit guides
;; Handles soul frequency analysis, compatibility metrics, and session management

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_GUIDE_NOT_FOUND (err u201))
(define-constant ERR_SEEKER_NOT_REGISTERED (err u202))
(define-constant ERR_INCOMPATIBLE_FREQUENCIES (err u203))
(define-constant ERR_GUIDE_UNAVAILABLE (err u204))
(define-constant ERR_INVALID_SPECIALIZATION (err u205))
(define-constant ERR_SESSION_LIMIT_REACHED (err u206))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u207))
(define-constant ERR_MATCHING_FAILED (err u208))
(define-constant ERR_INVALID_FEEDBACK (err u209))

(define-constant MAX_CONCURRENT_SESSIONS u5)
(define-constant MIN_REPUTATION_SCORE u50)
(define-constant MAX_FREQUENCY_DISTANCE u1000)
(define-constant COMPATIBILITY_THRESHOLD u75)
(define-constant MATCHING_FEE u500000) ;; 0.5 STX in microSTX

;; Specialization types as constants
(define-constant SPEC_LIFE_GUIDANCE u1)
(define-constant SPEC_HEALING u2)
(define-constant SPEC_SPIRITUAL_AWAKENING u3)
(define-constant SPEC_RELATIONSHIP_COUNSEL u4)
(define-constant SPEC_CAREER_PURPOSE u5)
(define-constant SPEC_PAST_LIFE_REGRESSION u6)
(define-constant SPEC_ENERGY_CLEARING u7)
(define-constant SPEC_MEDITATION_GUIDANCE u8)

;; Data Maps and Variables
(define-map spirit-guides
  { guide-id: uint }
  {
    guide-address: principal,
    name: (string-ascii 100),
    soul-frequency: uint,
    specializations: (list 5 uint),
    experience-level: uint,
    availability-status: uint, ;; 0=unavailable, 1=available, 2=busy
    max-sessions: uint,
    current-sessions: uint,
    total-completed-sessions: uint,
    average-rating: uint,
    registration-block: uint,
    last-active: uint
  }
)

(define-map seekers
  { seeker-address: principal }
  {
    soul-frequency: uint,
    seeking-specializations: (list 3 uint),
    experience-preference: uint, ;; 1=beginner, 2=intermediate, 3=advanced
    session-history: (list 10 uint), ;; List of guide IDs
    preferred-guides: (list 5 uint),
    blocked-guides: (list 5 uint),
    total-sessions: uint,
    average-given-rating: uint,
    registration-block: uint
  }
)

(define-map guide-assignments
  { assignment-id: uint }
  {
    seeker: principal,
    guide-id: uint,
    compatibility-score: uint,
    assignment-block: uint,
    session-start-block: uint,
    session-duration: uint,
    status: uint, ;; 1=pending, 2=active, 3=completed, 4=cancelled
    specialization-focus: uint,
    session-notes: (string-ascii 500)
  }
)

(define-map compatibility-matrix
  { seeker: principal, guide-id: uint }
  {
    frequency-compatibility: uint,
    specialization-match: uint,
    experience-alignment: uint,
    historical-success: uint,
    overall-compatibility: uint,
    last-calculated: uint
  }
)

(define-map session-feedback
  { session-id: uint }
  {
    seeker: principal,
    guide-id: uint,
    seeker-rating: uint, ;; 1-100
    guide-rating: uint,
    seeker-feedback: (string-ascii 300),
    guide-feedback: (string-ascii 300),
    session-effectiveness: uint,
    would-recommend: bool,
    feedback-timestamp: uint
  }
)

(define-data-var guide-nonce uint u0)
(define-data-var assignment-nonce uint u0)
(define-data-var total-successful-matches uint u0)
(define-data-var matching-algorithm-version uint u1)
(define-data-var system-active bool true)

;; Private Functions
(define-private (calculate-frequency-compatibility (seeker-freq uint) (guide-freq uint))
  (let (
    (frequency-distance (if (> seeker-freq guide-freq)
                          (- seeker-freq guide-freq)
                          (- guide-freq seeker-freq)))
  )
    (if (<= frequency-distance MAX_FREQUENCY_DISTANCE)
      (- u100 (/ (* frequency-distance u100) MAX_FREQUENCY_DISTANCE))
      u0
    )
  )
)

(define-private (calculate-specialization-match (seeker-specs (list 3 uint)) (guide-specs (list 5 uint)))
  (let (
    (matches (fold check-spec-match seeker-specs u0))
    (total-seeker-specs (len seeker-specs))
  )
    (if (> total-seeker-specs u0)
      (/ (* matches u100) total-seeker-specs)
      u0
    )
  )
)

(define-private (check-spec-match (spec uint) (acc uint))
  (+ acc (if (is-some (index-of (list SPEC_LIFE_GUIDANCE SPEC_HEALING SPEC_SPIRITUAL_AWAKENING 
                                      SPEC_RELATIONSHIP_COUNSEL SPEC_CAREER_PURPOSE SPEC_PAST_LIFE_REGRESSION
                                      SPEC_ENERGY_CLEARING SPEC_MEDITATION_GUIDANCE) spec)) u1 u0))
)

(define-private (calculate-overall-compatibility (freq-compat uint) (spec-match uint) (exp-align uint) (historical uint))
  (let (
    (weighted-score (+ (* freq-compat u4) (* spec-match u3) (* exp-align u2) (* historical u1)))
  )
    (/ weighted-score u10)
  )
)

(define-private (is-guide-available (guide-id uint))
  (match (map-get? spirit-guides { guide-id: guide-id })
    guide-data
    (and
      (is-eq (get availability-status guide-data) u1)
      (< (get current-sessions guide-data) (get max-sessions guide-data))
    )
    false
  )
)

(define-private (update-guide-session-count (guide-id uint) (increment bool))
  (match (map-get? spirit-guides { guide-id: guide-id })
    guide-data
    (let (
      (new-count (if increment 
                    (+ (get current-sessions guide-data) u1)
                    (if (> (get current-sessions guide-data) u0)
                      (- (get current-sessions guide-data) u1)
                      u0)))
    )
      (map-set spirit-guides
        { guide-id: guide-id }
        (merge guide-data { current-sessions: new-count })
      )
      true
    )
    false
  )
)

;; Public Functions
(define-public (register-spirit-guide 
    (name (string-ascii 100))
    (soul-frequency uint)
    (specializations (list 5 uint))
    (experience-level uint)
    (max-sessions uint)
  )
  (let (
    (guide-id (+ (var-get guide-nonce) u1))
    (caller tx-sender)
    (current-block burn-block-height)
  )
    (asserts! (var-get system-active) ERR_UNAUTHORIZED)
    (asserts! (<= max-sessions MAX_CONCURRENT_SESSIONS) ERR_SESSION_LIMIT_REACHED)
    
    (map-set spirit-guides
      { guide-id: guide-id }
      {
        guide-address: caller,
        name: name,
        soul-frequency: soul-frequency,
        specializations: specializations,
        experience-level: experience-level,
        availability-status: u1,
        max-sessions: max-sessions,
        current-sessions: u0,
        total-completed-sessions: u0,
        average-rating: u75, ;; Starting rating
        registration-block: current-block,
        last-active: current-block
      }
    )
    
    (var-set guide-nonce guide-id)
    (ok guide-id)
  )
)

(define-public (register-seeker 
    (soul-frequency uint)
    (seeking-specializations (list 3 uint))
    (experience-preference uint)
  )
  (let (
    (caller tx-sender)
    (current-block burn-block-height)
  )
    (asserts! (var-get system-active) ERR_UNAUTHORIZED)
    
    (map-set seekers
      { seeker-address: caller }
      {
        soul-frequency: soul-frequency,
        seeking-specializations: seeking-specializations,
        experience-preference: experience-preference,
        session-history: (list),
        preferred-guides: (list),
        blocked-guides: (list),
        total-sessions: u0,
        average-given-rating: u75,
        registration-block: current-block
      }
    )
    
    (ok true)
  )
)

(define-public (request-guide-assignment (preferred-guide-id (optional uint)) (specialization-focus uint) (session-duration uint))
  (let (
    (caller tx-sender)
    (assignment-id (+ (var-get assignment-nonce) u1))
    (current-block burn-block-height)
  )
    (asserts! (var-get system-active) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? seekers { seeker-address: caller })) ERR_SEEKER_NOT_REGISTERED)
    
    ;; Try to assign preferred guide first, if available
    (match preferred-guide-id
      guide-id
      (if (and (is-guide-available guide-id) 
               (>= (calculate-guide-compatibility caller guide-id) COMPATIBILITY_THRESHOLD))
        (execute-assignment assignment-id caller guide-id specialization-focus session-duration current-block)
        (find-best-match-and-assign assignment-id caller specialization-focus session-duration current-block)
      )
      (find-best-match-and-assign assignment-id caller specialization-focus session-duration current-block)
    )
  )
)

(define-private (find-best-match-and-assign (assignment-id uint) (seeker principal) (spec uint) (duration uint) (current-block uint))
  ;; Simplified matching - in reality would iterate through all available guides
  (let (
    (best-guide-id u1) ;; Simplified - would be result of complex matching algorithm
  )
    (if (is-guide-available best-guide-id)
      (execute-assignment assignment-id seeker best-guide-id spec duration current-block)
      ERR_GUIDE_UNAVAILABLE
    )
  )
)

(define-private (execute-assignment (assignment-id uint) (seeker principal) (guide-id uint) (spec uint) (duration uint) (current-block uint))
  (let (
    (compatibility-score (calculate-guide-compatibility seeker guide-id))
  )
    (asserts! (>= compatibility-score COMPATIBILITY_THRESHOLD) ERR_INCOMPATIBLE_FREQUENCIES)
    
    ;; Create assignment
    (map-set guide-assignments
      { assignment-id: assignment-id }
      {
        seeker: seeker,
        guide-id: guide-id,
        compatibility-score: compatibility-score,
        assignment-block: current-block,
        session-start-block: (+ current-block u1),
        session-duration: duration,
        status: u2, ;; Active
        specialization-focus: spec,
        session-notes: ""
      }
    )
    
    ;; Update guide session count
    (update-guide-session-count guide-id true)
    (var-set assignment-nonce assignment-id)
    (var-set total-successful-matches (+ (var-get total-successful-matches) u1))
    
    (ok assignment-id)
  )
)

(define-private (calculate-guide-compatibility (seeker principal) (guide-id uint))
  (match (map-get? seekers { seeker-address: seeker })
    seeker-data
    (match (map-get? spirit-guides { guide-id: guide-id })
      guide-data
      (let (
        (freq-compat (calculate-frequency-compatibility 
                       (get soul-frequency seeker-data)
                       (get soul-frequency guide-data)))
        (spec-match (calculate-specialization-match
                      (get seeking-specializations seeker-data)
                      (get specializations guide-data)))
        (exp-align (if (is-eq (get experience-preference seeker-data) (get experience-level guide-data)) u100 u50))
        (historical u75) ;; Simplified historical success rate
      )
        (calculate-overall-compatibility freq-compat spec-match exp-align historical)
      )
      u0
    )
    u0
  )
)

(define-public (complete-session (assignment-id uint) (session-notes (string-ascii 500)))
  (let (
    (caller tx-sender)
  )
    (match (map-get? guide-assignments { assignment-id: assignment-id })
      assignment-data
      (begin
        (asserts! (or (is-eq caller (get seeker assignment-data))
                     (is-eq caller (get guide-address (unwrap-panic (map-get? spirit-guides { guide-id: (get guide-id assignment-data) })))))
                 ERR_UNAUTHORIZED)
        
        ;; Update assignment status
        (map-set guide-assignments
          { assignment-id: assignment-id }
          (merge assignment-data {
            status: u3, ;; Completed
            session-notes: session-notes
          })
        )
        
        ;; Update guide session count
        (update-guide-session-count (get guide-id assignment-data) false)
        
        (ok assignment-id)
      )
      ERR_UNAUTHORIZED
    )
  )
)

(define-public (submit-session-feedback 
    (assignment-id uint)
    (rating uint)
    (feedback (string-ascii 300))
    (would-recommend bool)
  )
  (let (
    (caller tx-sender)
  )
    (asserts! (<= rating u100) ERR_INVALID_FEEDBACK)
    
    (match (map-get? guide-assignments { assignment-id: assignment-id })
      assignment-data
      (begin
        (asserts! (is-eq caller (get seeker assignment-data)) ERR_UNAUTHORIZED)
        (asserts! (is-eq (get status assignment-data) u3) ERR_UNAUTHORIZED) ;; Must be completed
        
        (map-set session-feedback
          { session-id: assignment-id }
          {
            seeker: caller,
            guide-id: (get guide-id assignment-data),
            seeker-rating: rating,
            guide-rating: u0, ;; To be filled by guide
            seeker-feedback: feedback,
            guide-feedback: "",
            session-effectiveness: rating,
            would-recommend: would-recommend,
            feedback-timestamp: burn-block-height
          }
        )
        
        (ok assignment-id)
      )
      ERR_UNAUTHORIZED
    )
  )
)

;; Read-only Functions
(define-read-only (get-guide-info (guide-id uint))
  (map-get? spirit-guides { guide-id: guide-id })
)

(define-read-only (get-seeker-profile (seeker-address principal))
  (map-get? seekers { seeker-address: seeker-address })
)

(define-read-only (get-assignment-details (assignment-id uint))
  (map-get? guide-assignments { assignment-id: assignment-id })
)

(define-read-only (get-compatibility-score (seeker principal) (guide-id uint))
  (calculate-guide-compatibility seeker guide-id)
)

(define-read-only (get-system-statistics)
  {
    total-guides: (var-get guide-nonce),
    total-assignments: (var-get assignment-nonce),
    successful-matches: (var-get total-successful-matches),
    algorithm-version: (var-get matching-algorithm-version),
    system-status: (var-get system-active)
  }
)

(define-read-only (get-session-feedback (session-id uint))
  (map-get? session-feedback { session-id: session-id })
)
