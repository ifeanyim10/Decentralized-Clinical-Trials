;; Decentralized Clinical Trials Smart Contract
;; Patient-owned trial participation with transparent results

;; Contract constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-phase (err u103))
(define-constant err-trial-not-active (err u104))
(define-constant err-already-enrolled (err u105))
(define-constant err-not-enrolled (err u106))
(define-constant err-insufficient-funds (err u107))
(define-constant err-trial-completed (err u108))
(define-constant err-invalid-data (err u109))
(define-constant err-withdrawal-failed (err u110))

;; Trial phases
(define-constant phase-preclinical u0)
(define-constant phase-1 u1)
(define-constant phase-2 u2)
(define-constant phase-3 u3)
(define-constant phase-4 u4)

;; Trial status
(define-constant status-recruiting u0)
(define-constant status-active u1)
(define-constant status-completed u2)
(define-constant status-terminated u3)

;; Data maps
(define-map trials
  { trial-id: uint }
  {
    sponsor: principal,
    title: (string-ascii 200),
    description: (string-ascii 500),
    phase: uint,
    status: uint,
    max-participants: uint,
    current-participants: uint,
    compensation-amount: uint,
    start-block: uint,
    end-block: uint,
    primary-endpoint: (string-ascii 200),
    secondary-endpoints: (string-ascii 500),
    inclusion-criteria: (string-ascii 500),
    exclusion-criteria: (string-ascii 500),
    data-hash: (buff 32),
    results-published: bool
  }
)

(define-map patient-enrollments
  { patient: principal, trial-id: uint }
  {
    enrollment-block: uint,
    consent-hash: (buff 32),
    compensation-claimed: bool,
    data-contributions: uint,
    withdrawal-block: (optional uint),
    completion-status: bool
  }
)

(define-map trial-data
  { trial-id: uint, data-point-id: uint }
  {
    patient: principal,
    data-hash: (buff 32),
    timestamp: uint,
    data-type: (string-ascii 50),
    verified: bool,
    verifier: (optional principal)
  }
)

(define-map patient-profiles
  { patient: principal }
  {
    age-range: uint,
    gender: (string-ascii 10),
    medical-history-hash: (buff 32),
    consent-preferences: uint,
    reputation-score: uint,
    total-trials: uint,
    active-trials: uint
  }
)

(define-map trial-investigators
  { trial-id: uint, investigator: principal }
  {
    role: (string-ascii 50),
    credentials-hash: (buff 32),
    authorized: bool
  }
)

(define-map trial-results
  { trial-id: uint }
  {
    primary-outcome: (string-ascii 500),
    secondary-outcomes: (string-ascii 1000),
    adverse-events: uint,
    completion-rate: uint,
    statistical-significance: bool,
    results-hash: (buff 32),
    publication-block: uint,
    peer-reviewed: bool
  }
)

;; Data variables
(define-data-var next-trial-id uint u1)
(define-data-var next-data-point-id uint u1)
(define-data-var platform-fee uint u50) ;; 0.5% in basis points
(define-data-var min-compensation uint u1000000) ;; 1 STX minimum

;; Authorization functions
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)

(define-private (is-trial-sponsor (trial-id uint))
  (match (map-get? trials { trial-id: trial-id })
    trial (is-eq tx-sender (get sponsor trial))
    false
  )
)

(define-private (is-authorized-investigator (trial-id uint))
  (match (map-get? trial-investigators { trial-id: trial-id, investigator: tx-sender })
    investigator (get authorized investigator)
    false
  )
)

;; Trial management functions
(define-public (create-trial 
  (title (string-ascii 200))
  (description (string-ascii 500))
  (phase uint)
  (max-participants uint)
  (compensation-amount uint)
  (duration-blocks uint)
  (primary-endpoint (string-ascii 200))
  (secondary-endpoints (string-ascii 500))
  (inclusion-criteria (string-ascii 500))
  (exclusion-criteria (string-ascii 500))
)
  (let
    (
      (trial-id (var-get next-trial-id))
      (current-block block-height)
    )
    (asserts! (>= compensation-amount (var-get min-compensation)) err-insufficient-funds)
    (asserts! (and (>= phase phase-preclinical) (<= phase phase-4)) err-invalid-phase)
    (asserts! (> max-participants u0) err-invalid-data)
    (asserts! (> duration-blocks u0) err-invalid-data)
    
    (map-set trials
      { trial-id: trial-id }
      {
        sponsor: tx-sender,
        title: title,
        description: description,
        phase: phase,
        status: status-recruiting,
        max-participants: max-participants,
        current-participants: u0,
        compensation-amount: compensation-amount,
        start-block: current-block,
        end-block: (+ current-block duration-blocks),
        primary-endpoint: primary-endpoint,
        secondary-endpoints: secondary-endpoints,
        inclusion-criteria: inclusion-criteria,
        exclusion-criteria: exclusion-criteria,
        data-hash: 0x0000000000000000000000000000000000000000000000000000000000000000,
        results-published: false
      }
    )
    
    (var-set next-trial-id (+ trial-id u1))
    (ok trial-id)
  )
)

(define-public (update-trial-status (trial-id uint) (new-status uint))
  (let
    (
      (trial (unwrap! (map-get? trials { trial-id: trial-id }) err-not-found))
    )
    (asserts! (is-trial-sponsor trial-id) err-unauthorized)
    (asserts! (<= new-status status-terminated) err-invalid-data)
    
    (map-set trials
      { trial-id: trial-id }
      (merge trial { status: new-status })
    )
    (ok true)
  )
)

(define-public (add-investigator 
  (trial-id uint) 
  (investigator principal) 
  (role (string-ascii 50))
  (credentials-hash (buff 32))
)
  (begin
    (asserts! (is-trial-sponsor trial-id) err-unauthorized)
    (map-set trial-investigators
      { trial-id: trial-id, investigator: investigator }
      {
        role: role,
        credentials-hash: credentials-hash,
        authorized: true
      }
    )
    (ok true)
  )
)

;; Patient enrollment functions
(define-public (enroll-patient (trial-id uint) (consent-hash (buff 32)))
  (let
    (
      (trial (unwrap! (map-get? trials { trial-id: trial-id }) err-not-found))
      (current-participants (get current-participants trial))
    )
    (asserts! (is-eq (get status trial) status-recruiting) err-trial-not-active)
    (asserts! (< current-participants (get max-participants trial)) err-invalid-data)
    (asserts! (is-none (map-get? patient-enrollments { patient: tx-sender, trial-id: trial-id })) err-already-enrolled)
    
    ;; Update patient profile
    (match (map-get? patient-profiles { patient: tx-sender })
      profile (map-set patient-profiles
        { patient: tx-sender }
        (merge profile { 
          total-trials: (+ (get total-trials profile) u1),
          active-trials: (+ (get active-trials profile) u1)
        })
      )
      ;; Create new profile if doesn't exist
      (map-set patient-profiles
        { patient: tx-sender }
        {
          age-range: u0,
          gender: "unknown",
          medical-history-hash: 0x0000000000000000000000000000000000000000000000000000000000000000,
          consent-preferences: u0,
          reputation-score: u100,
          total-trials: u1,
          active-trials: u1
        }
      )
    )
    
    ;; Record enrollment
    (map-set patient-enrollments
      { patient: tx-sender, trial-id: trial-id }
      {
        enrollment-block: block-height,
        consent-hash: consent-hash,
        compensation-claimed: false,
        data-contributions: u0,
        withdrawal-block: none,
        completion-status: false
      }
    )
    
    ;; Update trial participant count
    (map-set trials
      { trial-id: trial-id }
      (merge trial { current-participants: (+ current-participants u1) })
    )
    
    (ok true)
  )
)

(define-public (withdraw-from-trial (trial-id uint))
  (let
    (
      (enrollment (unwrap! (map-get? patient-enrollments { patient: tx-sender, trial-id: trial-id }) err-not-enrolled))
      (trial (unwrap! (map-get? trials { trial-id: trial-id }) err-not-found))
    )
    (asserts! (is-none (get withdrawal-block enrollment)) err-withdrawal-failed)
    
    ;; Update enrollment record
    (map-set patient-enrollments
      { patient: tx-sender, trial-id: trial-id }
      (merge enrollment { withdrawal-block: (some block-height) })
    )
    
    ;; Update patient profile
    (match (map-get? patient-profiles { patient: tx-sender })
      profile (begin
        (map-set patient-profiles
          { patient: tx-sender }
          (merge profile { active-trials: (- (get active-trials profile) u1) })
        )
        true
      )
      false
    )
    
    ;; Update trial participant count
    (map-set trials
      { trial-id: trial-id }
      (merge trial { current-participants: (- (get current-participants trial) u1) })
    )
    
    (ok true)
  )
)

;; Data submission functions
(define-public (submit-trial-data 
  (trial-id uint) 
  (data-hash (buff 32)) 
  (data-type (string-ascii 50))
)
  (let
    (
      (enrollment (unwrap! (map-get? patient-enrollments { patient: tx-sender, trial-id: trial-id }) err-not-enrolled))
      (data-point-id (var-get next-data-point-id))
    )
    (asserts! (is-none (get withdrawal-block enrollment)) err-not-enrolled)
    
    (map-set trial-data
      { trial-id: trial-id, data-point-id: data-point-id }
      {
        patient: tx-sender,
        data-hash: data-hash,
        timestamp: block-height,
        data-type: data-type,
        verified: false,
        verifier: none
      }
    )
    
    ;; Update enrollment data contributions
    (map-set patient-enrollments
      { patient: tx-sender, trial-id: trial-id }
      (merge enrollment { data-contributions: (+ (get data-contributions enrollment) u1) })
    )
    
    (var-set next-data-point-id (+ data-point-id u1))
    (ok data-point-id)
  )
)

(define-public (verify-trial-data (trial-id uint) (data-point-id uint))
  (let
    (
      (data-point (unwrap! (map-get? trial-data { trial-id: trial-id, data-point-id: data-point-id }) err-not-found))
    )
    (asserts! (or (is-trial-sponsor trial-id) (is-authorized-investigator trial-id)) err-unauthorized)
    
    (map-set trial-data
      { trial-id: trial-id, data-point-id: data-point-id }
      (merge data-point { 
        verified: true,
        verifier: (some tx-sender)
      })
    )
    (ok true)
  )
)

;; Results publication functions
(define-public (publish-trial-results 
  (trial-id uint)
  (primary-outcome (string-ascii 500))
  (secondary-outcomes (string-ascii 1000))
  (adverse-events uint)
  (completion-rate uint)
  (statistical-significance bool)
  (results-hash (buff 32))
)
  (let
    (
      (trial (unwrap! (map-get? trials { trial-id: trial-id }) err-not-found))
    )
    (asserts! (is-trial-sponsor trial-id) err-unauthorized)
    (asserts! (is-eq (get status trial) status-completed) err-trial-not-active)
    
    (map-set trial-results
      { trial-id: trial-id }
      {
        primary-outcome: primary-outcome,
        secondary-outcomes: secondary-outcomes,
        adverse-events: adverse-events,
        completion-rate: completion-rate,
        statistical-significance: statistical-significance,
        results-hash: results-hash,
        publication-block: block-height,
        peer-reviewed: false
      }
    )
    
    (map-set trials
      { trial-id: trial-id }
      (merge trial { results-published: true })
    )
    
    (ok true)
  )
)

;; Compensation functions
(define-public (claim-compensation (trial-id uint))
  (let
    (
      (enrollment (unwrap! (map-get? patient-enrollments { patient: tx-sender, trial-id: trial-id }) err-not-enrolled))
      (trial (unwrap! (map-get? trials { trial-id: trial-id }) err-not-found))
    )
    (asserts! (get completion-status enrollment) err-trial-not-active)
    (asserts! (not (get compensation-claimed enrollment)) err-unauthorized)
    (asserts! (> (get data-contributions enrollment) u0) err-invalid-data)
    
    ;; Update enrollment record
    (map-set patient-enrollments
      { patient: tx-sender, trial-id: trial-id }
      (merge enrollment { compensation-claimed: true })
    )
    
    ;; Transfer compensation (simplified - in real implementation would handle STX transfer)
    (ok (get compensation-amount trial))
  )
)

;; Read-only functions
(define-read-only (get-trial (trial-id uint))
  (map-get? trials { trial-id: trial-id })
)

(define-read-only (get-patient-enrollment (patient principal) (trial-id uint))
  (map-get? patient-enrollments { patient: patient, trial-id: trial-id })
)

(define-read-only (get-trial-data (trial-id uint) (data-point-id uint))
  (map-get? trial-data { trial-id: trial-id, data-point-id: data-point-id })
)

(define-read-only (get-patient-profile (patient principal))
  (map-get? patient-profiles { patient: patient })
)

(define-read-only (get-trial-results (trial-id uint))
  (map-get? trial-results { trial-id: trial-id })
)

(define-read-only (get-next-trial-id)
  (var-get next-trial-id)
)

(define-read-only (is-patient-enrolled (patient principal) (trial-id uint))
  (is-some (map-get? patient-enrollments { patient: patient, trial-id: trial-id }))
)