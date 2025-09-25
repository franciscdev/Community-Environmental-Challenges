;; Community Environmental Challenges Smart Contract
;; Gamified sustainability platform with token rewards

;; Define constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-balance (err u103))
(define-constant err-challenge-not-active (err u104))
(define-constant err-already-completed (err u105))
(define-constant err-invalid-evidence (err u106))
(define-constant err-unauthorized (err u107))

;; Define data variables
(define-data-var total-challenges uint u0)
(define-data-var total-participants uint u0)
(define-data-var reward-pool uint u0)

;; Define maps
(define-map challenges
  { challenge-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 500),
    reward-amount: uint,
    start-block: uint,
    end-block: uint,
    max-participants: uint,
    current-participants: uint,
    category: (string-ascii 50),
    difficulty: uint,
    is-active: bool,
    creator: principal
  }
)

(define-map user-profiles
  { user: principal }
  {
    total-points: uint,
    challenges-completed: uint,
    badges-earned: uint,
    level: uint,
    join-block: uint
  }
)

(define-map challenge-participants
  { challenge-id: uint, user: principal }
  {
    joined-block: uint,
    is-completed: bool,
    completion-block: (optional uint),
    evidence-hash: (optional (string-ascii 100)),
    reward-claimed: bool
  }
)

(define-map user-challenge-count
  { user: principal }
  { count: uint }
)

(define-map challenge-leaderboard
  { challenge-id: uint, rank: uint }
  {
    user: principal,
    completion-time: uint,
    points-earned: uint
  }
)

(define-map badges
  { badge-id: uint }
  {
    name: (string-ascii 50),
    description: (string-ascii 200),
    image-url: (string-ascii 200),
    requirement: uint
  }
)

(define-map user-badges
  { user: principal, badge-id: uint }
  { earned-block: uint }
)

;; Initialize default badges
(map-set badges { badge-id: u1 } {
  name: "Green Starter",
  description: "Complete your first environmental challenge",
  image-url: "ipfs://badge1hash",
  requirement: u1
})

(map-set badges { badge-id: u2 } {
  name: "Eco Warrior",
  description: "Complete 5 environmental challenges",
  image-url: "ipfs://badge2hash",
  requirement: u5
})

(map-set badges { badge-id: u3 } {
  name: "Planet Guardian",
  description: "Complete 25 environmental challenges",
  image-url: "ipfs://badge3hash",
  requirement: u25
})

;; Public functions

;; Create a new environmental challenge
(define-public (create-challenge 
  (title (string-ascii 100))
  (description (string-ascii 500))
  (reward-amount uint)
  (duration-blocks uint)
  (max-participants uint)
  (category (string-ascii 50))
  (difficulty uint))
  (let
    (
      (challenge-id (+ (var-get total-challenges) u1))
      (start-block block-height)
      (end-block (+ block-height duration-blocks))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> reward-amount u0) (err u108))
    (asserts! (> duration-blocks u0) (err u109))
    (asserts! (> max-participants u0) (err u110))
    (asserts! (<= difficulty u5) (err u111))
    
    (map-set challenges
      { challenge-id: challenge-id }
      {
        title: title,
        description: description,
        reward-amount: reward-amount,
        start-block: start-block,
        end-block: end-block,
        max-participants: max-participants,
        current-participants: u0,
        category: category,
        difficulty: difficulty,
        is-active: true,
        creator: tx-sender
      }
    )
    
    (var-set total-challenges challenge-id)
    (ok challenge-id)
  )
)

;; Join an environmental challenge
(define-public (join-challenge (challenge-id uint))
  (let
    (
      (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) err-not-found))
      (user-count (default-to u0 (get count (map-get? user-challenge-count { user: tx-sender }))))
    )
    (asserts! (get is-active challenge) err-challenge-not-active)
    (asserts! (< block-height (get end-block challenge)) err-challenge-not-active)
    (asserts! (< (get current-participants challenge) (get max-participants challenge)) (err u112))
    (asserts! (is-none (map-get? challenge-participants { challenge-id: challenge-id, user: tx-sender })) err-already-exists)
    
    ;; Create user profile if doesn't exist
    (if (is-none (map-get? user-profiles { user: tx-sender }))
      (begin
        (map-set user-profiles
          { user: tx-sender }
          {
            total-points: u0,
            challenges-completed: u0,
            badges-earned: u0,
            level: u1,
            join-block: block-height
          }
        )
        (var-set total-participants (+ (var-get total-participants) u1))
      )
      true
    )
    
    ;; Add participant to challenge
    (map-set challenge-participants
      { challenge-id: challenge-id, user: tx-sender }
      {
        joined-block: block-height,
        is-completed: false,
        completion-block: none,
        evidence-hash: none,
        reward-claimed: false
      }
    )
    
    ;; Update challenge participant count
    (map-set challenges
      { challenge-id: challenge-id }
      (merge challenge { current-participants: (+ (get current-participants challenge) u1) })
    )
    
    ;; Update user challenge count
    (map-set user-challenge-count
      { user: tx-sender }
      { count: (+ user-count u1) }
    )
    
    (ok true)
  )
)

;; Submit challenge completion with evidence
(define-public (submit-completion 
  (challenge-id uint)
  (evidence-hash (string-ascii 100)))
  (let
    (
      (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) err-not-found))
      (participation (unwrap! (map-get? challenge-participants { challenge-id: challenge-id, user: tx-sender }) err-not-found))
      (user-profile (unwrap! (map-get? user-profiles { user: tx-sender }) err-not-found))
    )
    (asserts! (get is-active challenge) err-challenge-not-active)
    (asserts! (< block-height (get end-block challenge)) err-challenge-not-active)
    (asserts! (not (get is-completed participation)) err-already-completed)
    (asserts! (> (len evidence-hash) u0) err-invalid-evidence)
    
    ;; Calculate points based on difficulty and completion time
    (let
      (
        (base-points (* (get difficulty challenge) u100))
        (time-bonus (if (< block-height (+ (get start-block challenge) (/ (- (get end-block challenge) (get start-block challenge)) u2)))
                      u50
                      u0))
        (total-points (+ base-points time-bonus))
      )
      
      ;; Update participation record
      (map-set challenge-participants
        { challenge-id: challenge-id, user: tx-sender }
        (merge participation {
          is-completed: true,
          completion-block: (some block-height),
          evidence-hash: (some evidence-hash)
        })
      )
      
      ;; Update user profile
      (map-set user-profiles
        { user: tx-sender }
        (merge user-profile {
          total-points: (+ (get total-points user-profile) total-points),
          challenges-completed: (+ (get challenges-completed user-profile) u1),
          level: (calculate-level (+ (get total-points user-profile) total-points))
        })
      )
      
      ;; Check and award badges
      (try! (check-and-award-badges tx-sender (+ (get challenges-completed user-profile) u1)))
      
      (ok total-points)
    )
  )
)

;; Claim reward tokens for completed challenge
(define-public (claim-reward (challenge-id uint))
  (let
    (
      (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) err-not-found))
      (participation (unwrap! (map-get? challenge-participants { challenge-id: challenge-id, user: tx-sender }) err-not-found))
    )
    (asserts! (get is-completed participation) (err u113))
    (asserts! (not (get reward-claimed participation)) err-already-exists)
    (asserts! (>= (var-get reward-pool) (get reward-amount challenge)) err-insufficient-balance)
    
    ;; Update participation to mark reward as claimed
    (map-set challenge-participants
      { challenge-id: challenge-id, user: tx-sender }
      (merge participation { reward-claimed: true })
    )
    
    ;; Deduct from reward pool
    (var-set reward-pool (- (var-get reward-pool) (get reward-amount challenge)))
    
    ;; Transfer tokens (simplified - in production would use fungible tokens)
    (ok (get reward-amount challenge))
  )
)

;; Fund the reward pool
(define-public (fund-reward-pool (amount uint))
  (begin
    (asserts! (> amount u0) (err u114))
    (var-set reward-pool (+ (var-get reward-pool) amount))
    (ok true)
  )
)

;; Deactivate a challenge (admin only)
(define-public (deactivate-challenge (challenge-id uint))
  (let
    (
      (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get is-active challenge) (err u115))
    
    (map-set challenges
      { challenge-id: challenge-id }
      (merge challenge { is-active: false })
    )
    
    (ok true)
  )
)

;; Private functions

;; Calculate user level based on total points
(define-private (calculate-level (points uint))
  (if (>= points u10000)
    u10
    (if (>= points u5000)
      u9
      (if (>= points u2500)
        u8
        (if (>= points u1000)
          u7
          (if (>= points u500)
            u6
            (if (>= points u250)
              u5
              (if (>= points u100)
                u4
                (if (>= points u50)
                  u3
                  (if (>= points u20)
                    u2
                    u1))))))))))

;; Check and award badges based on achievements
(define-private (check-and-award-badges (user principal) (completed-challenges uint))
  (begin
    ;; Green Starter badge (1 challenge)
    (if (and (>= completed-challenges u1) 
             (is-none (map-get? user-badges { user: user, badge-id: u1 })))
      (begin
        (map-set user-badges { user: user, badge-id: u1 } { earned-block: block-height })
        (let ((profile (unwrap! (map-get? user-profiles { user: user }) err-not-found)))
          (map-set user-profiles
            { user: user }
            (merge profile { badges-earned: (+ (get badges-earned profile) u1) })
          )
        )
      )
      true
    )
    
    ;; Eco Warrior badge (5 challenges)
    (if (and (>= completed-challenges u5)
             (is-none (map-get? user-badges { user: user, badge-id: u2 })))
      (begin
        (map-set user-badges { user: user, badge-id: u2 } { earned-block: block-height })
        (let ((profile (unwrap! (map-get? user-profiles { user: user }) err-not-found)))
          (map-set user-profiles
            { user: user }
            (merge profile { badges-earned: (+ (get badges-earned profile) u1) })
          )
        )
      )
      true
    )
    
    ;; Planet Guardian badge (25 challenges)
    (if (and (>= completed-challenges u25)
             (is-none (map-get? user-badges { user: user, badge-id: u3 })))
      (begin
        (map-set user-badges { user: user, badge-id: u3 } { earned-block: block-height })
        (let ((profile (unwrap! (map-get? user-profiles { user: user }) err-not-found)))
          (map-set user-profiles
            { user: user }
            (merge profile { badges-earned: (+ (get badges-earned profile) u1) })
          )
        )
      )
      true
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get challenge details
(define-read-only (get-challenge (challenge-id uint))
  (map-get? challenges { challenge-id: challenge-id })
)

;; Get user profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

;; Get user participation in specific challenge
(define-read-only (get-user-participation (challenge-id uint) (user principal))
  (map-get? challenge-participants { challenge-id: challenge-id, user: user })
)

;; Get total number of challenges
(define-read-only (get-total-challenges)
  (var-get total-challenges)
)

;; Get total participants
(define-read-only (get-total-participants)
  (var-get total-participants)
)

;; Get reward pool balance
(define-read-only (get-reward-pool)
  (var-get reward-pool)
)

;; Check if user has specific badge
(define-read-only (has-badge (user principal) (badge-id uint))
  (is-some (map-get? user-badges { user: user, badge-id: badge-id }))
)

;; Get badge information
(define-read-only (get-badge (badge-id uint))
  (map-get? badges { badge-id: badge-id })
)

;; Get user's active challenges
(define-read-only (get-user-active-challenges (user principal))
  (let
    (
      (user-count (default-to u0 (get count (map-get? user-challenge-count { user: user }))))
    )
    user-count
  )
)

;; Check if challenge is still active and accepting participants
(define-read-only (is-challenge-joinable (challenge-id uint))
  (match (map-get? challenges { challenge-id: challenge-id })
    challenge (and 
                (get is-active challenge)
                (< block-height (get end-block challenge))
                (< (get current-participants challenge) (get max-participants challenge)))
    false
  )
)

;; Calculate potential reward for a challenge
(define-read-only (calculate-potential-reward (challenge-id uint))
  (match (map-get? challenges { challenge-id: challenge-id })
    challenge (let
                (
                  (base-reward (get reward-amount challenge))
                  (difficulty-multiplier (get difficulty challenge))
                )
                (* base-reward difficulty-multiplier))
    u0
  )
)

;; Get leaderboard for specific challenge
(define-read-only (get-challenge-leaderboard (challenge-id uint) (rank uint))
  (map-get? challenge-leaderboard { challenge-id: challenge-id, rank: rank })
)

;; Administrative functions

;; Update challenge status
(define-public (update-challenge-status (challenge-id uint) (is-active bool))
  (let
    (
      (challenge (unwrap! (map-get? challenges { challenge-id: challenge-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set challenges
      { challenge-id: challenge-id }
      (merge challenge { is-active: is-active })
    )
    
    (ok true)
  )
)

;; Emergency withdraw from reward pool (admin only)
(define-public (emergency-withdraw (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get reward-pool)) err-insufficient-balance)
    (var-set reward-pool (- (var-get reward-pool) amount))
    (ok amount)
  )
)

;; Validate challenge completion (admin function for disputed cases)
(define-public (validate-completion 
  (challenge-id uint)
  (user principal)
  (is-valid bool))
  (let
    (
      (participation (unwrap! (map-get? challenge-participants { challenge-id: challenge-id, user: user }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get is-completed participation) (err u116))
    
    (if is-valid
      (ok true)
      (begin
        ;; Invalidate completion
        (map-set challenge-participants
          { challenge-id: challenge-id, user: user }
          (merge participation {
            is-completed: false,
            completion-block: none,
            evidence-hash: none
          })
        )
        (ok false)
      )
    )
  )
)

;; Get contract statistics
(define-read-only (get-contract-stats)
  {
    total-challenges: (var-get total-challenges),
    total-participants: (var-get total-participants),
    reward-pool: (var-get reward-pool)
  }
)