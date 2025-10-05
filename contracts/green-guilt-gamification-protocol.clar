;; title: green-guilt-gamification-protocol
;; version: 1.0.0
;; summary: Converts environmental anxiety into engagement metrics and NFT rewards
;; description: A comprehensive gamification system that transforms environmental guilt
;;              into actionable engagement through rewards, achievements, and community features.

;; traits
;; No cross-contract calls or trait usage as per requirements

;; token definitions
(define-non-fungible-token eco-achievement-nft uint)
(define-fungible-token eco-guilt-points)
(define-fungible-token carbon-credit-tokens)

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-INVALID-USER (err u101))
(define-constant ERR-INSUFFICIENT-POINTS (err u102))
(define-constant ERR-NFT-NOT-FOUND (err u103))
(define-constant ERR-ALREADY-CLAIMED (err u104))
(define-constant ERR-INVALID-ACTIVITY (err u105))
(define-constant ERR-NEGATIVE-VALUE (err u106))
(define-constant ERR-MAX-ACHIEVEMENTS (err u107))

;; Activity types for environmental actions
(define-constant ACTIVITY-ENERGY-SAVE u1)
(define-constant ACTIVITY-TRANSPORT-ECO u2)
(define-constant ACTIVITY-WASTE-REDUCE u3)
(define-constant ACTIVITY-RENEWABLE-USE u4)
(define-constant ACTIVITY-EDUCATION u5)
(define-constant ACTIVITY-COMMUNITY u6)

;; Achievement levels
(define-constant LEVEL-BRONZE u1)
(define-constant LEVEL-SILVER u2)
(define-constant LEVEL-GOLD u3)
(define-constant LEVEL-PLATINUM u4)
(define-constant LEVEL-DIAMOND u5)

;; Point rewards for activities
(define-constant POINTS-ENERGY-SAVE u50)
(define-constant POINTS-TRANSPORT-ECO u75)
(define-constant POINTS-WASTE-REDUCE u25)
(define-constant POINTS-RENEWABLE-USE u100)
(define-constant POINTS-EDUCATION u30)
(define-constant POINTS-COMMUNITY u150)

;; data vars
(define-data-var next-achievement-id uint u1)
(define-data-var total-participants uint u0)
(define-data-var total-guilt-converted uint u0)
(define-data-var total-carbon-credits uint u0)
(define-data-var guilt-conversion-rate uint u10) ;; 10 guilt points = 1 carbon credit
(define-data-var achievement-threshold-bronze uint u100)
(define-data-var achievement-threshold-silver uint u500)
(define-data-var achievement-threshold-gold uint u1000)
(define-data-var achievement-threshold-platinum uint u5000)
(define-data-var achievement-threshold-diamond uint u10000)

;; data maps
(define-map user-profiles
  { user: principal }
  {
    total-guilt-points: uint,
    total-carbon-credits: uint,
    environmental-score: uint,
    achievement-count: uint,
    registration-block: uint,
    last-activity-block: uint,
    current-streak: uint,
    max-streak: uint
  }
)

(define-map user-activities
  { user: principal, activity-id: uint }
  {
    activity-type: uint,
    guilt-points-earned: uint,
    carbon-impact: uint,
    timestamp: uint,
    verified: bool,
    description: (string-ascii 256)
  }
)

(define-map achievement-metadata
  { achievement-id: uint }
  {
    owner: principal,
    achievement-level: uint,
    activity-type: uint,
    guilt-points-required: uint,
    mint-block: uint,
    title: (string-ascii 64),
    description: (string-ascii 256)
  }
)

(define-map leaderboard-entries
  { rank: uint }
  {
    user: principal,
    total-points: uint,
    environmental-score: uint,
    achievement-count: uint
  }
)

(define-map daily-challenges
  { challenge-date: uint }
  {
    activity-type: uint,
    points-multiplier: uint,
    participants: uint,
    completed: uint,
    description: (string-ascii 256)
  }
)

(define-map user-challenge-participation
  { user: principal, challenge-date: uint }
  {
    completed: bool,
    points-earned: uint,
    completion-block: uint
  }
)

;; public functions

;; Register a new user in the eco-guilt system
(define-public (register-user)
  (let (
    (caller tx-sender)
    (current-block burn-block-height)
  )
    (asserts! (is-none (map-get? user-profiles { user: caller })) ERR-ALREADY-CLAIMED)
    (map-set user-profiles
      { user: caller }
      {
        total-guilt-points: u0,
        total-carbon-credits: u0,
        environmental-score: u0,
        achievement-count: u0,
        registration-block: current-block,
        last-activity-block: current-block,
        current-streak: u0,
        max-streak: u0
      }
    )
    (var-set total-participants (+ (var-get total-participants) u1))
    (ft-mint? eco-guilt-points u100 caller) ;; Welcome bonus
  )
)

;; Record environmental activity and earn guilt points
(define-public (record-environmental-activity (activity-type uint) (carbon-impact uint) (description (string-ascii 256)))
  (let (
    (caller tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: caller }) ERR-INVALID-USER))
    (activity-points (get-activity-points activity-type))
    (new-activity-id (+ (get last-activity-block user-profile) u1))
  )
    (asserts! (> activity-points u0) ERR-INVALID-ACTIVITY)
    (asserts! (<= carbon-impact u10000) ERR-NEGATIVE-VALUE) ;; Reasonable carbon impact limit
    
    ;; Record the activity
    (map-set user-activities
      { user: caller, activity-id: new-activity-id }
      {
        activity-type: activity-type,
        guilt-points-earned: activity-points,
        carbon-impact: carbon-impact,
        timestamp: burn-block-height,
        verified: false,
        description: description
      }
    )
    
    ;; Update user profile
    (let (
      (new-guilt-points (+ (get total-guilt-points user-profile) activity-points))
      (new-env-score (+ (get environmental-score user-profile) (+ activity-points carbon-impact)))
      (streak (calculate-streak caller))
    )
      (map-set user-profiles
        { user: caller }
        (merge user-profile {
          total-guilt-points: new-guilt-points,
          environmental-score: new-env-score,
          last-activity-block: burn-block-height,
          current-streak: (get current-streak streak),
          max-streak: (get max-streak streak)
        })
      )
      
      ;; Mint guilt points as fungible tokens
      (try! (ft-mint? eco-guilt-points activity-points caller))
      
      ;; Check for achievement eligibility
      (try! (check-and-mint-achievement caller new-guilt-points activity-type))
      
      (ok activity-points)
    )
  )
)

;; Convert guilt points to carbon credit tokens
(define-public (convert-guilt-to-carbon-credits (guilt-amount uint))
  (let (
    (caller tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: caller }) ERR-INVALID-USER))
    (conversion-rate (var-get guilt-conversion-rate))
    (carbon-credits (/ guilt-amount conversion-rate))
  )
    (asserts! (>= (get total-guilt-points user-profile) guilt-amount) ERR-INSUFFICIENT-POINTS)
    (asserts! (> carbon-credits u0) ERR-NEGATIVE-VALUE)
    
    ;; Burn guilt points and mint carbon credits
    (try! (ft-burn? eco-guilt-points guilt-amount caller))
    (try! (ft-mint? carbon-credit-tokens carbon-credits caller))
    
    ;; Update user profile
    (map-set user-profiles
      { user: caller }
      (merge user-profile {
        total-guilt-points: (- (get total-guilt-points user-profile) guilt-amount),
        total-carbon-credits: (+ (get total-carbon-credits user-profile) carbon-credits)
      })
    )
    
    ;; Update global statistics
    (var-set total-guilt-converted (+ (var-get total-guilt-converted) guilt-amount))
    (var-set total-carbon-credits (+ (var-get total-carbon-credits) carbon-credits))
    
    (ok carbon-credits)
  )
)

;; Participate in daily environmental challenge
(define-public (participate-daily-challenge (challenge-date uint) (activity-type uint))
  (let (
    (caller tx-sender)
    (user-profile (unwrap! (map-get? user-profiles { user: caller }) ERR-INVALID-USER))
    (challenge (map-get? daily-challenges { challenge-date: challenge-date }))
  )
    (asserts! (is-some challenge) ERR-INVALID-ACTIVITY)
    (asserts! (is-none (map-get? user-challenge-participation { user: caller, challenge-date: challenge-date })) ERR-ALREADY-CLAIMED)
    
    (let (
      (challenge-data (unwrap-panic challenge))
      (base-points (get-activity-points activity-type))
      (multiplier (get points-multiplier challenge-data))
      (total-points (* base-points multiplier))
    )
      ;; Record participation
      (map-set user-challenge-participation
        { user: caller, challenge-date: challenge-date }
        {
          completed: true,
          points-earned: total-points,
          completion-block: burn-block-height
        }
      )
      
      ;; Update challenge statistics
      (map-set daily-challenges
        { challenge-date: challenge-date }
        (merge challenge-data {
          completed: (+ (get completed challenge-data) u1)
        })
      )
      
      ;; Reward user
      (try! (ft-mint? eco-guilt-points total-points caller))
      
      (ok total-points)
    )
  )
)

;; Admin function to create daily challenge
(define-public (create-daily-challenge (challenge-date uint) (activity-type uint) (multiplier uint) (description (string-ascii 256)))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    (asserts! (> multiplier u0) ERR-NEGATIVE-VALUE)
    (asserts! (is-none (map-get? daily-challenges { challenge-date: challenge-date })) ERR-ALREADY-CLAIMED)
    
    (map-set daily-challenges
      { challenge-date: challenge-date }
      {
        activity-type: activity-type,
        points-multiplier: multiplier,
        participants: u0,
        completed: u0,
        description: description
      }
    )
    
    (ok true)
  )
)

;; read only functions

;; Get user profile information
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles { user: user })
)

;; Get user activity details
(define-read-only (get-user-activity (user principal) (activity-id uint))
  (map-get? user-activities { user: user, activity-id: activity-id })
)

;; Get achievement metadata
(define-read-only (get-achievement-metadata (achievement-id uint))
  (map-get? achievement-metadata { achievement-id: achievement-id })
)

;; Get leaderboard entry
(define-read-only (get-leaderboard-entry (rank uint))
  (map-get? leaderboard-entries { rank: rank })
)

;; Get daily challenge information
(define-read-only (get-daily-challenge (challenge-date uint))
  (map-get? daily-challenges { challenge-date: challenge-date })
)

;; Get global statistics
(define-read-only (get-global-stats)
  {
    total-participants: (var-get total-participants),
    total-guilt-converted: (var-get total-guilt-converted),
    total-carbon-credits: (var-get total-carbon-credits),
    conversion-rate: (var-get guilt-conversion-rate),
    next-achievement-id: (var-get next-achievement-id)
  }
)

;; Check if user is eligible for achievement
(define-read-only (check-achievement-eligibility (user principal) (activity-type uint))
  (let (
    (user-profile (map-get? user-profiles { user: user }))
  )
    (match user-profile
      profile (get-achievement-level (get total-guilt-points profile))
      u0
    )
  )
)

;; Calculate environmental impact score
(define-read-only (calculate-environmental-impact (user principal))
  (let (
    (user-profile (map-get? user-profiles { user: user }))
  )
    (match user-profile
      profile (
        (+ 
          (* (get total-guilt-points profile) u2)
          (* (get total-carbon-credits profile) u10)
          (* (get achievement-count profile) u50)
          (* (get max-streak profile) u25)
        )
      )
      u0
    )
  )
)

;; private functions

;; Get points for activity type
(define-private (get-activity-points (activity-type uint))
  (if (is-eq activity-type ACTIVITY-ENERGY-SAVE) POINTS-ENERGY-SAVE
  (if (is-eq activity-type ACTIVITY-TRANSPORT-ECO) POINTS-TRANSPORT-ECO
  (if (is-eq activity-type ACTIVITY-WASTE-REDUCE) POINTS-WASTE-REDUCE
  (if (is-eq activity-type ACTIVITY-RENEWABLE-USE) POINTS-RENEWABLE-USE
  (if (is-eq activity-type ACTIVITY-EDUCATION) POINTS-EDUCATION
  (if (is-eq activity-type ACTIVITY-COMMUNITY) POINTS-COMMUNITY
    u0
  ))))))
)

;; Determine achievement level based on points
(define-private (get-achievement-level (points uint))
  (if (>= points (var-get achievement-threshold-diamond)) LEVEL-DIAMOND
  (if (>= points (var-get achievement-threshold-platinum)) LEVEL-PLATINUM
  (if (>= points (var-get achievement-threshold-gold)) LEVEL-GOLD
  (if (>= points (var-get achievement-threshold-silver)) LEVEL-SILVER
  (if (>= points (var-get achievement-threshold-bronze)) LEVEL-BRONZE
    u0
  )))))
)

;; Calculate user activity streak
(define-private (calculate-streak (user principal))
  (let (
    (profile (unwrap-panic (map-get? user-profiles { user: user })))
    (last-activity (get last-activity-block profile))
    (current-streak (get current-streak profile))
    (max-streak (get max-streak profile))
  )
    (if (< (- burn-block-height last-activity) u144)
      (let ((new-streak (+ current-streak u1)))
        { current-streak: new-streak, max-streak: (if (> new-streak max-streak) new-streak max-streak) })
      { current-streak: u0, max-streak: max-streak }
    )
  )
)

;; Check and mint achievement NFT if eligible
(define-private (check-and-mint-achievement (user principal) (total-points uint) (activity-type uint))
  (let (
    (achievement-level (get-achievement-level total-points))
    (current-id (var-get next-achievement-id))
  )
    (if (> achievement-level u0)
      (begin
        ;; Mint achievement NFT
        (try! (nft-mint? eco-achievement-nft current-id user))
        
        ;; Store achievement metadata
        (map-set achievement-metadata
          { achievement-id: current-id }
          {
            owner: user,
            achievement-level: achievement-level,
            activity-type: activity-type,
            guilt-points-required: total-points,
            mint-block: burn-block-height,
            title: (get-achievement-title achievement-level),
            description: (get-achievement-description achievement-level activity-type)
          }
        )
        
        ;; Update counters
        (var-set next-achievement-id (+ current-id u1))
        
        ;; Update user achievement count
        (let ((user-profile (unwrap-panic (map-get? user-profiles { user: user }))))
          (map-set user-profiles
            { user: user }
            (merge user-profile {
              achievement-count: (+ (get achievement-count user-profile) u1)
            })
          )
        )
        
        (ok current-id)
      )
      (ok u0)
    )
  )
)

;; Generate achievement title based on level
(define-private (get-achievement-title (level uint))
  (if (is-eq level LEVEL-DIAMOND) "Diamond Eco-Warrior"
  (if (is-eq level LEVEL-PLATINUM) "Platinum Planet Protector"
  (if (is-eq level LEVEL-GOLD) "Gold Green Guardian"
  (if (is-eq level LEVEL-SILVER) "Silver Sustainability Champion"
  (if (is-eq level LEVEL-BRONZE) "Bronze Environmental Advocate"
    "Eco-Newcomer"
  )))))
)

;; Generate achievement description
(define-private (get-achievement-description (level uint) (activity-type uint))
  "Achievement earned through dedicated environmental action and guilt conversion into positive impact."
)
