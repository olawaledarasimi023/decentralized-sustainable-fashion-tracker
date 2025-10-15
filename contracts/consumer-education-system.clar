;; Consumer Education System Smart Contract
;; Educates consumers about sustainable fashion choices
;; Provides brand accountability ratings, tracks purchasing behavior, rewards sustainable choices

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u600))
(define-constant ERR_CONSUMER_NOT_FOUND (err u601))
(define-constant ERR_BRAND_NOT_FOUND (err u602))
(define-constant ERR_INVALID_RATING (err u603))
(define-constant ERR_INSUFFICIENT_REWARDS (err u604))
(define-constant ERR_PURCHASE_NOT_FOUND (err u605))
(define-constant ERR_INVALID_EDUCATION_CONTENT (err u606))
(define-constant ERR_REWARD_ALREADY_CLAIMED (err u607))
(define-constant ERR_INVALID_SUSTAINABILITY_LEVEL (err u608))
(define-constant ERR_EDUCATIONAL_MODULE_NOT_FOUND (err u609))
(define-constant ERR_QUIZ_NOT_COMPLETED (err u610))

;; Reward constants
(define-constant REWARD_SUSTAINABLE_PURCHASE u10)
(define-constant REWARD_EDUCATION_COMPLETION u5)
(define-constant REWARD_BRAND_REVIEW u3)
(define-constant REWARD_QUIZ_COMPLETION u2)

;; Data Variables
(define-data-var next-consumer-id uint u1)
(define-data-var next-brand-id uint u1)
(define-data-var next-purchase-id uint u1)
(define-data-var next-education-module-id uint u1)
(define-data-var total-rewards-distributed uint u0)
(define-data-var platform-education-score uint u85)

;; Data Maps
(define-map consumers
  { consumer-id: uint }
  {
    consumer-address: principal,
    name: (string-ascii 100),
    email-hash: (buff 32),
    sustainability-score: uint,
    total-purchases: uint,
    sustainable-purchases: uint,
    reward-points: uint,
    education-level: uint,
    modules-completed: uint,
    registration-date: uint,
    last-activity: uint
  }
)

(define-map brands
  { brand-id: uint }
  {
    brand-name: (string-ascii 100),
    brand-address: principal,
    sustainability-rating: uint,
    transparency-score: uint,
    labor-rating: uint,
    environmental-rating: uint,
    total-reviews: uint,
    average-rating: uint,
    certifications: (string-ascii 200),
    improvement-areas: (string-ascii 300),
    last-updated: uint,
    is-verified: bool
  }
)

(define-map purchases
  { purchase-id: uint }
  {
    consumer-id: uint,
    brand-id: uint,
    product-name: (string-ascii 100),
    purchase-amount: uint,
    sustainability-score: uint,
    is-sustainable: bool,
    carbon-footprint: uint,
    reward-earned: uint,
    purchase-date: uint,
    review-submitted: bool
  }
)

(define-map brand-reviews
  { brand-id: uint, consumer-id: uint }
  {
    overall-rating: uint,
    sustainability-rating: uint,
    quality-rating: uint,
    transparency-rating: uint,
    review-text: (string-ascii 400),
    would-recommend: bool,
    review-date: uint,
    helpful-votes: uint
  }
)

(define-map educational-modules
  { module-id: uint }
  {
    title: (string-ascii 100),
    description: (string-ascii 300),
    content-hash: (buff 32),
    difficulty-level: uint,
    completion-reward: uint,
    quiz-questions: uint,
    pass-threshold: uint,
    completions: uint,
    average-score: uint,
    created-at: uint
  }
)

(define-map consumer-education-progress
  { consumer-id: uint, module-id: uint }
  {
    started-at: uint,
    completed-at: (optional uint),
    quiz-score: uint,
    attempts: uint,
    is-completed: bool,
    reward-claimed: bool
  }
)

(define-map sustainability-tips
  { tip-id: uint }
  {
    tip-category: (string-ascii 50),
    tip-title: (string-ascii 100),
    tip-content: (string-ascii 300),
    impact-level: uint,
    popularity: uint,
    created-by: principal,
    creation-date: uint
  }
)

(define-map consumer-achievements
  { consumer-id: uint, achievement-type: (string-ascii 50) }
  {
    achievement-name: (string-ascii 100),
    description: (string-ascii 200),
    earned-date: uint,
    reward-amount: uint,
    milestone-reached: uint
  }
)

(define-map brand-accountability-metrics
  { brand-id: uint }
  {
    supply-chain-transparency: uint,
    labor-practices-score: uint,
    environmental-impact-score: uint,
    consumer-satisfaction: uint,
    improvement-commitment: uint,
    public-reporting: bool,
    third-party-audited: bool,
    last-assessment: uint
  }
)

;; Consumer address mapping
(define-map consumer-addresses
  { consumer-address: principal }
  { consumer-id: uint }
)

;; Brand address mapping
(define-map brand-addresses
  { brand-address: principal }
  { brand-id: uint }
)

;; Public Functions

;; Register a new consumer
(define-public (register-consumer
    (name (string-ascii 100))
    (email-hash (buff 32))
  )
  (let
    (
      (consumer-id (var-get next-consumer-id))
      (existing-consumer (map-get? consumer-addresses { consumer-address: tx-sender }))
    )
    (asserts! (is-none existing-consumer) ERR_NOT_AUTHORIZED)
    
    (map-set consumers
      { consumer-id: consumer-id }
      {
        consumer-address: tx-sender,
        name: name,
        email-hash: email-hash,
        sustainability-score: u50,
        total-purchases: u0,
        sustainable-purchases: u0,
        reward-points: u0,
        education-level: u1,
        modules-completed: u0,
        registration-date: block-height,
        last-activity: block-height
      }
    )
    
    (map-set consumer-addresses { consumer-address: tx-sender } { consumer-id: consumer-id })
    (var-set next-consumer-id (+ consumer-id u1))
    (ok consumer-id)
  )
)

;; Register a new brand
(define-public (register-brand
    (brand-name (string-ascii 100))
    (certifications (string-ascii 200))
  )
  (let
    (
      (brand-id (var-get next-brand-id))
      (existing-brand (map-get? brand-addresses { brand-address: tx-sender }))
    )
    (asserts! (is-none existing-brand) ERR_NOT_AUTHORIZED)
    
    (map-set brands
      { brand-id: brand-id }
      {
        brand-name: brand-name,
        brand-address: tx-sender,
        sustainability-rating: u0,
        transparency-score: u0,
        labor-rating: u0,
        environmental-rating: u0,
        total-reviews: u0,
        average-rating: u0,
        certifications: certifications,
        improvement-areas: "Assessment pending",
        last-updated: block-height,
        is-verified: false
      }
    )
    
    (map-set brand-addresses { brand-address: tx-sender } { brand-id: brand-id })
    (var-set next-brand-id (+ brand-id u1))
    (ok brand-id)
  )
)

;; Record a consumer purchase
(define-public (record-purchase
    (brand-id uint)
    (product-name (string-ascii 100))
    (purchase-amount uint)
    (sustainability-score uint)
    (carbon-footprint uint)
  )
  (let
    (
      (purchase-id (var-get next-purchase-id))
      (consumer-data (unwrap! (map-get? consumer-addresses { consumer-address: tx-sender }) ERR_CONSUMER_NOT_FOUND))
      (consumer-id (get consumer-id consumer-data))
      (consumer (unwrap! (map-get? consumers { consumer-id: consumer-id }) ERR_CONSUMER_NOT_FOUND))
      (brand (unwrap! (map-get? brands { brand-id: brand-id }) ERR_BRAND_NOT_FOUND))
      (is-sustainable (>= sustainability-score u70))
      (reward-earned (if is-sustainable REWARD_SUSTAINABLE_PURCHASE u0))
    )
    (asserts! (<= sustainability-score u100) ERR_INVALID_SUSTAINABILITY_LEVEL)
    
    ;; Record purchase
    (map-set purchases
      { purchase-id: purchase-id }
      {
        consumer-id: consumer-id,
        brand-id: brand-id,
        product-name: product-name,
        purchase-amount: purchase-amount,
        sustainability-score: sustainability-score,
        is-sustainable: is-sustainable,
        carbon-footprint: carbon-footprint,
        reward-earned: reward-earned,
        purchase-date: block-height,
        review-submitted: false
      }
    )
    
    ;; Update consumer statistics
    (map-set consumers
      { consumer-id: consumer-id }
      (merge consumer {
        total-purchases: (+ (get total-purchases consumer) u1),
        sustainable-purchases: (if is-sustainable (+ (get sustainable-purchases consumer) u1) (get sustainable-purchases consumer)),
        reward-points: (+ (get reward-points consumer) reward-earned),
        sustainability-score: (calculate-consumer-sustainability-score consumer is-sustainable),
        last-activity: block-height
      })
    )
    
    (var-set next-purchase-id (+ purchase-id u1))
    (if is-sustainable
        (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) reward-earned))
        true
    )
    (ok purchase-id)
  )
)

;; Submit brand review
(define-public (submit-brand-review
    (brand-id uint)
    (overall-rating uint)
    (sustainability-rating uint)
    (quality-rating uint)
    (transparency-rating uint)
    (review-text (string-ascii 400))
    (would-recommend bool)
  )
  (let
    (
      (consumer-data (unwrap! (map-get? consumer-addresses { consumer-address: tx-sender }) ERR_CONSUMER_NOT_FOUND))
      (consumer-id (get consumer-id consumer-data))
      (consumer (unwrap! (map-get? consumers { consumer-id: consumer-id }) ERR_CONSUMER_NOT_FOUND))
      (brand (unwrap! (map-get? brands { brand-id: brand-id }) ERR_BRAND_NOT_FOUND))
      (existing-review (map-get? brand-reviews { brand-id: brand-id, consumer-id: consumer-id }))
    )
    (asserts! (and (<= overall-rating u5) (>= overall-rating u1)) ERR_INVALID_RATING)
    (asserts! (and (<= sustainability-rating u5) (>= sustainability-rating u1)) ERR_INVALID_RATING)
    (asserts! (is-none existing-review) ERR_NOT_AUTHORIZED)
    
    ;; Submit review
    (map-set brand-reviews
      { brand-id: brand-id, consumer-id: consumer-id }
      {
        overall-rating: overall-rating,
        sustainability-rating: sustainability-rating,
        quality-rating: quality-rating,
        transparency-rating: transparency-rating,
        review-text: review-text,
        would-recommend: would-recommend,
        review-date: block-height,
        helpful-votes: u0
      }
    )
    
    ;; Update brand statistics
    (let
      (
        (new-total-reviews (+ (get total-reviews brand) u1))
        (current-avg (get average-rating brand))
        (new-average (if (is-eq current-avg u0)
                        overall-rating
                        (/ (+ (* current-avg (- new-total-reviews u1)) overall-rating) new-total-reviews)
                    ))
      )
      (map-set brands
        { brand-id: brand-id }
        (merge brand {
          total-reviews: new-total-reviews,
          average-rating: new-average,
          sustainability-rating: (/ (+ (get sustainability-rating brand) sustainability-rating) u2),
          last-updated: block-height
        })
      )
    )
    
    ;; Reward consumer for review
    (map-set consumers
      { consumer-id: consumer-id }
      (merge consumer {
        reward-points: (+ (get reward-points consumer) REWARD_BRAND_REVIEW),
        last-activity: block-height
      })
    )
    
    (ok true)
  )
)

;; Create educational module
(define-public (create-educational-module
    (title (string-ascii 100))
    (description (string-ascii 300))
    (content-hash (buff 32))
    (difficulty-level uint)
    (quiz-questions uint)
    (pass-threshold uint)
  )
  (let
    (
      (module-id (var-get next-education-module-id))
      (completion-reward (* difficulty-level REWARD_EDUCATION_COMPLETION))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) ERR_INVALID_EDUCATION_CONTENT)
    (asserts! (<= pass-threshold u100) ERR_INVALID_EDUCATION_CONTENT)
    
    (map-set educational-modules
      { module-id: module-id }
      {
        title: title,
        description: description,
        content-hash: content-hash,
        difficulty-level: difficulty-level,
        completion-reward: completion-reward,
        quiz-questions: quiz-questions,
        pass-threshold: pass-threshold,
        completions: u0,
        average-score: u0,
        created-at: block-height
      }
    )
    
    (var-set next-education-module-id (+ module-id u1))
    (ok module-id)
  )
)

;; Complete educational module
(define-public (complete-educational-module
    (module-id uint)
    (quiz-score uint)
  )
  (let
    (
      (consumer-data (unwrap! (map-get? consumer-addresses { consumer-address: tx-sender }) ERR_CONSUMER_NOT_FOUND))
      (consumer-id (get consumer-id consumer-data))
      (consumer (unwrap! (map-get? consumers { consumer-id: consumer-id }) ERR_CONSUMER_NOT_FOUND))
      (module (unwrap! (map-get? educational-modules { module-id: module-id }) ERR_EDUCATIONAL_MODULE_NOT_FOUND))
      (progress (map-get? consumer-education-progress { consumer-id: consumer-id, module-id: module-id }))
      (is-passing (>= quiz-score (get pass-threshold module)))
    )
    (asserts! (<= quiz-score u100) ERR_INVALID_RATING)
    
    (if (is-some progress)
        ;; Update existing progress
        (let
          (
            (current-progress (unwrap-panic progress))
          )
          (map-set consumer-education-progress
            { consumer-id: consumer-id, module-id: module-id }
            (merge current-progress {
              quiz-score: quiz-score,
              attempts: (+ (get attempts current-progress) u1),
              is-completed: is-passing,
              completed-at: (if is-passing (some block-height) none)
            })
          )
        )
        ;; Create new progress record
        (map-set consumer-education-progress
          { consumer-id: consumer-id, module-id: module-id }
          {
            started-at: block-height,
            completed-at: (if is-passing (some block-height) none),
            quiz-score: quiz-score,
            attempts: u1,
            is-completed: is-passing,
            reward-claimed: false
          }
        )
    )
    
    ;; If passing, update consumer and module stats
    (if is-passing
        (begin
          ;; Update consumer
          (map-set consumers
            { consumer-id: consumer-id }
            (merge consumer {
              modules-completed: (+ (get modules-completed consumer) u1),
              education-level: (+ (get education-level consumer) (get difficulty-level module)),
              reward-points: (+ (get reward-points consumer) (get completion-reward module)),
              last-activity: block-height
            })
          )
          
          ;; Update module statistics
          (let
            (
              (new-completions (+ (get completions module) u1))
              (current-avg (get average-score module))
              (new-average (if (is-eq current-avg u0)
                              quiz-score
                              (/ (+ (* current-avg (- new-completions u1)) quiz-score) new-completions)
                          ))
            )
            (map-set educational-modules
              { module-id: module-id }
              (merge module {
                completions: new-completions,
                average-score: new-average
              })
            )
          )
          
          (var-set total-rewards-distributed (+ (var-get total-rewards-distributed) (get completion-reward module)))
        )
        true
    )
    
    (ok is-passing)
  )
)

;; Update brand accountability metrics
(define-public (update-brand-accountability
    (brand-id uint)
    (supply-chain-transparency uint)
    (labor-practices-score uint)
    (environmental-impact-score uint)
    (improvement-commitment uint)
    (public-reporting bool)
    (third-party-audited bool)
  )
  (let
    (
      (brand (unwrap! (map-get? brands { brand-id: brand-id }) ERR_BRAND_NOT_FOUND))
      (consumer-satisfaction (get average-rating brand))
    )
    (asserts! (is-eq (get brand-address brand) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (and (<= supply-chain-transparency u100) (<= labor-practices-score u100) (<= environmental-impact-score u100)) ERR_INVALID_RATING)
    
    (map-set brand-accountability-metrics
      { brand-id: brand-id }
      {
        supply-chain-transparency: supply-chain-transparency,
        labor-practices-score: labor-practices-score,
        environmental-impact-score: environmental-impact-score,
        consumer-satisfaction: consumer-satisfaction,
        improvement-commitment: improvement-commitment,
        public-reporting: public-reporting,
        third-party-audited: third-party-audited,
        last-assessment: block-height
      }
    )
    
    ;; Update brand overall ratings
    (map-set brands
      { brand-id: brand-id }
      (merge brand {
        transparency-score: supply-chain-transparency,
        labor-rating: labor-practices-score,
        environmental-rating: environmental-impact-score,
        is-verified: (and third-party-audited (> labor-practices-score u70)),
        last-updated: block-height
      })
    )
    (ok true)
  )
)

;; Private helper functions

(define-private (calculate-consumer-sustainability-score (consumer (tuple (consumer-address principal) (name (string-ascii 100)) (email-hash (buff 32)) (sustainability-score uint) (total-purchases uint) (sustainable-purchases uint) (reward-points uint) (education-level uint) (modules-completed uint) (registration-date uint) (last-activity uint))) (is-sustainable-purchase bool))
  (let
    (
      (current-score (get sustainability-score consumer))
      (total-purchases (get total-purchases consumer))
      (sustainable-purchases (get sustainable-purchases consumer))
      (education-bonus (* (get education-level consumer) u2))
      (purchase-ratio (if (> total-purchases u0) (/ (* sustainable-purchases u100) total-purchases) u50))
    )
    (if (<= (+ purchase-ratio education-bonus) u100)
        (+ purchase-ratio education-bonus)
        u100
    )
  )
)

;; Read-only functions

(define-read-only (get-consumer (consumer-id uint))
  (map-get? consumers { consumer-id: consumer-id })
)

(define-read-only (get-consumer-by-address (consumer-address principal))
  (map-get? consumer-addresses { consumer-address: consumer-address })
)

(define-read-only (get-brand (brand-id uint))
  (map-get? brands { brand-id: brand-id })
)

(define-read-only (get-brand-by-address (brand-address principal))
  (map-get? brand-addresses { brand-address: brand-address })
)

(define-read-only (get-purchase (purchase-id uint))
  (map-get? purchases { purchase-id: purchase-id })
)

(define-read-only (get-brand-review (brand-id uint) (consumer-id uint))
  (map-get? brand-reviews { brand-id: brand-id, consumer-id: consumer-id })
)

(define-read-only (get-educational-module (module-id uint))
  (map-get? educational-modules { module-id: module-id })
)

(define-read-only (get-education-progress (consumer-id uint) (module-id uint))
  (map-get? consumer-education-progress { consumer-id: consumer-id, module-id: module-id })
)

(define-read-only (get-brand-accountability-metrics (brand-id uint))
  (map-get? brand-accountability-metrics { brand-id: brand-id })
)

(define-read-only (get-platform-education-stats)
  {
    total-rewards-distributed: (var-get total-rewards-distributed),
    platform-education-score: (var-get platform-education-score),
    next-consumer-id: (var-get next-consumer-id),
    next-brand-id: (var-get next-brand-id),
    next-purchase-id: (var-get next-purchase-id),
    next-education-module-id: (var-get next-education-module-id)
  }
)


;; title: consumer-education-system
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

