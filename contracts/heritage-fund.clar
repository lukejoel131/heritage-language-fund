;; Heritage Language Preservation Fund Contract
;; A decentralized platform to reward content creators teaching and documenting indigenous languages

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-invalid-input (err u105))
(define-constant err-not-verified (err u106))
(define-constant err-already-voted (err u107))
(define-constant err-invalid-amount (err u108))
(define-constant err-content-not-approved (err u109))

;; Data Variables
(define-data-var total-fund-balance uint u0)
(define-data-var total-creators uint u0)
(define-data-var total-content-items uint u0)
(define-data-var total-languages uint u0)
(define-data-var minimum-validation-score uint u70)
(define-data-var reward-percentage uint u80)
(define-data-var next-creator-id uint u1)
(define-data-var next-content-id uint u1)
(define-data-var next-language-id uint u1)

;; Creator Profile Structure
(define-map creators
  { creator-id: uint }
  {
    wallet: principal,
    name: (string-ascii 100),
    verified: bool,
    language-specialty: (string-ascii 50),
    total-contributions: uint,
    total-rewards: uint,
    reputation-score: uint,
    registration-block: uint
  }
)

;; Wallet to Creator ID mapping
(define-map wallet-to-creator
  { wallet: principal }
  { creator-id: uint }
)

;; Content Submission Structure
(define-map content-registry
  { content-id: uint }
  {
    creator-id: uint,
    language-id: uint,
    title: (string-ascii 200),
    description: (string-ascii 500),
    content-type: (string-ascii 50),
    submission-block: uint,
    validation-score: uint,
    total-votes: uint,
    approved: bool,
    reward-claimed: bool,
    reward-amount: uint
  }
)

;; Language Registry
(define-map languages
  { language-id: uint }
  {
    name: (string-ascii 100),
    region: (string-ascii 100),
    total-content: uint,
    total-funding: uint,
    active-creators: uint
  }
)

;; Language name to ID mapping
(define-map language-name-to-id
  { name: (string-ascii 100) }
  { language-id: uint }
)

;; Content Voting Records
(define-map content-votes
  { content-id: uint, voter: principal }
  { vote-weight: uint, approved: bool }
)

;; Fund Contributions
(define-map fund-contributions
  { contributor: principal, language-id: uint }
  { total-contributed: uint, contribution-count: uint }
)

;; Milestone Achievements
(define-map creator-milestones
  { creator-id: uint, milestone-type: (string-ascii 50) }
  { achieved: bool, reward-amount: uint, achievement-block: uint }
)

;; Read-only functions

(define-read-only (get-contract-balance)
  (var-get total-fund-balance)
)

(define-read-only (get-creator (creator-id uint))
  (map-get? creators { creator-id: creator-id })
)

(define-read-only (get-creator-by-wallet (wallet principal))
  (match (map-get? wallet-to-creator { wallet: wallet })
    mapping (get-creator (get creator-id mapping))
    none
  )
)

(define-read-only (get-content (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

(define-read-only (get-language (language-id uint))
  (map-get? languages { language-id: language-id })
)

(define-read-only (get-language-by-name (name (string-ascii 100)))
  (match (map-get? language-name-to-id { name: name })
    mapping (get-language (get language-id mapping))
    none
  )
)

(define-read-only (get-total-stats)
  {
    total-fund: (var-get total-fund-balance),
    total-creators: (var-get total-creators),
    total-content: (var-get total-content-items),
    total-languages: (var-get total-languages)
  }
)

(define-read-only (get-vote-record (content-id uint) (voter principal))
  (map-get? content-votes { content-id: content-id, voter: voter })
)

(define-read-only (calculate-reward-amount (content-id uint))
  (match (get-content content-id)
    content-data
    (let
      (
        (validation-score (get validation-score content-data))
        (base-reward (/ (* (var-get total-fund-balance) (var-get reward-percentage)) u10000))
        (score-multiplier (/ validation-score u100))
      )
      (ok (/ (* base-reward score-multiplier) u100))
    )
    (err err-not-found)
  )
)

;; Public functions

(define-public (register-creator (name (string-ascii 100)) (language-specialty (string-ascii 50)))
  (let
    (
      (creator-id (var-get next-creator-id))
      (caller tx-sender)
    )
    (asserts! (is-none (map-get? wallet-to-creator { wallet: caller })) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len language-specialty) u0) err-invalid-input)
    
    (map-set creators
      { creator-id: creator-id }
      {
        wallet: caller,
        name: name,
        verified: false,
        language-specialty: language-specialty,
        total-contributions: u0,
        total-rewards: u0,
        reputation-score: u50,
        registration-block: stacks-block-height
      }
    )
    
    (map-set wallet-to-creator
      { wallet: caller }
      { creator-id: creator-id }
    )
    
    (var-set next-creator-id (+ creator-id u1))
    (var-set total-creators (+ (var-get total-creators) u1))
    (ok creator-id)
  )
)

(define-public (verify-creator (creator-id uint))
  (let
    (
      (creator-data (unwrap! (get-creator creator-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set creators
      { creator-id: creator-id }
      (merge creator-data { verified: true })
    )
    (ok true)
  )
)

(define-public (register-language (name (string-ascii 100)) (region (string-ascii 100)))
  (let
    (
      (language-id (var-get next-language-id))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (is-none (map-get? language-name-to-id { name: name })) err-already-exists)
    (asserts! (> (len name) u0) err-invalid-input)
    
    (map-set languages
      { language-id: language-id }
      {
        name: name,
        region: region,
        total-content: u0,
        total-funding: u0,
        active-creators: u0
      }
    )
    
    (map-set language-name-to-id
      { name: name }
      { language-id: language-id }
    )
    
    (var-set next-language-id (+ language-id u1))
    (var-set total-languages (+ (var-get total-languages) u1))
    (ok language-id)
  )
)

(define-public (submit-content 
  (language-id uint)
  (title (string-ascii 200))
  (description (string-ascii 500))
  (content-type (string-ascii 50))
  )
  (let
    (
      (content-id (var-get next-content-id))
      (creator-mapping (unwrap! (map-get? wallet-to-creator { wallet: tx-sender }) err-unauthorized))
      (creator-id (get creator-id creator-mapping))
      (creator-data (unwrap! (get-creator creator-id) err-not-found))
      (language-data (unwrap! (get-language language-id) err-not-found))
    )
    (asserts! (get verified creator-data) err-not-verified)
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> (len description) u0) err-invalid-input)
    
    (map-set content-registry
      { content-id: content-id }
      {
        creator-id: creator-id,
        language-id: language-id,
        title: title,
        description: description,
        content-type: content-type,
        submission-block: stacks-block-height,
        validation-score: u0,
        total-votes: u0,
        approved: false,
        reward-claimed: false,
        reward-amount: u0
      }
    )
    
    (map-set creators
      { creator-id: creator-id }
      (merge creator-data { total-contributions: (+ (get total-contributions creator-data) u1) })
    )
    
    (map-set languages
      { language-id: language-id }
      (merge language-data { total-content: (+ (get total-content language-data) u1) })
    )
    
    (var-set next-content-id (+ content-id u1))
    (var-set total-content-items (+ (var-get total-content-items) u1))
    (ok content-id)
  )
)

(define-public (vote-on-content (content-id uint) (approved bool) (vote-weight uint))
  (let
    (
      (content-data (unwrap! (get-content content-id) err-not-found))
      (voter tx-sender)
    )
    (asserts! (is-none (map-get? content-votes { content-id: content-id, voter: voter })) err-already-voted)
    (asserts! (> vote-weight u0) err-invalid-input)
    (asserts! (<= vote-weight u100) err-invalid-input)
    
    (map-set content-votes
      { content-id: content-id, voter: voter }
      { vote-weight: vote-weight, approved: approved }
    )
    
    (let
      (
        (new-total-votes (+ (get total-votes content-data) u1))
        (score-increment (if approved vote-weight u0))
        (new-validation-score (+ (get validation-score content-data) score-increment))
        (average-score (/ new-validation-score new-total-votes))
      )
      (map-set content-registry
        { content-id: content-id }
        (merge content-data 
          {
            validation-score: average-score,
            total-votes: new-total-votes,
            approved: (>= average-score (var-get minimum-validation-score))
          }
        )
      )
    )
    (ok true)
  )
)

(define-public (contribute-to-fund (language-id uint) (amount uint))
  (let
    (
      (contributor tx-sender)
      (language-data (unwrap! (get-language language-id) err-not-found))
      (existing-contribution (default-to 
        { total-contributed: u0, contribution-count: u0 }
        (map-get? fund-contributions { contributor: contributor, language-id: language-id })
      ))
    )
    (asserts! (> amount u0) err-invalid-amount)
    
    (try! (stx-transfer? amount contributor (as-contract tx-sender)))
    
    (map-set fund-contributions
      { contributor: contributor, language-id: language-id }
      {
        total-contributed: (+ (get total-contributed existing-contribution) amount),
        contribution-count: (+ (get contribution-count existing-contribution) u1)
      }
    )
    
    (map-set languages
      { language-id: language-id }
      (merge language-data { total-funding: (+ (get total-funding language-data) amount) })
    )
    
    (var-set total-fund-balance (+ (var-get total-fund-balance) amount))
    (ok true)
  )
)

(define-public (claim-reward (content-id uint))
  (let
    (
      (content-data (unwrap! (get-content content-id) err-not-found))
      (creator-id (get creator-id content-data))
      (creator-data (unwrap! (get-creator creator-id) err-not-found))
      (claimer tx-sender)
    )
    (asserts! (is-eq (get wallet creator-data) claimer) err-unauthorized)
    (asserts! (get approved content-data) err-content-not-approved)
    (asserts! (not (get reward-claimed content-data)) err-already-exists)
    
    (let
      (
        (reward-amount (unwrap! (calculate-reward-amount content-id) err-insufficient-funds))
      )
      (asserts! (>= (var-get total-fund-balance) reward-amount) err-insufficient-funds)
      
      (try! (as-contract (stx-transfer? reward-amount tx-sender claimer)))
      
      (map-set content-registry
        { content-id: content-id }
        (merge content-data { reward-claimed: true, reward-amount: reward-amount })
      )
      
      (map-set creators
        { creator-id: creator-id }
        (merge creator-data 
          { 
            total-rewards: (+ (get total-rewards creator-data) reward-amount),
            reputation-score: (if (> (+ (get reputation-score creator-data) u5) u100) u100 (+ (get reputation-score creator-data) u5))
          }
        )
      )
      
      (var-set total-fund-balance (- (var-get total-fund-balance) reward-amount))
      (ok reward-amount)
    )
  )
)

(define-public (award-milestone-bonus (creator-id uint) (milestone-type (string-ascii 50)) (bonus-amount uint))
  (let
    (
      (creator-data (unwrap! (get-creator creator-id) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (>= (var-get total-fund-balance) bonus-amount) err-insufficient-funds)
    (asserts! (is-none (map-get? creator-milestones { creator-id: creator-id, milestone-type: milestone-type })) err-already-exists)
    
    (try! (as-contract (stx-transfer? bonus-amount tx-sender (get wallet creator-data))))
    
    (map-set creator-milestones
      { creator-id: creator-id, milestone-type: milestone-type }
      { achieved: true, reward-amount: bonus-amount, achievement-block: stacks-block-height }
    )
    
    (map-set creators
      { creator-id: creator-id }
      (merge creator-data 
        { 
          total-rewards: (+ (get total-rewards creator-data) bonus-amount),
          reputation-score: (if (> (+ (get reputation-score creator-data) u10) u100) u100 (+ (get reputation-score creator-data) u10))
        }
      )
    )
    
    (var-set total-fund-balance (- (var-get total-fund-balance) bonus-amount))
    (ok true)
  )
)

(define-public (update-validation-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-threshold u100) err-invalid-input)
    (var-set minimum-validation-score new-threshold)
    (ok true)
  )
)

(define-public (update-reward-percentage (new-percentage uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-percentage u100) err-invalid-input)
    (var-set reward-percentage new-percentage)
    (ok true)
  )
)

;; title: heritage-fund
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

