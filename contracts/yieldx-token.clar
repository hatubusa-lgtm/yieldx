;; title: YieldX - Agricultural Yield-Backed Token System
;; version: 1.0.0
;; summary: A comprehensive smart contract for tokenizing agricultural yields
;; description: This contract manages farm registration, yield verification,
;;              token minting/burning, profit distribution, and governance

;; traits
;;

;; token definitions
(define-fungible-token yieldx-token)

;; constants
(define-constant ERR_UNAUTHORIZED (err u401))
(define-constant ERR_NOT_FOUND (err u404))
(define-constant ERR_ALREADY_EXISTS (err u409))
(define-constant ERR_INVALID_AMOUNT (err u400))
(define-constant ERR_INSUFFICIENT_BALANCE (err u402))
(define-constant ERR_CONTRACT_PAUSED (err u403))
(define-constant ERR_INVALID_FARM (err u405))
(define-constant ERR_YIELD_NOT_VERIFIED (err u406))
(define-constant ERR_INVALID_GOVERNANCE_PERIOD (err u407))
(define-constant ERR_ALREADY_VOTED (err u408))

(define-constant CONTRACT_OWNER tx-sender)
(define-constant VERIFICATION_THRESHOLD u3)
(define-constant GOVERNANCE_VOTING_PERIOD u1440) ;; blocks (~10 days)
(define-constant MIN_YIELD_AMOUNT u1000)
(define-constant MAX_YIELD_AMOUNT u1000000)

;; data vars
(define-data-var contract-paused bool false)
(define-data-var total-farms uint u0)
(define-data-var total-verified-farms uint u0)
(define-data-var total-yield-value uint u0)
(define-data-var profit-pool uint u0)
(define-data-var governance-proposal-count uint u0)
(define-data-var last-profit-distribution uint u0)

;; data maps
(define-map farms
  { farm-id: uint }
  {
    owner: principal,
    location: (string-ascii 100),
    crop-type: (string-ascii 50),
    capacity: uint,
    verified: bool,
    verification-count: uint,
    registration-block: uint,
    total-yield-tokenized: uint
  }
)

(define-map farm-owners
  { owner: principal }
  { farm-id: uint }
)

(define-map yield-predictions
  { farm-id: uint, season: uint }
  {
    predicted-yield: uint,
    tokens-minted: uint,
    verified: bool,
    verification-block: uint,
    actual-yield: (optional uint),
    profit-generated: uint
  }
)

(define-map farm-verifiers
  { farm-id: uint, verifier: principal }
  { verified: bool, verification-block: uint }
)

(define-map token-holders
  { holder: principal }
  {
    balance: uint,
    last-profit-claim: uint,
    total-profits-claimed: uint
  }
)

(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    votes-for: uint,
    votes-against: uint,
    voting-ends: uint,
    executed: bool
  }
)

(define-map governance-votes
  { proposal-id: uint, voter: principal }
  { vote: bool, voting-power: uint }
)

;; public functions

;; Farm registration function
(define-public (register-farm (location (string-ascii 100)) (crop-type (string-ascii 50)) (capacity uint))
  (let
    (
      (farm-id (+ (var-get total-farms) u1))
      (caller tx-sender)
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> capacity u0) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? farm-owners { owner: caller })) ERR_ALREADY_EXISTS)
    
    ;; Create farm record
    (map-set farms
      { farm-id: farm-id }
      {
        owner: caller,
        location: location,
        crop-type: crop-type,
        capacity: capacity,
        verified: false,
        verification-count: u0,
        registration-block: stacks-block-height,
        total-yield-tokenized: u0
      }
    )
    
    ;; Map owner to farm
    (map-set farm-owners
      { owner: caller }
      { farm-id: farm-id }
    )
    
    ;; Update total farms count
    (var-set total-farms farm-id)
    
    (ok farm-id)
  )
)

;; Farm verification function
(define-public (verify-farm (farm-id uint))
  (let
    (
      (caller tx-sender)
      (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR_NOT_FOUND))
      (current-verification-count (get verification-count farm-data))
      (already-verified (default-to false 
        (get verified (map-get? farm-verifiers { farm-id: farm-id, verifier: caller }))))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (not already-verified) ERR_ALREADY_EXISTS)
    (asserts! (not (is-eq caller (get owner farm-data))) ERR_UNAUTHORIZED)
    
    ;; Record verification
    (map-set farm-verifiers
      { farm-id: farm-id, verifier: caller }
      { verified: true, verification-block: stacks-block-height }
    )
    
    ;; Update farm verification count
    (let ((new-count (+ current-verification-count u1)))
      (map-set farms
        { farm-id: farm-id }
        (merge farm-data { verification-count: new-count })
      )
      
      ;; Check if farm reaches verification threshold
      (if (>= new-count VERIFICATION_THRESHOLD)
        (begin
          (map-set farms
            { farm-id: farm-id }
            (merge farm-data { verified: true, verification-count: new-count })
          )
          (var-set total-verified-farms (+ (var-get total-verified-farms) u1))
        )
        false
      )
    )
    
    (ok true)
  )
)

;; Submit yield prediction and mint tokens
(define-public (submit-yield-prediction (farm-id uint) (season uint) (predicted-yield uint))
  (let
    (
      (caller tx-sender)
      (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR_NOT_FOUND))
      (tokens-to-mint (* predicted-yield u1)) ;; 1:1 ratio for simplicity
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq caller (get owner farm-data)) ERR_UNAUTHORIZED)
    (asserts! (get verified farm-data) ERR_YIELD_NOT_VERIFIED)
    (asserts! (and (>= predicted-yield MIN_YIELD_AMOUNT) 
                   (<= predicted-yield MAX_YIELD_AMOUNT)) ERR_INVALID_AMOUNT)
    (asserts! (is-none (map-get? yield-predictions { farm-id: farm-id, season: season })) ERR_ALREADY_EXISTS)
    
    ;; Create yield prediction record
    (map-set yield-predictions
      { farm-id: farm-id, season: season }
      {
        predicted-yield: predicted-yield,
        tokens-minted: tokens-to-mint,
        verified: false,
        verification-block: u0,
        actual-yield: none,
        profit-generated: u0
      }
    )
    
    ;; Mint tokens to farmer
    (try! (ft-mint? yieldx-token tokens-to-mint caller))
    
    ;; Update holder record
    (let ((current-holder (default-to 
      { balance: u0, last-profit-claim: u0, total-profits-claimed: u0 }
      (map-get? token-holders { holder: caller }))))
      (map-set token-holders
        { holder: caller }
        (merge current-holder { balance: (+ (get balance current-holder) tokens-to-mint) })
      )
    )
    
    ;; Update farm tokenized yield
    (map-set farms
      { farm-id: farm-id }
      (merge farm-data { total-yield-tokenized: (+ (get total-yield-tokenized farm-data) tokens-to-mint) })
    )
    
    ;; Update global yield value
    (var-set total-yield-value (+ (var-get total-yield-value) predicted-yield))
    
    (ok tokens-to-mint)
  )
)

;; Record actual yield and distribute profits
(define-public (record-actual-yield (farm-id uint) (season uint) (actual-yield uint) (profit-amount uint))
  (let
    (
      (caller tx-sender)
      (farm-data (unwrap! (map-get? farms { farm-id: farm-id }) ERR_NOT_FOUND))
      (yield-data (unwrap! (map-get? yield-predictions { farm-id: farm-id, season: season }) ERR_NOT_FOUND))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-eq caller (get owner farm-data)) ERR_UNAUTHORIZED)
    (asserts! (> actual-yield u0) ERR_INVALID_AMOUNT)
    
    ;; Update yield record with actual data
    (map-set yield-predictions
      { farm-id: farm-id, season: season }
      (merge yield-data {
        actual-yield: (some actual-yield),
        profit-generated: profit-amount
      })
    )
    
    ;; Add profit to pool for distribution
    (var-set profit-pool (+ (var-get profit-pool) profit-amount))
    
    ;; Burn tokens based on actual vs predicted yield
    (let ((tokens-to-burn 
      (if (< actual-yield (get predicted-yield yield-data))
        (- (get tokens-minted yield-data) actual-yield)
        u0)))
      (if (> tokens-to-burn u0)
        (try! (ft-burn? yieldx-token tokens-to-burn (get owner farm-data)))
        true
      )
    )
    
    (ok true)
  )
)

;; Claim profit distribution
(define-public (claim-profits)
  (let
    (
      (caller tx-sender)
      (holder-data (unwrap! (map-get? token-holders { holder: caller }) ERR_NOT_FOUND))
      (total-supply (ft-get-supply yieldx-token))
      (holder-balance (get balance holder-data))
      (available-profits (var-get profit-pool))
      (profit-share (if (> total-supply u0)
                      (/ (* available-profits holder-balance) total-supply)
                      u0))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (> holder-balance u0) ERR_INSUFFICIENT_BALANCE)
    (asserts! (> profit-share u0) ERR_INVALID_AMOUNT)
    
    ;; Update holder record
    (map-set token-holders
      { holder: caller }
      (merge holder-data {
        last-profit-claim: stacks-block-height,
        total-profits-claimed: (+ (get total-profits-claimed holder-data) profit-share)
      })
    )
    
    ;; Reduce profit pool
    (var-set profit-pool (- available-profits profit-share))
    
    ;; Transfer STX profit to holder
    (try! (stx-transfer? profit-share (as-contract tx-sender) caller))
    
    (ok profit-share)
  )
)

;; Create governance proposal
(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)))
  (let
    (
      (caller tx-sender)
      (proposal-id (+ (var-get governance-proposal-count) u1))
      (holder-data (map-get? token-holders { holder: caller }))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (is-some holder-data) ERR_UNAUTHORIZED)
    (asserts! (> (get balance (unwrap-panic holder-data)) u0) ERR_INSUFFICIENT_BALANCE)
    
    ;; Create proposal
    (map-set governance-proposals
      { proposal-id: proposal-id }
      {
        proposer: caller,
        title: title,
        description: description,
        votes-for: u0,
        votes-against: u0,
        voting-ends: (+ stacks-block-height GOVERNANCE_VOTING_PERIOD),
        executed: false
      }
    )
    
    (var-set governance-proposal-count proposal-id)
    
    (ok proposal-id)
  )
)

;; Vote on governance proposal
(define-public (vote-on-proposal (proposal-id uint) (vote bool))
  (let
    (
      (caller tx-sender)
      (proposal-data (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR_NOT_FOUND))
      (holder-data (unwrap! (map-get? token-holders { holder: caller }) ERR_UNAUTHORIZED))
      (voting-power (get balance holder-data))
      (already-voted (is-some (map-get? governance-votes { proposal-id: proposal-id, voter: caller })))
    )
    (asserts! (not (var-get contract-paused)) ERR_CONTRACT_PAUSED)
    (asserts! (not already-voted) ERR_ALREADY_VOTED)
    (asserts! (< stacks-block-height (get voting-ends proposal-data)) ERR_INVALID_GOVERNANCE_PERIOD)
    (asserts! (> voting-power u0) ERR_INSUFFICIENT_BALANCE)
    
    ;; Record vote
    (map-set governance-votes
      { proposal-id: proposal-id, voter: caller }
      { vote: vote, voting-power: voting-power }
    )
    
    ;; Update proposal vote counts
    (map-set governance-proposals
      { proposal-id: proposal-id }
      (merge proposal-data {
        votes-for: (if vote (+ (get votes-for proposal-data) voting-power) (get votes-for proposal-data)),
        votes-against: (if vote (get votes-against proposal-data) (+ (get votes-against proposal-data) voting-power))
      })
    )
    
    (ok true)
  )
)

;; Emergency pause function (owner only)
(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-paused true)
    (ok true)
  )
)

;; Unpause function (owner only)
(define-public (unpause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (var-set contract-paused false)
    (ok true)
  )
)

;; read only functions

(define-read-only (get-farm-info (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-yield-prediction (farm-id uint) (season uint))
  (map-get? yield-predictions { farm-id: farm-id, season: season })
)

(define-read-only (get-token-holder-info (holder principal))
  (map-get? token-holders { holder: holder })
)

(define-read-only (get-governance-proposal (proposal-id uint))
  (map-get? governance-proposals { proposal-id: proposal-id })
)

(define-read-only (get-contract-stats)
  {
    total-farms: (var-get total-farms),
    total-verified-farms: (var-get total-verified-farms),
    total-yield-value: (var-get total-yield-value),
    profit-pool: (var-get profit-pool),
    total-supply: (ft-get-supply yieldx-token),
    contract-paused: (var-get contract-paused)
  }
)

(define-read-only (get-farm-by-owner (owner principal))
  (map-get? farm-owners { owner: owner })
)

;; private functions

(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT_OWNER)
)

(define-private (calculate-profit-share (holder-balance uint) (total-supply uint) (available-profit-pool uint))
  (if (> total-supply u0)
    (/ (* available-profit-pool holder-balance) total-supply)
    u0
  )
)
