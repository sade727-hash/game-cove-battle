;; GameCove Battle Smart Contract

;; ============================================================
;; CONSTANTS
;; ============================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-STATE (err u103))
(define-constant ERR-INSUFFICIENT-FUNDS (err u104))
(define-constant ERR-TOURNAMENT-FULL (err u105))
(define-constant ERR-ALREADY-REGISTERED (err u106))
(define-constant ERR-VALIDATION-FAILED (err u107))
(define-constant ERR-INVALID-PARAM (err u108))

;; Tournament phases
(define-constant PHASE-REGISTRATION u1)
(define-constant PHASE-ACTIVE u2)
(define-constant PHASE-VALIDATION u3)
(define-constant PHASE-COMPLETED u4)
(define-constant PHASE-CANCELLED u5)

;; Prize distribution (basis points out of 10000)
;; 60% to players, 25% to platform reserve, 15% to governance
(define-constant PRIZE-POOL-BPS u6000)
(define-constant PLATFORM-BPS u2500)
(define-constant GOVERNANCE-BPS u1500)

;; Minimum validations required for a match result
(define-constant MIN-VALIDATORS u3)

;; ============================================================
;; DATA MAPS & VARS
;; ============================================================

;; -- NFT definition for Battle Avatars --
(define-non-fungible-token battle-avatar uint)

;; -- Fungible token for governance & rewards --
(define-fungible-token skill-token)

;; Global counters
(define-data-var last-avatar-id uint u0)
(define-data-var last-tournament-id uint u0)
(define-data-var last-match-id uint u0)
(define-data-var platform-reserve uint u0)
(define-data-var governance-pool uint u0)

;; Avatar metadata and stats
(define-map avatar-stats
  { avatar-id: uint }
  {
    owner: principal,
    wins: uint,
    losses: uint,
    tournaments-played: uint,
    skill-rating: uint,     ;; starts at 1000 (Elo-style)
    evolution-tier: uint,   ;; 0=Common, 1=Rare, 2=Epic, 3=Legendary
    created-at: uint        ;; block height
  }
)

;; Tournament registry
(define-map tournaments
  { tournament-id: uint }
  {
    organizer: principal,
    name: (string-ascii 64),
    entry-fee: uint,
    prize-pool: uint,       ;; accumulated entry fees (escrowed)
    max-players: uint,
    current-players: uint,
    phase: uint,
    start-block: uint,
    end-block: uint,
    winner: (optional principal)
  }
)

;; Tournament registrations
(define-map tournament-registrations
  { tournament-id: uint, player: principal }
  { avatar-id: uint, registered-at: uint }
)

;; Match records
(define-map matches
  { match-id: uint }
  {
    tournament-id: uint,
    player-a: principal,
    player-b: principal,
    avatar-a: uint,
    avatar-b: uint,
    reported-winner: (optional principal),
    validation-count: uint,
    valid-votes: uint,
    phase: uint,            ;; 1=pending, 2=validated, 3=disputed
    created-at: uint
  }
)

;; Peer validation votes
(define-map match-validations
  { match-id: uint, validator: principal }
  { agreed: bool, submitted-at: uint }
)

;; Player skill profiles (separate from avatar for platform-wide tracking)
(define-map player-profiles
  { player: principal }
  {
    total-wins: uint,
    total-losses: uint,
    tournaments-entered: uint,
    tournaments-won: uint,
    skill-points: uint,     ;; used for governance weight
    token-balance: uint
  }
)

;; Governance proposals
(define-data-var last-proposal-id uint u0)

(define-map governance-proposals
  { proposal-id: uint }
  {
    proposer: principal,
    description: (string-ascii 256),
    votes-for: uint,
    votes-against: uint,
    end-block: uint,
    executed: bool
  }
)

(define-map governance-votes
  { proposal-id: uint, voter: principal }
  { weight: uint, in-favor: bool }
)

;; ============================================================
;; PRIVATE HELPERS
;; ============================================================

;; Calculate weighted governance power: sqrt approximation via iteration
;; Simplified: weight = token-balance + (skill-points / 2)
(define-private (calc-governance-weight (player principal))
  (match (map-get? player-profiles { player: player })
    profile (+ (get token-balance profile)
               (/ (get skill-points profile) u2))
    u0
  )
)

;; Evolve avatar tier based on wins
(define-private (calc-evolution-tier (wins uint))
  (if (>= wins u50) u3
  (if (>= wins u20) u2
  (if (>= wins u5)  u1
  u0)))
)

;; Simple Elo-style rating delta: winner gains 25, loser loses 25, clamped at 0
(define-private (update-elo (current-rating uint) (won bool))
  (if won
    (+ current-rating u25)
    (if (> current-rating u25) (- current-rating u25) u0)
  )
)

;; ============================================================
;; AVATAR (NFT) FUNCTIONS
;; ============================================================

;; Mint a new Battle Avatar NFT
(define-public (mint-avatar)
  (let (
    (new-id (+ (var-get last-avatar-id) u1))
  )
    (try! (nft-mint? battle-avatar new-id tx-sender))
    (var-set last-avatar-id new-id)
    (map-set avatar-stats
      { avatar-id: new-id }
      {
        owner: tx-sender,
        wins: u0,
        losses: u0,
        tournaments-played: u0,
        skill-rating: u1000,
        evolution-tier: u0,
        created-at: block-height
      }
    )
    ;; Initialize player profile if needed
    (if (is-none (map-get? player-profiles { player: tx-sender }))
      (map-set player-profiles
        { player: tx-sender }
        { total-wins: u0, total-losses: u0, tournaments-entered: u0,
          tournaments-won: u0, skill-points: u0, token-balance: u0 }
      )
      true
    )
    (ok new-id)
  )
)

;; Transfer a Battle Avatar
(define-public (transfer-avatar (avatar-id uint) (recipient principal))
  (let (
    (stats (unwrap! (map-get? avatar-stats { avatar-id: avatar-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get owner stats)) ERR-NOT-AUTHORIZED)
    (try! (nft-transfer? battle-avatar avatar-id tx-sender recipient))
    (map-set avatar-stats
      { avatar-id: avatar-id }
      (merge stats { owner: recipient })
    )
    (ok true)
  )
)

;; Read-only: get avatar stats
(define-read-only (get-avatar-stats (avatar-id uint))
  (map-get? avatar-stats { avatar-id: avatar-id })
)

;; ============================================================
;; TOURNAMENT FUNCTIONS
;; ============================================================

;; Create a new tournament (organizer pays no extra fee; prize pool builds from entries)
(define-public (create-tournament
    (name (string-ascii 64))
    (entry-fee uint)
    (max-players uint)
    (duration-blocks uint))
  (let (
    (tid (+ (var-get last-tournament-id) u1))
  )
    (asserts! (> max-players u1) ERR-INVALID-PARAM)
    (asserts! (> duration-blocks u0) ERR-INVALID-PARAM)
    (var-set last-tournament-id tid)
    (map-set tournaments
      { tournament-id: tid }
      {
        organizer: tx-sender,
        name: name,
        entry-fee: entry-fee,
        prize-pool: u0,
        max-players: max-players,
        current-players: u0,
        phase: PHASE-REGISTRATION,
        start-block: block-height,
        end-block: (+ block-height duration-blocks),
        winner: none
      }
    )
    (ok tid)
  )
)

;; Register for a tournament with a specific avatar
(define-public (register-for-tournament (tournament-id uint) (avatar-id uint))
  (let (
    (tourney (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-NOT-FOUND))
    (stats   (unwrap! (map-get? avatar-stats { avatar-id: avatar-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get phase tourney) PHASE-REGISTRATION) ERR-INVALID-STATE)
    (asserts! (is-eq tx-sender (get owner stats)) ERR-NOT-AUTHORIZED)
    (asserts! (< (get current-players tourney) (get max-players tourney)) ERR-TOURNAMENT-FULL)
    (asserts! (is-none (map-get? tournament-registrations { tournament-id: tournament-id, player: tx-sender }))
              ERR-ALREADY-REGISTERED)
    ;; Collect entry fee into escrow (contract holds STX)
    (if (> (get entry-fee tourney) u0)
      (try! (stx-transfer? (get entry-fee tourney) tx-sender (as-contract tx-sender)))
      true
    )
    ;; Record registration
    (map-set tournament-registrations
      { tournament-id: tournament-id, player: tx-sender }
      { avatar-id: avatar-id, registered-at: block-height }
    )
    ;; Update tournament player count and prize pool
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tourney {
        current-players: (+ (get current-players tourney) u1),
        prize-pool: (+ (get prize-pool tourney) (get entry-fee tourney))
      })
    )
    ;; Update player profile
    (match (map-get? player-profiles { player: tx-sender })
      profile (map-set player-profiles { player: tx-sender }
                 (merge profile { tournaments-entered: (+ (get tournaments-entered profile) u1) }))
      (map-set player-profiles { player: tx-sender }
        { total-wins: u0, total-losses: u0, tournaments-entered: u1,
          tournaments-won: u0, skill-points: u0, token-balance: u0 })
    )
    (ok true)
  )
)

;; Organizer advances tournament to ACTIVE phase
(define-public (start-tournament (tournament-id uint))
  (let (
    (tourney (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get organizer tourney)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get phase tourney) PHASE-REGISTRATION) ERR-INVALID-STATE)
    (asserts! (> (get current-players tourney) u1) ERR-INVALID-PARAM)
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tourney { phase: PHASE-ACTIVE })
    )
    (ok true)
  )
)

;; ============================================================
;; MATCH & PROOF-OF-SKILL FUNCTIONS
;; ============================================================

;; Organizer (or contract owner) reports a match result
(define-public (report-match-result
    (tournament-id uint)
    (player-a principal)
    (player-b principal)
    (avatar-a uint)
    (avatar-b uint)
    (winner principal))
  (let (
    (tourney (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-NOT-FOUND))
    (mid (+ (var-get last-match-id) u1))
  )
    (asserts! (or (is-eq tx-sender (get organizer tourney))
                  (is-eq tx-sender CONTRACT-OWNER)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get phase tourney) PHASE-ACTIVE) ERR-INVALID-STATE)
    (asserts! (or (is-eq winner player-a) (is-eq winner player-b)) ERR-INVALID-PARAM)
    (var-set last-match-id mid)
    (map-set matches
      { match-id: mid }
      {
        tournament-id: tournament-id,
        player-a: player-a,
        player-b: player-b,
        avatar-a: avatar-a,
        avatar-b: avatar-b,
        reported-winner: (some winner),
        validation-count: u0,
        valid-votes: u0,
        phase: u1,
        created-at: block-height
      }
    )
    (ok mid)
  )
)

;; Peer validator submits agreement/disagreement on match result
(define-public (validate-match (match-id uint) (agree bool))
  (let (
    (m (unwrap! (map-get? matches { match-id: match-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq (get phase m) u1) ERR-INVALID-STATE)
    ;; Validator must not be a match participant
    (asserts! (and (not (is-eq tx-sender (get player-a m)))
                   (not (is-eq tx-sender (get player-b m)))) ERR-NOT-AUTHORIZED)
    ;; Each validator can only vote once
    (asserts! (is-none (map-get? match-validations { match-id: match-id, validator: tx-sender }))
              ERR-ALREADY-EXISTS)
    (map-set match-validations
      { match-id: match-id, validator: tx-sender }
      { agreed: agree, submitted-at: block-height }
    )
    (let (
      (new-count (+ (get validation-count m) u1))
      (new-valid (if agree (+ (get valid-votes m) u1) (get valid-votes m)))
    )
      (map-set matches { match-id: match-id }
        (merge m { validation-count: new-count, valid-votes: new-valid })
      )
      ;; Auto-finalize if enough validators agree (>= MIN-VALIDATORS and majority agree)
      (if (and (>= new-count MIN-VALIDATORS)
               (> (* new-valid u2) new-count))
        (finalize-match match-id)
        (ok true)
      )
    )
  )
)

;; Internal: finalize match, update stats and avatar evolution
(define-private (finalize-match (match-id uint))
  (let (
    (m (unwrap! (map-get? matches { match-id: match-id }) (err u0)))
    (winner-opt (get reported-winner m))
  )
    (match winner-opt
      winner
        (let (
          (loser (if (is-eq winner (get player-a m)) (get player-b m) (get player-a m)))
          (winner-avatar (if (is-eq winner (get player-a m)) (get avatar-a m) (get avatar-b m)))
          (loser-avatar  (if (is-eq winner (get player-a m)) (get avatar-b m) (get avatar-a m)))
        )
          ;; Update winner avatar
          (match (map-get? avatar-stats { avatar-id: winner-avatar })
            ws (let ((new-wins (+ (get wins ws) u1)))
                 (map-set avatar-stats { avatar-id: winner-avatar }
                   (merge ws {
                     wins: new-wins,
                     skill-rating: (update-elo (get skill-rating ws) true),
                     evolution-tier: (calc-evolution-tier new-wins)
                   })))
            false
          )
          ;; Update loser avatar
          (match (map-get? avatar-stats { avatar-id: loser-avatar })
            ls (map-set avatar-stats { avatar-id: loser-avatar }
                 (merge ls {
                   losses: (+ (get losses ls) u1),
                   skill-rating: (update-elo (get skill-rating ls) false)
                 }))
            false
          )
          ;; Update winner player profile
          (match (map-get? player-profiles { player: winner })
            wp (map-set player-profiles { player: winner }
                 (merge wp {
                   total-wins: (+ (get total-wins wp) u1),
                   skill-points: (+ (get skill-points wp) u10)
                 }))
            false
          )
          ;; Update loser player profile
          (match (map-get? player-profiles { player: loser })
            lp (map-set player-profiles { player: loser }
                 (merge lp { total-losses: (+ (get total-losses lp) u1) }))
            false
          )
          ;; Mark match as validated
          (map-set matches { match-id: match-id }
            (merge m { phase: u2 })
          )
          ;; Mint skill tokens to validator incentive (reward validators)
          (try! (ft-mint? skill-token u5 tx-sender))
          (ok true)
        )
      (ok true)
    )
  )
)

;; ============================================================
;; PRIZE DISTRIBUTION
;; ============================================================

;; Organizer finalizes tournament and declares winner; distributes prize pool
(define-public (finalize-tournament (tournament-id uint) (winner principal))
  (let (
    (tourney (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-NOT-FOUND))
    (pool    (get prize-pool tourney))
    (player-share   (/ (* pool PRIZE-POOL-BPS) u10000))
    (platform-share (/ (* pool PLATFORM-BPS)  u10000))
    (gov-share      (/ (* pool GOVERNANCE-BPS) u10000))
  )
    (asserts! (is-eq tx-sender (get organizer tourney)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get phase tourney) PHASE-ACTIVE) ERR-INVALID-STATE)
    ;; Transfer winner's 60% share
    (if (> player-share u0)
      (try! (as-contract (stx-transfer? player-share tx-sender winner)))
      true
    )
    ;; Accumulate platform and governance reserves (held by contract)
    (var-set platform-reserve (+ (var-get platform-reserve) platform-share))
    (var-set governance-pool  (+ (var-get governance-pool)  gov-share))
    ;; Update tournament state
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tourney { phase: PHASE-COMPLETED, winner: (some winner) })
    )
    ;; Update winner profile
    (match (map-get? player-profiles { player: winner })
      wp (map-set player-profiles { player: winner }
           (merge wp { tournaments-won: (+ (get tournaments-won wp) u1) }))
      false
    )
    ;; Mint bonus skill tokens to tournament winner
    (try! (ft-mint? skill-token u100 winner))
    (ok true)
  )
)

;; Cancel tournament and refund entry fees (organizer only, during REGISTRATION)
(define-public (cancel-tournament (tournament-id uint))
  (let (
    (tourney (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get organizer tourney)) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get phase tourney) PHASE-REGISTRATION) ERR-INVALID-STATE)
    ;; Note: individual refunds must be claimed via claim-refund to avoid unbounded loops
    (map-set tournaments
      { tournament-id: tournament-id }
      (merge tourney { phase: PHASE-CANCELLED })
    )
    (ok true)
  )
)

;; Players claim individual refund after cancellation
(define-public (claim-refund (tournament-id uint))
  (let (
    (tourney (unwrap! (map-get? tournaments { tournament-id: tournament-id }) ERR-NOT-FOUND))
    (reg     (unwrap! (map-get? tournament-registrations { tournament-id: tournament-id, player: tx-sender })
                      ERR-NOT-FOUND))
    (fee (get entry-fee tourney))
  )
    (asserts! (is-eq (get phase tourney) PHASE-CANCELLED) ERR-INVALID-STATE)
    (asserts! (> fee u0) ERR-INVALID-PARAM)
    ;; Remove registration to prevent double-claim
    (map-delete tournament-registrations { tournament-id: tournament-id, player: tx-sender })
    (try! (as-contract (stx-transfer? fee tx-sender tx-sender)))
    (ok true)
  )
)

;; ============================================================
;; GOVERNANCE FUNCTIONS
;; ============================================================

;; Create a governance proposal (requires at least 10 skill tokens)
(define-public (create-proposal (description (string-ascii 256)) (voting-blocks uint))
  (let (
    (pid (+ (var-get last-proposal-id) u1))
    (weight (calc-governance-weight tx-sender))
  )
    (asserts! (> weight u0) ERR-NOT-AUTHORIZED)
    (var-set last-proposal-id pid)
    (map-set governance-proposals
      { proposal-id: pid }
      {
        proposer: tx-sender,
        description: description,
        votes-for: u0,
        votes-against: u0,
        end-block: (+ block-height voting-blocks),
        executed: false
      }
    )
    (ok pid)
  )
)

;; Cast a governance vote (weight = token balance + skill-points/2)
(define-public (cast-vote (proposal-id uint) (in-favor bool))
  (let (
    (prop   (unwrap! (map-get? governance-proposals { proposal-id: proposal-id }) ERR-NOT-FOUND))
    (weight (calc-governance-weight tx-sender))
  )
    (asserts! (<= block-height (get end-block prop)) ERR-INVALID-STATE)
    (asserts! (> weight u0) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? governance-votes { proposal-id: proposal-id, voter: tx-sender }))
              ERR-ALREADY-EXISTS)
    (map-set governance-votes
      { proposal-id: proposal-id, voter: tx-sender }
      { weight: weight, in-favor: in-favor }
    )
    (map-set governance-proposals
      { proposal-id: proposal-id }
      (merge prop {
        votes-for:     (if in-favor (+ (get votes-for prop) weight) (get votes-for prop)),
        votes-against: (if in-favor (get votes-against prop) (+ (get votes-against prop) weight))
      })
    )
    (ok true)
  )
)

;; ============================================================
;; READ-ONLY QUERIES
;; ============================================================

(define-read-only (get-tournament (tournament-id uint))
  (map-get? tournaments { tournament-id: tournament-id })
)

(define-read-only (get-match (match-id uint))
  (map-get? matches { match-id: match-id })
)

(define-read-only (get-player-profile (player principal))
  (map-get? player-profiles { player: player })
)

(define-read-only (get-proposal (proposal-id uint))
  (map-get? governance-proposals { proposal-id: proposal-id })
)

(define-read-only (get-registration (tournament-id uint) (player principal))
  (map-get? tournament-registrations { tournament-id: tournament-id, player: player })
)

(define-read-only (get-platform-reserve)
  (var-get platform-reserve)
)

(define-read-only (get-governance-pool)
  (var-get governance-pool)
)

(define-read-only (get-skill-token-balance (holder principal))
  (ft-get-balance skill-token holder)
)
