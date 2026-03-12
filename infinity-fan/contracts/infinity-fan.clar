;; InfinityFan - Living Story NFT Platform

;; ===== CONSTANTS =====

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-STORY-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-EXISTS (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INSUFFICIENT-TOKENS (err u104))
(define-constant ERR-VOTE-CLOSED (err u105))
(define-constant ERR-ALREADY-VOTED (err u106))
(define-constant ERR-BRANCH-NOT-FOUND (err u107))
(define-constant ERR-OUTSIDE-INFLUENCE-BOUNDARY (err u108))
(define-constant ERR-STORY-INSURED (err u109))
(define-constant ERR-NOT-NFT-OWNER (err u110))

;; Revenue split: creator gets 60%, fans share 30%, platform gets 10%
(define-constant CREATOR-SHARE u60)
(define-constant FAN-POOL-SHARE u30)
(define-constant PLATFORM-SHARE u10)
(define-constant INFLUENCE-TOKEN-COST u10) ;; in microSTX
(define-constant MIN-CONTRIBUTION u1000)    ;; in microSTX

;; ===== FUNGIBLE TOKEN: Influence Token =====

(define-fungible-token influence-token)

;; ===== NON-FUNGIBLE TOKEN: Living Story NFT =====

(define-non-fungible-token living-story uint)

;; ===== NON-FUNGIBLE TOKEN: Participation Rights =====

(define-non-fungible-token participation-rights uint)

;; ===== DATA VARS =====

(define-data-var story-nonce uint u0)
(define-data-var participation-nonce uint u0)
(define-data-var platform-balance uint u0)

;; ===== DATA MAPS =====

;; Core story metadata
(define-map stories
  { story-id: uint }
  {
    creator: principal,
    title: (string-ascii 128),
    state: (string-ascii 32),   ;; "active" | "paused" | "completed"
    branch-count: uint,
    active-branch: uint,
    fan-pool: uint,             ;; accumulated microSTX for fans
    total-contributions: uint,
    insured: bool,
    insurance-threshold: uint   ;; max token-weight that can alter key elements
  }
)

;; Narrative branches per story
(define-map branches
  { story-id: uint, branch-id: uint }
  {
    description: (string-ascii 256),
    votes: uint,
    is-active: bool,
    contribution-weight: uint
  }
)

;; Influence boundaries: which branch-ids are locked by creator
(define-map influence-boundaries
  { story-id: uint, branch-id: uint }
  { locked: bool }
)

;; Fan reputation scores across all stories
(define-map fan-reputation
  { fan: principal }
  { score: uint }
)

;; Fan contributions per story
(define-map fan-contributions
  { story-id: uint, fan: principal }
  { amount: uint, tokens-earned: uint }
)

;; Vote records to prevent double voting
(define-map vote-records
  { story-id: uint, branch-id: uint, voter: principal }
  { voted: bool }
)

;; Participation rights metadata
(define-map participation-metadata
  { rights-id: uint }
  { story-id: uint, holder: principal, tier: uint }
)

;; Story NFT ownership index
(define-map story-nft-owner
  { story-id: uint }
  { owner: principal }
)

;; ===== PRIVATE HELPERS =====

(define-private (is-story-creator (story-id uint) (caller principal))
  (match (map-get? stories { story-id: story-id })
    story (is-eq (get creator story) caller)
    false
  )
)

(define-private (story-exists (story-id uint))
  (is-some (map-get? stories { story-id: story-id }))
)

(define-private (calc-tokens-for-contribution (amount uint))
  ;; 1 influence token per INFLUENCE-TOKEN-COST microSTX contributed
  (/ amount INFLUENCE-TOKEN-COST)
)

(define-private (update-fan-reputation (fan principal) (delta uint))
  (let ((current (default-to { score: u0 } (map-get? fan-reputation { fan: fan }))))
    (map-set fan-reputation
      { fan: fan }
      { score: (+ (get score current) delta) }
    )
  )
)

;; ===== PUBLIC FUNCTIONS =====

;; --- Story Management ---

;; Mint a new Living Story NFT and register it on the Narrative State Machine
(define-public (create-story
    (title (string-ascii 128))
    (initial-branch-desc (string-ascii 256))
    (insurance-threshold uint))
  (let (
    (new-id (+ (var-get story-nonce) u1))
  )
    (try! (nft-mint? living-story new-id tx-sender))
    (map-set stories
      { story-id: new-id }
      {
        creator: tx-sender,
        title: title,
        state: "active",
        branch-count: u1,
        active-branch: u1,
        fan-pool: u0,
        total-contributions: u0,
        insured: true,
        insurance-threshold: insurance-threshold
      }
    )
    (map-set branches
      { story-id: new-id, branch-id: u1 }
      {
        description: initial-branch-desc,
        votes: u0,
        is-active: true,
        contribution-weight: u0
      }
    )
    (map-set story-nft-owner { story-id: new-id } { owner: tx-sender })
    (var-set story-nonce new-id)
    (ok new-id)
  )
)

;; Add a new narrative branch to a story (creator only)
(define-public (add-branch
    (story-id uint)
    (description (string-ascii 256))
    (locked bool))
  (begin
    (asserts! (story-exists story-id) ERR-STORY-NOT-FOUND)
    (asserts! (is-story-creator story-id tx-sender) ERR-NOT-AUTHORIZED)
    (let ((story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND)))
      (let ((new-branch-id (+ (get branch-count story) u1)))
        (map-set branches
          { story-id: story-id, branch-id: new-branch-id }
          {
            description: description,
            votes: u0,
            is-active: true,
            contribution-weight: u0
          }
        )
        (map-set influence-boundaries
          { story-id: story-id, branch-id: new-branch-id }
          { locked: locked }
        )
        (map-set stories
          { story-id: story-id }
          (merge story { branch-count: new-branch-id })
        )
        (ok new-branch-id)
      )
    )
  )
)

;; Lock or unlock a branch via influence boundaries (creator only)
(define-public (set-influence-boundary
    (story-id uint)
    (branch-id uint)
    (locked bool))
  (begin
    (asserts! (story-exists story-id) ERR-STORY-NOT-FOUND)
    (asserts! (is-story-creator story-id tx-sender) ERR-NOT-AUTHORIZED)
    (map-set influence-boundaries
      { story-id: story-id, branch-id: branch-id }
      { locked: locked }
    )
    (ok true)
  )
)

;; Advance the story to a new active branch (creator or governance winner)
(define-public (advance-story (story-id uint) (branch-id uint))
  (begin
    (asserts! (story-exists story-id) ERR-STORY-NOT-FOUND)
    (asserts! (is-story-creator story-id tx-sender) ERR-NOT-AUTHORIZED)
    (let ((story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND)))
      (asserts! (is-some (map-get? branches { story-id: story-id, branch-id: branch-id }))
                ERR-BRANCH-NOT-FOUND)
      ;; Check story insurance: branch contribution-weight must not exceed threshold
      (let ((branch (unwrap! (map-get? branches { story-id: story-id, branch-id: branch-id })
                              ERR-BRANCH-NOT-FOUND)))
        (asserts!
          (or
            (not (get insured story))
            (<= (get contribution-weight branch) (get insurance-threshold story))
          )
          ERR-STORY-INSURED
        )
        (map-set stories
          { story-id: story-id }
          (merge story { active-branch: branch-id })
        )
        (ok true)
      )
    )
  )
)

;; Pause or resume a story (creator only)
(define-public (set-story-state (story-id uint) (new-state (string-ascii 32)))
  (begin
    (asserts! (story-exists story-id) ERR-STORY-NOT-FOUND)
    (asserts! (is-story-creator story-id tx-sender) ERR-NOT-AUTHORIZED)
    (let ((story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND)))
      (map-set stories { story-id: story-id } (merge story { state: new-state }))
      (ok true)
    )
  )
)

;; --- Fan Contributions & Revenue Distribution ---

;; Fan contributes STX to a story; earns influence tokens and participation rights
(define-public (contribute (story-id uint))
  (let (
    (amount (stx-get-balance tx-sender))  ;; caller sends STX via transfer below
    (contribution (stx-get-balance tx-sender))
  )
    ;; Use explicit transfer pattern: caller must send STX in same tx
    ;; Here we model it as a direct stx-transfer from caller
    (asserts! (story-exists story-id) ERR-STORY-NOT-FOUND)
    (asserts! (>= (stx-get-balance tx-sender) MIN-CONTRIBUTION) ERR-INVALID-AMOUNT)
    (let ((story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND)))
    (let ((contrib-amount MIN-CONTRIBUTION))
    (let ((creator-cut (/ (* contrib-amount CREATOR-SHARE) u100)))
    (let ((fan-cut (/ (* contrib-amount FAN-POOL-SHARE) u100)))
    (let ((platform-cut (/ (* contrib-amount PLATFORM-SHARE) u100)))
    (let ((tokens-earned (calc-tokens-for-contribution contrib-amount)))
    (let ((prev-contrib (default-to { amount: u0, tokens-earned: u0 }
                          (map-get? fan-contributions { story-id: story-id, fan: tx-sender }))))
    (let ((rights-id (+ (var-get participation-nonce) u1)))
    (let ((contrib-tier (if (>= (+ (get amount prev-contrib) contrib-amount) u100000) u3
                        (if (>= (+ (get amount prev-contrib) contrib-amount) u50000) u2 u1))))
      ;; Transfer STX: fan -> creator
      (try! (stx-transfer? creator-cut tx-sender (get creator story)))
      ;; Transfer STX: fan -> contract (fan pool + platform)
      (try! (stx-transfer? (+ fan-cut platform-cut) tx-sender (as-contract tx-sender)))
      ;; Mint influence tokens to fan
      (try! (ft-mint? influence-token tokens-earned tx-sender))
      ;; Mint participation rights NFT
      (try! (nft-mint? participation-rights rights-id tx-sender))
      (map-set participation-metadata
        { rights-id: rights-id }
        { story-id: story-id, holder: tx-sender, tier: contrib-tier }
      )
      ;; Update fan contribution record
      (map-set fan-contributions
        { story-id: story-id, fan: tx-sender }
        {
          amount: (+ (get amount prev-contrib) contrib-amount),
          tokens-earned: (+ (get tokens-earned prev-contrib) tokens-earned)
        }
      )
      ;; Update story fan pool and totals
      (map-set stories
        { story-id: story-id }
        (merge story {
          fan-pool: (+ (get fan-pool story) fan-cut),
          total-contributions: (+ (get total-contributions story) contrib-amount)
        })
      )
      ;; Update platform balance
      (var-set platform-balance (+ (var-get platform-balance) platform-cut))
      ;; Update fan global reputation
      (update-fan-reputation tx-sender tokens-earned)
      (var-set participation-nonce rights-id)
      (ok { tokens-earned: tokens-earned, rights-id: rights-id, tier: contrib-tier })
    )))))))))
  )
)

;; --- Token-Weighted Governance: Voting on Branches ---

;; Fan votes on a narrative branch using influence tokens as weight
(define-public (vote-on-branch
    (story-id uint)
    (branch-id uint)
    (token-weight uint))
  (begin
    (asserts! (story-exists story-id) ERR-STORY-NOT-FOUND)
    (asserts! (> token-weight u0) ERR-INVALID-AMOUNT)
    (asserts!
      (is-none (map-get? vote-records { story-id: story-id, branch-id: branch-id, voter: tx-sender }))
      ERR-ALREADY-VOTED
    )
    (asserts! (>= (ft-get-balance influence-token tx-sender) token-weight)
              ERR-INSUFFICIENT-TOKENS)
    (let ((story (unwrap! (map-get? stories { story-id: story-id }) ERR-STORY-NOT-FOUND)))
    (let ((branch (unwrap! (map-get? branches { story-id: story-id, branch-id: branch-id })
                            ERR-BRANCH-NOT-FOUND)))
    (let ((boundary (default-to { locked: false }
                      (map-get? influence-boundaries { story-id: story-id, branch-id: branch-id }))))
      (asserts! (not (get locked boundary)) ERR-OUTSIDE-INFLUENCE-BOUNDARY)
      ;; Burn tokens used for voting (anti-spam, quality gate)
      (try! (ft-burn? influence-token token-weight tx-sender))
      ;; Record vote
      (map-set vote-records
        { story-id: story-id, branch-id: branch-id, voter: tx-sender }
        { voted: true }
      )
      ;; Update branch votes and contribution-weight
      (map-set branches
        { story-id: story-id, branch-id: branch-id }
        (merge branch {
          votes: (+ (get votes branch) u1),
          contribution-weight: (+ (get contribution-weight branch) token-weight)
        })
      )
      ;; Reward voter with reputation for participating
      (update-fan-reputation tx-sender (/ token-weight u10))
      (ok true)
    )))
  )
)

;; --- Influence Token Trading ---

;; Transfer influence tokens to another principal (portable reputation economy)
(define-public (transfer-influence-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (ft-transfer? influence-token amount tx-sender recipient))
    (ok true)
  )
)

;; --- Participation Rights Transfer ---

(define-public (transfer-participation-rights (rights-id uint) (recipient principal))
  (begin
    (asserts!
      (is-eq (some tx-sender) (nft-get-owner? participation-rights rights-id))
      ERR-NOT-NFT-OWNER
    )
    (try! (nft-transfer? participation-rights rights-id tx-sender recipient))
    (map-set participation-metadata
      { rights-id: rights-id }
      (merge
        (unwrap! (map-get? participation-metadata { rights-id: rights-id }) ERR-NOT-NFT-OWNER)
        { holder: recipient }
      )
    )
    (ok true)
  )
)

;; --- Living Story NFT Transfer ---

(define-public (transfer-story-nft (story-id uint) (recipient principal))
  (begin
    (asserts!
      (is-eq (some tx-sender) (nft-get-owner? living-story story-id))
      ERR-NOT-NFT-OWNER
    )
    (try! (nft-transfer? living-story story-id tx-sender recipient))
    (map-set story-nft-owner { story-id: story-id } { owner: recipient })
    (ok true)
  )
)

;; --- Platform Admin ---

;; Withdraw platform fees (contract owner only)
(define-public (withdraw-platform-fees (amount uint) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount (var-get platform-balance)) ERR-INVALID-AMOUNT)
    (try! (as-contract (stx-transfer? amount tx-sender recipient)))
    (var-set platform-balance (- (var-get platform-balance) amount))
    (ok true)
  )
)

;; ===== READ-ONLY FUNCTIONS =====

(define-read-only (get-story (story-id uint))
  (map-get? stories { story-id: story-id })
)

(define-read-only (get-branch (story-id uint) (branch-id uint))
  (map-get? branches { story-id: story-id, branch-id: branch-id })
)

(define-read-only (get-influence-boundary (story-id uint) (branch-id uint))
  (map-get? influence-boundaries { story-id: story-id, branch-id: branch-id })
)

(define-read-only (get-fan-reputation (fan principal))
  (default-to { score: u0 } (map-get? fan-reputation { fan: fan }))
)

(define-read-only (get-fan-contributions (story-id uint) (fan principal))
  (default-to { amount: u0, tokens-earned: u0 }
    (map-get? fan-contributions { story-id: story-id, fan: fan }))
)

(define-read-only (get-influence-token-balance (holder principal))
  (ft-get-balance influence-token holder)
)

(define-read-only (get-story-nft-owner (story-id uint))
  (nft-get-owner? living-story story-id)
)

(define-read-only (get-participation-rights-owner (rights-id uint))
  (nft-get-owner? participation-rights rights-id)
)

(define-read-only (get-participation-metadata (rights-id uint))
  (map-get? participation-metadata { rights-id: rights-id })
)

(define-read-only (get-platform-balance)
  (var-get platform-balance)
)

(define-read-only (has-voted (story-id uint) (branch-id uint) (voter principal))
  (is-some (map-get? vote-records { story-id: story-id, branch-id: branch-id, voter: voter }))
)
