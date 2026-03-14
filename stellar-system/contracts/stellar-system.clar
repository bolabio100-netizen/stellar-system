;; StellarSystem - Decentralized Notification Infrastructure

;; =============================================================================
;; CONSTANTS
;; =============================================================================

(define-constant CONTRACT-OWNER tx-sender)

;; Error codes
(define-constant ERR-NOT-AUTHORIZED        (err u100))
(define-constant ERR-ALREADY-REGISTERED   (err u101))
(define-constant ERR-NOT-REGISTERED       (err u102))
(define-constant ERR-INSUFFICIENT-STAKE   (err u103))
(define-constant ERR-INVALID-AMOUNT       (err u104))
(define-constant ERR-SUBSCRIPTION-EXISTS  (err u105))
(define-constant ERR-NO-SUBSCRIPTION      (err u106))
(define-constant ERR-NOTIFICATION-EXISTS  (err u107))
(define-constant ERR-NOTIFICATION-NONE    (err u108))
(define-constant ERR-ALREADY-CONFIRMED    (err u109))
(define-constant ERR-DISPUTE-EXISTS       (err u110))
(define-constant ERR-NO-DISPUTE           (err u111))
(define-constant ERR-INVALID-SCORE        (err u112))
(define-constant ERR-TRANSFER-FAILED      (err u113))

;; Staking and scoring parameters
(define-constant MIN-VALIDATOR-STAKE      u1000000)  ;; 1 STX in microSTX
(define-constant BASE-REWARD-PER-DELIVERY u100)      ;; microSTX per confirmed delivery
(define-constant MAX-REPUTATION-SCORE     u100)
(define-constant INITIAL-REPUTATION       u50)
(define-constant DISPUTE-SLASH-AMOUNT     u50000)    ;; microSTX slashed on lost dispute

;; Subscription tiers (microSTX per block)
(define-constant TIER-BASIC    u10)
(define-constant TIER-PRO      u50)
(define-constant TIER-ENTERPRISE u200)

;; =============================================================================
;; DATA VARS
;; =============================================================================

(define-data-var total-validators     uint u0)
(define-data-var total-notifications  uint u0)
(define-data-var total-subscriptions  uint u0)
(define-data-var protocol-fee-pool    uint u0)   ;; accumulated protocol fees in microSTX

;; =============================================================================
;; DATA MAPS
;; =============================================================================

;; Validator registry
;; Maps principal -> validator info
(define-map validators
  principal
  {
    staked-amount:    uint,    ;; microSTX staked
    reputation:       uint,    ;; 0-100 score
    deliveries-ok:    uint,    ;; successful confirmed deliveries
    deliveries-total: uint,    ;; total deliveries attempted
    rewards-earned:   uint,    ;; total microSTX rewards earned (unclaimed)
    active:           bool,
    registered-at:    uint     ;; block height
  }
)

;; Subscriber registry
;; Maps principal -> subscription info
(define-map subscriptions
  principal
  {
    tier:           uint,   ;; 1=basic, 2=pro, 3=enterprise
    paid-until:     uint,   ;; block height subscription is valid until
    channels:       (list 5 (string-ascii 32)),  ;; e.g. "push","email","sms","wallet","webhook"
    filter-score:   uint,   ;; minimum relevance score 0-100 to receive notification
    active:         bool
  }
)

;; Sender registry (dApp developers / protocols)
;; Maps principal -> sender info
(define-map senders
  principal
  {
    reputation:      uint,
    notifications-sent: uint,
    disputes-lost:   uint,
    registered-at:   uint
  }
)

;; Notification records
;; Maps notification-id -> notification data
(define-map notifications
  uint
  {
    sender:          principal,
    validator:       principal,
    recipient:       principal,
    topic:           (string-ascii 64),   ;; e.g. "liquidation-risk","arb-opportunity"
    relevance-score: uint,                ;; AI-assigned 0-100
    delivered:       bool,
    confirmed:       bool,                ;; recipient acknowledged
    disputed:        bool,
    created-at:      uint,                ;; block height
    confirmed-at:    uint                 ;; block height of confirmation (0 if none)
  }
)

;; Dispute records
;; Maps notification-id -> dispute data
(define-map disputes
  uint
  {
    raised-by:   principal,
    reason:      (string-ascii 128),
    resolved:    bool,
    valid:       bool,   ;; true = dispute upheld, validator slashed
    resolved-at: uint
  }
)

;; =============================================================================
;; PRIVATE HELPERS
;; =============================================================================

;; Return validator data or fail
(define-private (get-validator-or-fail (addr principal))
  (match (map-get? validators addr)
    v (ok v)
    ERR-NOT-REGISTERED
  )
)

;; Clamp a uint to [0, MAX-REPUTATION-SCORE]
(define-private (clamp-reputation (score uint))
  (if (> score MAX-REPUTATION-SCORE)
    MAX-REPUTATION-SCORE
    score
  )
)

;; =============================================================================
;; VALIDATOR FUNCTIONS
;; =============================================================================

;; Register as a validator by staking STX
(define-public (register-validator)
  (let
    (
      (caller tx-sender)
      (stake  (stx-get-balance caller))
    )
    (asserts! (is-none (map-get? validators caller)) ERR-ALREADY-REGISTERED)
    (asserts! (>= stake MIN-VALIDATOR-STAKE) ERR-INSUFFICIENT-STAKE)
    (try! (stx-transfer? MIN-VALIDATOR-STAKE caller (as-contract tx-sender)))
    (map-set validators caller
      {
        staked-amount:    MIN-VALIDATOR-STAKE,
        reputation:       INITIAL-REPUTATION,
        deliveries-ok:    u0,
        deliveries-total: u0,
        rewards-earned:   u0,
        active:           true,
        registered-at:    block-height
      }
    )
    (var-set total-validators (+ (var-get total-validators) u1))
    (ok true)
  )
)

;; Validator adds more stake
(define-public (add-stake (amount uint))
  (let
    (
      (caller tx-sender)
      (v      (try! (get-validator-or-fail caller)))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? amount caller (as-contract tx-sender)))
    (map-set validators caller
      (merge v { staked-amount: (+ (get staked-amount v) amount) })
    )
    (ok true)
  )
)

;; Validator withdraws stake and deregisters
(define-public (deregister-validator)
  (let
    (
      (caller  tx-sender)
      (v       (try! (get-validator-or-fail caller)))
      (payout  (+ (get staked-amount v) (get rewards-earned v)))
    )
    (asserts! (get active v) ERR-NOT-REGISTERED)
    (try! (as-contract (stx-transfer? payout tx-sender caller)))
    (map-set validators caller
      (merge v { active: false, staked-amount: u0, rewards-earned: u0 })
    )
    (var-set total-validators (- (var-get total-validators) u1))
    (ok true)
  )
)

;; Validator claims accumulated rewards without deregistering
(define-public (claim-rewards)
  (let
    (
      (caller  tx-sender)
      (v       (try! (get-validator-or-fail caller)))
      (rewards (get rewards-earned v))
    )
    (asserts! (> rewards u0) ERR-INVALID-AMOUNT)
    (try! (as-contract (stx-transfer? rewards tx-sender caller)))
    (map-set validators caller (merge v { rewards-earned: u0 }))
    (ok rewards)
  )
)

;; =============================================================================
;; SUBSCRIPTION FUNCTIONS
;; =============================================================================

;; Subscribe to notification service
;; tier: 1=basic, 2=pro, 3=enterprise
;; duration-blocks: how many blocks to subscribe for
(define-public (subscribe
    (tier uint)
    (duration-blocks uint)
    (channels (list 5 (string-ascii 32)))
    (filter-score uint))
  (let
    (
      (caller        tx-sender)
      (rate          (if (is-eq tier u1) TIER-BASIC
                      (if (is-eq tier u2) TIER-PRO
                        TIER-ENTERPRISE)))
      (total-cost    (* rate duration-blocks))
      (expiry        (+ block-height duration-blocks))
    )
    (asserts! (is-none (map-get? subscriptions caller)) ERR-SUBSCRIPTION-EXISTS)
    (asserts! (and (>= tier u1) (<= tier u3)) ERR-INVALID-AMOUNT)
    (asserts! (<= filter-score u100) ERR-INVALID-SCORE)
    (asserts! (> duration-blocks u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? total-cost caller (as-contract tx-sender)))
    ;; 10% goes to protocol fee pool
    (var-set protocol-fee-pool (+ (var-get protocol-fee-pool) (/ total-cost u10)))
    (map-set subscriptions caller
      {
        tier:         tier,
        paid-until:   expiry,
        channels:     channels,
        filter-score: filter-score,
        active:       true
      }
    )
    (var-set total-subscriptions (+ (var-get total-subscriptions) u1))
    (ok expiry)
  )
)

;; Renew an existing subscription
(define-public (renew-subscription (additional-blocks uint))
  (let
    (
      (caller  tx-sender)
      (sub     (unwrap! (map-get? subscriptions caller) ERR-NO-SUBSCRIPTION))
      (rate    (if (is-eq (get tier sub) u1) TIER-BASIC
                 (if (is-eq (get tier sub) u2) TIER-PRO
                   TIER-ENTERPRISE)))
      (cost    (* rate additional-blocks))
      (new-expiry (+ (get paid-until sub) additional-blocks))
    )
    (asserts! (> additional-blocks u0) ERR-INVALID-AMOUNT)
    (try! (stx-transfer? cost caller (as-contract tx-sender)))
    (var-set protocol-fee-pool (+ (var-get protocol-fee-pool) (/ cost u10)))
    (map-set subscriptions caller (merge sub { paid-until: new-expiry }))
    (ok new-expiry)
  )
)

;; Cancel subscription (no refund - simplification)
(define-public (cancel-subscription)
  (let ((caller tx-sender))
    (asserts! (is-some (map-get? subscriptions caller)) ERR-NO-SUBSCRIPTION)
    (map-set subscriptions caller
      (merge (unwrap-panic (map-get? subscriptions caller)) { active: false })
    )
    (ok true)
  )
)

;; =============================================================================
;; SENDER REGISTRATION
;; =============================================================================

(define-public (register-sender)
  (let ((caller tx-sender))
    (asserts! (is-none (map-get? senders caller)) ERR-ALREADY-REGISTERED)
    (map-set senders caller
      {
        reputation:          INITIAL-REPUTATION,
        notifications-sent:  u0,
        disputes-lost:       u0,
        registered-at:       block-height
      }
    )
    (ok true)
  )
)

;; =============================================================================
;; NOTIFICATION LIFECYCLE
;; =============================================================================

;; Validator submits a new notification on behalf of a sender
;; relevance-score: AI-computed score 0-100
(define-public (submit-notification
    (recipient principal)
    (sender principal)
    (topic (string-ascii 64))
    (relevance-score uint))
  (let
    (
      (caller    tx-sender)
      (notif-id  (+ (var-get total-notifications) u1))
      (v         (try! (get-validator-or-fail caller)))
      (sub       (unwrap! (map-get? subscriptions recipient) ERR-NO-SUBSCRIPTION))
    )
    (asserts! (get active v) ERR-NOT-REGISTERED)
    (asserts! (get active sub) ERR-NO-SUBSCRIPTION)
    (asserts! (>= block-height (- (get paid-until sub) u1)) ERR-NO-SUBSCRIPTION)
    (asserts! (<= relevance-score u100) ERR-INVALID-SCORE)
    ;; Only deliver if relevance meets recipient's filter threshold
    (asserts! (>= relevance-score (get filter-score sub)) ERR-INVALID-SCORE)
    (map-set notifications notif-id
      {
        sender:          sender,
        validator:       caller,
        recipient:       recipient,
        topic:           topic,
        relevance-score: relevance-score,
        delivered:       true,
        confirmed:       false,
        disputed:        false,
        created-at:      block-height,
        confirmed-at:    u0
      }
    )
    ;; Update sender stats
    (match (map-get? senders sender)
      s (map-set senders sender
          (merge s { notifications-sent: (+ (get notifications-sent s) u1) }))
      true
    )
    ;; Update validator delivery count
    (map-set validators caller
      (merge v { deliveries-total: (+ (get deliveries-total v) u1) })
    )
    (var-set total-notifications notif-id)
    (ok notif-id)
  )
)

;; Recipient confirms delivery - triggers reward for validator
(define-public (confirm-delivery (notif-id uint))
  (let
    (
      (caller tx-sender)
      (n      (unwrap! (map-get? notifications notif-id) ERR-NOTIFICATION-NONE))
      (v      (try! (get-validator-or-fail (get validator n))))
    )
    (asserts! (is-eq caller (get recipient n)) ERR-NOT-AUTHORIZED)
    (asserts! (get delivered n) ERR-NOTIFICATION-NONE)
    (asserts! (not (get confirmed n)) ERR-ALREADY-CONFIRMED)
    ;; Mark confirmed
    (map-set notifications notif-id
      (merge n { confirmed: true, confirmed-at: block-height })
    )
    ;; Credit reward to validator
    (map-set validators (get validator n)
      (merge v
        {
          deliveries-ok:  (+ (get deliveries-ok v) u1),
          rewards-earned: (+ (get rewards-earned v) BASE-REWARD-PER-DELIVERY),
          reputation:     (clamp-reputation (+ (get reputation v) u1))
        }
      )
    )
    (ok true)
  )
)

;; =============================================================================
;; DISPUTE RESOLUTION
;; =============================================================================

;; Recipient or owner raises a dispute against a notification
(define-public (raise-dispute (notif-id uint) (reason (string-ascii 128)))
  (let
    (
      (caller tx-sender)
      (n      (unwrap! (map-get? notifications notif-id) ERR-NOTIFICATION-NONE))
    )
    (asserts!
      (or (is-eq caller (get recipient n)) (is-eq caller CONTRACT-OWNER))
      ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? disputes notif-id)) ERR-DISPUTE-EXISTS)
    (map-set disputes notif-id
      {
        raised-by:   caller,
        reason:      reason,
        resolved:    false,
        valid:       false,
        resolved-at: u0
      }
    )
    (map-set notifications notif-id (merge n { disputed: true }))
    (ok true)
  )
)

;; Contract owner resolves a dispute
;; upheld: true = dispute valid, slash validator; false = dispute rejected
(define-public (resolve-dispute (notif-id uint) (upheld bool))
  (let
    (
      (caller  tx-sender)
      (dispute (unwrap! (map-get? disputes notif-id) ERR-NO-DISPUTE))
      (n       (unwrap! (map-get? notifications notif-id) ERR-NOTIFICATION-NONE))
      (v       (try! (get-validator-or-fail (get validator n))))
    )
    (asserts! (is-eq caller CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (get resolved dispute)) ERR-ALREADY-CONFIRMED)
    (map-set disputes notif-id
      (merge dispute { resolved: true, valid: upheld, resolved-at: block-height })
    )
    (if upheld
      (let
        (
          (new-stake (if (>= (get staked-amount v) DISPUTE-SLASH-AMOUNT)
                       (- (get staked-amount v) DISPUTE-SLASH-AMOUNT)
                       u0))
        )
        ;; Slash validator stake and reduce reputation
        (map-set validators (get validator n)
          (merge v
            {
              staked-amount: new-stake,
              reputation:    (if (>= (get reputation v) u5)
                               (- (get reputation v) u5)
                               u0)
            }
          )
        )
        ;; Penalise sender reputation
        (match (map-get? senders (get sender n))
          s (map-set senders (get sender n)
              (merge s
                {
                  disputes-lost: (+ (get disputes-lost s) u1),
                  reputation:    (if (>= (get reputation s) u5)
                                   (- (get reputation s) u5)
                                   u0)
                }
              ))
          true
        )
      )
      ;; Dispute rejected - no penalties applied
      false
    )
    (ok upheld)
  )
)

;; =============================================================================
;; ADMIN
;; =============================================================================

;; Owner withdraws accumulated protocol fees
(define-public (withdraw-protocol-fees (amount uint))
  (let ((pool (var-get protocol-fee-pool)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= amount pool) ERR-INVALID-AMOUNT)
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT-OWNER)))
    (var-set protocol-fee-pool (- pool amount))
    (ok amount)
  )
)

;; =============================================================================
;; READ-ONLY FUNCTIONS
;; =============================================================================

(define-read-only (get-validator-info (addr principal))
  (map-get? validators addr)
)

(define-read-only (get-subscription-info (addr principal))
  (map-get? subscriptions addr)
)

(define-read-only (get-sender-info (addr principal))
  (map-get? senders addr)
)

(define-read-only (get-notification (notif-id uint))
  (map-get? notifications notif-id)
)

(define-read-only (get-dispute (notif-id uint))
  (map-get? disputes notif-id)
)

(define-read-only (get-protocol-stats)
  {
    total-validators:    (var-get total-validators),
    total-notifications: (var-get total-notifications),
    total-subscriptions: (var-get total-subscriptions),
    protocol-fee-pool:   (var-get protocol-fee-pool)
  }
)

(define-read-only (is-subscription-active (addr principal))
  (match (map-get? subscriptions addr)
    sub (and (get active sub) (>= (get paid-until sub) block-height))
    false
  )
)

(define-read-only (get-validator-delivery-rate (addr principal))
  (match (map-get? validators addr)
    v (if (is-eq (get deliveries-total v) u0)
        u0
        (/ (* (get deliveries-ok v) u100) (get deliveries-total v)))
    u0
  )
)
