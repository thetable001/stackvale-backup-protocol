;; Enhanced StackVale Backup Protocol
;; Improved version with better error handling, validation, and architecture

;; ============================================
;; ERROR CODES
;; ============================================
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-TIER (err u101))
(define-constant ERR-NODE-NOT-FOUND (err u102))
(define-constant ERR-INVALID-BACKUP (err u103))
(define-constant ERR-INVALID-STORAGE (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-PROTOCOL-INACTIVE (err u106))
(define-constant ERR-INSUFFICIENT-REPUTATION (err u107))
(define-constant ERR-BACKUP-ALREADY-VALIDATED (err u108))
(define-constant ERR-INVALID-RATING (err u109))
(define-constant ERR-NODE-INACTIVE (err u110))

;; ============================================
;; CONFIGURATION
;; ============================================
(define-data-var contract-owner principal tx-sender)
(define-data-var current-tier uint u1)
(define-data-var total-active-nodes uint u0)
(define-data-var base-reward uint u100)
(define-data-var protocol-active bool true)
(define-data-var next-backup-id uint u1)
(define-data-var validation-threshold uint u3) ;; Minimum validations needed
(define-data-var reputation-threshold uint u50) ;; Minimum reputation to validate

;; ============================================
;; TIER CONSTANTS
;; ============================================
(define-constant TIER-HOT u1)       ;; High-frequency access
(define-constant TIER-WARM u2)      ;; Medium-frequency access  
(define-constant TIER-COLD u3)      ;; Low-frequency access
(define-constant TIER-ARCHIVE u4)   ;; Long-term storage

;; ============================================
;; STORAGE TYPE CONSTANTS
;; ============================================
(define-constant STORAGE-DISTRIBUTED u1)  ;; Distributed across network
(define-constant STORAGE-REPLICATED u2)   ;; Multiple copies maintained
(define-constant STORAGE-CRITICAL u3)     ;; High-availability critical data

;; ============================================
;; REWARD MULTIPLIERS
;; ============================================
(define-constant MULTIPLIER-HOT u10)
(define-constant MULTIPLIER-WARM u8)
(define-constant MULTIPLIER-COLD u6)
(define-constant MULTIPLIER-ARCHIVE u15)

;; ============================================
;; DATA STRUCTURES
;; ============================================

;; Enhanced Node Structure
(define-map nodes 
  principal 
  {
    reputation-score: uint,
    total-backups: uint,
    validated-backups: uint,
    last-active-tier: uint,
    last-active-block: uint,
    is-active: bool,
    registration-block: uint,
    total-validations-performed: uint,
    successful-validations: uint
  }
)

;; Enhanced Backup Tracking
(define-map backups
  {node: principal, tier: uint, backup-id: uint}
  {
    storage-type: uint,
    reliability-rating: uint,
    block-height: uint,
    validated: bool,
    validation-count: uint,
    validators: (list 10 principal),
    data-hash: (buff 32),
    reward-claimed: bool
  }
)

;; Storage Analytics
(define-map storage-analytics
  uint
  {
    storage-type: uint,
    active-backups: uint,
    total-participation: uint,
    average-reliability: uint,
    last-updated: uint
  }
)

;; Tier Performance Metrics
(define-map tier-metrics
  uint
  {
    total-backups: uint,
    active-nodes: uint,
    rewards-distributed: uint,
    average-reliability: uint,
    last-epoch-block: uint
  }
)

;; Node Tier Participation
(define-map node-tier-stats
  {node: principal, tier: uint}
  {
    backups-count: uint,
    validations-count: uint,
    last-participation: uint,
    tier-reputation: uint
  }
)

;; Validation History
(define-map validation-history
  {backup-key: {node: principal, tier: uint, backup-id: uint}, validator: principal}
  {
    validation-block: uint,
    validation-result: bool,
    validator-reputation-at-time: uint
  }
)

;; ============================================
;; INITIALIZATION
;; ============================================
(define-private (initialize-protocol)
  (begin
    ;; Initialize storage analytics
    (map-set storage-analytics STORAGE-DISTRIBUTED {
      storage-type: STORAGE-DISTRIBUTED,
      active-backups: u0,
      total-participation: u0,
      average-reliability: u0,
      last-updated: block-height
    })
    (map-set storage-analytics STORAGE-REPLICATED {
      storage-type: STORAGE-REPLICATED,
      active-backups: u0,
      total-participation: u0,
      average-reliability: u0,
      last-updated: block-height
    })
    (map-set storage-analytics STORAGE-CRITICAL {
      storage-type: STORAGE-CRITICAL,
      active-backups: u0,
      total-participation: u0,
      average-reliability: u0,
      last-updated: block-height
    })
    
    ;; Initialize tier metrics
    (map-set tier-metrics TIER-HOT {
      total-backups: u0,
      active-nodes: u0,
      rewards-distributed: u0,
      average-reliability: u0,
      last-epoch-block: block-height
    })
    (map-set tier-metrics TIER-WARM {
      total-backups: u0,
      active-nodes: u0,
      rewards-distributed: u0,
      average-reliability: u0,
      last-epoch-block: block-height
    })
    (map-set tier-metrics TIER-COLD {
      total-backups: u0,
      active-nodes: u0,
      rewards-distributed: u0,
      average-reliability: u0,
      last-epoch-block: block-height
    })
    (map-set tier-metrics TIER-ARCHIVE {
      total-backups: u0,
      active-nodes: u0,
      rewards-distributed: u0,
      average-reliability: u0,
      last-epoch-block: block-height
    })
    (ok true)
  )
)

;; ============================================
;; ADMIN FUNCTIONS
;; ============================================
(define-public (set-base-reward (new-reward uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (> new-reward u0) ERR-INVALID-BACKUP)
    (var-set base-reward new-reward)
    (ok true)
  )
)

(define-public (advance-tier)
  (let ((current (var-get current-tier)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set current-tier 
      (if (is-eq current TIER-ARCHIVE) TIER-HOT (+ current u1)))
    (ok (var-get current-tier))
  )
)

(define-public (set-protocol-active (active bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set protocol-active active)
    (ok true)
  )
)

(define-public (update-validation-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= new-threshold u1) (<= new-threshold u10)) ERR-INVALID-BACKUP)
    (var-set validation-threshold new-threshold)
    (ok true)
  )
)

(define-public (update-reputation-threshold (new-threshold uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= new-threshold u0) (<= new-threshold u1000)) ERR-INVALID-BACKUP)
    (var-set reputation-threshold new-threshold)
    (ok true)
  )
)

;; ============================================
;; NODE MANAGEMENT
;; ============================================
(define-public (register-node)
  (let ((node tx-sender))
    (asserts! (var-get protocol-active) ERR-PROTOCOL-INACTIVE)
    (asserts! (is-none (map-get? nodes node)) ERR-ALREADY-EXISTS)
    
    (map-set nodes node {
      reputation-score: u100,
      total-backups: u0,
      validated-backups: u0,
      last-active-tier: (var-get current-tier),
      last-active-block: block-height,
      is-active: true,
      registration-block: block-height,
      total-validations-performed: u0,
      successful-validations: u0
    })
    (var-set total-active-nodes (+ (var-get total-active-nodes) u1))
    (ok true)
  )
)

(define-public (deactivate-node)
  (let (
    (node tx-sender)
    (node-data (unwrap! (map-get? nodes node) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-PROTOCOL-INACTIVE)
    (asserts! (get is-active node-data) ERR-NODE-INACTIVE)
    
    (map-set nodes node (merge node-data {
      is-active: false,
      last-active-block: block-height
    }))
    (var-set total-active-nodes (- (var-get total-active-nodes) u1))
    (ok true)
  )
)

(define-public (reactivate-node)
  (let (
    (node tx-sender)
    (node-data (unwrap! (map-get? nodes node) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-PROTOCOL-INACTIVE)
    (asserts! (not (get is-active node-data)) ERR-ALREADY-EXISTS)
    
    (map-set nodes node (merge node-data {
      is-active: true,
      last-active-block: block-height,
      last-active-tier: (var-get current-tier)
    }))
    (var-set total-active-nodes (+ (var-get total-active-nodes) u1))
    (ok true)
  )
)

;; ============================================
;; BACKUP OPERATIONS
;; ============================================
(define-public (submit-backup (storage-type uint) (reliability-rating uint) (data-hash (buff 32)))
  (let (
    (node tx-sender)
    (tier (var-get current-tier))
    (backup-id (var-get next-backup-id))
    (node-data (unwrap! (map-get? nodes node) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-PROTOCOL-INACTIVE)
    (asserts! (get is-active node-data) ERR-NODE-INACTIVE)
    (asserts! (is-valid-storage-type storage-type) ERR-INVALID-STORAGE)
    (asserts! (is-valid-reliability-rating reliability-rating) ERR-INVALID-RATING)
    
    ;; Record backup
    (map-set backups {node: node, tier: tier, backup-id: backup-id} {
      storage-type: storage-type,
      reliability-rating: reliability-rating,
      block-height: block-height,
      validated: false,
      validation-count: u0,
      validators: (list),
      data-hash: data-hash,
      reward-claimed: false
    })
    
    ;; Update node statistics
    (map-set nodes node (merge node-data {
      total-backups: (+ (get total-backups node-data) u1),
      last-active-tier: tier,
      last-active-block: block-height
    }))
    
    ;; Update node-tier statistics
    (update-node-tier-stats node tier u1 u0)
    
    ;; Update storage analytics (skip if fails)
    (update-storage-analytics-safe storage-type)
    
    ;; Update tier metrics (skip if fails)
    (update-tier-metrics-safe tier)
    
    ;; Increment backup counter
    (var-set next-backup-id (+ backup-id u1))
    (ok backup-id)
  )
)

(define-public (validate-backup (node principal) (tier uint) (backup-id uint) (validation-result bool))
  (let (
    (validator tx-sender)
    (backup-key {node: node, tier: tier, backup-id: backup-id})
    (backup-data (unwrap! (map-get? backups backup-key) ERR-NODE-NOT-FOUND))
    (validator-data (unwrap! (map-get? nodes validator) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-PROTOCOL-INACTIVE)
    (asserts! (get is-active validator-data) ERR-NODE-INACTIVE)
    (asserts! (not (is-eq validator node)) ERR-NOT-AUTHORIZED)
    (asserts! (>= (get reputation-score validator-data) (var-get reputation-threshold)) ERR-INSUFFICIENT-REPUTATION)
    (asserts! (< (get validation-count backup-data) (var-get validation-threshold)) ERR-BACKUP-ALREADY-VALIDATED)
    
    ;; Check if validator already validated this backup
    (asserts! (is-none (map-get? validation-history {backup-key: backup-key, validator: validator})) ERR-ALREADY-EXISTS)
    
    ;; Record validation
    (map-set validation-history {backup-key: backup-key, validator: validator} {
      validation-block: block-height,
      validation-result: validation-result,
      validator-reputation-at-time: (get reputation-score validator-data)
    })
    
    ;; Update backup validation info
    (let ((new-validation-count (+ (get validation-count backup-data) u1)))
      (map-set backups backup-key (merge backup-data {
        validation-count: new-validation-count,
        validators: (unwrap-panic (as-max-len? (append (get validators backup-data) validator) u10)),
        validated: (>= new-validation-count (var-get validation-threshold))
      }))
    )
    
    ;; Update validator statistics
    (map-set nodes validator (merge validator-data {
      total-validations-performed: (+ (get total-validations-performed validator-data) u1),
      successful-validations: (if validation-result 
        (+ (get successful-validations validator-data) u1)
        (get successful-validations validator-data)),
      reputation-score: (if validation-result 
        (+ (get reputation-score validator-data) u3)
        (get reputation-score validator-data)),
      last-active-block: block-height
    }))
    
    ;; Update node-tier stats for validator
    (update-node-tier-stats validator tier u0 u1)
    
    (ok true)
  )
)

;; ============================================
;; REWARD SYSTEM
;; ============================================
(define-public (claim-backup-reward (tier uint) (backup-id uint))
  (let (
    (node tx-sender)
    (backup-key {node: node, tier: tier, backup-id: backup-id})
    (backup-data (unwrap! (map-get? backups backup-key) ERR-NODE-NOT-FOUND))
    (node-data (unwrap! (map-get? nodes node) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-PROTOCOL-INACTIVE)
    (asserts! (get validated backup-data) ERR-INVALID-BACKUP)
    (asserts! (not (get reward-claimed backup-data)) ERR-ALREADY-EXISTS)
    
    ;; Calculate reward based on tier and reliability
    (let ((reward (calculate-backup-reward tier (get reliability-rating backup-data))))
      ;; Mark reward as claimed
      (map-set backups backup-key (merge backup-data {
        reward-claimed: true
      }))
      
      ;; Update node's validated backups count
      (map-set nodes node (merge node-data {
        validated-backups: (+ (get validated-backups node-data) u1)
      }))
      
      (ok reward)
    )
  )
)

(define-public (distribute-tier-rewards)
  (let ((tier (var-get current-tier)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    (let ((total-reward (calculate-tier-total-reward tier)))
      ;; Update tier metrics with reward distribution (skip if fails)
      (let ((tier-data-result (map-get? tier-metrics tier)))
        (match tier-data-result
          some-tier-data (begin
            (map-set tier-metrics tier (merge some-tier-data {
              rewards-distributed: (+ (get rewards-distributed some-tier-data) total-reward),
              last-epoch-block: block-height
            }))
            (ok total-reward))
          (ok total-reward)))
    )
  )
)

;; ============================================
;; HELPER FUNCTIONS
;; ============================================
(define-private (is-valid-storage-type (storage-type uint))
  (and (>= storage-type STORAGE-DISTRIBUTED) (<= storage-type STORAGE-CRITICAL))
)

(define-private (is-valid-reliability-rating (rating uint))
  (and (>= rating u1) (<= rating u10))
)

(define-private (calculate-backup-reward (tier uint) (reliability uint))
  (let ((base (var-get base-reward)))
    (* base 
       (get-tier-multiplier tier)
       reliability)
  )
)

(define-private (get-tier-multiplier (tier uint))
  (if (is-eq tier TIER-HOT) MULTIPLIER-HOT
    (if (is-eq tier TIER-WARM) MULTIPLIER-WARM
      (if (is-eq tier TIER-COLD) MULTIPLIER-COLD
        MULTIPLIER-ARCHIVE)))
)

(define-private (calculate-tier-total-reward (tier uint))
  (* (var-get base-reward) 
     (get-tier-multiplier tier) 
     (get-tier-activity tier))
)

(define-private (get-tier-activity (tier uint))
  (default-to u0 
    (get total-backups (map-get? tier-metrics tier)))
)

;; Safe version that doesn't cause type errors
(define-private (update-storage-analytics-safe (storage-type uint))
  (let ((analytics-result (map-get? storage-analytics storage-type)))
    (match analytics-result
      some-analytics (begin
        (map-set storage-analytics storage-type (merge some-analytics {
          total-participation: (+ (get total-participation some-analytics) u1),
          last-updated: block-height
        }))
        true)
      false))
)

;; Safe version that doesn't cause type errors  
(define-private (update-tier-metrics-safe (tier uint))
  (let ((metrics-result (map-get? tier-metrics tier)))
    (match metrics-result
      some-metrics (begin
        (map-set tier-metrics tier (merge some-metrics {
          total-backups: (+ (get total-backups some-metrics) u1)
        }))
        true)
      false))
)

(define-private (update-node-tier-stats (node principal) (tier uint) (backup-inc uint) (validation-inc uint))
  (let ((current-stats (default-to 
    {backups-count: u0, validations-count: u0, last-participation: u0, tier-reputation: u0}
    (map-get? node-tier-stats {node: node, tier: tier}))))
    (map-set node-tier-stats {node: node, tier: tier} {
      backups-count: (+ (get backups-count current-stats) backup-inc),
      validations-count: (+ (get validations-count current-stats) validation-inc),
      last-participation: block-height,
      tier-reputation: (+ (get tier-reputation current-stats) (+ backup-inc validation-inc))
    })
  )
)

;; ============================================
;; READ-ONLY FUNCTIONS
;; ============================================
(define-read-only (get-node-info (node principal))
  (map-get? nodes node)
)

(define-read-only (get-backup-info (node principal) (tier uint) (backup-id uint))
  (map-get? backups {node: node, tier: tier, backup-id: backup-id})
)

(define-read-only (get-storage-analytics (storage-type uint))
  (map-get? storage-analytics storage-type)
)

(define-read-only (get-tier-metrics (tier uint))
  (map-get? tier-metrics tier)
)

(define-read-only (get-node-tier-stats (node principal) (tier uint))
  (map-get? node-tier-stats {node: node, tier: tier})
)

(define-read-only (get-validation-info (backup-key {node: principal, tier: uint, backup-id: uint}) (validator principal))
  (map-get? validation-history {backup-key: backup-key, validator: validator})
)

(define-read-only (get-protocol-config)
  {
    current-tier: (var-get current-tier),
    total-active-nodes: (var-get total-active-nodes),
    base-reward: (var-get base-reward),
    protocol-active: (var-get protocol-active),
    next-backup-id: (var-get next-backup-id),
    validation-threshold: (var-get validation-threshold),
    reputation-threshold: (var-get reputation-threshold)
  }
)

(define-read-only (get-node-reputation-score (node principal))
  (default-to u0 
    (get reputation-score (map-get? nodes node)))
)

(define-read-only (calculate-node-efficiency (node principal))
  (let ((node-data (map-get? nodes node)))
    (match node-data
      some-data (let ((total-validations (get total-validations-performed some-data)))
        (if (> total-validations u0)
          (/ (* (get successful-validations some-data) u100) total-validations)
          u100))
      u0))
)


;; ============================================
;; CONTRACT INITIALIZATION
;; ============================================
(initialize-protocol)