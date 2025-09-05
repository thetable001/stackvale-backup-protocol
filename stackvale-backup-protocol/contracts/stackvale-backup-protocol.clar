;; Simplified StackVale Backup Protocol
;; Streamlined version with reduced complexity and error potential

;; Error Constants
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-INVALID-TIER (err u101))
(define-constant ERR-NODE-NOT-FOUND (err u102))
(define-constant ERR-INVALID-BACKUP (err u103))
(define-constant ERR-INVALID-STORAGE (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))

;; Data Variables
(define-data-var contract-owner principal tx-sender)
(define-data-var current-tier uint u1)
(define-data-var total-nodes uint u0)
(define-data-var base-reward uint u100)
(define-data-var protocol-active bool true)

;; Constants
(define-constant TIER-HOT u1)
(define-constant TIER-WARM u2)
(define-constant TIER-COLD u3)
(define-constant TIER-ARCHIVE u4)

(define-constant STORAGE-DISTRIBUTED u1)
(define-constant STORAGE-REPLICATED u2)
(define-constant STORAGE-CRITICAL u3)

;; Simplified Node Structure
(define-map nodes 
  principal 
  {
    reputation-score: uint,
    total-backups: uint,
    last-active-tier: uint,
    is-active: bool
  }
)

;; Simplified Backup Tracking
(define-map backups
  {node: principal, tier: uint, backup-id: uint}
  {
    storage-type: uint,
    reliability-rating: uint,
    block-height: uint,
    validated: bool
  }
)

;; Simple Storage Tracking
(define-map storages
  uint
  {
    storage-type: uint,
    active-backups: uint,
    total-participation: uint
  }
)

;; Tier Metrics
(define-map tier-stats
  uint
  {
    total-activity: uint,
    node-count: uint,
    rewards-distributed: uint
  }
)

;; Simple counter for backup IDs
(define-data-var next-backup-id uint u1)

;; Initialize Contract
(define-private (initialize-storages)
  (begin
    (map-set storages STORAGE-DISTRIBUTED {
      storage-type: STORAGE-DISTRIBUTED,
      active-backups: u0,
      total-participation: u0
    })
    (map-set storages STORAGE-REPLICATED {
      storage-type: STORAGE-REPLICATED,
      active-backups: u0,
      total-participation: u0
    })
    (map-set storages STORAGE-CRITICAL {
      storage-type: STORAGE-CRITICAL,
      active-backups: u0,
      total-participation: u0
    })
    (ok true)
  )
)

;; Owner Functions
(define-public (set-base-reward (new-reward uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set base-reward new-reward)
    (ok true)
  )
)

(define-public (advance-tier)
  (let ((current (var-get current-tier)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set current-tier 
      (if (is-eq current u4) u1 (+ current u1)))
    (ok true)
  )
)

(define-public (set-protocol-active (active bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    (var-set protocol-active active)
    (ok true)
  )
)

;; Node Functions
(define-public (register-node)
  (let ((node tx-sender))
    (asserts! (var-get protocol-active) ERR-NOT-AUTHORIZED)
    (asserts! (is-none (map-get? nodes node)) ERR-ALREADY-EXISTS)
    
    (map-set nodes node {
      reputation-score: u100,
      total-backups: u0,
      last-active-tier: (var-get current-tier),
      is-active: true
    })
    (var-set total-nodes (+ (var-get total-nodes) u1))
    (ok true)
  )
)

(define-public (submit-backup (storage-type uint) (reliability-rating uint))
  (let (
    (node tx-sender)
    (tier (var-get current-tier))
    (backup-id (var-get next-backup-id))
    (node-data (unwrap! (map-get? nodes node) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-NOT-AUTHORIZED)
    (asserts! (and (>= storage-type u1) (<= storage-type u3)) ERR-INVALID-STORAGE)
    (asserts! (and (>= reliability-rating u1) (<= reliability-rating u10)) ERR-INVALID-BACKUP)
    
    ;; Record backup
    (map-set backups {node: node, tier: tier, backup-id: backup-id} {
      storage-type: storage-type,
      reliability-rating: reliability-rating,
      block-height: block-height,
      validated: false
    })
    
    ;; Update node data
    (map-set nodes node (merge node-data {
      total-backups: (+ (get total-backups node-data) u1),
      last-active-tier: tier
    }))
    
    ;; Update storage participation
    (let ((storage-data (unwrap! (map-get? storages storage-type) ERR-INVALID-STORAGE)))
      (map-set storages storage-type (merge storage-data {
        total-participation: (+ (get total-participation storage-data) u1)
      }))
    )
    
    ;; Increment backup counter
    (var-set next-backup-id (+ backup-id u1))
    (ok backup-id)
  )
)

(define-public (validate-backup (node principal) (tier uint) (backup-id uint))
  (let (
    (validator tx-sender)
    (backup-key {node: node, tier: tier, backup-id: backup-id})
    (backup-data (unwrap! (map-get? backups backup-key) ERR-NODE-NOT-FOUND))
  )
    (asserts! (var-get protocol-active) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? nodes validator)) ERR-NODE-NOT-FOUND)
    (asserts! (not (is-eq validator node)) ERR-NOT-AUTHORIZED) ;; Can't validate own backup
    
    ;; Mark as validated
    (map-set backups backup-key (merge backup-data {
      validated: true
    }))
    
    ;; Update validator's reputation
    (let ((validator-data (unwrap! (map-get? nodes validator) ERR-NODE-NOT-FOUND)))
      (map-set nodes validator (merge validator-data {
        reputation-score: (+ (get reputation-score validator-data) u5)
      }))
    )
    
    (ok true)
  )
)

(define-public (distribute-tier-rewards)
  (let ((tier (var-get current-tier)))
    (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-NOT-AUTHORIZED)
    
    ;; Update tier stats
    (map-set tier-stats tier {
      total-activity: (get-tier-activity tier),
      node-count: (var-get total-nodes),
      rewards-distributed: (* (var-get base-reward) (var-get total-nodes))
    })
    (ok true)
  )
)

;; Helper Functions
(define-private (get-tier-activity (tier uint))
  ;; Simple activity calculation - returns a placeholder value
  ;; In a real implementation, this would count actual backups for the tier
  u10
)

;; Read-Only Functions
(define-read-only (get-node-info (node principal))
  (map-get? nodes node)
)

(define-read-only (get-backup (node principal) (tier uint) (backup-id uint))
  (map-get? backups {node: node, tier: tier, backup-id: backup-id})
)

(define-read-only (get-storage-info (storage-type uint))
  (map-get? storages storage-type)
)

(define-read-only (get-tier-stats (tier uint))
  (map-get? tier-stats tier)
)

(define-read-only (get-current-tier)
  (var-get current-tier)
)

(define-read-only (get-protocol-status)
  (var-get protocol-active)
)

(define-read-only (get-contract-stats)
  {
    current-tier: (var-get current-tier),
    total-nodes: (var-get total-nodes),
    base-reward: (var-get base-reward),
    protocol-active: (var-get protocol-active),
    next-backup-id: (var-get next-backup-id)
  }
)

(define-read-only (get-node-backups (node principal) (tier uint))
  ;; Returns basic info about node's backups for a tier
  {
    node: node,
    tier: tier,
    total-backups: (default-to u0 
      (get total-backups (map-get? nodes node)))
  }
)

;; Initialize contract on deployment
(initialize-storages)