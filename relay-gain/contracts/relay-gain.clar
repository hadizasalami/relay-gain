;; RelayGain - Decentralized Storage Infrastructure with Predictive Caching
;; A storage platform with incentive mechanisms, reputation scoring, and dual-token economics

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-balance (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-price (err u104))
(define-constant err-node-not-registered (err u105))
(define-constant err-file-exists (err u106))
(define-constant err-insufficient-reputation (err u107))
(define-constant err-lock-active (err u108))
(define-constant err-invalid-redundancy (err u109))

;; Minimum reputation score required for storage operations
(define-constant min-reputation-score u50)
(define-constant max-redundancy-factor u10)
(define-constant reputation-decay-rate u1) ;; Per 1000 blocks

;; Data Variables
(define-data-var file-nonce uint u0)
(define-data-var node-nonce uint u0)
(define-data-var base-storage-price uint u1000) ;; Base price per MB per 1000 blocks
(define-data-var relay-token-supply uint u1000000000) ;; Governance token supply
(define-data-var gain-token-supply uint u10000000000) ;; Transaction token supply
(define-data-var total-network-capacity uint u0)
(define-data-var total-stored-data uint u0)

;; Data Maps

;; Storage Node Registry
(define-map storage-nodes
  { node-id: uint }
  {
    operator: principal,
    node-address: (string-ascii 128),
    capacity: uint, ;; in MB
    available-capacity: uint,
    reputation-score: uint,
    total-stored: uint,
    uptime-percentage: uint,
    registration-height: uint,
    last-active-height: uint,
    earnings: uint,
    stake-amount: uint
  }
)

;; File Storage Records
(define-map stored-files
  { file-id: uint }
  {
    owner: principal,
    file-hash: (buff 32),
    file-size: uint, ;; in MB
    shard-count: uint,
    redundancy-factor: uint,
    storage-cost: uint,
    payment-height: uint,
    expiry-height: uint,
    access-count: uint,
    is-encrypted: bool,
    metadata-uri: (string-ascii 256)
  }
)

;; File Shard Distribution (which nodes store which file shards)
(define-map file-shards
  { file-id: uint, shard-index: uint }
  {
    node-id: uint,
    shard-hash: (buff 32),
    verified: bool
  }
)

;; Data Inheritance Protocol (time-locked access)
(define-map inheritance-locks
  { file-id: uint }
  {
    beneficiary: principal,
    unlock-height: uint,
    conditions-met: bool
  }
)

;; User token balances (RELAY governance token)
(define-map relay-balances
  { user: principal }
  { balance: uint }
)

;; User token balances (GAIN transaction token)
(define-map gain-balances
  { user: principal }
  { balance: uint }
)

;; Node operator staking
(define-map node-stakes
  { operator: principal }
  {
    staked-relay: uint,
    stake-height: uint,
    unlock-height: uint
  }
)

;; Storage payments ledger
(define-map payment-records
  { payment-id: uint }
  {
    payer: principal,
    file-id: uint,
    amount: uint,
    payment-height: uint,
    duration: uint
  }
)

;; Caching prediction scores (simulated ML output)
(define-map cache-predictions
  { file-id: uint }
  {
    prediction-score: uint, ;; 0-100
    access-frequency: uint,
    last-accessed: uint,
    cache-priority: uint
  }
)

;; Audit trail for compliance
(define-map audit-logs
  { log-id: uint }
  {
    file-id: uint,
    action: (string-ascii 64),
    actor: principal,
    timestamp: uint,
    details: (string-ascii 256)
  }
)

;; Read-only functions

(define-read-only (get-storage-node (node-id uint))
  (map-get? storage-nodes { node-id: node-id })
)

(define-read-only (get-file-info (file-id uint))
  (map-get? stored-files { file-id: file-id })
)

(define-read-only (get-file-shard (file-id uint) (shard-index uint))
  (map-get? file-shards { file-id: file-id, shard-index: shard-index })
)

(define-read-only (get-relay-balance (user principal))
  (default-to { balance: u0 } (map-get? relay-balances { user: user }))
)

(define-read-only (get-gain-balance (user principal))
  (default-to { balance: u0 } (map-get? gain-balances { user: user }))
)

(define-read-only (get-inheritance-lock (file-id uint))
  (map-get? inheritance-locks { file-id: file-id })
)

(define-read-only (get-cache-prediction (file-id uint))
  (map-get? cache-predictions { file-id: file-id })
)

(define-read-only (get-node-stake (operator principal))
  (map-get? node-stakes { operator: operator })
)

;; Calculate dynamic storage price based on network supply/demand
(define-read-only (calculate-storage-price (size uint) (duration uint))
  (let
    (
      (capacity-utilization (if (> (var-get total-network-capacity) u0)
        (/ (* (var-get total-stored-data) u100) (var-get total-network-capacity))
        u50))
      (demand-multiplier (+ u100 capacity-utilization))
      (base-cost (* (var-get base-storage-price) size))
      (duration-cost (* base-cost (/ duration u1000)))
      (final-price (/ (* duration-cost demand-multiplier) u100))
    )
    final-price
  )
)

;; Calculate node reputation decay
(define-read-only (calculate-reputation (node-id uint))
  (match (get-storage-node node-id)
    node
      (let
        (
          (blocks-inactive (- block-height (get last-active-height node)))
          (decay-amount (/ (* blocks-inactive reputation-decay-rate) u1000))
          (current-reputation (get reputation-score node))
          (decayed-reputation (if (> current-reputation decay-amount)
            (- current-reputation decay-amount)
            u0))
        )
        decayed-reputation
      )
    u0
  )
)

;; Public functions

;; Initialize user with RELAY and GAIN tokens
(define-public (initialize-user (relay-amount uint) (gain-amount uint))
  (begin
    (map-set relay-balances
      { user: tx-sender }
      { balance: relay-amount }
    )
    (map-set gain-balances
      { user: tx-sender }
      { balance: gain-amount }
    )
    (ok true)
  )
)

;; Register as a storage node operator
(define-public (register-storage-node 
  (node-address (string-ascii 128))
  (capacity uint)
  (stake-amount uint))
  (let
    (
      (node-id (+ (var-get node-nonce) u1))
      (caller tx-sender)
      (relay-balance (get balance (get-relay-balance caller)))
    )
    ;; Verify sufficient RELAY tokens for staking
    (asserts! (>= relay-balance stake-amount) err-insufficient-balance)
    
    ;; Register node
    (map-set storage-nodes
      { node-id: node-id }
      {
        operator: caller,
        node-address: node-address,
        capacity: capacity,
        available-capacity: capacity,
        reputation-score: u100,
        total-stored: u0,
        uptime-percentage: u100,
        registration-height: block-height,
        last-active-height: block-height,
        earnings: u0,
        stake-amount: stake-amount
      }
    )
    
    ;; Record stake
    (map-set node-stakes
      { operator: caller }
      {
        staked-relay: stake-amount,
        stake-height: block-height,
        unlock-height: (+ block-height u144000) ;; ~1000 days
      }
    )
    
    ;; Deduct stake from balance
    (map-set relay-balances
      { user: caller }
      { balance: (- relay-balance stake-amount) }
    )
    
    ;; Update network capacity
    (var-set total-network-capacity (+ (var-get total-network-capacity) capacity))
    (var-set node-nonce node-id)
    
    (ok node-id)
  )
)

;; Store a file on the network
(define-public (store-file
  (file-hash (buff 32))
  (file-size uint)
  (shard-count uint)
  (redundancy-factor uint)
  (duration uint)
  (is-encrypted bool)
  (metadata-uri (string-ascii 256)))
  (let
    (
      (file-id (+ (var-get file-nonce) u1))
      (caller tx-sender)
      (storage-cost (calculate-storage-price file-size duration))
      (gain-balance (get balance (get-gain-balance caller)))
      (expiry-height (+ block-height duration))
    )
    ;; Validate inputs
    (asserts! (<= redundancy-factor max-redundancy-factor) err-invalid-redundancy)
    (asserts! (>= gain-balance storage-cost) err-insufficient-balance)
    
    ;; Store file record
    (map-set stored-files
      { file-id: file-id }
      {
        owner: caller,
        file-hash: file-hash,
        file-size: file-size,
        shard-count: shard-count,
        redundancy-factor: redundancy-factor,
        storage-cost: storage-cost,
        payment-height: block-height,
        expiry-height: expiry-height,
        access-count: u0,
        is-encrypted: is-encrypted,
        metadata-uri: metadata-uri
      }
    )
    
    ;; Deduct GAIN tokens for storage
    (map-set gain-balances
      { user: caller }
      { balance: (- gain-balance storage-cost) }
    )
    
    ;; Burn a portion of GAIN tokens (10% deflationary mechanism)
    (var-set gain-token-supply (- (var-get gain-token-supply) (/ storage-cost u10)))
    
    ;; Update total stored data
    (var-set total-stored-data (+ (var-get total-stored-data) file-size))
    (var-set file-nonce file-id)
    
    ;; Initialize cache prediction
    (map-set cache-predictions
      { file-id: file-id }
      {
        prediction-score: u50,
        access-frequency: u0,
        last-accessed: block-height,
        cache-priority: u5
      }
    )
    
    (ok file-id)
  )
)

;; Assign file shard to storage node
(define-public (assign-shard-to-node
  (file-id uint)
  (shard-index uint)
  (node-id uint)
  (shard-hash (buff 32)))
  (let
    (
      (file-info (unwrap! (get-file-info file-id) err-not-found))
      (node (unwrap! (get-storage-node node-id) err-node-not-registered))
      (caller tx-sender)
    )
    ;; Verify caller owns the file
    (asserts! (is-eq caller (get owner file-info)) err-unauthorized)
    
    ;; Verify node has sufficient capacity
    (asserts! (>= (get available-capacity node) (get file-size file-info)) err-insufficient-balance)
    
    ;; Verify node reputation
    (asserts! (>= (get reputation-score node) min-reputation-score) err-insufficient-reputation)
    
    ;; Assign shard
    (map-set file-shards
      { file-id: file-id, shard-index: shard-index }
      {
        node-id: node-id,
        shard-hash: shard-hash,
        verified: false
      }
    )
    
    ;; Update node capacity
    (map-set storage-nodes
      { node-id: node-id }
      (merge node {
        available-capacity: (- (get available-capacity node) (get file-size file-info)),
        total-stored: (+ (get total-stored node) (get file-size file-info))
      })
    )
    
    (ok true)
  )
)

;; Verify shard storage (node confirms storage)
(define-public (verify-shard-storage (file-id uint) (shard-index uint))
  (let
    (
      (shard (unwrap! (get-file-shard file-id shard-index) err-not-found))
      (node (unwrap! (get-storage-node (get node-id shard)) err-node-not-registered))
    )
    ;; Verify caller is the node operator
    (asserts! (is-eq tx-sender (get operator node)) err-unauthorized)
    
    ;; Mark shard as verified
    (map-set file-shards
      { file-id: file-id, shard-index: shard-index }
      (merge shard { verified: true })
    )
    
    ;; Update node activity
    (map-set storage-nodes
      { node-id: (get node-id shard) }
      (merge node { last-active-height: block-height })
    )
    
    (ok true)
  )
)

;; Access file (increments access count for ML caching predictions)
(define-public (access-file (file-id uint))
  (let
    (
      (file-info (unwrap! (get-file-info file-id) err-not-found))
      (cache-data (unwrap! (get-cache-prediction file-id) err-not-found))
    )
    ;; Update access count
    (map-set stored-files
      { file-id: file-id }
      (merge file-info { access-count: (+ (get access-count file-info) u1) })
    )
    
    ;; Update cache prediction
    (map-set cache-predictions
      { file-id: file-id }
      (merge cache-data {
        access-frequency: (+ (get access-frequency cache-data) u1),
        last-accessed: block-height,
        prediction-score: (if (< (get prediction-score cache-data) u95)
          (+ (get prediction-score cache-data) u5)
          u100),
        cache-priority: (if (> (get access-frequency cache-data) u10) u10 u5)
      })
    )
    
    (ok true)
  )
)

;; Set up data inheritance protocol
(define-public (setup-inheritance-lock
  (file-id uint)
  (beneficiary principal)
  (unlock-duration uint))
  (let
    (
      (file-info (unwrap! (get-file-info file-id) err-not-found))
      (caller tx-sender)
    )
    ;; Verify caller owns the file
    (asserts! (is-eq caller (get owner file-info)) err-unauthorized)
    
    ;; Create inheritance lock
    (map-set inheritance-locks
      { file-id: file-id }
      {
        beneficiary: beneficiary,
        unlock-height: (+ block-height unlock-duration),
        conditions-met: false
      }
    )
    
    (ok true)
  )
)

;; Claim inherited file access
(define-public (claim-inherited-file (file-id uint))
  (let
    (
      (lock (unwrap! (get-inheritance-lock file-id) err-not-found))
      (caller tx-sender)
    )
    ;; Verify caller is beneficiary
    (asserts! (is-eq caller (get beneficiary lock)) err-unauthorized)
    
    ;; Verify unlock period has passed
    (asserts! (>= block-height (get unlock-height lock)) err-lock-active)
    
    ;; Mark conditions as met
    (map-set inheritance-locks
      { file-id: file-id }
      (merge lock { conditions-met: true })
    )
    
    (ok true)
  )
)

;; Update node reputation (by contract owner or oracle)
(define-public (update-node-reputation (node-id uint) (new-reputation uint) (new-uptime uint))
  (let
    (
      (node (unwrap! (get-storage-node node-id) err-node-not-registered))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set storage-nodes
      { node-id: node-id }
      (merge node {
        reputation-score: new-reputation,
        uptime-percentage: new-uptime
      })
    )
    
    (ok true)
  )
)

;; Distribute storage earnings to node
(define-public (distribute-earnings (node-id uint) (amount uint))
  (let
    (
      (node (unwrap! (get-storage-node node-id) err-node-not-registered))
      (operator (get operator node))
      (operator-balance (get balance (get-gain-balance operator)))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    ;; Update node earnings
    (map-set storage-nodes
      { node-id: node-id }
      (merge node { earnings: (+ (get earnings node) amount) })
    )
    
    ;; Credit GAIN tokens to operator
    (map-set gain-balances
      { user: operator }
      { balance: (+ operator-balance amount) }
    )
    
    (ok true)
  )
)

;; Transfer RELAY tokens (governance)
(define-public (transfer-relay (recipient principal) (amount uint))
  (let
    (
      (sender-balance (get balance (get-relay-balance tx-sender)))
      (recipient-balance (get balance (get-relay-balance recipient)))
    )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set relay-balances { user: tx-sender } { balance: (- sender-balance amount) })
    (map-set relay-balances { user: recipient } { balance: (+ recipient-balance amount) })
    
    (ok true)
  )
)

;; Transfer GAIN tokens (transaction)
(define-public (transfer-gain (recipient principal) (amount uint))
  (let
    (
      (sender-balance (get balance (get-gain-balance tx-sender)))
      (recipient-balance (get balance (get-gain-balance recipient)))
    )
    (asserts! (>= sender-balance amount) err-insufficient-balance)
    
    (map-set gain-balances { user: tx-sender } { balance: (- sender-balance amount) })
    (map-set gain-balances { user: recipient } { balance: (+ recipient-balance amount) })
    
    (ok true)
  )
)

;; Admin function to adjust base storage price
(define-public (set-base-storage-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-price)
    (var-set base-storage-price new-price)
    (ok true)
  )
)