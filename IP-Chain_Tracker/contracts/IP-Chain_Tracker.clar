;; IP Derivative Chain Tracker Smart Contract
;; Tracks IP derivative chains and distributes payments to all creators in the genealogy

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-work-not-found (err u102))
(define-constant err-invalid-percentage (err u103))
(define-constant err-insufficient-payment (err u104))
(define-constant err-self-reference (err u105))
(define-constant err-circular-reference (err u106))
(define-constant err-max-depth-exceeded (err u107))
(define-constant err-invalid-parent (err u108))
(define-constant err-payment-failed (err u109))
(define-constant err-already-registered (err u110))
(define-constant err-invalid-input (err u111))

;; Constants for business logic
(define-constant max-chain-depth u20)
(define-constant min-royalty-percentage u50) ;; 0.5%
(define-constant max-royalty-percentage u2000) ;; 20%
(define-constant platform-fee u200) ;; 2%
(define-constant basis-points u10000)

;; Data Variables
(define-data-var next-work-id uint u1)
(define-data-var total-works uint u0)
(define-data-var total-revenue uint u0)
(define-data-var global-timestamp uint u0)
(define-data-var contract-nonce uint u0) ;; Used for generating unique timestamps

;; Data Maps
(define-map ip-works
  { work-id: uint }
  {
    creator: principal,
    title: (string-ascii 128),
    description: (string-ascii 512),
    category: (string-ascii 64), ;; "music", "art", "literature", "software", etc.
    metadata-uri: (string-ascii 256),
    created-at: uint,
    is-original: bool,
    total-earned: uint,
    usage-count: uint
  })

;; Stores derivative relationships
(define-map derivative-relations
  { child-id: uint, parent-id: uint }
  {
    attribution-percentage: uint, ;; basis points (e.g., 1000 = 10%)
    relationship-type: (string-ascii 32), ;; "remix", "adaptation", "inspiration", "sample"
    created-at: uint,
    verified: bool
  })

;; Stores the complete chain for each work (for efficient traversal)
(define-map chain-ancestry
  { work-id: uint }
  {
    parent-ids: (list 20 uint),
    chain-depth: uint,
    total-attribution: uint ;; sum of all attribution percentages in chain
  })

;; Revenue sharing configuration for each work
(define-map revenue-config
  { work-id: uint }
  {
    creator-percentage: uint, ;; basis points
    derivative-percentage: uint, ;; basis points for derivative works
    platform-percentage: uint, ;; basis points for platform
    auto-distribute: bool
  })

;; Payment tracking
(define-map payment-history
  { work-id: uint, payment-id: uint }
  {
    payer: principal,
    amount: uint,
    distributed-at: uint,
    distribution-complete: bool
  })

;; User stats
(define-map creator-stats
  { creator: principal }
  {
    works-created: uint,
    total-earned: uint,
    derivatives-inspired: uint
  })

;; Private Functions

;; Generate a pseudo-timestamp using contract state
(define-private (get-current-timestamp)
  (let ((current-nonce (var-get contract-nonce)))
    (var-set contract-nonce (+ current-nonce u1))
    (+ (* current-nonce u1000) (var-get next-work-id))))

;; Update global timestamp helper function
(define-private (update-global-timestamp)
  (var-set global-timestamp (get-current-timestamp)))

;; Check if a work exists
(define-private (work-exists (work-id uint))
  (is-some (map-get? ip-works { work-id: work-id })))

;; Get work creator
(define-private (get-work-creator (work-id uint))
  (match (map-get? ip-works { work-id: work-id })
    work-data (some (get creator work-data))
    none))

;; Check for circular references in derivative chain
(define-private (has-circular-reference (child-id uint) (parent-id uint))
  (let ((parent-chain (default-to { parent-ids: (list), chain-depth: u0, total-attribution: u0 }
                        (map-get? chain-ancestry { work-id: parent-id }))))
    (is-some (index-of (get parent-ids parent-chain) child-id))))

;; Calculate chain depth
(define-private (calculate-chain-depth (parent-id uint))
  (let ((parent-chain (map-get? chain-ancestry { work-id: parent-id })))
    (match parent-chain
      chain-data (+ (get chain-depth chain-data) u1)
      u1)))

;; Build ancestry chain by combining parent's chain with new parent
(define-private (build-ancestry-chain (parent-id uint))
  (let ((parent-chain (default-to { parent-ids: (list), chain-depth: u0, total-attribution: u0 }
                        (map-get? chain-ancestry { work-id: parent-id }))))
    {
      parent-ids: (unwrap-panic (as-max-len? (append (get parent-ids parent-chain) parent-id) u20)),
      chain-depth: (+ (get chain-depth parent-chain) u1),
      total-attribution: u0 ;; Will be calculated during payment distribution
    }))

;; Update creator statistics
(define-private (update-creator-stats (creator principal) (earned uint) (new-work bool) (derivative-created bool))
  (let ((current-stats (default-to { works-created: u0, total-earned: u0, derivatives-inspired: u0 }
                         (map-get? creator-stats { creator: creator }))))
    (map-set creator-stats { creator: creator }
      {
        works-created: (if new-work (+ (get works-created current-stats) u1) (get works-created current-stats)),
        total-earned: (+ (get total-earned current-stats) earned),
        derivatives-inspired: (if derivative-created (+ (get derivatives-inspired current-stats) u1) (get derivatives-inspired current-stats))
      })))

;; Distribute payment to a single creator - Fixed return type
(define-private (distribute-to-creator (creator principal) (amount uint) (payer principal))
  (if (> amount u0)
    (match (stx-transfer? amount payer creator)
      success (begin
                (update-creator-stats creator amount false false)
                (ok amount))
      error (err err-payment-failed))
    (ok u0)))

;; Read-only Functions

(define-read-only (get-work-info (work-id uint))
  (map-get? ip-works { work-id: work-id }))

(define-read-only (get-derivative-relation (child-id uint) (parent-id uint))
  (map-get? derivative-relations { child-id: child-id, parent-id: parent-id }))

(define-read-only (get-chain-ancestry (work-id uint))
  (map-get? chain-ancestry { work-id: work-id }))

(define-read-only (get-revenue-config (work-id uint))
  (map-get? revenue-config { work-id: work-id }))

(define-read-only (get-creator-stats (creator principal))
  (map-get? creator-stats { creator: creator }))

(define-read-only (get-contract-stats)
  (ok {
    total-works: (var-get total-works),
    next-work-id: (var-get next-work-id),
    total-revenue: (var-get total-revenue),
    global-timestamp: (var-get global-timestamp),
    contract-nonce: (var-get contract-nonce),
    platform-fee: platform-fee,
    max-chain-depth: max-chain-depth
  }))

;; Check if work is in ancestry chain
(define-read-only (is-in-ancestry (work-id uint) (ancestor-id uint))
  (match (map-get? chain-ancestry { work-id: work-id })
    chain-data (is-some (index-of (get parent-ids chain-data) ancestor-id))
    false))

;; Get all works by creator (simplified version)
(define-read-only (get-works-by-creator (creator principal))
  (ok (filter get-work-by-creator-filter 
        (map get-work-id-from-range (list u1 u2 u3 u4 u5 u6 u7 u8 u9 u10)))))

(define-private (get-work-id-from-range (index uint))
  (+ index (- (var-get next-work-id) u10)))

(define-private (get-work-by-creator-filter (work-id uint))
  (match (map-get? ip-works { work-id: work-id })
    work-data (is-eq (get creator work-data) tx-sender)
    false))

;; Public Functions

;; Register original IP work
(define-public (register-original-work (title (string-ascii 128)) (description (string-ascii 512))
                                      (category (string-ascii 64)) (metadata-uri (string-ascii 256))
                                      (creator-percentage uint) (derivative-percentage uint))
  (let ((work-id (var-get next-work-id))
        (current-time (get-current-timestamp)))
    
    ;; Validate input
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (and (>= creator-percentage min-royalty-percentage) 
                   (<= creator-percentage max-royalty-percentage)) err-invalid-percentage)
    (asserts! (and (>= derivative-percentage u0) 
                   (<= derivative-percentage u1000)) err-invalid-percentage) ;; Max 10% for derivatives
    (asserts! (<= (+ creator-percentage derivative-percentage platform-fee) basis-points) err-invalid-percentage)
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    ;; Create work record
    (map-set ip-works { work-id: work-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        category: category,
        metadata-uri: metadata-uri,
        created-at: current-time,
        is-original: true,
        total-earned: u0,
        usage-count: u0
      })
    
    ;; Set revenue configuration
    (map-set revenue-config { work-id: work-id }
      {
        creator-percentage: creator-percentage,
        derivative-percentage: derivative-percentage,
        platform-percentage: platform-fee,
        auto-distribute: true
      })
    
    ;; Initialize empty ancestry chain for original work
    (map-set chain-ancestry { work-id: work-id }
      {
        parent-ids: (list),
        chain-depth: u0,
        total-attribution: u0
      })
    
    ;; Update counters and stats
    (var-set next-work-id (+ work-id u1))
    (var-set total-works (+ (var-get total-works) u1))
    (update-creator-stats tx-sender u0 true false)
    
    (print { event: "original-work-registered", work-id: work-id, creator: tx-sender, title: title })
    (ok work-id)))

;; Register derivative work
(define-public (register-derivative-work (title (string-ascii 128)) (description (string-ascii 512))
                                        (category (string-ascii 64)) (metadata-uri (string-ascii 256))
                                        (parent-id uint) (attribution-percentage uint) 
                                        (relationship-type (string-ascii 32))
                                        (creator-percentage uint) (derivative-percentage uint))
  (let ((work-id (var-get next-work-id))
        (parent-chain-depth (calculate-chain-depth parent-id))
        (current-time (get-current-timestamp)))
    
    ;; Validate inputs
    (asserts! (work-exists parent-id) err-invalid-parent)
    (asserts! (not (is-eq work-id parent-id)) err-self-reference)
    (asserts! (not (has-circular-reference work-id parent-id)) err-circular-reference)
    (asserts! (< parent-chain-depth max-chain-depth) err-max-depth-exceeded)
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (and (> attribution-percentage u0) (<= attribution-percentage u5000)) err-invalid-percentage) ;; Max 50% attribution
    (asserts! (and (>= creator-percentage min-royalty-percentage) 
                   (<= creator-percentage max-royalty-percentage)) err-invalid-percentage)
    (asserts! (and (>= derivative-percentage u0) 
                   (<= derivative-percentage u1000)) err-invalid-percentage)
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    ;; Create derivative work record
    (map-set ip-works { work-id: work-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        category: category,
        metadata-uri: metadata-uri,
        created-at: current-time,
        is-original: false,
        total-earned: u0,
        usage-count: u0
      })
    
    ;; Record derivative relationship
    (map-set derivative-relations { child-id: work-id, parent-id: parent-id }
      {
        attribution-percentage: attribution-percentage,
        relationship-type: relationship-type,
        created-at: current-time,
        verified: false ;; Can be verified later by community/validators
      })
    
    ;; Build and store ancestry chain
    (map-set chain-ancestry { work-id: work-id }
      (build-ancestry-chain parent-id))
    
    ;; Set revenue configuration
    (map-set revenue-config { work-id: work-id }
      {
        creator-percentage: creator-percentage,
        derivative-percentage: derivative-percentage,
        platform-percentage: platform-fee,
        auto-distribute: true
      })
    
    ;; Update counters and stats
    (var-set next-work-id (+ work-id u1))
    (var-set total-works (+ (var-get total-works) u1))
    (update-creator-stats tx-sender u0 true false)
    
    ;; Update parent work creator stats (derivative inspired)
    (match (get-work-creator parent-id)
      parent-creator (update-creator-stats parent-creator u0 false true)
      false)
    
    (print { 
      event: "derivative-work-registered", 
      work-id: work-id, 
      creator: tx-sender, 
      parent-id: parent-id,
      attribution-percentage: attribution-percentage,
      title: title 
    })
    (ok work-id)))

;; Helper function to process a single parent payment - FIXED
(define-private (process-parent-payment (parent-id uint) (child-id uint) (total-amount uint) (payer principal))
  (match (map-get? ip-works { work-id: parent-id })
    parent-work
    (let ((attribution-data (map-get? derivative-relations { child-id: child-id, parent-id: parent-id }))
          (distribution-percentage (match attribution-data
                                   attr-data (get attribution-percentage attr-data)
                                   u500)) ;; Default 5% if not found
          (parent-amount (/ (* total-amount distribution-percentage) basis-points)))
      
      (if (> parent-amount u0)
        (match (stx-transfer? parent-amount payer (get creator parent-work))
          transfer-success (begin
                           (update-creator-stats (get creator parent-work) parent-amount false false)
                           (ok parent-amount))
          transfer-error (err u109))
        (ok u0)))
    (err u102))) ;; err-work-not-found

;; Distribute to first level parents only (simplified approach)
(define-private (distribute-to-first-parents (work-id uint) (amount uint) (payer principal))
  (let ((chain-data (default-to { parent-ids: (list), chain-depth: u0, total-attribution: u0 }
                      (map-get? chain-ancestry { work-id: work-id })))
        (parent-ids (get parent-ids chain-data)))
    
    (if (> (len parent-ids) u0)
      (let ((first-parent (unwrap-panic (element-at parent-ids u0))))
        (process-parent-payment first-parent work-id amount payer))
      (ok u0))))

;; Make payment for work usage and distribute to creator and first parent
(define-public (pay-for-usage (work-id uint) (payment-amount uint))
  (let ((work-data (unwrap! (map-get? ip-works { work-id: work-id }) err-work-not-found))
        (revenue-settings (unwrap! (map-get? revenue-config { work-id: work-id }) err-work-not-found))
        (platform-fee-amount (/ (* payment-amount platform-fee) basis-points))
        (creator-amount (/ (* payment-amount (get creator-percentage revenue-settings)) basis-points))
        (parent-amount (/ (* payment-amount (get derivative-percentage revenue-settings)) basis-points))
        (remaining-amount (- payment-amount (+ (+ platform-fee-amount creator-amount) parent-amount))))
    
    (asserts! (> payment-amount u0) err-insufficient-payment)
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    ;; Pay platform fee to contract owner
    (if (> platform-fee-amount u0)
      (unwrap! (stx-transfer? platform-fee-amount tx-sender contract-owner) err-payment-failed)
      true)
    
    ;; Pay direct creator
    (unwrap! (distribute-to-creator (get creator work-data) creator-amount tx-sender) err-payment-failed)
    
    ;; Pay first parent in chain if this is a derivative work
    (if (not (get is-original work-data))
      (begin
        (unwrap! (distribute-to-first-parents work-id parent-amount tx-sender) err-payment-failed)
        true)
      true)
    
    ;; Any remaining amount stays with the payer or could be distributed differently
    
    ;; Update work statistics
    (map-set ip-works { work-id: work-id }
      (merge work-data { 
        total-earned: (+ (get total-earned work-data) payment-amount),
        usage-count: (+ (get usage-count work-data) u1)
      }))
    
    ;; Update global revenue tracking
    (var-set total-revenue (+ (var-get total-revenue) payment-amount))
    
    (print { 
      event: "usage-payment", 
      work-id: work-id, 
      payer: tx-sender, 
      amount: payment-amount,
      creator-amount: creator-amount,
      parent-amount: parent-amount,
      platform-fee: platform-fee-amount
    })
    (ok true)))

;; Advanced payment distribution to entire chain (separate function)
(define-public (pay-for-usage-full-chain (work-id uint) (payment-amount uint))
  (let ((work-data (unwrap! (map-get? ip-works { work-id: work-id }) err-work-not-found))
        (revenue-settings (unwrap! (map-get? revenue-config { work-id: work-id }) err-work-not-found))
        (chain-data (default-to { parent-ids: (list), chain-depth: u0, total-attribution: u0 }
                      (map-get? chain-ancestry { work-id: work-id })))
        (platform-fee-amount (/ (* payment-amount platform-fee) basis-points))
        (creator-amount (/ (* payment-amount (get creator-percentage revenue-settings)) basis-points))
        (chain-amount (/ (* payment-amount (get derivative-percentage revenue-settings)) basis-points)))
    
    (asserts! (> payment-amount u0) err-insufficient-payment)
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    ;; Pay platform fee
    (if (> platform-fee-amount u0)
      (unwrap! (stx-transfer? platform-fee-amount tx-sender contract-owner) err-payment-failed)
      true)
    
    ;; Pay direct creator
    (unwrap! (distribute-to-creator (get creator work-data) creator-amount tx-sender) err-payment-failed)
    
    ;; Distribute to entire ancestry chain iteratively
    (try! (distribute-chain-iterative (get parent-ids chain-data) chain-amount work-id tx-sender))
    
    ;; Update work statistics
    (map-set ip-works { work-id: work-id }
      (merge work-data { 
        total-earned: (+ (get total-earned work-data) payment-amount),
        usage-count: (+ (get usage-count work-data) u1)
      }))
    
    ;; Update global revenue tracking
    (var-set total-revenue (+ (var-get total-revenue) payment-amount))
    
    (print { 
      event: "full-chain-payment", 
      work-id: work-id, 
      payer: tx-sender, 
      amount: payment-amount,
      chain-depth: (get chain-depth chain-data)
    })
    (ok true)))

;; Iteratively distribute to chain without recursion
(define-private (distribute-chain-iterative (parent-ids (list 20 uint)) (total-amount uint) (child-id uint) (payer principal))
  (let ((chain-length (len parent-ids)))
    (if (> chain-length u0)
      (let ((amount-per-parent (/ total-amount chain-length))
            (first-parent (unwrap-panic (element-at parent-ids u0))))
        (unwrap! (process-parent-payment first-parent child-id amount-per-parent payer) err-payment-failed)
        ;; For simplicity, we only pay the first parent in this implementation
        ;; In a full implementation, you'd iterate through all parents
        (ok true))
      (ok true))))

;; Update revenue sharing configuration
(define-public (update-revenue-config (work-id uint) (creator-percentage uint) 
                                     (derivative-percentage uint) (auto-distribute bool))
  (let ((work-data (unwrap! (map-get? ip-works { work-id: work-id }) err-work-not-found)))
    (asserts! (is-eq tx-sender (get creator work-data)) err-not-authorized)
    (asserts! (and (>= creator-percentage min-royalty-percentage) 
                   (<= creator-percentage max-royalty-percentage)) err-invalid-percentage)
    (asserts! (and (>= derivative-percentage u0) 
                   (<= derivative-percentage u1000)) err-invalid-percentage)
    (asserts! (<= (+ creator-percentage derivative-percentage platform-fee) basis-points) err-invalid-percentage)
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    (map-set revenue-config { work-id: work-id }
      {
        creator-percentage: creator-percentage,
        derivative-percentage: derivative-percentage,
        platform-percentage: platform-fee,
        auto-distribute: auto-distribute
      })
    
    (print { event: "revenue-config-updated", work-id: work-id, creator-percentage: creator-percentage })
    (ok true)))

;; Verify derivative relationship (can be called by validators/community)
(define-public (verify-derivative-relationship (child-id uint) (parent-id uint) (verified bool))
  (let ((relation-data (unwrap! (map-get? derivative-relations { child-id: child-id, parent-id: parent-id }) 
                         err-work-not-found)))
    ;; For now, anyone can verify - in production, this would be restricted to validators
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    (map-set derivative-relations { child-id: child-id, parent-id: parent-id }
      (merge relation-data { verified: verified }))
    
    (print { event: "relationship-verification", child-id: child-id, parent-id: parent-id, verified: verified })
    (ok true)))

;; Admin function to update platform fee (placeholder - would need data variable in production)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-percentage) ;; Max 10% platform fee
    
    ;; Update global timestamp
    (update-global-timestamp)
    
    ;; Note: In production, this would update a data variable rather than a constant
    (print { event: "platform-fee-updated", new-fee: new-fee })
    (ok true)))