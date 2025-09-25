;; IP Tokenization System Contract
;; Tokenize intellectual property, manage fractional ownership, and distribute licensing revenues

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-INVALID-AMOUNT (err u103))
(define-constant ERR-INSUFFICIENT-BALANCE (err u104))
(define-constant ERR-ALREADY-EXISTS (err u105))
(define-constant ERR-TRANSFER-FAILED (err u106))
(define-constant ERR-INVALID-PERCENTAGE (err u107))
(define-constant ERR-IP-NOT-ACTIVE (err u108))
(define-constant ERR-NO-REVENUE (err u109))

;; IP Status constants
(define-constant STATUS-PENDING u0)
(define-constant STATUS-ACTIVE u1)
(define-constant STATUS-SUSPENDED u2)
(define-constant STATUS-EXPIRED u3)

;; Fee constants
(define-constant TOKENIZATION-FEE u5000000) ;; 5 STX in microSTX
(define-constant PLATFORM-FEE-PERCENTAGE u5) ;; 5% platform fee
(define-constant MIN-TOKEN-SUPPLY u1000)
(define-constant MAX-TOKEN-SUPPLY u1000000000)

;; Data Variables
(define-data-var next-ip-id uint u1)
(define-data-var total-ips uint u0)
(define-data-var total-revenue-distributed uint u0)
(define-data-var platform-treasury uint u0)

;; IP Registry - Core intellectual property data
(define-map ip-registry
  { ip-id: uint }
  {
    owner: principal,
    title: (string-ascii 200),
    description: (string-ascii 1000),
    ip-type: (string-ascii 50), ;; patent, trademark, copyright, etc
    legal-hash: (string-ascii 64), ;; IPFS hash of legal documents
    metadata-hash: (string-ascii 64), ;; IPFS hash of metadata
    creation-time: uint,
    expiry-time: uint,
    status: uint,
    total-supply: uint,
    tokenization-fee-paid: bool,
    verified: bool
  }
)

;; Token Balances - Track fractional ownership
(define-map token-balances
  { ip-id: uint, holder: principal }
  { balance: uint }
)

;; Token Supply Tracking
(define-map token-supplies
  { ip-id: uint }
  { total-supply: uint, circulating-supply: uint }
)

;; Licensing Agreements
(define-map licensing-agreements
  { agreement-id: uint }
  {
    ip-id: uint,
    licensee: principal,
    revenue-share-percentage: uint,
    agreement-hash: (string-ascii 64),
    start-time: uint,
    end-time: uint,
    active: bool
  }
)

;; Revenue Distribution Records
(define-map revenue-distributions
  { distribution-id: uint }
  {
    ip-id: uint,
    total-revenue: uint,
    distribution-time: uint,
    revenue-source: (string-ascii 100),
    distributed-amount: uint,
    platform-fee: uint
  }
)

;; IP Ownership History
(define-map ownership-history
  { ip-id: uint, transfer-id: uint }
  {
    from: principal,
    to: principal,
    amount: uint,
    transfer-time: uint,
    transfer-type: (string-ascii 50) ;; mint, transfer, burn
  }
)

;; Holder Statistics
(define-map holder-stats
  { holder: principal }
  {
    total-investments: uint,
    total-revenue-earned: uint,
    active-holdings: uint,
    first-investment: uint
  }
)

;; Revenue Claims Tracking
(define-map revenue-claims
  { ip-id: uint, holder: principal, distribution-id: uint }
  { claimed: bool, claim-time: uint, amount: uint }
)

;; Data Variables for IDs
(define-data-var next-agreement-id uint u1)
(define-data-var next-distribution-id uint u1)
(define-data-var next-transfer-id uint u1)

;; Read-only functions

;; Get IP details
(define-read-only (get-ip-details (ip-id uint))
  (map-get? ip-registry { ip-id: ip-id })
)

;; Get token balance
(define-read-only (get-token-balance (ip-id uint) (holder principal))
  (default-to u0
    (get balance (map-get? token-balances { ip-id: ip-id, holder: holder }))
  )
)

;; Get token supply
(define-read-only (get-token-supply (ip-id uint))
  (map-get? token-supplies { ip-id: ip-id })
)

;; Get ownership percentage
(define-read-only (get-ownership-percentage (ip-id uint) (holder principal))
  (let (
    (balance (get-token-balance ip-id holder))
    (supply-info (map-get? token-supplies { ip-id: ip-id }))
  )
    (match supply-info
      some-supply
        (let ((total-supply (get total-supply some-supply)))
          (if (is-eq total-supply u0)
            u0
            (* (/ balance total-supply) u100)
          )
        )
      u0
    )
  )
)

;; Get licensing agreement
(define-read-only (get-licensing-agreement (agreement-id uint))
  (map-get? licensing-agreements { agreement-id: agreement-id })
)

;; Get revenue distribution
(define-read-only (get-revenue-distribution (distribution-id uint))
  (map-get? revenue-distributions { distribution-id: distribution-id })
)

;; Get holder statistics
(define-read-only (get-holder-stats (holder principal))
  (map-get? holder-stats { holder: holder })
)

;; Check if revenue claimed
(define-read-only (is-revenue-claimed (ip-id uint) (holder principal) (distribution-id uint))
  (default-to false
    (get claimed
      (map-get? revenue-claims
        { ip-id: ip-id, holder: holder, distribution-id: distribution-id }
      )
    )
  )
)

;; Get system statistics
(define-read-only (get-system-stats)
  {
    total-ips: (var-get total-ips),
    total-revenue-distributed: (var-get total-revenue-distributed),
    platform-treasury: (var-get platform-treasury),
    next-ip-id: (var-get next-ip-id)
  }
)

;; Public functions

;; Register and tokenize intellectual property
(define-public (tokenize-ip
    (title (string-ascii 200))
    (description (string-ascii 1000))
    (ip-type (string-ascii 50))
    (legal-hash (string-ascii 64))
    (metadata-hash (string-ascii 64))
    (total-supply uint)
    (expiry-time uint)
  )
  (let (
    (ip-id (var-get next-ip-id))
    (current-time block-height)
  )
    ;; Validate inputs
    (asserts! (and (>= total-supply MIN-TOKEN-SUPPLY) (<= total-supply MAX-TOKEN-SUPPLY)) ERR-INVALID-AMOUNT)
    (asserts! (> expiry-time current-time) ERR-INVALID-AMOUNT)
    (asserts! (>= (stx-get-balance tx-sender) TOKENIZATION-FEE) ERR-INSUFFICIENT-BALANCE)
    
    ;; Pay tokenization fee
    (try! (stx-transfer? TOKENIZATION-FEE tx-sender CONTRACT-OWNER))
    
    ;; Register IP
    (map-set ip-registry
      { ip-id: ip-id }
      {
        owner: tx-sender,
        title: title,
        description: description,
        ip-type: ip-type,
        legal-hash: legal-hash,
        metadata-hash: metadata-hash,
        creation-time: current-time,
        expiry-time: expiry-time,
        status: STATUS-PENDING,
        total-supply: total-supply,
        tokenization-fee-paid: true,
        verified: false
      }
    )
    
    ;; Initialize token supply
    (map-set token-supplies
      { ip-id: ip-id }
      { total-supply: total-supply, circulating-supply: u0 }
    )
    
    ;; Mint initial tokens to owner
    (map-set token-balances
      { ip-id: ip-id, holder: tx-sender }
      { balance: total-supply }
    )
    
    ;; Update circulating supply
    (map-set token-supplies
      { ip-id: ip-id }
      { total-supply: total-supply, circulating-supply: total-supply }
    )
    
    ;; Record ownership transfer (mint)
    (map-set ownership-history
      { ip-id: ip-id, transfer-id: u1 }
      {
        from: CONTRACT-OWNER,
        to: tx-sender,
        amount: total-supply,
        transfer-time: current-time,
        transfer-type: "mint"
      }
    )
    
    ;; Update holder statistics
    (map-set holder-stats
      { holder: tx-sender }
      (merge
        (default-to
          { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
          (map-get? holder-stats { holder: tx-sender })
        )
        {
          total-investments: (+ (get total-investments
            (default-to
              { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
              (map-get? holder-stats { holder: tx-sender })
            )
          ) u1),
          active-holdings: (+ (get active-holdings
            (default-to
              { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
              (map-get? holder-stats { holder: tx-sender })
            )
          ) u1),
          first-investment: current-time
        }
      )
    )
    
    ;; Update counters
    (var-set next-ip-id (+ ip-id u1))
    (var-set total-ips (+ (var-get total-ips) u1))
    
    (ok ip-id)
  )
)

;; Transfer IP tokens
(define-public (transfer-tokens (ip-id uint) (amount uint) (recipient principal))
  (let (
    (sender-balance (get-token-balance ip-id tx-sender))
    (recipient-balance (get-token-balance ip-id recipient))
    (ip-info (unwrap! (map-get? ip-registry { ip-id: ip-id }) ERR-NOT-FOUND))
    (transfer-id (var-get next-transfer-id))
  )
    ;; Validate transfer
    (asserts! (>= sender-balance amount) ERR-INSUFFICIENT-BALANCE)
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq tx-sender recipient)) ERR-INVALID-AMOUNT)
    (asserts! (is-eq (get status ip-info) STATUS-ACTIVE) ERR-IP-NOT-ACTIVE)
    
    ;; Update balances
    (map-set token-balances
      { ip-id: ip-id, holder: tx-sender }
      { balance: (- sender-balance amount) }
    )
    
    (map-set token-balances
      { ip-id: ip-id, holder: recipient }
      { balance: (+ recipient-balance amount) }
    )
    
    ;; Record transfer
    (map-set ownership-history
      { ip-id: ip-id, transfer-id: transfer-id }
      {
        from: tx-sender,
        to: recipient,
        amount: amount,
        transfer-time: block-height,
        transfer-type: "transfer"
      }
    )
    
    ;; Update holder stats for recipient
    (map-set holder-stats
      { holder: recipient }
      (merge
        (default-to
          { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
          (map-get? holder-stats { holder: recipient })
        )
        {
          total-investments: (+ (get total-investments
            (default-to
              { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
              (map-get? holder-stats { holder: recipient })
            )
          ) u1),
          active-holdings: (+ (get active-holdings
            (default-to
              { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
              (map-get? holder-stats { holder: recipient })
            )
          ) u1)
        }
      )
    )
    
    ;; Update transfer counter
    (var-set next-transfer-id (+ transfer-id u1))
    
    (ok true)
  )
)

;; Create licensing agreement
(define-public (create-licensing-agreement
    (ip-id uint)
    (licensee principal)
    (revenue-share-percentage uint)
    (agreement-hash (string-ascii 64))
    (duration uint)
  )
  (let (
    (agreement-id (var-get next-agreement-id))
    (ip-info (unwrap! (map-get? ip-registry { ip-id: ip-id }) ERR-NOT-FOUND))
    (current-time block-height)
  )
    ;; Only IP owner can create licensing agreements
    (asserts! (is-eq tx-sender (get owner ip-info)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status ip-info) STATUS-ACTIVE) ERR-IP-NOT-ACTIVE)
    (asserts! (<= revenue-share-percentage u100) ERR-INVALID-PERCENTAGE)
    
    ;; Create agreement
    (map-set licensing-agreements
      { agreement-id: agreement-id }
      {
        ip-id: ip-id,
        licensee: licensee,
        revenue-share-percentage: revenue-share-percentage,
        agreement-hash: agreement-hash,
        start-time: current-time,
        end-time: (+ current-time duration),
        active: true
      }
    )
    
    ;; Update counter
    (var-set next-agreement-id (+ agreement-id u1))
    
    (ok agreement-id)
  )
)

;; Distribute revenue to token holders
(define-public (distribute-revenue
    (ip-id uint)
    (total-revenue uint)
    (revenue-source (string-ascii 100))
  )
  (let (
    (distribution-id (var-get next-distribution-id))
    (ip-info (unwrap! (map-get? ip-registry { ip-id: ip-id }) ERR-NOT-FOUND))
    (platform-fee (/ (* total-revenue PLATFORM-FEE-PERCENTAGE) u100))
    (distributable-amount (- total-revenue platform-fee))
  )
    ;; Only IP owner can distribute revenue
    (asserts! (is-eq tx-sender (get owner ip-info)) ERR-UNAUTHORIZED)
    (asserts! (is-eq (get status ip-info) STATUS-ACTIVE) ERR-IP-NOT-ACTIVE)
    (asserts! (> total-revenue u0) ERR-NO-REVENUE)
    
    ;; Record distribution
    (map-set revenue-distributions
      { distribution-id: distribution-id }
      {
        ip-id: ip-id,
        total-revenue: total-revenue,
        distribution-time: block-height,
        revenue-source: revenue-source,
        distributed-amount: distributable-amount,
        platform-fee: platform-fee
      }
    )
    
    ;; Update platform treasury
    (var-set platform-treasury (+ (var-get platform-treasury) platform-fee))
    
    ;; Update total revenue distributed
    (var-set total-revenue-distributed (+ (var-get total-revenue-distributed) distributable-amount))
    
    ;; Update counter
    (var-set next-distribution-id (+ distribution-id u1))
    
    (ok distribution-id)
  )
)

;; Claim revenue share
(define-public (claim-revenue-share (ip-id uint) (distribution-id uint))
  (let (
    (distribution (unwrap! (map-get? revenue-distributions { distribution-id: distribution-id }) ERR-NOT-FOUND))
    (ip-info (unwrap! (map-get? ip-registry { ip-id: ip-id }) ERR-NOT-FOUND))
    (holder-balance (get-token-balance ip-id tx-sender))
    (supply-info (unwrap! (map-get? token-supplies { ip-id: ip-id }) ERR-NOT-FOUND))
    (total-supply (get total-supply supply-info))
    (distributable-amount (get distributed-amount distribution))
    (claim-amount (/ (* distributable-amount holder-balance) total-supply))
  )
    ;; Validate claim
    (asserts! (is-eq ip-id (get ip-id distribution)) ERR-INVALID-AMOUNT)
    (asserts! (> holder-balance u0) ERR-INSUFFICIENT-BALANCE)
    (asserts! (not (is-revenue-claimed ip-id tx-sender distribution-id)) ERR-ALREADY-EXISTS)
    
    ;; Transfer revenue share
    (try! (stx-transfer? claim-amount CONTRACT-OWNER tx-sender))
    
    ;; Record claim
    (map-set revenue-claims
      { ip-id: ip-id, holder: tx-sender, distribution-id: distribution-id }
      { claimed: true, claim-time: block-height, amount: claim-amount }
    )
    
    ;; Update holder stats
    (let (
      (current-stats (default-to
        { total-investments: u0, total-revenue-earned: u0, active-holdings: u0, first-investment: u0 }
        (map-get? holder-stats { holder: tx-sender })
      ))
    )
      (map-set holder-stats
        { holder: tx-sender }
        (merge current-stats
          { total-revenue-earned: (+ (get total-revenue-earned current-stats) claim-amount) }
        )
      )
    )
    
    (ok claim-amount)
  )
)

;; Admin functions

;; Activate IP (admin only)
(define-public (activate-ip (ip-id uint))
  (let (
    (ip-info (unwrap! (map-get? ip-registry { ip-id: ip-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set ip-registry
      { ip-id: ip-id }
      (merge ip-info { status: STATUS-ACTIVE, verified: true })
    )
    
    (ok true)
  )
)

;; Update IP status (admin only)
(define-public (update-ip-status (ip-id uint) (new-status uint))
  (let (
    (ip-info (unwrap! (map-get? ip-registry { ip-id: ip-id }) ERR-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
    
    (map-set ip-registry
      { ip-id: ip-id }
      (merge ip-info { status: new-status })
    )
    
    (ok true)
  )
)


;; title: ip-tokenization-system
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

