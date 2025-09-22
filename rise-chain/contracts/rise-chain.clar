;; RiseChain - Decentralized Music Ecosystem Smart Contract

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-insufficient-funds (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-percentage (err u104))
(define-constant err-already-exists (err u105))

;; Data Variables
(define-data-var platform-fee-percentage uint u250) ;; 2.5% (250 basis points)
(define-data-var total-tracks uint u0)

;; Data Maps
;; Track information
(define-map tracks 
  { track-id: uint }
  {
    artist: principal,
    title: (string-ascii 100),
    ipfs-hash: (string-ascii 100),
    total-supply: uint,
    price-per-token: uint,
    created-at: uint
  }
)

;; Performance Rights Tokens (PRTs)
(define-map prt-balances 
  { track-id: uint, holder: principal }
  { balance: uint }
)

;; Master Rights Tokens (MRTs)
(define-map mrt-balances 
  { track-id: uint, holder: principal }
  { balance: uint }
)

;; Collaboration Tokens (CTs)
(define-map ct-balances 
  { track-id: uint, holder: principal }
  { balance: uint }
)

;; Revenue splits configuration
(define-map revenue-splits
  { track-id: uint }
  {
    artist-percentage: uint,
    prt-percentage: uint,
    mrt-percentage: uint,
    ct-percentage: uint
  }
)

;; Collaborators for each track
(define-map collaborators
  { track-id: uint, collaborator: principal }
  { percentage: uint, role: (string-ascii 50) }
)

;; Listener validation stakes
(define-map listener-stakes
  { listener: principal }
  { staked-amount: uint, reputation: uint }
)

;; Validated plays for revenue calculation
(define-map validated-plays
  { track-id: uint }
  { total-plays: uint, last-payout-block: uint }
)

;; Revenue pool for each track
(define-map revenue-pools
  { track-id: uint }
  { total-revenue: uint, undistributed: uint }
)

;; Public Functions

;; Mint a new track NFT with tokenized rights
(define-public (mint-track 
    (title (string-ascii 100))
    (ipfs-hash (string-ascii 100))
    (total-supply uint)
    (price-per-token uint)
    (artist-pct uint)
    (prt-pct uint)
    (mrt-pct uint)
    (ct-pct uint))
  (let 
    (
      (track-id (+ (var-get total-tracks) u1))
      (total-percentage (+ (+ artist-pct prt-pct) (+ mrt-pct ct-pct)))
    )
    (asserts! (is-eq total-percentage u10000) err-invalid-percentage) ;; Must equal 100% (10000 basis points)
    (asserts! (> total-supply u0) err-invalid-percentage)
    (asserts! (> price-per-token u0) err-invalid-percentage)
    
    ;; Create track record
    (map-set tracks 
      { track-id: track-id }
      {
        artist: tx-sender,
        title: title,
        ipfs-hash: ipfs-hash,
        total-supply: total-supply,
        price-per-token: price-per-token,
        created-at: block-height
      }
    )
    
    ;; Set revenue splits
    (map-set revenue-splits
      { track-id: track-id }
      {
        artist-percentage: artist-pct,
        prt-percentage: prt-pct,
        mrt-percentage: mrt-pct,
        ct-percentage: ct-pct
      }
    )
    
    ;; Initialize revenue pool
    (map-set revenue-pools
      { track-id: track-id }
      { total-revenue: u0, undistributed: u0 }
    )
    
    ;; Initialize validated plays
    (map-set validated-plays
      { track-id: track-id }
      { total-plays: u0, last-payout-block: block-height }
    )
    
    ;; Give artist initial token allocation
    (map-set prt-balances { track-id: track-id, holder: tx-sender } { balance: (/ (* total-supply artist-pct) u10000) })
    (map-set mrt-balances { track-id: track-id, holder: tx-sender } { balance: (/ (* total-supply artist-pct) u10000) })
    
    (var-set total-tracks track-id)
    (ok track-id)
  )
)

;; Purchase fractional ownership tokens
(define-public (purchase-tokens (track-id uint) (token-type (string-ascii 10)) (amount uint))
  (let 
    (
      (track-data (unwrap! (map-get? tracks { track-id: track-id }) err-not-found))
      (total-cost (* amount (get price-per-token track-data)))
    )
    ;; Transfer STX payment
    (try! (stx-transfer? total-cost tx-sender contract-owner))
    
    ;; Add tokens to buyer's balance based on type
    (if (is-eq token-type "PRT")
      (map-set prt-balances 
        { track-id: track-id, holder: tx-sender }
        { balance: (+ amount (get-token-balance track-id tx-sender "PRT")) }
      )
      (if (is-eq token-type "MRT")
        (map-set mrt-balances 
          { track-id: track-id, holder: tx-sender }
          { balance: (+ amount (get-token-balance track-id tx-sender "MRT")) }
        )
        (map-set ct-balances 
          { track-id: track-id, holder: tx-sender }
          { balance: (+ amount (get-token-balance track-id tx-sender "CT")) }
        )
      )
    )
    
    (ok true)
  )
)

;; Stake tokens for listener validation
(define-public (stake-for-validation (amount uint))
  (begin
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (map-set listener-stakes
      { listener: tx-sender }
      { 
        staked-amount: (+ amount (get-stake-amount tx-sender)),
        reputation: (get-reputation tx-sender)
      }
    )
    (ok true)
  )
)

;; Validate a play (simplified - in production would require more complex verification)
(define-public (validate-play (track-id uint))
  (let 
    (
      (stake-data (unwrap! (map-get? listener-stakes { listener: tx-sender }) err-unauthorized))
      (current-plays (get-validated-plays track-id))
    )
    (asserts! (> (get staked-amount stake-data) u1000) err-insufficient-funds) ;; Minimum stake required
    
    ;; Update validated plays count
    (map-set validated-plays
      { track-id: track-id }
      { 
        total-plays: (+ current-plays u1),
        last-payout-block: (get-last-payout-block track-id)
      }
    )
    
    ;; Reward validator with micro-payment (simplified)
    (try! (as-contract (stx-transfer? u10 tx-sender tx-sender)))
    
    (ok true)
  )
)

;; Add revenue to track pool
(define-public (add-revenue (track-id uint) (amount uint))
  (let 
    (
      (track-data (unwrap! (map-get? tracks { track-id: track-id }) err-not-found))
      (current-pool (unwrap! (map-get? revenue-pools { track-id: track-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get artist track-data)) err-unauthorized)
    
    ;; Transfer revenue to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    
    ;; Update revenue pool
    (map-set revenue-pools
      { track-id: track-id }
      {
        total-revenue: (+ (get total-revenue current-pool) amount),
        undistributed: (+ (get undistributed current-pool) amount)
      }
    )
    
    (ok true)
  )
)

;; Distribute revenue based on token holdings and plays
(define-public (distribute-revenue (track-id uint))
  (let 
    (
      (track-data (unwrap! (map-get? tracks { track-id: track-id }) err-not-found))
      (revenue-pool (unwrap! (map-get? revenue-pools { track-id: track-id }) err-not-found))
      (splits (unwrap! (map-get? revenue-splits { track-id: track-id }) err-not-found))
      (undistributed (get undistributed revenue-pool))
      (platform-fee (/ (* undistributed (var-get platform-fee-percentage)) u10000))
      (distributable (- undistributed platform-fee))
    )
    (asserts! (> undistributed u0) err-insufficient-funds)
    
    ;; Calculate distribution amounts
    (let 
      (
        (artist-share (/ (* distributable (get artist-percentage splits)) u10000))
        (prt-share (/ (* distributable (get prt-percentage splits)) u10000))
        (mrt-share (/ (* distributable (get mrt-percentage splits)) u10000))
        (ct-share (/ (* distributable (get ct-percentage splits)) u10000))
      )
      
      ;; Distribute to artist
      (try! (as-contract (stx-transfer? artist-share tx-sender (get artist track-data))))
      
      ;; Mark as distributed
      (map-set revenue-pools
        { track-id: track-id }
        {
          total-revenue: (get total-revenue revenue-pool),
          undistributed: u0
        }
      )
      
      ;; Update last payout block
      (map-set validated-plays
        { track-id: track-id }
        { 
          total-plays: (get-validated-plays track-id),
          last-payout-block: block-height
        }
      )
      
      (ok distributable)
    )
  )
)

;; Add collaborator to track
(define-public (add-collaborator (track-id uint) (collaborator principal) (percentage uint) (role (string-ascii 50)))
  (let 
    (
      (track-data (unwrap! (map-get? tracks { track-id: track-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get artist track-data)) err-unauthorized)
    (asserts! (<= percentage u10000) err-invalid-percentage)
    
    (map-set collaborators
      { track-id: track-id, collaborator: collaborator }
      { percentage: percentage, role: role }
    )
    
    (ok true)
  )
)

;; Read-only functions

;; Get track information
(define-read-only (get-track (track-id uint))
  (map-get? tracks { track-id: track-id })
)

;; Get token balance for specific type
(define-read-only (get-token-balance (track-id uint) (holder principal) (token-type (string-ascii 10)))
  (if (is-eq token-type "PRT")
    (default-to u0 (get balance (map-get? prt-balances { track-id: track-id, holder: holder })))
    (if (is-eq token-type "MRT")
      (default-to u0 (get balance (map-get? mrt-balances { track-id: track-id, holder: holder })))
      (default-to u0 (get balance (map-get? ct-balances { track-id: track-id, holder: holder })))
    )
  )
)

;; Get revenue splits
(define-read-only (get-revenue-splits (track-id uint))
  (map-get? revenue-splits { track-id: track-id })
)

;; Get validated plays count
(define-read-only (get-validated-plays (track-id uint))
  (default-to u0 (get total-plays (map-get? validated-plays { track-id: track-id })))
)

;; Get last payout block
(define-read-only (get-last-payout-block (track-id uint))
  (default-to u0 (get last-payout-block (map-get? validated-plays { track-id: track-id })))
)

;; Get stake amount for listener
(define-read-only (get-stake-amount (listener principal))
  (default-to u0 (get staked-amount (map-get? listener-stakes { listener: listener })))
)

;; Get reputation for listener
(define-read-only (get-reputation (listener principal))
  (default-to u0 (get reputation (map-get? listener-stakes { listener: listener })))
)

;; Get revenue pool info
(define-read-only (get-revenue-pool (track-id uint))
  (map-get? revenue-pools { track-id: track-id })
)

;; Get collaborator info
(define-read-only (get-collaborator (track-id uint) (collaborator principal))
  (map-get? collaborators { track-id: track-id, collaborator: collaborator })
)

;; Get total tracks count
(define-read-only (get-total-tracks)
  (var-get total-tracks)
)

;; Get platform fee percentage
(define-read-only (get-platform-fee)
  (var-get platform-fee-percentage)
)

;; Admin functions

;; Update platform fee (owner only)
(define-public (set-platform-fee (new-fee uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-fee u1000) err-invalid-percentage) ;; Max 10%
    (var-set platform-fee-percentage new-fee)
    (ok true)
  )
)
