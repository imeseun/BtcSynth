;; title: BtcSynth
;; version: 1.0.0
;; summary: AMM for minting and trading synthetic Bitcoin assets
;; description: Provides leverage and exposure to BTC price movements via on-chain derivatives

;; traits
;;

;; token definitions
;; Define the synthetic BTC token (sBTC)
(define-fungible-token sbtc)

;; constants
;;
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-insufficient-balance (err u101))
(define-constant err-insufficient-liquidity (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-slippage-exceeded (err u104))
(define-constant err-invalid-leverage (err u105))
(define-constant err-position-not-found (err u106))
(define-constant err-unauthorized (err u107))
(define-constant err-invalid-price (err u108))

;; Fee constants (basis points)
(define-constant mint-fee-bps u30) ;; 0.3%
(define-constant burn-fee-bps u30) ;; 0.3%
(define-constant swap-fee-bps u30) ;; 0.3%

;; Leverage limits
(define-constant min-leverage u100) ;; 1x (100%)
(define-constant max-leverage u500) ;; 5x (500%)

;; data vars
;;
(define-data-var btc-price uint u50000000000) ;; BTC price in micro-units (50,000 USD)
(define-data-var stx-reserve uint u0) ;; STX reserve in the AMM pool
(define-data-var sbtc-reserve uint u0) ;; sBTC reserve in the AMM pool
(define-data-var total-liquidity uint u0) ;; Total liquidity tokens
(define-data-var protocol-fees uint u0) ;; Accumulated protocol fees
(define-data-var paused bool false) ;; Emergency pause switch
(define-data-var position-id-nonce uint u0) ;; Counter for position IDs

;; data maps
;;
;; Liquidity provider balances
(define-map liquidity-providers principal uint)

;; Leveraged positions
(define-map positions
  uint ;; position-id
  {
    owner: principal,
    collateral: uint,
    borrowed: uint,
    leverage: uint,
    entry-price: uint,
    timestamp: uint
  }
)

;; User position IDs
(define-map user-positions principal (list 100 uint))

;; public functions
;;

;; Initialize the AMM pool with initial liquidity
(define-public (initialize-pool (stx-amount uint) (sbtc-amount uint))
  (let
    (
      (sender tx-sender)
    )
    (asserts! (is-eq sender contract-owner) err-owner-only)
    (asserts! (> stx-amount u0) err-invalid-amount)
    (asserts! (> sbtc-amount u0) err-invalid-amount)
    (asserts! (is-eq (var-get stx-reserve) u0) err-owner-only)

    ;; Transfer STX to contract
    (try! (stx-transfer? stx-amount sender (as-contract tx-sender)))

    ;; Mint sBTC to contract
    (try! (ft-mint? sbtc sbtc-amount (as-contract tx-sender)))

    ;; Set reserves
    (var-set stx-reserve stx-amount)
    (var-set sbtc-reserve sbtc-amount)

    ;; Mint liquidity tokens
    (let ((liquidity (sqrt (* stx-amount sbtc-amount))))
      (var-set total-liquidity liquidity)
      (map-set liquidity-providers sender liquidity)
      (ok liquidity)
    )
  )
)

;; Add liquidity to the pool
(define-public (add-liquidity (stx-amount uint))
  (let
    (
      (sender tx-sender)
      (current-stx-reserve (var-get stx-reserve))
      (current-sbtc-reserve (var-get sbtc-reserve))
      (current-liquidity (var-get total-liquidity))
    )
    (asserts! (not (var-get paused)) err-unauthorized)
    (asserts! (> stx-amount u0) err-invalid-amount)
    (asserts! (> current-stx-reserve u0) err-insufficient-liquidity)

    ;; Calculate proportional sBTC amount
    (let
      (
        (sbtc-amount (/ (* stx-amount current-sbtc-reserve) current-stx-reserve))
        (liquidity-minted (/ (* stx-amount current-liquidity) current-stx-reserve))
      )

      ;; Transfer STX from user
      (try! (stx-transfer? stx-amount sender (as-contract tx-sender)))

      ;; Mint sBTC to contract
      (try! (ft-mint? sbtc sbtc-amount (as-contract tx-sender)))

      ;; Update reserves
      (var-set stx-reserve (+ current-stx-reserve stx-amount))
      (var-set sbtc-reserve (+ current-sbtc-reserve sbtc-amount))

      ;; Update liquidity
      (var-set total-liquidity (+ current-liquidity liquidity-minted))
      (map-set liquidity-providers sender
        (+ (default-to u0 (map-get? liquidity-providers sender)) liquidity-minted))

      (ok {stx: stx-amount, sbtc: sbtc-amount, liquidity: liquidity-minted})
    )
  )
)

;; Remove liquidity from the pool
(define-public (remove-liquidity (liquidity-amount uint))
  (let
    (
      (sender tx-sender)
      (user-liquidity (default-to u0 (map-get? liquidity-providers sender)))
      (current-stx-reserve (var-get stx-reserve))
      (current-sbtc-reserve (var-get sbtc-reserve))
      (current-liquidity (var-get total-liquidity))
    )
    (asserts! (>= user-liquidity liquidity-amount) err-insufficient-balance)
    (asserts! (> liquidity-amount u0) err-invalid-amount)

    ;; Calculate proportional amounts
    (let
      (
        (stx-amount (/ (* liquidity-amount current-stx-reserve) current-liquidity))
        (sbtc-amount (/ (* liquidity-amount current-sbtc-reserve) current-liquidity))
      )

      ;; Transfer STX to user
      (try! (as-contract (stx-transfer? stx-amount tx-sender sender)))

      ;; Transfer sBTC to user
      (try! (as-contract (ft-transfer? sbtc sbtc-amount tx-sender sender)))

      ;; Update reserves
      (var-set stx-reserve (- current-stx-reserve stx-amount))
      (var-set sbtc-reserve (- current-sbtc-reserve sbtc-amount))

      ;; Update liquidity
      (var-set total-liquidity (- current-liquidity liquidity-amount))
      (map-set liquidity-providers sender (- user-liquidity liquidity-amount))

      (ok {stx: stx-amount, sbtc: sbtc-amount})
    )
  )
)

;; Mint sBTC by depositing STX (collateral)
(define-public (mint-sbtc (stx-amount uint) (min-sbtc-out uint))
  (let
    (
      (sender tx-sender)
      (current-stx-reserve (var-get stx-reserve))
      (current-sbtc-reserve (var-get sbtc-reserve))
    )
    (asserts! (not (var-get paused)) err-unauthorized)
    (asserts! (> stx-amount u0) err-invalid-amount)
    (asserts! (> current-stx-reserve u0) err-insufficient-liquidity)

    ;; Calculate sBTC amount using constant product formula (x * y = k)
    (let
      (
        (sbtc-out (get-amount-out stx-amount current-stx-reserve current-sbtc-reserve))
        (fee (/ (* sbtc-out mint-fee-bps) u10000))
        (sbtc-after-fee (- sbtc-out fee))
      )

      ;; Check slippage
      (asserts! (>= sbtc-after-fee min-sbtc-out) err-slippage-exceeded)

      ;; Transfer STX from user
      (try! (stx-transfer? stx-amount sender (as-contract tx-sender)))

      ;; Mint sBTC to user
      (try! (ft-mint? sbtc sbtc-after-fee sender))

      ;; Update reserves
      (var-set stx-reserve (+ current-stx-reserve stx-amount))
      (var-set sbtc-reserve (- current-sbtc-reserve sbtc-out))

      ;; Add fees to protocol
      (var-set protocol-fees (+ (var-get protocol-fees) fee))

      (ok sbtc-after-fee)
    )
  )
)

;; Burn sBTC to receive STX
(define-public (burn-sbtc (sbtc-amount uint) (min-stx-out uint))
  (let
    (
      (sender tx-sender)
      (current-stx-reserve (var-get stx-reserve))
      (current-sbtc-reserve (var-get sbtc-reserve))
    )
    (asserts! (not (var-get paused)) err-unauthorized)
    (asserts! (> sbtc-amount u0) err-invalid-amount)
    (asserts! (> current-sbtc-reserve u0) err-insufficient-liquidity)

    ;; Calculate STX amount
    (let
      (
        (stx-out (get-amount-out sbtc-amount current-sbtc-reserve current-stx-reserve))
        (fee (/ (* stx-out burn-fee-bps) u10000))
        (stx-after-fee (- stx-out fee))
      )

      ;; Check slippage
      (asserts! (>= stx-after-fee min-stx-out) err-slippage-exceeded)

      ;; Burn sBTC from user
      (try! (ft-burn? sbtc sbtc-amount sender))

      ;; Transfer STX to user
      (try! (as-contract (stx-transfer? stx-after-fee tx-sender sender)))

      ;; Update reserves
      (var-set stx-reserve (- current-stx-reserve stx-out))
      (var-set sbtc-reserve (+ current-sbtc-reserve sbtc-amount))

      ;; Add fees to protocol
      (var-set protocol-fees (+ (var-get protocol-fees) fee))

      (ok stx-after-fee)
    )
  )
)

;; Open a leveraged position
(define-public (open-position (collateral-amount uint) (leverage uint))
  (let
    (
      (sender tx-sender)
      (current-price (var-get btc-price))
      (position-id (+ (var-get position-id-nonce) u1))
    )
    (asserts! (not (var-get paused)) err-unauthorized)
    (asserts! (> collateral-amount u0) err-invalid-amount)
    (asserts! (and (>= leverage min-leverage) (<= leverage max-leverage)) err-invalid-leverage)

    ;; Calculate borrowed amount
    (let
      (
        (borrowed-amount (/ (* collateral-amount (- leverage u100)) u100))
      )

      ;; Transfer collateral from user
      (try! (stx-transfer? collateral-amount sender (as-contract tx-sender)))

      ;; Store position
      (map-set positions position-id
        {
          owner: sender,
          collateral: collateral-amount,
          borrowed: borrowed-amount,
          leverage: leverage,
          entry-price: current-price,
          timestamp: stacks-block-height
        }
      )

      ;; Update position ID nonce
      (var-set position-id-nonce position-id)

      ;; Add position ID to user's list
      (let ((user-pos-list (default-to (list) (map-get? user-positions sender))))
        (map-set user-positions sender (unwrap-panic (as-max-len? (append user-pos-list position-id) u100)))
      )

      (ok position-id)
    )
  )
)

;; Close a leveraged position
(define-public (close-position (position-id uint))
  (let
    (
      (sender tx-sender)
      (position (unwrap! (map-get? positions position-id) err-position-not-found))
      (current-price (var-get btc-price))
    )
    (asserts! (is-eq sender (get owner position)) err-unauthorized)
    (asserts! (not (var-get paused)) err-unauthorized)

    ;; Calculate PnL
    (let
      (
        (entry-price (get entry-price position))
        (collateral (get collateral position))
        (borrowed (get borrowed position))
        (leverage (get leverage position))
        (total-position-value (/ (* collateral leverage) u100))
        (price-change (if (> current-price entry-price)
                         (- current-price entry-price)
                         (- entry-price current-price)))
        (pnl (/ (* total-position-value price-change) entry-price))
        (final-amount (if (> current-price entry-price)
                         (+ collateral pnl)
                         (if (> pnl collateral) u0 (- collateral pnl))))
      )

      ;; Transfer final amount to user (if any)
      (if (> final-amount u0)
        (try! (as-contract (stx-transfer? final-amount tx-sender sender)))
        true
      )

      ;; Delete position
      (map-delete positions position-id)

      (ok final-amount)
    )
  )
)

;; Swap STX for sBTC
(define-public (swap-stx-for-sbtc (stx-amount uint) (min-sbtc-out uint))
  (mint-sbtc stx-amount min-sbtc-out)
)

;; Swap sBTC for STX
(define-public (swap-sbtc-for-stx (sbtc-amount uint) (min-stx-out uint))
  (burn-sbtc sbtc-amount min-stx-out)
)

;; Update BTC price (owner only - in production, use oracle)
(define-public (update-btc-price (new-price uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (> new-price u0) err-invalid-price)
    (var-set btc-price new-price)
    (ok true)
  )
)

;; Emergency pause (owner only)
(define-public (set-paused (paused-state bool))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (var-set paused paused-state)
    (ok true)
  )
)

;; Withdraw protocol fees (owner only)
(define-public (withdraw-fees (amount uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= amount (var-get protocol-fees)) err-insufficient-balance)
    (try! (as-contract (stx-transfer? amount tx-sender contract-owner)))
    (var-set protocol-fees (- (var-get protocol-fees) amount))
    (ok amount)
  )
)

;; read only functions
;;

;; Get sBTC balance
(define-read-only (get-sbtc-balance (account principal))
  (ok (ft-get-balance sbtc account))
)

;; Get total sBTC supply
(define-read-only (get-total-sbtc-supply)
  (ok (ft-get-supply sbtc))
)

;; Get liquidity provider balance
(define-read-only (get-liquidity-balance (provider principal))
  (ok (default-to u0 (map-get? liquidity-providers provider)))
)

;; Get reserves
(define-read-only (get-reserves)
  (ok {stx: (var-get stx-reserve), sbtc: (var-get sbtc-reserve)})
)

;; Get current BTC price
(define-read-only (get-btc-price)
  (ok (var-get btc-price))
)

;; Get position details
(define-read-only (get-position (position-id uint))
  (ok (map-get? positions position-id))
)

;; Get user positions
(define-read-only (get-user-positions (user principal))
  (ok (map-get? user-positions user))
)

;; Get quote for minting sBTC
(define-read-only (get-mint-quote (stx-amount uint))
  (let
    (
      (current-stx-reserve (var-get stx-reserve))
      (current-sbtc-reserve (var-get sbtc-reserve))
    )
    (if (is-eq current-stx-reserve u0)
      (ok u0)
      (let
        (
          (sbtc-out (get-amount-out stx-amount current-stx-reserve current-sbtc-reserve))
          (fee (/ (* sbtc-out mint-fee-bps) u10000))
          (sbtc-after-fee (- sbtc-out fee))
        )
        (ok sbtc-after-fee)
      )
    )
  )
)

;; Get quote for burning sBTC
(define-read-only (get-burn-quote (sbtc-amount uint))
  (let
    (
      (current-stx-reserve (var-get stx-reserve))
      (current-sbtc-reserve (var-get sbtc-reserve))
    )
    (if (is-eq current-sbtc-reserve u0)
      (ok u0)
      (let
        (
          (stx-out (get-amount-out sbtc-amount current-sbtc-reserve current-stx-reserve))
          (fee (/ (* stx-out burn-fee-bps) u10000))
          (stx-after-fee (- stx-out fee))
        )
        (ok stx-after-fee)
      )
    )
  )
)

;; Get protocol fees
(define-read-only (get-protocol-fees)
  (ok (var-get protocol-fees))
)

;; Get total liquidity
(define-read-only (get-total-liquidity)
  (ok (var-get total-liquidity))
)

;; Check if paused
(define-read-only (is-paused)
  (ok (var-get paused))
)

;; private functions
;;

;; Calculate output amount using constant product formula (x * y = k)
(define-private (get-amount-out (amount-in uint) (reserve-in uint) (reserve-out uint))
  (let
    (
      (amount-in-with-fee (* amount-in u997)) ;; 0.3% fee
      (numerator (* amount-in-with-fee reserve-out))
      (denominator (+ (* reserve-in u1000) amount-in-with-fee))
    )
    (/ numerator denominator)
  )
)

;; Integer square root (Newton's method approximation)
(define-private (sqrt (x uint))
  (if (<= x u1)
    x
    (if (<= x u3)
      u1
      (let
        (
          (z0 (/ (+ x u1) u2))
          (z1 (/ (+ z0 (/ x z0)) u2))
          (z2 (/ (+ z1 (/ x z1)) u2))
          (z3 (/ (+ z2 (/ x z2)) u2))
          (z4 (/ (+ z3 (/ x z3)) u2))
          (z5 (/ (+ z4 (/ x z4)) u2))
          (z6 (/ (+ z5 (/ x z5)) u2))
          (z7 (/ (+ z6 (/ x z6)) u2))
          (z8 (/ (+ z7 (/ x z7)) u2))
          (z9 (/ (+ z8 (/ x z8)) u2))
        )
        z9
      )
    )
  )
)
