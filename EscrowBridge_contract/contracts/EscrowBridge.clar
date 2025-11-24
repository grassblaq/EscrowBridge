;; title: EscrowBridge
;; version: 1.0.0
;; summary: A dual-purpose liquidity pool and on-chain escrow service for sBTC
;; description: This contract provides liquidity pool functionality combined with
;;              escrow services for sBTC, securing assets until counterparty
;;              verification or dispute resolution.

;; traits
;;

;; token definitions
;;

;; constants
;;

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ESCROW-NOT-FOUND (err u101))
(define-constant ERR-ESCROW-ALREADY-RELEASED (err u102))
(define-constant ERR-ESCROW-EXPIRED (err u103))
(define-constant ERR-ESCROW-NOT-EXPIRED (err u104))
(define-constant ERR-INVALID-AMOUNT (err u105))
(define-constant ERR-INSUFFICIENT-LIQUIDITY (err u106))
(define-constant ERR-ALREADY-DISPUTED (err u107))
(define-constant ERR-NOT-IN-DISPUTE (err u108))
(define-constant ERR-INVALID-BENEFICIARY (err u109))
(define-constant ERR-TRANSFER-FAILED (err u110))

;; Contract owner
(define-constant CONTRACT-OWNER tx-sender)

;; Escrow timeout (in blocks) - approximately 144 blocks per day
(define-constant ESCROW-TIMEOUT u1008) ;; ~7 days

;; Dispute resolution timeout
(define-constant DISPUTE-TIMEOUT u288) ;; ~2 days

;; data vars
;;

;; Counter for escrow IDs
(define-data-var escrow-nonce uint u0)

;; Total liquidity in the pool
(define-data-var total-pool-liquidity uint u0)

;; Fee percentage (in basis points, e.g., 100 = 1%)
(define-data-var escrow-fee-bp uint u50) ;; 0.5% default fee

;; data maps
;;

;; Liquidity provider balances
(define-map liquidity-providers
  principal
  uint
)

;; Escrow records
(define-map escrows
  uint
  {
    depositor: principal,
    beneficiary: principal,
    amount: uint,
    created-at: uint,
    released: bool,
    disputed: bool,
    dispute-started-at: (optional uint)
  }
)

;; private functions
;;

;; Calculate fee amount
(define-private (calculate-fee (amount uint))
  (/ (* amount (var-get escrow-fee-bp)) u10000)
)

;; read only functions
;;

;; Get escrow details
(define-read-only (get-escrow (escrow-id uint))
  (map-get? escrows escrow-id)
)

;; Get liquidity provider balance
(define-read-only (get-liquidity-balance (provider principal))
  (default-to u0 (map-get? liquidity-providers provider))
)

;; Get total pool liquidity
(define-read-only (get-total-liquidity)
  (var-get total-pool-liquidity)
)

;; Get current escrow fee
(define-read-only (get-escrow-fee)
  (var-get escrow-fee-bp)
)

;; Get next escrow ID
(define-read-only (get-next-escrow-id)
  (var-get escrow-nonce)
)

;; Check if escrow is expired (pass current block height)
(define-read-only (is-escrow-expired (escrow-id uint) (current-block uint))
  (match (map-get? escrows escrow-id)
    escrow-data
      (>= current-block (+ (get created-at escrow-data) ESCROW-TIMEOUT))
    false
  )
)

;; Check if dispute period is over (pass current block height)
(define-read-only (is-dispute-expired (escrow-id uint) (current-block uint))
  (match (map-get? escrows escrow-id)
    escrow-data
      (match (get dispute-started-at escrow-data)
        dispute-block
          (>= current-block (+ dispute-block DISPUTE-TIMEOUT))
        false
      )
    false
  )
)

;; public functions
;;

;; Add liquidity to the pool
(define-public (add-liquidity (amount uint))
  (let
    (
      (current-balance (get-liquidity-balance tx-sender))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)

    ;; Transfer sBTC to contract (simulated with STX for this example)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Update provider balance
    (map-set liquidity-providers tx-sender (+ current-balance amount))

    ;; Update total pool liquidity
    (var-set total-pool-liquidity (+ (var-get total-pool-liquidity) amount))

    (ok amount)
  )
)

;; Remove liquidity from the pool
(define-public (remove-liquidity (amount uint))
  (let
    (
      (current-balance (get-liquidity-balance tx-sender))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (>= current-balance amount) ERR-INSUFFICIENT-LIQUIDITY)

    ;; Update provider balance
    (map-set liquidity-providers tx-sender (- current-balance amount))

    ;; Update total pool liquidity
    (var-set total-pool-liquidity (- (var-get total-pool-liquidity) amount))

    ;; Transfer sBTC back to provider (simulated with STX)
    (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))

    (ok amount)
  )
)

;; Create a new escrow
(define-public (create-escrow (beneficiary principal) (amount uint))
  (let
    (
      (escrow-id (var-get escrow-nonce))
      (fee (calculate-fee amount))
      (total-amount (+ amount fee))
    )
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR-INVALID-BENEFICIARY)

    ;; Transfer amount + fee to contract
    (try! (stx-transfer? total-amount tx-sender (as-contract tx-sender)))

    ;; Add fee to liquidity pool
    (var-set total-pool-liquidity (+ (var-get total-pool-liquidity) fee))

    ;; Create escrow record
    (map-set escrows escrow-id {
      depositor: tx-sender,
      beneficiary: beneficiary,
      amount: amount,
      created-at: stacks-block-height,
      released: false,
      disputed: false,
      dispute-started-at: none
    })

    ;; Increment nonce
    (var-set escrow-nonce (+ escrow-id u1))

    (ok escrow-id)
  )
)

;; Release escrow to beneficiary (only by depositor or after timeout)
(define-public (release-escrow (escrow-id uint))
  (let
    (
      (escrow-data (unwrap! (map-get? escrows escrow-id) ERR-ESCROW-NOT-FOUND))
    )
    (asserts! (not (get released escrow-data)) ERR-ESCROW-ALREADY-RELEASED)
    (asserts! (not (get disputed escrow-data)) ERR-ALREADY-DISPUTED)

    ;; Check authorization: depositor can always release, or anyone after timeout
    (asserts!
      (or
        (is-eq tx-sender (get depositor escrow-data))
        (>= stacks-block-height (+ (get created-at escrow-data) ESCROW-TIMEOUT))
      )
      ERR-NOT-AUTHORIZED
    )

    ;; Update escrow status
    (map-set escrows escrow-id (merge escrow-data { released: true }))

    ;; Transfer funds to beneficiary
    (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get beneficiary escrow-data))))

    (ok true)
  )
)

;; Cancel escrow and return funds to depositor (only before timeout)
(define-public (cancel-escrow (escrow-id uint))
  (let
    (
      (escrow-data (unwrap! (map-get? escrows escrow-id) ERR-ESCROW-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get depositor escrow-data)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get released escrow-data)) ERR-ESCROW-ALREADY-RELEASED)
    (asserts! (not (get disputed escrow-data)) ERR-ALREADY-DISPUTED)
    (asserts! (< stacks-block-height (+ (get created-at escrow-data) ESCROW-TIMEOUT)) ERR-ESCROW-EXPIRED)

    ;; Update escrow status
    (map-set escrows escrow-id (merge escrow-data { released: true }))

    ;; Return funds to depositor
    (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender (get depositor escrow-data))))

    (ok true)
  )
)

;; Initiate dispute (by beneficiary only)
(define-public (dispute-escrow (escrow-id uint))
  (let
    (
      (escrow-data (unwrap! (map-get? escrows escrow-id) ERR-ESCROW-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender (get beneficiary escrow-data)) ERR-NOT-AUTHORIZED)
    (asserts! (not (get released escrow-data)) ERR-ESCROW-ALREADY-RELEASED)
    (asserts! (not (get disputed escrow-data)) ERR-ALREADY-DISPUTED)

    ;; Update escrow to disputed status
    (map-set escrows escrow-id
      (merge escrow-data {
        disputed: true,
        dispute-started-at: (some stacks-block-height)
      })
    )

    (ok true)
  )
)

;; Resolve dispute (only by contract owner)
(define-public (resolve-dispute (escrow-id uint) (release-to-beneficiary bool))
  (let
    (
      (escrow-data (unwrap! (map-get? escrows escrow-id) ERR-ESCROW-NOT-FOUND))
      (recipient (if release-to-beneficiary
                   (get beneficiary escrow-data)
                   (get depositor escrow-data)))
    )
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (not (get released escrow-data)) ERR-ESCROW-ALREADY-RELEASED)
    (asserts! (get disputed escrow-data) ERR-NOT-IN-DISPUTE)

    ;; Update escrow status
    (map-set escrows escrow-id (merge escrow-data { released: true }))

    ;; Transfer funds to determined recipient
    (try! (as-contract (stx-transfer? (get amount escrow-data) tx-sender recipient)))

    (ok true)
  )
)

;; Update escrow fee (only by contract owner)
(define-public (set-escrow-fee (new-fee-bp uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-fee-bp u1000) ERR-INVALID-AMOUNT) ;; Max 10%
    (var-set escrow-fee-bp new-fee-bp)
    (ok true)
  )
)
