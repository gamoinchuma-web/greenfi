;; Greenhouse Token - SIP-010 Fungible Token for GreenFi Platform
;; Represents ownership shares in tokenized greenhouse projects

;; SIP-010 Fungible Token Standard Implementation

;; Token Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant TOKEN_NAME "Greenhouse Token")
(define-constant TOKEN_SYMBOL "GHST")
(define-constant TOKEN_DECIMALS u6)
(define-constant TOKEN_MAX_SUPPLY u1000000000000) ;; 1 million tokens with 6 decimals

;; Error Constants
(define-constant ERR_UNAUTHORIZED (err u1))
(define-constant ERR_INSUFFICIENT_BALANCE (err u2))
(define-constant ERR_INVALID_AMOUNT (err u3))
(define-constant ERR_TRANSFER_FAILED (err u4))
(define-constant ERR_MINT_FAILED (err u5))
(define-constant ERR_BURN_FAILED (err u6))
(define-constant ERR_ALREADY_INITIALIZED (err u7))
(define-constant ERR_NOT_INITIALIZED (err u8))

;; Data Variables
(define-data-var token-name (string-ascii 32) TOKEN_NAME)
(define-data-var token-symbol (string-ascii 10) TOKEN_SYMBOL)
(define-data-var token-decimals uint TOKEN_DECIMALS)
(define-data-var total-supply uint u0)
(define-data-var contract-initialized bool false)
(define-data-var project-id uint u0)
(define-data-var project-owner (optional principal) none)
(define-data-var token-price uint u1000000) ;; Price per token in microSTX (1 STX = 100 tokens)

;; Data Maps
(define-map token-balances principal uint)
(define-map token-allowances {owner: principal, spender: principal} uint)
(define-map authorized-minters principal bool)
(define-map investor-contributions principal uint)
(define-map revenue-claims principal uint)

;; SIP-010 Trait Functions

;; Get token name
(define-read-only (get-name)
  (ok (var-get token-name))
)

;; Get token symbol
(define-read-only (get-symbol)
  (ok (var-get token-symbol))
)

;; Get token decimals
(define-read-only (get-decimals)
  (ok (var-get token-decimals))
)

;; Get token balance for a principal
(define-read-only (get-balance (account principal))
  (ok (default-to u0 (map-get? token-balances account)))
)

;; Get total token supply
(define-read-only (get-total-supply)
  (ok (var-get total-supply))
)

;; Get token URI (returns none for this implementation)
(define-read-only (get-token-uri)
  (ok none)
)

;; Transfer tokens between accounts
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (asserts! (is-eq sender tx-sender) ERR_UNAUTHORIZED)
    (let ((sender-balance (unwrap-panic (get-balance sender)))
          (recipient-balance (unwrap-panic (get-balance recipient))))
      (asserts! (>= sender-balance amount) ERR_INSUFFICIENT_BALANCE)
      (map-set token-balances sender (- sender-balance amount))
      (map-set token-balances recipient (+ recipient-balance amount))
      (print {
        type: "transfer",
        from: sender,
        to: recipient,
        amount: amount,
        memo: memo
      })
      (ok true)
    )
  )
)

;; Project Management Functions

;; Initialize token for a specific greenhouse project
(define-public (initialize-project (new-project-id uint) (owner principal) (initial-supply uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (not (var-get contract-initialized)) ERR_ALREADY_INITIALIZED)
    (asserts! (> initial-supply u0) ERR_INVALID_AMOUNT)
    (asserts! (<= initial-supply TOKEN_MAX_SUPPLY) ERR_INVALID_AMOUNT)
    
    (var-set contract-initialized true)
    (var-set project-id new-project-id)
    (var-set project-owner (some owner))
    (var-set total-supply initial-supply)
    (map-set token-balances owner initial-supply)
    (map-set authorized-minters owner true)
    
    (print {
      type: "project-initialized",
      project-id: new-project-id,
      owner: owner,
      initial-supply: initial-supply
    })
    
    (ok true)
  )
)

;; Mint new tokens (only authorized minters)
(define-public (mint (amount uint) (recipient principal))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (default-to false (map-get? authorized-minters tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (let ((current-supply (var-get total-supply))
          (recipient-balance (unwrap-panic (get-balance recipient))))
      (asserts! (<= (+ current-supply amount) TOKEN_MAX_SUPPLY) ERR_MINT_FAILED)
      
      (var-set total-supply (+ current-supply amount))
      (map-set token-balances recipient (+ recipient-balance amount))
      
      (print {
        type: "mint",
        recipient: recipient,
        amount: amount,
        new-supply: (+ current-supply amount)
      })
      
      (ok true)
    )
  )
)

;; Burn tokens from caller's balance
(define-public (burn (amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    
    (let ((caller-balance (unwrap-panic (get-balance tx-sender)))
          (current-supply (var-get total-supply)))
      (asserts! (>= caller-balance amount) ERR_INSUFFICIENT_BALANCE)
      
      (var-set total-supply (- current-supply amount))
      (map-set token-balances tx-sender (- caller-balance amount))
      
      (print {
        type: "burn",
        account: tx-sender,
        amount: amount,
        new-supply: (- current-supply amount)
      })
      
      (ok true)
    )
  )
)

;; Investment Tracking Functions

;; Record investor contribution
(define-public (record-investment (investor principal) (stx-amount uint) (token-amount uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (default-to false (map-get? authorized-minters tx-sender)) ERR_UNAUTHORIZED)
    (asserts! (> stx-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> token-amount u0) ERR_INVALID_AMOUNT)
    
    (let ((current-contribution (default-to u0 (map-get? investor-contributions investor))))
      (map-set investor-contributions investor (+ current-contribution stx-amount))
      
      (print {
        type: "investment-recorded",
        investor: investor,
        stx-amount: stx-amount,
        token-amount: token-amount,
        total-contribution: (+ current-contribution stx-amount)
      })
      
      (ok true)
    )
  )
)

;; Get investor's total contribution
(define-read-only (get-investor-contribution (investor principal))
  (ok (default-to u0 (map-get? investor-contributions investor)))
)

;; Revenue Distribution Functions

;; Distribute revenue to token holders
(define-public (distribute-revenue (revenue-per-token uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (is-eq tx-sender (unwrap-panic (var-get project-owner))) ERR_UNAUTHORIZED)
    (asserts! (> revenue-per-token u0) ERR_INVALID_AMOUNT)
    
    (print {
      type: "revenue-distribution",
      revenue-per-token: revenue-per-token,
      total-supply: (var-get total-supply),
      timestamp: stacks-block-height
    })
    
    (ok true)
  )
)

;; Claim revenue for token holder
(define-public (claim-revenue (distribution-id uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    
    (let ((caller-balance (unwrap-panic (get-balance tx-sender)))
          (claimed-amount (default-to u0 (map-get? revenue-claims tx-sender))))
      
      ;; Simple implementation - in practice would calculate based on distribution history
      (asserts! (> caller-balance u0) ERR_INSUFFICIENT_BALANCE)
      
      (map-set revenue-claims tx-sender (+ claimed-amount caller-balance))
      
      (print {
        type: "revenue-claimed",
        claimant: tx-sender,
        distribution-id: distribution-id,
        token-balance: caller-balance,
        claimed-amount: caller-balance
      })
      
      (ok caller-balance)
    )
  )
)

;; Administrative Functions

;; Add authorized minter
(define-public (add-minter (minter principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-set authorized-minters minter true)
    (ok true)
  )
)

;; Remove authorized minter
(define-public (remove-minter (minter principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (map-delete authorized-minters minter)
    (ok true)
  )
)

;; Check if address is authorized minter
(define-read-only (is-authorized-minter (minter principal))
  (default-to false (map-get? authorized-minters minter))
)

;; Get project information
(define-read-only (get-project-info)
  (ok {
    project-id: (var-get project-id),
    project-owner: (var-get project-owner),
    token-price: (var-get token-price),
    total-supply: (var-get total-supply),
    initialized: (var-get contract-initialized)
  })
)

;; Update token price (only project owner)
(define-public (update-token-price (new-price uint))
  (begin
    (asserts! (var-get contract-initialized) ERR_NOT_INITIALIZED)
    (asserts! (is-eq tx-sender (unwrap-panic (var-get project-owner))) ERR_UNAUTHORIZED)
    (asserts! (> new-price u0) ERR_INVALID_AMOUNT)
    
    (var-set token-price new-price)
    
    (print {
      type: "price-updated",
      old-price: (var-get token-price),
      new-price: new-price
    })
    
    (ok true)
  )
)

;; title: greenhouse-token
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

