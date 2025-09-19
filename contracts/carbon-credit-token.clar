;; Carbon Credit Token Contract
;; A comprehensive ERC-20 compatible token for verified carbon credits

;; ===========================================
;; CONSTANTS
;; ===========================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant TOKEN-NAME "Carbon Credit Token")
(define-constant TOKEN-SYMBOL "CCT")
(define-constant TOKEN-DECIMALS u8)
(define-constant TOKEN-URI "https://carbon-credits.org/metadata/")

;; Error constants
(define-constant ERR-UNAUTHORIZED u100)
(define-constant ERR-INSUFFICIENT-BALANCE u101)
(define-constant ERR-INVALID-AMOUNT u102)
(define-constant ERR-ALREADY-EXISTS u103)
(define-constant ERR-NOT-FOUND u104)
(define-constant ERR-TRANSFER-FAILED u105)
(define-constant ERR-INVALID-RECIPIENT u106)
(define-constant ERR-SELF-TRANSFER u107)

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var total-supply uint u0)
(define-data-var contract-paused bool false)
(define-data-var mint-enabled bool true)

;; ===========================================
;; DATA MAPS
;; ===========================================

;; Token balances
(define-map balances principal uint)

;; Allowances for spending
(define-map allowances { owner: principal, spender: principal } uint)

;; Carbon credit metadata
(define-map credit-metadata 
  uint 
  {
    project-id: (string-ascii 50),
    verification-standard: (string-ascii 20),
    vintage-year: uint,
    methodology: (string-ascii 100),
    country: (string-ascii 30),
    verified: bool,
    issuer: principal
  }
)

;; Credit ID counter
(define-data-var next-credit-id uint u1)

;; Admin addresses
(define-map admins principal bool)

;; ===========================================
;; PRIVATE FUNCTIONS
;; ===========================================

(define-private (is-admin (address principal))
  (or 
    (is-eq address CONTRACT-OWNER)
    (default-to false (map-get? admins address))
  )
)

(define-private (get-balance-of (account principal))
  (default-to u0 (map-get? balances account))
)

(define-private (set-balance (account principal) (amount uint))
  (map-set balances account amount)
)

;; ===========================================
;; PUBLIC FUNCTIONS - TOKEN STANDARD
;; ===========================================

;; Get token name
(define-read-only (get-name)
  (ok TOKEN-NAME)
)

;; Get token symbol
(define-read-only (get-symbol)
  (ok TOKEN-SYMBOL)
)

;; Get token decimals
(define-read-only (get-decimals)
  (ok TOKEN-DECIMALS)
)

;; Get total supply
(define-read-only (get-total-supply)
  (ok (var-get total-supply))
)

;; Get token URI
(define-read-only (get-token-uri)
  (ok (some TOKEN-URI))
)

;; Get balance of specific account
(define-read-only (get-balance (account principal))
  (ok (get-balance-of account))
)

;; Get allowance between owner and spender
(define-read-only (get-allowance (owner principal) (spender principal))
  (ok (default-to u0 (map-get? allowances { owner: owner, spender: spender })))
)

;; Transfer tokens
(define-public (transfer (amount uint) (sender principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    ;; Check if contract is paused
    (asserts! (not (var-get contract-paused)) (err ERR-UNAUTHORIZED))
    
    ;; Check if sender is tx-sender
    (asserts! (is-eq tx-sender sender) (err ERR-UNAUTHORIZED))
    
    ;; Check for self-transfer
    (asserts! (not (is-eq sender recipient)) (err ERR-SELF-TRANSFER))
    
    ;; Check amount is valid
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    
    ;; Check sender balance
    (let ((sender-balance (get-balance-of sender)))
      (asserts! (>= sender-balance amount) (err ERR-INSUFFICIENT-BALANCE))
      
      ;; Update balances
      (set-balance sender (- sender-balance amount))
      (set-balance recipient (+ (get-balance-of recipient) amount))
      
      ;; Print transfer event
      (print { 
        event: "transfer",
        sender: sender,
        recipient: recipient,
        amount: amount,
        memo: memo
      })
      
      (ok true)
    )
  )
)

;; Approve spender
(define-public (approve (spender principal) (amount uint))
  (begin
    (asserts! (not (var-get contract-paused)) (err ERR-UNAUTHORIZED))
    (asserts! (not (is-eq tx-sender spender)) (err ERR-INVALID-RECIPIENT))
    
    (map-set allowances { owner: tx-sender, spender: spender } amount)
    
    (print {
      event: "approval",
      owner: tx-sender,
      spender: spender,
      amount: amount
    })
    
    (ok true)
  )
)

;; Transfer from (using allowance)
(define-public (transfer-from (amount uint) (owner principal) (recipient principal) (memo (optional (buff 34))))
  (begin
    (asserts! (not (var-get contract-paused)) (err ERR-UNAUTHORIZED))
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    
    (let (
      (current-allowance (default-to u0 (map-get? allowances { owner: owner, spender: tx-sender })))
      (owner-balance (get-balance-of owner))
    )
      ;; Check allowance
      (asserts! (>= current-allowance amount) (err ERR-UNAUTHORIZED))
      
      ;; Check owner balance
      (asserts! (>= owner-balance amount) (err ERR-INSUFFICIENT-BALANCE))
      
      ;; Update allowance
      (map-set allowances { owner: owner, spender: tx-sender } (- current-allowance amount))
      
      ;; Update balances
      (set-balance owner (- owner-balance amount))
      (set-balance recipient (+ (get-balance-of recipient) amount))
      
      (print {
        event: "transfer-from",
        owner: owner,
        spender: tx-sender,
        recipient: recipient,
        amount: amount,
        memo: memo
      })
      
      (ok true)
    )
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - CARBON CREDIT SPECIFIC
;; ===========================================

;; Mint carbon credits (admin only)
(define-public (mint (amount uint) (recipient principal) (project-id (string-ascii 50)) (verification-standard (string-ascii 20)) (vintage-year uint) (methodology (string-ascii 100)) (country (string-ascii 30)))
  (begin
    ;; Check authorization
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (asserts! (var-get mint-enabled) (err ERR-UNAUTHORIZED))
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    
    ;; Create credit metadata
    (let ((credit-id (var-get next-credit-id)))
      (map-set credit-metadata 
        credit-id
        {
          project-id: project-id,
          verification-standard: verification-standard,
          vintage-year: vintage-year,
          methodology: methodology,
          country: country,
          verified: true,
          issuer: tx-sender
        }
      )
      
      ;; Update credit ID counter
      (var-set next-credit-id (+ credit-id u1))
      
      ;; Update balances and supply
      (set-balance recipient (+ (get-balance-of recipient) amount))
      (var-set total-supply (+ (var-get total-supply) amount))
      
      (print {
        event: "mint",
        recipient: recipient,
        amount: amount,
        credit-id: credit-id,
        project-id: project-id
      })
      
      (ok credit-id)
    )
  )
)

;; Burn carbon credits
(define-public (burn (amount uint))
  (begin
    (asserts! (> amount u0) (err ERR-INVALID-AMOUNT))
    
    (let ((sender-balance (get-balance-of tx-sender)))
      (asserts! (>= sender-balance amount) (err ERR-INSUFFICIENT-BALANCE))
      
      ;; Update balance and supply
      (set-balance tx-sender (- sender-balance amount))
      (var-set total-supply (- (var-get total-supply) amount))
      
      (print {
        event: "burn",
        burner: tx-sender,
        amount: amount
      })
      
      (ok true)
    )
  )
)

;; Get credit metadata
(define-read-only (get-credit-metadata (credit-id uint))
  (map-get? credit-metadata credit-id)
)

;; ===========================================
;; ADMIN FUNCTIONS
;; ===========================================

;; Add admin
(define-public (add-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-set admins new-admin true)
    (ok true)
  )
)

;; Remove admin
(define-public (remove-admin (admin principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (map-delete admins admin)
    (ok true)
  )
)

;; Pause contract
(define-public (pause-contract)
  (begin
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (var-set contract-paused true)
    (ok true)
  )
)

;; Unpause contract
(define-public (unpause-contract)
  (begin
    (asserts! (is-admin tx-sender) (err ERR-UNAUTHORIZED))
    (var-set contract-paused false)
    (ok true)
  )
)

;; Toggle minting
(define-public (toggle-minting)
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) (err ERR-UNAUTHORIZED))
    (var-set mint-enabled (not (var-get mint-enabled)))
    (ok (var-get mint-enabled))
  )
)

;; ===========================================
;; READ-ONLY UTILITY FUNCTIONS
;; ===========================================

;; Check if contract is paused
(define-read-only (is-paused)
  (var-get contract-paused)
)

;; Check if minting is enabled
(define-read-only (is-minting-enabled)
  (var-get mint-enabled)
)

;; Check if address is admin
(define-read-only (check-admin (address principal))
  (is-admin address)
)

;; Get contract owner
(define-read-only (get-contract-owner)
  CONTRACT-OWNER
)


;; title: carbon-credit-token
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

