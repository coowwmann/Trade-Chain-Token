;; International Trade Settlement Token (ITST) 
;; A blockchain-based tokenized settlement system for international trade
;; that automates payment releases through verified shipping milestones.
;; 
;; This contract enables:
;; - Escrow-based trade agreements between exporters and importers
;; - Document verification and tracking for trade compliance
;; - Automated token settlement upon shipment confirmation
;; - Multi-party trade finance workflows with cryptographic proof
;; 

;; CONSTANTS - Error Codes
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-INSUFFICIENT-TOKEN-BALANCE (err u101))
(define-constant ERR-INVALID-TOKEN-AMOUNT (err u102))
(define-constant ERR-ACCOUNT-FROZEN (err u103))
(define-constant ERR-ALLOWANCE-EXCEEDED (err u104))
(define-constant ERR-TRADE-NOT-FOUND (err u105))
(define-constant ERR-INVALID-TRADE-STATUS (err u106))
(define-constant ERR-SHIPMENT-NOT-FOUND (err u107))
(define-constant ERR-CONTRACT-PAUSED (err u108))
(define-constant ERR-DUPLICATE-ENTRY (err u109))
(define-constant ERR-DOCUMENT-NOT-FOUND (err u110))
(define-constant ERR-CALLER-NOT-OWNER (err u111))
(define-constant ERR-INVALID-RECIPIENT (err u112))
(define-constant ERR-INVALID-SPENDER (err u113))

;; CONSTANTS - Token Configuration
(define-constant contract-deployer tx-sender)
(define-constant token-full-name "International Trade Settlement Token")
(define-constant token-ticker "ITST")
(define-constant token-decimal-places u6)
(define-constant maximum-token-supply u1000000000000)

;; Trade status constants
(define-constant trade-status-pending "PENDING")
(define-constant trade-status-approved "APPROVED")
(define-constant trade-status-shipped "SHIPPED")
(define-constant trade-status-completed "COMPLETED")
(define-constant trade-status-cancelled "CANCELLED")

;; Shipment status constants
(define-constant shipment-status-transit "IN_TRANSIT")
(define-constant shipment-status-delivered "DELIVERED")
(define-constant shipment-status-failed "FAILED")

;; DATA VARIABLES
(define-data-var metadata-uri (optional (string-utf8 256)) none)
(define-data-var is-contract-paused bool false)
(define-data-var next-trade-identifier uint u0)
(define-data-var next-shipment-identifier uint u0)

;; DATA MAPS - Token Management
(define-map token-balances 
  principal 
  uint
)

(define-map spending-allowances 
  {token-owner: principal, authorized-spender: principal} 
  uint
)

(define-map account-freeze-status 
  principal 
  bool
)

;; DATA MAPS - Trade Finance Operations
(define-map international-trade-agreements
  uint
  {
    goods-exporter: principal,
    goods-importer: principal,
    escrowed-token-amount: uint,
    current-trade-status: (string-ascii 20),
    agreement-creation-block: uint,
    agreement-completion-block: (optional uint),
    trade-reference-code: (optional (string-ascii 100))
  }
)

(define-map cargo-shipment-records
  uint
  {
    associated-trade-id: uint,
    carrier-tracking-code: (string-ascii 50),
    current-shipment-status: (string-ascii 20),
    logistics-provider: principal,
    shipment-initiation-block: uint,
    delivery-confirmation-block: (optional uint)
  }
)

(define-map trade-document-registry
  {trade-agreement-id: uint, document-category: (string-ascii 30)}
  {
    document-content-hash: (buff 32),
    document-submitter: principal,
    submission-block-height: uint,
    is-document-verified: bool,
    verifier-principal: (optional principal)
  }
)

;; PRIVATE HELPER FUNCTIONS
(define-private (validate-contract-active)
  (if (var-get is-contract-paused)
    ERR-CONTRACT-PAUSED
    (ok true)
  )
)

(define-private (validate-account-not-frozen (account-principal principal))
  (if (default-to false (map-get? account-freeze-status account-principal))
    ERR-ACCOUNT-FROZEN
    (ok true)
  )
)

(define-private (get-current-token-balance (account-principal principal))
  (default-to u0 (map-get? token-balances account-principal))
)

(define-private (update-token-balance (account-principal principal) (new-balance-amount uint))
  (map-set token-balances account-principal new-balance-amount)
)

(define-private (validate-string-not-empty (input-string (string-ascii 100)))
  (> (len input-string) u0)
)

(define-private (validate-tracking-number (tracking-num (string-ascii 50)))
  (and 
    (> (len tracking-num) u0)
    (<= (len tracking-num) u50)
  )
)

(define-private (validate-document-type (doc-type (string-ascii 30)))
  (and 
    (> (len doc-type) u0)
    (<= (len doc-type) u30)
  )
)

(define-private (validate-document-hash (hash-value (buff 32)))
  (is-eq (len hash-value) u32)
)

(define-private (validate-principal-standard (user-principal principal))
  (is-standard user-principal)
)

(define-private (validate-metadata-uri (uri (string-utf8 256)))
  (and 
    (> (len uri) u0)
    (<= (len uri) u256)
  )
)

;; READ-ONLY FUNCTIONS - Token Information
(define-read-only (get-token-name)
  (ok token-full-name)
)

(define-read-only (get-token-symbol)
  (ok token-ticker)
)

(define-read-only (get-token-decimals)
  (ok token-decimal-places)
)

(define-read-only (get-total-token-supply)
  (ok maximum-token-supply)
)

(define-read-only (get-metadata-uri)
  (ok (var-get metadata-uri))
)

(define-read-only (get-account-balance (account-principal principal))
  (ok (get-current-token-balance account-principal))
)

(define-read-only (get-spending-allowance (owner-principal principal) (spender-principal principal))
  (ok (default-to u0 (map-get? spending-allowances {token-owner: owner-principal, authorized-spender: spender-principal})))
)

(define-read-only (check-if-account-frozen (account-principal principal))
  (ok (default-to false (map-get? account-freeze-status account-principal)))
)

(define-read-only (check-if-contract-paused)
  (ok (var-get is-contract-paused))
)

;; READ-ONLY FUNCTIONS - Trade Finance Queries
(define-read-only (get-trade-agreement-details (trade-identifier uint))
  (ok (map-get? international-trade-agreements trade-identifier))
)

(define-read-only (get-shipment-details (shipment-identifier uint))
  (ok (map-get? cargo-shipment-records shipment-identifier))
)

(define-read-only (get-trade-document (trade-identifier uint) (document-type (string-ascii 30)))
  (ok (map-get? trade-document-registry {trade-agreement-id: trade-identifier, document-category: document-type}))
)

(define-read-only (get-next-trade-id)
  (ok (var-get next-trade-identifier))
)

(define-read-only (get-next-shipment-id)
  (ok (var-get next-shipment-identifier))
)

;; PUBLIC FUNCTIONS - Core Token Operations
(define-public (transfer-tokens 
  (transfer-amount uint) 
  (sender-principal principal) 
  (recipient-principal principal) 
  (transfer-memo (optional (buff 34))))
  
  (let
    (
      (sender-current-balance (get-current-token-balance sender-principal))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (try! (validate-account-not-frozen sender-principal))
    (asserts! (is-eq tx-sender sender-principal) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (> transfer-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (>= sender-current-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    
    ;; Validate recipient after checking sender (to avoid unnecessary checks)
    (asserts! (not (is-eq recipient-principal sender-principal)) ERR-INVALID-RECIPIENT)
    (try! (validate-account-not-frozen recipient-principal))
    
    ;; Get recipient balance only after validation
    (let
      (
        (recipient-current-balance (get-current-token-balance recipient-principal))
      )
      
      ;; Execute transfer
      (update-token-balance sender-principal (- sender-current-balance transfer-amount))
      (update-token-balance recipient-principal (+ recipient-current-balance transfer-amount))
      
      ;; Emit event
      (print {
        notification-type: "token-transfer",
        from-address: sender-principal,
        to-address: recipient-principal,
        transferred-amount: transfer-amount,
        transaction-memo: transfer-memo,
        block-height: stacks-block-height
      })
      
      (ok true)
    )
  )
)

(define-public (authorize-spender 
  (spender-principal principal) 
  (approved-amount uint))
  
  (begin
    ;; Validation checks
    (try! (validate-contract-active))
    (try! (validate-account-not-frozen tx-sender))
    (asserts! (not (is-eq spender-principal tx-sender)) ERR-INVALID-SPENDER)
    (asserts! (> approved-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    
    ;; Set allowance
    (map-set spending-allowances 
      {token-owner: tx-sender, authorized-spender: spender-principal} 
      approved-amount
    )
    
    ;; Emit event
    (print {
      notification-type: "allowance-approved",
      token-owner: tx-sender,
      authorized-spender: spender-principal,
      approved-amount: approved-amount,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (transfer-tokens-from 
  (transfer-amount uint) 
  (owner-principal principal) 
  (recipient-principal principal) 
  (transfer-memo (optional (buff 34))))
  
  (let
    (
      (current-allowance (default-to u0 (map-get? spending-allowances 
        {token-owner: owner-principal, authorized-spender: tx-sender})))
      (owner-current-balance (get-current-token-balance owner-principal))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (try! (validate-account-not-frozen owner-principal))
    (asserts! (> transfer-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (>= current-allowance transfer-amount) ERR-ALLOWANCE-EXCEEDED)
    (asserts! (>= owner-current-balance transfer-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    
    ;; Validate recipient
    (asserts! (not (is-eq recipient-principal owner-principal)) ERR-INVALID-RECIPIENT)
    (try! (validate-account-not-frozen recipient-principal))
    
    ;; Get recipient balance only after validation
    (let
      (
        (recipient-current-balance (get-current-token-balance recipient-principal))
      )
      
      ;; Update allowance and balances
      (map-set spending-allowances 
        {token-owner: owner-principal, authorized-spender: tx-sender} 
        (- current-allowance transfer-amount)
      )
      (update-token-balance owner-principal (- owner-current-balance transfer-amount))
      (update-token-balance recipient-principal (+ recipient-current-balance transfer-amount))
      
      ;; Emit event
      (print {
        notification-type: "delegated-transfer",
        token-owner: owner-principal,
        authorized-spender: tx-sender,
        recipient-address: recipient-principal,
        transferred-amount: transfer-amount,
        transaction-memo: transfer-memo,
        block-height: stacks-block-height
      })
      
      (ok true)
    )
  )
)

;; PUBLIC FUNCTIONS - Trade Finance Workflow
(define-public (initiate-trade-agreement 
  (importer-principal principal) 
  (escrow-token-amount uint)
  (reference-code (optional (string-ascii 100))))
  
  (let
    (
      (current-trade-id (var-get next-trade-identifier))
      (exporter-balance (get-current-token-balance tx-sender))
      (validated-reference-code 
        (if (is-some reference-code)
          (if (validate-string-not-empty (unwrap-panic reference-code))
            reference-code
            none)
          none))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (try! (validate-account-not-frozen tx-sender))
    (asserts! (not (is-eq importer-principal tx-sender)) ERR-INVALID-RECIPIENT)
    (asserts! (validate-principal-standard importer-principal) ERR-INVALID-RECIPIENT)
    (try! (validate-account-not-frozen importer-principal))
    (asserts! (> escrow-token-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (>= exporter-balance escrow-token-amount) ERR-INSUFFICIENT-TOKEN-BALANCE)
    
    ;; Lock tokens in escrow (deduct from exporter balance)
    (update-token-balance tx-sender (- exporter-balance escrow-token-amount))
    
    ;; Create trade agreement record
    (map-set international-trade-agreements current-trade-id {
      goods-exporter: tx-sender,
      goods-importer: importer-principal,
      escrowed-token-amount: escrow-token-amount,
      current-trade-status: trade-status-pending,
      agreement-creation-block: stacks-block-height,
      agreement-completion-block: none,
      trade-reference-code: validated-reference-code
    })
    
    ;; Increment trade ID counter
    (var-set next-trade-identifier (+ current-trade-id u1))
    
    ;; Emit event
    (print {
      notification-type: "trade-agreement-initiated",
      trade-identifier: current-trade-id,
      exporter-address: tx-sender,
      importer-address: importer-principal,
      escrowed-amount: escrow-token-amount,
      reference-code: validated-reference-code,
      block-height: stacks-block-height
    })
    
    (ok current-trade-id)
  )
)

(define-public (approve-trade-agreement (trade-identifier uint))
  (let
    (
      (trade-details (unwrap! (map-get? international-trade-agreements trade-identifier) 
        ERR-TRADE-NOT-FOUND))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (asserts! (is-eq tx-sender (get goods-importer trade-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-trade-status trade-details) trade-status-pending) 
      ERR-INVALID-TRADE-STATUS)
    
    ;; Update trade status
    (map-set international-trade-agreements trade-identifier 
      (merge trade-details {current-trade-status: trade-status-approved})
    )
    
    ;; Emit event
    (print {
      notification-type: "trade-agreement-approved",
      trade-identifier: trade-identifier,
      approving-importer: tx-sender,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (register-shipment 
  (trade-identifier uint) 
  (tracking-number (string-ascii 50)))
  
  (let
    (
      (trade-details (unwrap! (map-get? international-trade-agreements trade-identifier) 
        ERR-TRADE-NOT-FOUND))
      (current-shipment-id (var-get next-shipment-identifier))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (asserts! (is-eq tx-sender (get goods-exporter trade-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-trade-status trade-details) trade-status-approved) 
      ERR-INVALID-TRADE-STATUS)
    (asserts! (validate-tracking-number tracking-number) ERR-INVALID-TOKEN-AMOUNT)
    
    ;; Create shipment record
    (map-set cargo-shipment-records current-shipment-id {
      associated-trade-id: trade-identifier,
      carrier-tracking-code: tracking-number,
      current-shipment-status: shipment-status-transit,
      logistics-provider: tx-sender,
      shipment-initiation-block: stacks-block-height,
      delivery-confirmation-block: none
    })
    
    ;; Update trade status to shipped
    (map-set international-trade-agreements trade-identifier 
      (merge trade-details {current-trade-status: trade-status-shipped})
    )
    
    ;; Increment shipment ID counter
    (var-set next-shipment-identifier (+ current-shipment-id u1))
    
    ;; Emit event
    (print {
      notification-type: "shipment-registered",
      shipment-identifier: current-shipment-id,
      trade-identifier: trade-identifier,
      tracking-number: tracking-number,
      exporter-address: tx-sender,
      block-height: stacks-block-height
    })
    
    (ok current-shipment-id)
  )
)

(define-public (confirm-goods-delivery (shipment-identifier uint))
  (let
    (
      (shipment-details (unwrap! (map-get? cargo-shipment-records shipment-identifier) 
        ERR-SHIPMENT-NOT-FOUND))
      (trade-details (unwrap! (map-get? international-trade-agreements 
        (get associated-trade-id shipment-details)) ERR-TRADE-NOT-FOUND))
      (importer-balance (get-current-token-balance (get goods-importer trade-details)))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (asserts! (is-eq tx-sender (get goods-importer trade-details)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (is-eq (get current-shipment-status shipment-details) shipment-status-transit) 
      ERR-INVALID-TRADE-STATUS)
    
    ;; Release escrowed tokens to importer
    (update-token-balance 
      (get goods-importer trade-details) 
      (+ importer-balance (get escrowed-token-amount trade-details))
    )
    
    ;; Update shipment status
    (map-set cargo-shipment-records shipment-identifier 
      (merge shipment-details {
        current-shipment-status: shipment-status-delivered,
        delivery-confirmation-block: (some stacks-block-height)
      })
    )
    
    ;; Complete trade agreement
    (map-set international-trade-agreements (get associated-trade-id shipment-details)
      (merge trade-details {
        current-trade-status: trade-status-completed,
        agreement-completion-block: (some stacks-block-height)
      })
    )
    
    ;; Emit event
    (print {
      notification-type: "delivery-confirmed-settlement-complete",
      shipment-identifier: shipment-identifier,
      trade-identifier: (get associated-trade-id shipment-details),
      settling-importer: tx-sender,
      settled-amount: (get escrowed-token-amount trade-details),
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (submit-trade-document 
  (trade-identifier uint) 
  (document-type (string-ascii 30)) 
  (document-hash (buff 32)))
  
  (let
    (
      (trade-details (unwrap! (map-get? international-trade-agreements trade-identifier) 
        ERR-TRADE-NOT-FOUND))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (asserts! 
      (or 
        (is-eq tx-sender (get goods-exporter trade-details)) 
        (is-eq tx-sender (get goods-importer trade-details))
      )
      ERR-UNAUTHORIZED-ACCESS
    )
    (asserts! (validate-document-type document-type) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (validate-document-hash document-hash) ERR-INVALID-TOKEN-AMOUNT)
    
    ;; Store document record
    (map-set trade-document-registry 
      {trade-agreement-id: trade-identifier, document-category: document-type}
      {
        document-content-hash: document-hash,
        document-submitter: tx-sender,
        submission-block-height: stacks-block-height,
        is-document-verified: false,
        verifier-principal: none
      }
    )
    
    ;; Emit event
    (print {
      notification-type: "trade-document-submitted",
      trade-identifier: trade-identifier,
      document-type: document-type,
      submitter-address: tx-sender,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (verify-trade-document 
  (trade-identifier uint) 
  (document-type (string-ascii 30)))
  
  (let
    (
      (trade-details (unwrap! (map-get? international-trade-agreements trade-identifier) 
        ERR-TRADE-NOT-FOUND))
      (document-details (unwrap! (map-get? trade-document-registry 
        {trade-agreement-id: trade-identifier, document-category: document-type}) 
        ERR-DOCUMENT-NOT-FOUND))
    )
    
    ;; Validation checks
    (try! (validate-contract-active))
    (asserts! 
      (or 
        (is-eq tx-sender (get goods-exporter trade-details)) 
        (is-eq tx-sender (get goods-importer trade-details))
      )
      ERR-UNAUTHORIZED-ACCESS
    )
    (asserts! (validate-document-type document-type) ERR-INVALID-TOKEN-AMOUNT)
    
    ;; Update document verification status
    (map-set trade-document-registry 
      {trade-agreement-id: trade-identifier, document-category: document-type}
      (merge document-details {
        is-document-verified: true,
        verifier-principal: (some tx-sender)
      })
    )
    
    ;; Emit event
    (print {
      notification-type: "document-verified",
      trade-identifier: trade-identifier,
      document-type: document-type,
      verifier-address: tx-sender,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

;; ADMIN FUNCTIONS - Contract Management
(define-public (mint-new-tokens 
  (mint-amount uint) 
  (recipient-principal principal))
  
  (begin
    ;; Authorization check
    (asserts! (is-eq tx-sender contract-deployer) ERR-CALLER-NOT-OWNER)
    (asserts! (> mint-amount u0) ERR-INVALID-TOKEN-AMOUNT)
    (asserts! (validate-principal-standard recipient-principal) ERR-INVALID-RECIPIENT)
    (try! (validate-account-not-frozen recipient-principal))
    
    (let
      (
        (recipient-balance (get-current-token-balance recipient-principal))
      )
      
      ;; Mint tokens to recipient
      (update-token-balance recipient-principal (+ recipient-balance mint-amount))
      
      ;; Emit event
      (print {
        notification-type: "tokens-minted",
        recipient-address: recipient-principal,
        minted-amount: mint-amount,
        block-height: stacks-block-height
      })
      
      (ok true)
    )
  )
)

(define-public (freeze-user-account (target-account principal))
  (begin
    ;; Authorization and validation checks
    (asserts! (is-eq tx-sender contract-deployer) ERR-CALLER-NOT-OWNER)
    (asserts! (validate-principal-standard target-account) ERR-INVALID-RECIPIENT)
    (asserts! (not (is-eq target-account contract-deployer)) ERR-UNAUTHORIZED-ACCESS)
    
    (map-set account-freeze-status target-account true)
    
    (print {
      notification-type: "account-frozen",
      frozen-account: target-account,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (unfreeze-user-account (target-account principal))
  (begin
    ;; Authorization and validation checks
    (asserts! (is-eq tx-sender contract-deployer) ERR-CALLER-NOT-OWNER)
    (asserts! (validate-principal-standard target-account) ERR-INVALID-RECIPIENT)
    
    (map-set account-freeze-status target-account false)
    
    (print {
      notification-type: "account-unfrozen",
      unfrozen-account: target-account,
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (pause-all-operations)
  (begin
    (asserts! (is-eq tx-sender contract-deployer) ERR-CALLER-NOT-OWNER)
    
    (var-set is-contract-paused true)
    
    (print {
      notification-type: "contract-operations-paused",
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (resume-all-operations)
  (begin
    (asserts! (is-eq tx-sender contract-deployer) ERR-CALLER-NOT-OWNER)
    
    (var-set is-contract-paused false)
    
    (print {
      notification-type: "contract-operations-resumed",
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

(define-public (update-metadata-uri (new-uri (string-utf8 256)))
  (begin
    ;; Authorization and validation checks
    (asserts! (is-eq tx-sender contract-deployer) ERR-CALLER-NOT-OWNER)
    (asserts! (validate-metadata-uri new-uri) ERR-INVALID-TOKEN-AMOUNT)
    
    (var-set metadata-uri (some new-uri))
    
    (print {
      notification-type: "metadata-uri-updated",
      block-height: stacks-block-height
    })
    
    (ok true)
  )
)

;; CONTRACT INITIALIZATION
(update-token-balance contract-deployer maximum-token-supply)