;; Cross-Border Tax Optimization Smart Contract
;; Automated tax-efficient international payments with regulatory compliance

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u401))
(define-constant ERR_INVALID_AMOUNT (err u402))
(define-constant ERR_INVALID_JURISDICTION (err u403))
(define-constant ERR_INSUFFICIENT_BALANCE (err u404))
(define-constant ERR_PAYMENT_NOT_FOUND (err u405))
(define-constant ERR_INVALID_TAX_RATE (err u406))
(define-constant ERR_PAYMENT_ALREADY_PROCESSED (err u407))
(define-constant ERR_RECIPIENT_NOT_FOUND (err u408))
(define-constant ERR_TREATY_NOT_EXISTS (err u409))
(define-constant MAX_TAX_RATE u5000) ;; 50% in basis points
(define-constant MIN_PAYMENT_AMOUNT u1000000) ;; 1 STX minimum

;; Data Variables
(define-data-var next-payment-id uint u1)
(define-data-var contract-paused bool false)
(define-data-var treasury-balance uint u0)

;; Data Maps
(define-map jurisdictions 
  { jurisdiction-id: uint } 
  { 
    name: (string-ascii 50),
    tax-rate: uint,
    treaty-benefits: bool,
    active: bool
  })

(define-map tax-treaties
  { from-jurisdiction: uint, to-jurisdiction: uint }
  {
    treaty-rate: uint,
    withholding-reduction: uint,
    active: bool
  })

(define-map authorized-users
  { user: principal }
  { authorized: bool })

(define-map cross-border-payments
  { payment-id: uint }
  {
    sender: principal,
    recipient: principal,
    amount: uint,
    from-jurisdiction: uint,
    to-jurisdiction: uint,
    gross-amount: uint,
    tax-amount: uint,
    net-amount: uint,
    status: (string-ascii 20),
    timestamp: uint,
    processed: bool
  })

(define-map user-balances
  { user: principal }
  { balance: uint })

;; Authorization Functions
(define-private (is-authorized (user principal))
  (or 
    (is-eq user CONTRACT_OWNER)
    (default-to false (get authorized (map-get? authorized-users { user: user })))))

(define-public (authorize-user (user principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-users { user: user } { authorized: true }))))

(define-public (revoke-authorization (user principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-users { user: user } { authorized: false }))))

;; Jurisdiction Management
(define-public (add-jurisdiction (jurisdiction-id uint) (name (string-ascii 50)) (tax-rate uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= tax-rate MAX_TAX_RATE) ERR_INVALID_TAX_RATE)
    (ok (map-set jurisdictions 
      { jurisdiction-id: jurisdiction-id }
      { 
        name: name,
        tax-rate: tax-rate,
        treaty-benefits: false,
        active: true
      }))))

(define-public (update-tax-rate (jurisdiction-id uint) (new-rate uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-rate MAX_TAX_RATE) ERR_INVALID_TAX_RATE)
    (match (map-get? jurisdictions { jurisdiction-id: jurisdiction-id })
      jurisdiction
      (ok (map-set jurisdictions 
        { jurisdiction-id: jurisdiction-id }
        (merge jurisdiction { tax-rate: new-rate })))
      ERR_INVALID_JURISDICTION)))

;; Tax Treaty Management
(define-public (add-tax-treaty 
  (from-jurisdiction uint) 
  (to-jurisdiction uint) 
  (treaty-rate uint) 
  (withholding-reduction uint))
  (begin
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= treaty-rate MAX_TAX_RATE) ERR_INVALID_TAX_RATE)
    (ok (map-set tax-treaties
      { from-jurisdiction: from-jurisdiction, to-jurisdiction: to-jurisdiction }
      {
        treaty-rate: treaty-rate,
        withholding-reduction: withholding-reduction,
        active: true
      }))))

;; Tax Calculation Functions
(define-private (calculate-optimal-tax 
  (amount uint) 
  (from-jurisdiction uint) 
  (to-jurisdiction uint))
  (let 
    (
      (base-rate (default-to u0 
        (get tax-rate (map-get? jurisdictions { jurisdiction-id: from-jurisdiction }))))
      (treaty (map-get? tax-treaties 
        { from-jurisdiction: from-jurisdiction, to-jurisdiction: to-jurisdiction }))
    )
    (match treaty
      treaty-data
      (if (get active treaty-data)
        (min (get treaty-rate treaty-data) base-rate)
        base-rate)
      base-rate)))

(define-private (calculate-tax-amounts (gross-amount uint) (tax-rate uint))
  (let 
    (
      (tax-amount (/ (* gross-amount tax-rate) u10000))
      (net-amount (- gross-amount tax-amount))
    )
    { tax-amount: tax-amount, net-amount: net-amount }))

;; Balance Management
(define-public (deposit (amount uint))
  (begin
    (asserts! (> amount u0) ERR_INVALID_AMOUNT)
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
    (let 
      (
        (current-balance (default-to u0 
          (get balance (map-get? user-balances { user: tx-sender }))))
        (new-balance (+ current-balance amount))
      )
      (begin
        (map-set user-balances 
          { user: tx-sender } 
          { balance: new-balance })
        (ok amount)))))

(define-public (withdraw (amount uint))
  (let 
    (
      (current-balance (default-to u0 
        (get balance (map-get? user-balances { user: tx-sender }))))
    )
    (begin
      (asserts! (>= current-balance amount) ERR_INSUFFICIENT_BALANCE)
      (try! (as-contract (stx-transfer? amount tx-sender tx-sender)))
      (let
        (
          (new-balance (- current-balance amount))
        )
        (begin
          (map-set user-balances 
            { user: tx-sender } 
            { balance: new-balance })
          (ok amount))))))

;; Cross-Border Payment Processing
(define-public (initiate-cross-border-payment
  (recipient principal)
  (gross-amount uint)
  (from-jurisdiction uint)
  (to-jurisdiction uint))
  (let 
    (
      (payment-id (var-get next-payment-id))
      (sender-balance (default-to u0 
        (get balance (map-get? user-balances { user: tx-sender }))))
      (optimal-tax-rate (calculate-optimal-tax gross-amount from-jurisdiction to-jurisdiction))
      (tax-calculation (calculate-tax-amounts gross-amount optimal-tax-rate))
      (tax-amount (get tax-amount tax-calculation))
      (net-amount (get net-amount tax-calculation))
      (new-sender-balance (- sender-balance gross-amount))
    )
    (begin
      (asserts! (>= gross-amount MIN_PAYMENT_AMOUNT) ERR_INVALID_AMOUNT)
      (asserts! (>= sender-balance gross-amount) ERR_INSUFFICIENT_BALANCE)
      (asserts! (is-some (map-get? jurisdictions { jurisdiction-id: from-jurisdiction })) 
        ERR_INVALID_JURISDICTION)
      (asserts! (is-some (map-get? jurisdictions { jurisdiction-id: to-jurisdiction })) 
        ERR_INVALID_JURISDICTION)
      
      ;; Deduct from sender balance
      (map-set user-balances 
        { user: tx-sender } 
        { balance: new-sender-balance })
      
      ;; Create payment record
      (map-set cross-border-payments
        { payment-id: payment-id }
        {
          sender: tx-sender,
          recipient: recipient,
          amount: gross-amount,
          from-jurisdiction: from-jurisdiction,
          to-jurisdiction: to-jurisdiction,
          gross-amount: gross-amount,
          tax-amount: tax-amount,
          net-amount: net-amount,
          status: "pending",
          timestamp: stacks-block-height,
          processed: false
        })
      
      (var-set next-payment-id (+ payment-id u1))
      (ok payment-id))))

(define-public (process-payment (payment-id uint))
  (let 
    (
      (payment (unwrap! (map-get? cross-border-payments { payment-id: payment-id }) 
        ERR_PAYMENT_NOT_FOUND))
      (recipient (get recipient payment))
      (net-amount (get net-amount payment))
      (tax-amount (get tax-amount payment))
    )
    (begin
      (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
      (asserts! (not (get processed payment)) ERR_PAYMENT_ALREADY_PROCESSED)
      
      ;; Credit recipient with net amount
      (let 
        (
          (recipient-balance (default-to u0 
            (get balance (map-get? user-balances { user: recipient }))))
          (new-recipient-balance (+ recipient-balance net-amount))
          (new-treasury-balance (+ (var-get treasury-balance) tax-amount))
        )
        (begin
          (map-set user-balances 
            { user: recipient } 
            { balance: new-recipient-balance })
          
          ;; Add tax to treasury
          (var-set treasury-balance new-treasury-balance)
          
          ;; Update payment status
          (map-set cross-border-payments
            { payment-id: payment-id }
            (merge payment { 
              status: "completed", 
              processed: true 
            }))
          
          (ok net-amount))))))

;; Read-only Functions
(define-read-only (get-payment-details (payment-id uint))
  (map-get? cross-border-payments { payment-id: payment-id }))

(define-read-only (get-user-balance (user principal))
  (default-to u0 (get balance (map-get? user-balances { user: user }))))

(define-read-only (get-jurisdiction (jurisdiction-id uint))
  (map-get? jurisdictions { jurisdiction-id: jurisdiction-id }))

(define-read-only (get-tax-treaty (from-jurisdiction uint) (to-jurisdiction uint))
  (map-get? tax-treaties 
    { from-jurisdiction: from-jurisdiction, to-jurisdiction: to-jurisdiction }))

(define-read-only (get-treasury-balance)
  (var-get treasury-balance))

(define-read-only (estimate-payment-cost 
  (gross-amount uint) 
  (from-jurisdiction uint) 
  (to-jurisdiction uint))
  (let 
    (
      (tax-rate (calculate-optimal-tax gross-amount from-jurisdiction to-jurisdiction))
      (calculation (calculate-tax-amounts gross-amount tax-rate))
    )
    {
      gross-amount: gross-amount,
      tax-rate: tax-rate,
      tax-amount: (get tax-amount calculation),
      net-amount: (get net-amount calculation)
    }))

;; Emergency Functions
(define-public (pause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (var-set contract-paused true))))

(define-public (unpause-contract)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (ok (var-set contract-paused false))))

(define-public (emergency-withdraw-treasury (amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (<= amount (var-get treasury-balance)) ERR_INSUFFICIENT_BALANCE)
    (try! (as-contract (stx-transfer? amount tx-sender CONTRACT_OWNER)))
    (var-set treasury-balance (- (var-get treasury-balance) amount))
    (ok amount)))