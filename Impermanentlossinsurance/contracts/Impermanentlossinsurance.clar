;; Impermanent Loss Insurance Contract
;; Provides protection against liquidity provider losses in AMM pools

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-invalid-amount (err u101))
(define-constant err-insufficient-premium (err u102))
(define-constant err-policy-not-found (err u103))
(define-constant err-claim-already-processed (err u104))
(define-constant err-invalid-loss-percentage (err u105))

;; Data structures
(define-map insurance-policies
  {policy-holder: principal, pool-id: uint}
  {
    premium-paid: uint,
    liquidity-amount: uint,
    initial-token-ratio: uint,
    policy-start: uint,
    is-active: bool,
    claim-processed: bool
  })

(define-map pool-reserves uint uint) ;; Total insurance reserves per pool
(define-data-var total-reserves uint u0)

;; Purchase insurance policy for liquidity position
;; Users pay a premium based on their liquidity amount to get protection
(define-public (purchase-policy (pool-id uint) (liquidity-amount uint) (initial-token-ratio uint))
  (let
    ((premium (/ (* liquidity-amount u5) u100)) ;; 5% premium rate
     (policy-key {policy-holder: tx-sender, pool-id: pool-id}))
    (begin
      ;; Validate inputs
      (asserts! (> liquidity-amount u0) err-invalid-amount)
      (asserts! (> initial-token-ratio u0) err-invalid-amount)
      
      ;; Transfer premium to contract
      (try! (stx-transfer? premium tx-sender (as-contract tx-sender)))
      
      ;; Create insurance policy
      (map-set insurance-policies policy-key
        {
          premium-paid: premium,  
          liquidity-amount: liquidity-amount,
          initial-token-ratio: initial-token-ratio,
          policy-start: stacks-block-height,
          is-active: true,
          claim-processed: false
        })
      
      ;; Update reserves
      (map-set pool-reserves pool-id 
        (+ (default-to u0 (map-get? pool-reserves pool-id)) premium))
      (var-set total-reserves (+ (var-get total-reserves) premium))
      
      (ok {policy-created: true, premium-paid: premium}))))

;; Claim insurance for impermanent loss
;; Users can claim compensation when they experience significant impermanent loss
(define-public (claim-insurance (pool-id uint) (current-token-ratio uint) (withdrawn-liquidity uint))
  (let
    ((policy-key {policy-holder: tx-sender, pool-id: pool-id})
     (policy (unwrap! (map-get? insurance-policies policy-key) err-policy-not-found)))
    (begin
      ;; Validate policy exists and is active
      (asserts! (get is-active policy) err-policy-not-found)
      (asserts! (not (get claim-processed policy)) err-claim-already-processed)
      
      ;; Calculate impermanent loss percentage
      ;; Simplified calculation: if ratio changed by >20%, eligible for claim
      (let
        ((ratio-change (if (> current-token-ratio (get initial-token-ratio policy))
                          (/ (* (- current-token-ratio (get initial-token-ratio policy)) u100) 
                             (get initial-token-ratio policy))
                          (/ (* (- (get initial-token-ratio policy) current-token-ratio) u100)
                             (get initial-token-ratio policy))))
         (loss-threshold u20) ;; 20% threshold
         (compensation-rate u50)) ;; 50% compensation of premium
        
        (begin
          (asserts! (> ratio-change loss-threshold) err-invalid-loss-percentage)
          
          ;; Calculate compensation (50% of premium paid)
          (let ((compensation (/ (get premium-paid policy) u2)))
            (begin
              ;; Mark claim as processed
              (map-set insurance-policies policy-key
                (merge policy {claim-processed: true, is-active: false}))
              
              ;; Transfer compensation to policy holder
              (try! (as-contract (stx-transfer? compensation tx-sender (get policy-holder policy-key))))
              
              ;; Update reserves
              (var-set total-reserves (- (var-get total-reserves) compensation))
              (map-set pool-reserves pool-id 
                (- (default-to u0 (map-get? pool-reserves pool-id)) compensation))
              
              (ok {compensation-paid: compensation, loss-percentage: ratio-change}))))))))

;; Read-only functions
(define-read-only (get-policy (policy-holder principal) (pool-id uint))
  (map-get? insurance-policies {policy-holder: policy-holder, pool-id: pool-id}))

(define-read-only (get-pool-reserves (pool-id uint))
  (default-to u0 (map-get? pool-reserves pool-id)))

(define-read-only (get-total-reserves)
  (var-get total-reserves))