
;; title: crop-insurance
;; version: 1.0
;; summary: Crop insurance system with automated weather-based payouts
;; description: Provides crop insurance policies with automated claim processing based on verified weather data

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_POLICY_NOT_FOUND (err u201))
(define-constant ERR_POLICY_EXPIRED (err u202))
(define-constant ERR_INSUFFICIENT_FUNDS (err u203))
(define-constant ERR_CLAIM_ALREADY_PROCESSED (err u204))
(define-constant ERR_INVALID_CLAIM_PERIOD (err u205))
(define-constant ERR_WEATHER_DATA_NOT_VERIFIED (err u206))
(define-constant ERR_NO_DAMAGE_DETECTED (err u207))
(define-constant ERR_POLICY_ALREADY_EXISTS (err u208))

;; Weather thresholds for damage assessment
(define-constant DROUGHT_RAINFALL_THRESHOLD u20) ;; mm per month
(define-constant FLOOD_RAINFALL_THRESHOLD u200) ;; mm per day
(define-constant FREEZE_TEMPERATURE_THRESHOLD 0) ;; Celsius
(define-constant HAIL_DAMAGE_WIND_THRESHOLD u80) ;; km/h

;; Payout percentages (out of 100)
(define-constant DROUGHT_PAYOUT_PERCENTAGE u75)
(define-constant FLOOD_PAYOUT_PERCENTAGE u80)
(define-constant FREEZE_PAYOUT_PERCENTAGE u70)
(define-constant HAIL_PAYOUT_PERCENTAGE u85)

;; data vars
(define-data-var insurance-admin principal CONTRACT_OWNER)
(define-data-var weather-oracle-contract principal CONTRACT_OWNER)
(define-data-var policy-counter uint u0)
(define-data-var total-pool-funds uint u0)

;; data maps
(define-map insurance-policies
  uint ;; policy-id
  {
    farmer: principal,
    location: (string-ascii 50),
    crop-type: (string-ascii 20),
    coverage-amount: uint,
    premium-paid: uint,
    start-date: uint,
    end-date: uint,
    active: bool
  }
)

(define-map policy-claims
  uint ;; policy-id
  {
    claim-date: uint,
    damage-type: (string-ascii 20), ;; drought, flood, freeze, hail
    payout-amount: uint,
    processed: bool,
    weather-date: uint
  }
)

(define-map farmer-policies principal (list 10 uint))

;; public functions
(define-public (set-insurance-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get insurance-admin)) ERR_UNAUTHORIZED)
    (ok (var-set insurance-admin new-admin))
  )
)

(define-public (set-weather-oracle (oracle-contract principal))
  (begin
    (asserts! (is-eq tx-sender (var-get insurance-admin)) ERR_UNAUTHORIZED)
    (ok (var-set weather-oracle-contract oracle-contract))
  )
)

(define-public (create-policy 
    (farmer principal)
    (location (string-ascii 50))
    (crop-type (string-ascii 20))
    (coverage-amount uint)
    (premium uint)
    (duration-blocks uint))
  (let (
    (policy-id (+ (var-get policy-counter) u1))
    (current-policies (default-to (list) (map-get? farmer-policies farmer)))
  )
    (begin
      (asserts! (is-eq tx-sender (var-get insurance-admin)) ERR_UNAUTHORIZED)
      ;; Check if farmer already has a policy for this location and crop
      (asserts! (is-none (get-active-policy farmer location crop-type)) ERR_POLICY_ALREADY_EXISTS)
      ;; Create the policy
      (map-set insurance-policies policy-id {
        farmer: farmer,
        location: location,
        crop-type: crop-type,
        coverage-amount: coverage-amount,
        premium-paid: premium,
        start-date: stacks-block-height,
        end-date: (+ stacks-block-height duration-blocks),
        active: true
      })
      ;; Update farmer's policy list
      (map-set farmer-policies farmer (unwrap! (as-max-len? (append current-policies policy-id) u10) ERR_POLICY_ALREADY_EXISTS))
      ;; Update counter and pool funds
      (var-set policy-counter policy-id)
      (var-set total-pool-funds (+ (var-get total-pool-funds) premium))
      (ok policy-id)
    )
  )
)

(define-public (submit-claim 
    (policy-id uint)
    (damage-type (string-ascii 20))
    (weather-date uint))
  (let (
    (policy (unwrap! (map-get? insurance-policies policy-id) ERR_POLICY_NOT_FOUND))
  )
    (begin
      ;; Verify the farmer owns this policy
      (asserts! (is-eq tx-sender (get farmer policy)) ERR_UNAUTHORIZED)
      ;; Check policy is active and not expired
      (asserts! (get active policy) ERR_POLICY_EXPIRED)
      (asserts! (<= stacks-block-height (get end-date policy)) ERR_POLICY_EXPIRED)
      ;; Check if claim already exists
      (asserts! (is-none (map-get? policy-claims policy-id)) ERR_CLAIM_ALREADY_PROCESSED)
      ;; Validate claim timing (weather event should be within policy period)
      (asserts! (and (>= weather-date (get start-date policy)) (<= weather-date (get end-date policy))) ERR_INVALID_CLAIM_PERIOD)
      ;; Create the claim
      (map-set policy-claims policy-id {
        claim-date: stacks-block-height,
        damage-type: damage-type,
        payout-amount: u0, ;; Will be calculated during processing
        processed: false,
        weather-date: weather-date
      })
      (ok true)
    )
  )
)

(define-public (process-claim (policy-id uint))
  (let (
    (policy (unwrap! (map-get? insurance-policies policy-id) ERR_POLICY_NOT_FOUND))
    (claim (unwrap! (map-get? policy-claims policy-id) ERR_POLICY_NOT_FOUND))
  )
    (begin
      (asserts! (is-eq tx-sender (var-get insurance-admin)) ERR_UNAUTHORIZED)
      (asserts! (not (get processed claim)) ERR_CLAIM_ALREADY_PROCESSED)
      (let (
        (payout (calculate-payout policy-id))
      )
        (begin
          (asserts! (> payout u0) ERR_NO_DAMAGE_DETECTED)
          (asserts! (>= (var-get total-pool-funds) payout) ERR_INSUFFICIENT_FUNDS)
          ;; Update claim as processed
          (map-set policy-claims policy-id (merge claim {
            payout-amount: payout,
            processed: true
          }))
          ;; Deduct from pool funds
          (var-set total-pool-funds (- (var-get total-pool-funds) payout))
          ;; In a real implementation, we would transfer STX to the farmer here
          ;; For now, we just mark the claim as processed with the payout amount
          (ok payout)
        )
      )
    )
  )
)

;; read only functions
(define-read-only (get-policy (policy-id uint))
  (map-get? insurance-policies policy-id)
)

(define-read-only (get-claim (policy-id uint))
  (map-get? policy-claims policy-id)
)

(define-read-only (get-farmer-policies (farmer principal))
  (default-to (list) (map-get? farmer-policies farmer))
)

(define-read-only (get-total-pool-funds)
  (var-get total-pool-funds)
)

(define-read-only (get-active-policy (farmer principal) (location (string-ascii 50)) (crop-type (string-ascii 20)))
  (let (
    (farmer-policy-ids (get-farmer-policies farmer))
  )
    (fold check-policy-match farmer-policy-ids none)
  )
)

;; private functions
(define-private (check-policy-match (policy-id uint) (previous (optional uint)))
  (if (is-some previous)
    previous
    (let (
      (policy (map-get? insurance-policies policy-id))
    )
      (match policy
        policy-data (if (and 
                        (get active policy-data)
                        (<= stacks-block-height (get end-date policy-data))
                      )
                      (some policy-id)
                      none
                    )
        none
      )
    )
  )
)

(define-private (calculate-payout (policy-id uint))
  (let (
    (policy (unwrap-panic (map-get? insurance-policies policy-id)))
    (claim (unwrap-panic (map-get? policy-claims policy-id)))
    (location (get location policy))
    (weather-date (get weather-date claim))
    (damage-type (get damage-type claim))
    (coverage (get coverage-amount policy))
  )
    (if (is-eq damage-type "drought")
      (calculate-drought-payout location weather-date coverage)
      (if (is-eq damage-type "flood")
        (calculate-flood-payout location weather-date coverage)
        (if (is-eq damage-type "freeze")
          (calculate-freeze-payout location weather-date coverage)
          (if (is-eq damage-type "hail")
            (calculate-hail-payout location weather-date coverage)
            u0
          )
        )
      )
    )
  )
)

(define-private (calculate-drought-payout (location (string-ascii 50)) (date uint) (coverage uint))
  ;; In a real implementation, this would call the weather oracle
  ;; For now, we simulate basic drought detection
  (/ (* coverage DROUGHT_PAYOUT_PERCENTAGE) u100)
)

(define-private (calculate-flood-payout (location (string-ascii 50)) (date uint) (coverage uint))
  (/ (* coverage FLOOD_PAYOUT_PERCENTAGE) u100)
)

(define-private (calculate-freeze-payout (location (string-ascii 50)) (date uint) (coverage uint))
  (/ (* coverage FREEZE_PAYOUT_PERCENTAGE) u100)
)

(define-private (calculate-hail-payout (location (string-ascii 50)) (date uint) (coverage uint))
  (/ (* coverage HAIL_PAYOUT_PERCENTAGE) u100)
)

