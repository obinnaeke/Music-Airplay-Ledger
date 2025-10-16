;; Decentralized Music Airplay Royalty Distribution System
;; A transparent blockchain-based platform for tracking radio airplays and 
;; automating royalty payments to artists. This system ensures fair compensation
;; for music creators by recording every radio play on-chain and facilitating
;; instant royalty distributions based on actual airplay data.

;; Error Constants
(define-constant ERR-UNAUTHORIZED-ACCESS (err u100))
(define-constant ERR-OWNER-ONLY-OPERATION (err u101))
(define-constant ERR-MUSICAL-TRACK-NOT-FOUND (err u102))
(define-constant ERR-BROADCAST-STATION-NOT-FOUND (err u103))
(define-constant ERR-DUPLICATE-ENTRY-EXISTS (err u104))
(define-constant ERR-INVALID-PARAMETER-VALUE (err u105))
(define-constant ERR-INSUFFICIENT-FUND-BALANCE (err u106))
(define-constant ERR-AIRPLAY-RECORD-NOT-FOUND (err u107))
(define-constant ERR-ROYALTY-ALREADY-PROCESSED (err u108))
(define-constant ERR-UNVERIFIED-BROADCAST-DATA (err u109))
(define-constant ERR-INACTIVE-ENTITY-STATUS (err u110))

;; Configuration Constants
(define-constant CONTRACT-ADMINISTRATOR tx-sender)
(define-constant MINIMUM-PLAY-DURATION-SECONDS u30)
(define-constant MAXIMUM-PLAY-DURATION-SECONDS u600)
(define-constant DEFAULT-ROYALTY-PER-PLAY-MICROSTX u1000)
(define-constant DEFAULT-PLATFORM-COMMISSION-PERCENTAGE u10)
(define-constant MAXIMUM-STATIONS-PER-OPERATOR u10)
(define-constant FULL-DURATION-MULTIPLIER-THRESHOLD u180)
(define-constant MAXIMUM-MULTIPLIER u10)
(define-constant PERCENTAGE-DIVISOR u100)

;; State Variables
(define-data-var current-royalty-rate-microstx uint DEFAULT-ROYALTY-PER-PLAY-MICROSTX)
(define-data-var current-platform-fee-percentage uint DEFAULT-PLATFORM-COMMISSION-PERCENTAGE)
(define-data-var accumulated-platform-revenue uint u0)
(define-data-var lifetime-broadcast-count uint u0)
(define-data-var next-track-identifier uint u1)
(define-data-var next-station-identifier uint u1)
(define-data-var next-broadcast-identifier uint u1)

;; Core Data Structures
;; Musical Track Registry
(define-map musical-track-registry
  { track-id: uint }
  {
    track-title: (string-ascii 100),
    rights-holder: principal,
    international-standard-recording-code: (string-ascii 20),
    registration-block-height: uint,
    cumulative-broadcast-count: uint,
    cumulative-royalty-earnings: uint,
    is-currently-active: bool
  }
)

;; Broadcasting Station Registry
(define-map broadcasting-station-registry
  { station-id: uint }
  {
    station-name: (string-ascii 100),
    station-operator-principal: principal,
    broadcasting-license-identifier: (string-ascii 50),
    registration-block-height: uint,
    cumulative-reports-submitted: uint,
    is-currently-active: bool
  }
)

;; Broadcast Event Records
(define-map broadcast-event-ledger
  { broadcast-id: uint }
  {
    referenced-track-id: uint,
    originating-station-id: uint,
    broadcast-block-height: uint,
    playback-duration-seconds: uint,
    reporting-principal: principal,
    verification-status: bool,
    payment-completion-status: bool
  }
)

;; Helper function to create broadcast record with validated IDs
(define-private (create-broadcast-record-internal 
    (broadcast-id uint)
    (track-data { track-title: (string-ascii 100), rights-holder: principal, international-standard-recording-code: (string-ascii 20), registration-block-height: uint, cumulative-broadcast-count: uint, cumulative-royalty-earnings: uint, is-currently-active: bool })
    (station-data { station-name: (string-ascii 100), station-operator-principal: principal, broadcasting-license-identifier: (string-ascii 50), registration-block-height: uint, cumulative-reports-submitted: uint, is-currently-active: bool })
    (track-key { track-id: uint })
    (station-key { station-id: uint })
    (duration uint)
    (reporter principal))
  (begin
    (map-set broadcast-event-ledger
      { broadcast-id: broadcast-id }
      {
        referenced-track-id: (get track-id track-key),
        originating-station-id: (get station-id station-key),
        broadcast-block-height: stacks-block-height,
        playback-duration-seconds: duration,
        reporting-principal: reporter,
        verification-status: true,
        payment-completion-status: false
      }
    )
    (update-track-broadcast-count-internal track-key track-data)
    (update-station-reports-count-internal station-key station-data)
    broadcast-id
  )
)

;; Artist Financial Tracking
(define-map artist-financial-records
  { rights-holder-address: principal }
  {
    lifetime-earnings-total: uint,
    total-amount-withdrawn: uint,
    pending-royalty-balance: uint
  }
)

;; Station Operator Management
(define-map operator-station-mapping
  { operator-address: principal }
  {
    managed-station-identifiers: (list 10 uint)
  }
)

;; Utility Functions - ID Management
(define-private (generate-new-track-id)
  (let ((new-track-id (var-get next-track-identifier)))
    (var-set next-track-identifier (+ new-track-id u1))
    new-track-id
  )
)

(define-private (generate-new-station-id)
  (let ((new-station-id (var-get next-station-identifier)))
    (var-set next-station-identifier (+ new-station-id u1))
    new-station-id
  )
)

(define-private (generate-new-broadcast-id)
  (let ((new-broadcast-id (var-get next-broadcast-identifier)))
    (var-set next-broadcast-identifier (+ new-broadcast-id u1))
    new-broadcast-id
  )
)

;; Utility Functions - Financial Calculations
(define-private (compute-royalty-amount (playback-duration-in-seconds uint))
  (let (
    (base-royalty-rate (var-get current-royalty-rate-microstx))
    (duration-multiplier-factor (if (>= playback-duration-in-seconds FULL-DURATION-MULTIPLIER-THRESHOLD) 
                                    MAXIMUM-MULTIPLIER 
                                    (/ (* playback-duration-in-seconds MAXIMUM-MULTIPLIER) FULL-DURATION-MULTIPLIER-THRESHOLD)))
  )
    (/ (* base-royalty-rate duration-multiplier-factor) MAXIMUM-MULTIPLIER)
  )
)

(define-private (compute-platform-commission (gross-royalty-amount uint))
  (/ (* gross-royalty-amount (var-get current-platform-fee-percentage)) PERCENTAGE-DIVISOR)
)

(define-private (compute-net-artist-payment (gross-royalty-amount uint))
  (- gross-royalty-amount (compute-platform-commission gross-royalty-amount))
)

;; Utility Functions - Validation
(define-private (validate-playback-duration (duration-in-seconds uint))
  (and 
    (>= duration-in-seconds MINIMUM-PLAY-DURATION-SECONDS)
    (<= duration-in-seconds MAXIMUM-PLAY-DURATION-SECONDS)
  )
)

(define-private (validate-string-not-empty (input-string (string-ascii 100)))
  (> (len input-string) u0)
)

(define-private (is-track-owner (track-id uint) (caller-principal principal))
  (match (map-get? musical-track-registry { track-id: track-id })
    track-data (is-eq caller-principal (get rights-holder track-data))
    false
  )
)

(define-private (is-station-operator (station-id uint) (caller-principal principal))
  (match (map-get? broadcasting-station-registry { station-id: station-id })
    station-data (is-eq caller-principal (get station-operator-principal station-data))
    false
  )
)

;; Private Helper Functions - Update Operations
(define-private (update-track-status-internal (validated-track-key { track-id: uint }) (track-record { track-title: (string-ascii 100), rights-holder: principal, international-standard-recording-code: (string-ascii 20), registration-block-height: uint, cumulative-broadcast-count: uint, cumulative-royalty-earnings: uint, is-currently-active: bool }) (new-status bool))
  (map-set musical-track-registry validated-track-key (merge track-record { is-currently-active: new-status }))
)

(define-private (update-track-title-internal (validated-track-key { track-id: uint }) (track-record { track-title: (string-ascii 100), rights-holder: principal, international-standard-recording-code: (string-ascii 20), registration-block-height: uint, cumulative-broadcast-count: uint, cumulative-royalty-earnings: uint, is-currently-active: bool }) (new-title (string-ascii 100)))
  (map-set musical-track-registry validated-track-key (merge track-record { track-title: new-title }))
)

(define-private (update-station-status-internal (validated-station-key { station-id: uint }) (station-record { station-name: (string-ascii 100), station-operator-principal: principal, broadcasting-license-identifier: (string-ascii 50), registration-block-height: uint, cumulative-reports-submitted: uint, is-currently-active: bool }) (new-status bool))
  (map-set broadcasting-station-registry validated-station-key (merge station-record { is-currently-active: new-status }))
)

(define-private (update-track-broadcast-count-internal (validated-track-key { track-id: uint }) (track-record { track-title: (string-ascii 100), rights-holder: principal, international-standard-recording-code: (string-ascii 20), registration-block-height: uint, cumulative-broadcast-count: uint, cumulative-royalty-earnings: uint, is-currently-active: bool }))
  (map-set musical-track-registry validated-track-key (merge track-record { cumulative-broadcast-count: (+ (get cumulative-broadcast-count track-record) u1) }))
)

(define-private (update-station-reports-count-internal (validated-station-key { station-id: uint }) (station-record { station-name: (string-ascii 100), station-operator-principal: principal, broadcasting-license-identifier: (string-ascii 50), registration-block-height: uint, cumulative-reports-submitted: uint, is-currently-active: bool }))
  (map-set broadcasting-station-registry validated-station-key (merge station-record { cumulative-reports-submitted: (+ (get cumulative-reports-submitted station-record) u1) }))
)

(define-private (update-broadcast-payment-status-internal (validated-broadcast-key { broadcast-id: uint }) (broadcast-record { referenced-track-id: uint, originating-station-id: uint, broadcast-block-height: uint, playback-duration-seconds: uint, reporting-principal: principal, verification-status: bool, payment-completion-status: bool }))
  (map-set broadcast-event-ledger validated-broadcast-key (merge broadcast-record { payment-completion-status: true }))
)

(define-private (update-track-earnings-internal (validated-track-key { track-id: uint }) (track-record { track-title: (string-ascii 100), rights-holder: principal, international-standard-recording-code: (string-ascii 20), registration-block-height: uint, cumulative-broadcast-count: uint, cumulative-royalty-earnings: uint, is-currently-active: bool }) (payment-amount uint))
  (map-set musical-track-registry validated-track-key (merge track-record { cumulative-royalty-earnings: (+ (get cumulative-royalty-earnings track-record) payment-amount) }))
)

;; Public Functions - Track Registration & Management
(define-public (register-musical-track 
    (track-title (string-ascii 100)) 
    (isrc-code (string-ascii 20)))
  (let (
    (new-track-id (generate-new-track-id))
  )
    (asserts! (validate-string-not-empty track-title) ERR-INVALID-PARAMETER-VALUE)
    (asserts! (> (len isrc-code) u0) ERR-INVALID-PARAMETER-VALUE)
    
    (map-set musical-track-registry
      { track-id: new-track-id }
      {
        track-title: track-title,
        rights-holder: tx-sender,
        international-standard-recording-code: isrc-code,
        registration-block-height: stacks-block-height,
        cumulative-broadcast-count: u0,
        cumulative-royalty-earnings: u0,
        is-currently-active: true
      }
    )
    
    (ok new-track-id)
  )
)

(define-public (toggle-track-active-status (input-track-id uint) (new-activation-status bool))
  (let (
    (track-lookup-result (map-get? musical-track-registry { track-id: input-track-id }))
    (track-data (unwrap! track-lookup-result ERR-MUSICAL-TRACK-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get rights-holder track-data)) ERR-UNAUTHORIZED-ACCESS)
    (ok (update-track-status-internal { track-id: input-track-id } track-data new-activation-status))
  )
)

(define-public (update-track-metadata 
    (input-track-id uint) 
    (new-track-title (string-ascii 100)))
  (let (
    (track-lookup-result (map-get? musical-track-registry { track-id: input-track-id }))
    (track-data (unwrap! track-lookup-result ERR-MUSICAL-TRACK-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get rights-holder track-data)) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-string-not-empty new-track-title) ERR-INVALID-PARAMETER-VALUE)
    (ok (update-track-title-internal { track-id: input-track-id } track-data new-track-title))
  )
)

;; Public Functions - Station Registration & Management
(define-public (register-broadcasting-station 
    (station-name (string-ascii 100)) 
    (license-identifier (string-ascii 50)))
  (let (
    (new-station-id (generate-new-station-id))
    (operator-current-stations-list (default-to 
      (list) 
      (get managed-station-identifiers 
        (map-get? operator-station-mapping { operator-address: tx-sender }))))
  )
    (asserts! (validate-string-not-empty station-name) ERR-INVALID-PARAMETER-VALUE)
    (asserts! (> (len license-identifier) u0) ERR-INVALID-PARAMETER-VALUE)
    (asserts! (< (len operator-current-stations-list) MAXIMUM-STATIONS-PER-OPERATOR) ERR-INVALID-PARAMETER-VALUE)
    
    (map-set broadcasting-station-registry
      { station-id: new-station-id }
      {
        station-name: station-name,
        station-operator-principal: tx-sender,
        broadcasting-license-identifier: license-identifier,
        registration-block-height: stacks-block-height,
        cumulative-reports-submitted: u0,
        is-currently-active: true
      }
    )
    
    (map-set operator-station-mapping
      { operator-address: tx-sender }
      { 
        managed-station-identifiers: (unwrap-panic 
          (as-max-len? (append operator-current-stations-list new-station-id) u10)) 
      }
    )
    
    (ok new-station-id)
  )
)

(define-public (toggle-station-active-status (input-station-id uint) (new-activation-status bool))
  (let (
    (station-lookup-result (map-get? broadcasting-station-registry { station-id: input-station-id }))
    (station-data (unwrap! station-lookup-result ERR-BROADCAST-STATION-NOT-FOUND))
  )
    (asserts! (is-eq tx-sender (get station-operator-principal station-data)) ERR-UNAUTHORIZED-ACCESS)
    (ok (update-station-status-internal { station-id: input-station-id } station-data new-activation-status))
  )
)

;; Public Functions - Airplay Reporting
(define-public (submit-broadcast-event 
    (input-track-id uint) 
    (input-station-id uint) 
    (playback-duration-seconds uint))
  (let (
    (track-lookup-result (map-get? musical-track-registry { track-id: input-track-id }))
    (track-data (unwrap! track-lookup-result ERR-MUSICAL-TRACK-NOT-FOUND))
    (station-lookup-result (map-get? broadcasting-station-registry { station-id: input-station-id }))
    (station-data (unwrap! station-lookup-result ERR-BROADCAST-STATION-NOT-FOUND))
    (track-key { track-id: input-track-id })
    (station-key { station-id: input-station-id })
  )
    ;; Validate all conditions before generating broadcast ID
    (asserts! (get is-currently-active track-data) ERR-INACTIVE-ENTITY-STATUS)
    (asserts! (get is-currently-active station-data) ERR-INACTIVE-ENTITY-STATUS)
    (asserts! (is-station-operator input-station-id tx-sender) ERR-UNAUTHORIZED-ACCESS)
    (asserts! (validate-playback-duration playback-duration-seconds) ERR-INVALID-PARAMETER-VALUE)
    
    ;; After validation, generate broadcast ID and store event using helper
    (let (
      (new-broadcast-id (generate-new-broadcast-id))
    )
      ;; Use helper function that accepts validated track and station data
      (create-broadcast-record-internal 
        new-broadcast-id
        track-data
        station-data
        track-key
        station-key
        playback-duration-seconds
        tx-sender)
      
      (var-set lifetime-broadcast-count (+ (var-get lifetime-broadcast-count) u1))
      
      (ok new-broadcast-id)
    )
  )
)

;; Public Functions - Royalty Payment Processing
(define-public (process-royalty-payment (input-broadcast-id uint))
  (let (
    (broadcast-lookup-result (map-get? broadcast-event-ledger { broadcast-id: input-broadcast-id }))
    (broadcast-data (unwrap! broadcast-lookup-result ERR-AIRPLAY-RECORD-NOT-FOUND))
    (referenced-track-id (get referenced-track-id broadcast-data))
    (track-data (unwrap! (map-get? musical-track-registry { track-id: referenced-track-id }) ERR-MUSICAL-TRACK-NOT-FOUND))
    (gross-royalty-amount (compute-royalty-amount (get playback-duration-seconds broadcast-data)))
    (platform-commission-amount (compute-platform-commission gross-royalty-amount))
    (net-artist-payment-amount (compute-net-artist-payment gross-royalty-amount))
    (artist-principal-address (get rights-holder track-data))
    (current-artist-financials (default-to 
      { lifetime-earnings-total: u0, total-amount-withdrawn: u0, pending-royalty-balance: u0 }
      (map-get? artist-financial-records { rights-holder-address: artist-principal-address })))
  )
    (asserts! (not (get payment-completion-status broadcast-data)) ERR-ROYALTY-ALREADY-PROCESSED)
    (asserts! (get verification-status broadcast-data) ERR-UNVERIFIED-BROADCAST-DATA)
    
    (try! (stx-transfer? net-artist-payment-amount tx-sender artist-principal-address))
    
    (update-broadcast-payment-status-internal { broadcast-id: input-broadcast-id } broadcast-data)
    (update-track-earnings-internal { track-id: referenced-track-id } track-data net-artist-payment-amount)
    
    (map-set artist-financial-records
      { rights-holder-address: artist-principal-address }
      {
        lifetime-earnings-total: (+ (get lifetime-earnings-total current-artist-financials) net-artist-payment-amount),
        total-amount-withdrawn: (get total-amount-withdrawn current-artist-financials),
        pending-royalty-balance: (+ (get pending-royalty-balance current-artist-financials) net-artist-payment-amount)
      }
    )
    
    (var-set accumulated-platform-revenue (+ (var-get accumulated-platform-revenue) platform-commission-amount))
    
    (ok { 
      net-payment: net-artist-payment-amount, 
      platform-fee: platform-commission-amount,
      artist: artist-principal-address
    })
  )
)

;; Public Functions - Artist Withdrawal
(define-public (withdraw-artist-earnings (withdrawal-amount uint))
  (let (
    (artist-financials (unwrap! (map-get? artist-financial-records 
                                  { rights-holder-address: tx-sender })
                                  ERR-UNAUTHORIZED-ACCESS))
  )
    (asserts! (<= withdrawal-amount (get pending-royalty-balance artist-financials))
              ERR-INSUFFICIENT-FUND-BALANCE)
    
    (map-set artist-financial-records
      { rights-holder-address: tx-sender }
      (merge artist-financials {
        total-amount-withdrawn: (+ (get total-amount-withdrawn artist-financials) withdrawal-amount),
        pending-royalty-balance: (- (get pending-royalty-balance artist-financials) withdrawal-amount)
      })
    )
    
    (ok withdrawal-amount)
  )
)

;; Administrative Functions
(define-public (update-royalty-rate-configuration (new-royalty-rate-microstx uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY-OPERATION)
    (asserts! (> new-royalty-rate-microstx u0) ERR-INVALID-PARAMETER-VALUE)
    (var-set current-royalty-rate-microstx new-royalty-rate-microstx)
    (ok true)
  )
)

(define-public (update-platform-fee-configuration (new-platform-fee-percentage uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY-OPERATION)
    (asserts! (<= new-platform-fee-percentage PERCENTAGE-DIVISOR) ERR-INVALID-PARAMETER-VALUE)
    (var-set current-platform-fee-percentage new-platform-fee-percentage)
    (ok true)
  )
)

(define-public (withdraw-accumulated-platform-fees (withdrawal-amount uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-ADMINISTRATOR) ERR-OWNER-ONLY-OPERATION)
    (asserts! (<= withdrawal-amount (var-get accumulated-platform-revenue)) ERR-INSUFFICIENT-FUND-BALANCE)
    (var-set accumulated-platform-revenue (- (var-get accumulated-platform-revenue) withdrawal-amount))
    (ok withdrawal-amount)
  )
)

;; Read-Only Query Functions - Entity Retrieval
(define-read-only (get-track-information (track-id uint))
  (map-get? musical-track-registry { track-id: track-id })
)

(define-read-only (get-station-information (station-id uint))
  (map-get? broadcasting-station-registry { station-id: station-id })
)

(define-read-only (get-broadcast-details (broadcast-id uint))
  (map-get? broadcast-event-ledger { broadcast-id: broadcast-id })
)

(define-read-only (get-artist-financial-summary (artist-principal-address principal))
  (map-get? artist-financial-records { rights-holder-address: artist-principal-address })
)

(define-read-only (get-operator-stations (operator-principal-address principal))
  (map-get? operator-station-mapping { operator-address: operator-principal-address })
)

;; Read-Only Query Functions - Statistics & Metrics
(define-read-only (get-total-registered-tracks)
  (- (var-get next-track-identifier) u1)
)

(define-read-only (get-total-registered-stations)
  (- (var-get next-station-identifier) u1)
)

(define-read-only (get-lifetime-broadcast-total)
  (var-get lifetime-broadcast-count)
)

(define-read-only (get-current-royalty-rate)
  (var-get current-royalty-rate-microstx)
)

(define-read-only (get-current-platform-fee-percentage)
  (var-get current-platform-fee-percentage)
)

(define-read-only (get-platform-revenue-balance)
  (var-get accumulated-platform-revenue)
)

(define-read-only (calculate-estimated-royalty (duration-in-seconds uint))
  (ok {
    gross-amount: (compute-royalty-amount duration-in-seconds),
    platform-fee: (compute-platform-commission (compute-royalty-amount duration-in-seconds)),
    net-to-artist: (compute-net-artist-payment (compute-royalty-amount duration-in-seconds))
  })
)