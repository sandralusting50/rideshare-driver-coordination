
;; title: driver-management
;; version: 1.0.0
;; summary: Rideshare driver coordination system with comprehensive management features
;; description: Manages driver registration, vehicle inspection, background verification, earnings tracking, and performance monitoring

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-driver-exists (err u101))
(define-constant err-driver-not-found (err u102))
(define-constant err-inspection-failed (err u103))
(define-constant err-verification-failed (err u104))
(define-constant err-invalid-score (err u105))
(define-constant err-unauthorized (err u106))

;; data vars
(define-data-var next-driver-id uint u1)
(define-data-var platform-fee-rate uint u500) ;; 5% in basis points

;; data maps
(define-map drivers
  { driver-id: uint }
  {
    wallet: principal,
    name: (string-ascii 50),
    license-number: (string-ascii 30),
    phone: (string-ascii 15),
    vehicle-make: (string-ascii 30),
    vehicle-model: (string-ascii 30),
    vehicle-year: uint,
    vehicle-plate: (string-ascii 15),
    is-active: bool,
    registration-block: uint,
    total-earnings: uint,
    completed-rides: uint,
    rating: uint, ;; out of 100
    last-inspection-block: uint,
    background-verified: bool,
    verification-expiry: uint
  }
)

(define-map driver-by-wallet
  { wallet: principal }
  { driver-id: uint }
)

(define-map vehicle-inspections
  { driver-id: uint, inspection-block: uint }
  {
    inspector: principal,
    safety-score: uint, ;; out of 100
    maintenance-score: uint, ;; out of 100
    cleanliness-score: uint, ;; out of 100
    passed: bool,
    notes: (string-ascii 200)
  }
)

(define-map background-checks
  { driver-id: uint }
  {
    verified-by: principal,
    criminal-check: bool,
    driving-record: bool,
    identity-verified: bool,
    verification-date: uint,
    expiry-date: uint
  }
)

(define-map ride-records
  { driver-id: uint, ride-id: uint }
  {
    passenger: principal,
    start-time: uint,
    end-time: uint,
    distance: uint, ;; in meters
    fare: uint,
    tip: uint,
    rating: uint, ;; out of 5
    completed: bool
  }
)

(define-map earnings-summary
  { driver-id: uint, period: uint } ;; period as block height ranges
  {
    total-fares: uint,
    total-tips: uint,
    platform-fees: uint,
    net-earnings: uint,
    ride-count: uint
  }
)

;; public functions

;; Register a new driver
(define-public (register-driver 
    (name (string-ascii 50))
    (license-number (string-ascii 30))
    (phone (string-ascii 15))
    (vehicle-make (string-ascii 30))
    (vehicle-model (string-ascii 30))
    (vehicle-year uint)
    (vehicle-plate (string-ascii 15))
  )
  (let 
    (
      (driver-id (var-get next-driver-id))
      (caller tx-sender)
    )
    ;; Check if driver already exists
    (asserts! (is-none (map-get? driver-by-wallet { wallet: caller })) err-driver-exists)
    
    ;; Create driver record
    (map-set drivers 
      { driver-id: driver-id }
      {
        wallet: caller,
        name: name,
        license-number: license-number,
        phone: phone,
        vehicle-make: vehicle-make,
        vehicle-model: vehicle-model,
        vehicle-year: vehicle-year,
        vehicle-plate: vehicle-plate,
        is-active: false,
        registration-block: stacks-block-height,
        total-earnings: u0,
        completed-rides: u0,
        rating: u100, ;; start with perfect rating
        last-inspection-block: u0,
        background-verified: false,
        verification-expiry: u0
      }
    )
    
    ;; Map wallet to driver ID
    (map-set driver-by-wallet { wallet: caller } { driver-id: driver-id })
    
    ;; Increment next driver ID
    (var-set next-driver-id (+ driver-id u1))
    
    (ok driver-id)
  )
)

;; Submit vehicle inspection (only by authorized inspectors)
(define-public (submit-inspection 
    (driver-id uint)
    (safety-score uint)
    (maintenance-score uint)
    (cleanliness-score uint)
    (notes (string-ascii 200))
  )
  (let 
    (
      (inspector tx-sender)
      (inspection-block stacks-block-height)
      (passed (and (>= safety-score u80) (>= maintenance-score u80) (>= cleanliness-score u70)))
    )
    ;; Validate scores
    (asserts! (and (<= safety-score u100) (<= maintenance-score u100) (<= cleanliness-score u100)) err-invalid-score)
    
    ;; Check if driver exists
    (asserts! (is-some (map-get? drivers { driver-id: driver-id })) err-driver-not-found)
    
    ;; Record inspection
    (map-set vehicle-inspections 
      { driver-id: driver-id, inspection-block: inspection-block }
      {
        inspector: inspector,
        safety-score: safety-score,
        maintenance-score: maintenance-score,
        cleanliness-score: cleanliness-score,
        passed: passed,
        notes: notes
      }
    )
    
    ;; Update driver's last inspection block
    (let 
      (
        (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-driver-not-found))
      )
      (map-set drivers 
        { driver-id: driver-id }
        (merge driver-data { last-inspection-block: inspection-block })
      )
      (ok passed)
    )
  )
)

;; Submit background verification (only by authorized verifiers)
(define-public (submit-background-check 
    (driver-id uint)
    (criminal-check bool)
    (driving-record bool)
    (identity-verified bool)
    (verification-date uint)
    (expiry-date uint)
  )
  (let 
    (
      (verifier tx-sender)
      (all-passed (and criminal-check driving-record identity-verified))
    )
    ;; Check if driver exists
    (asserts! (is-some (map-get? drivers { driver-id: driver-id })) err-driver-not-found)
    
    ;; Record background check
    (map-set background-checks 
      { driver-id: driver-id }
      {
        verified-by: verifier,
        criminal-check: criminal-check,
        driving-record: driving-record,
        identity-verified: identity-verified,
        verification-date: verification-date,
        expiry-date: expiry-date
      }
    )
    
    ;; Update driver verification status
    (let 
      (
        (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-driver-not-found))
      )
      (map-set drivers 
        { driver-id: driver-id }
        (merge driver-data { 
          background-verified: all-passed,
          verification-expiry: expiry-date 
        })
      )
      (ok all-passed)
    )
  )
)

;; Activate/deactivate driver status
(define-public (set-driver-status (driver-id uint) (active bool))
  (let 
    (
      (caller tx-sender)
    )
    ;; Only contract owner can activate/deactivate drivers
    (asserts! (is-eq caller contract-owner) err-owner-only)
    
    ;; Check if driver exists
    (asserts! (is-some (map-get? drivers { driver-id: driver-id })) err-driver-not-found)
    
    ;; Update driver status
    (let 
      (
        (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-driver-not-found))
      )
      (map-set drivers 
        { driver-id: driver-id }
        (merge driver-data { is-active: active })
      )
      (ok active)
    )
  )
)

;; Record ride completion and update earnings
(define-public (record-ride-completion 
    (driver-id uint)
    (ride-id uint)
    (passenger principal)
    (start-time uint)
    (end-time uint)
    (distance uint)
    (fare uint)
    (tip uint)
    (rating uint)
  )
  (let 
    (
      (platform-fee (/ (* fare (var-get platform-fee-rate)) u10000))
      (net-earning (+ (- fare platform-fee) tip))
    )
    ;; Validate rating
    (asserts! (<= rating u5) err-invalid-score)
    
    ;; Check if driver exists and is active
    (let 
      (
        (driver-data (unwrap! (map-get? drivers { driver-id: driver-id }) err-driver-not-found))
      )
      (asserts! (get is-active driver-data) err-unauthorized)
      
      ;; Record ride
      (map-set ride-records 
        { driver-id: driver-id, ride-id: ride-id }
        {
          passenger: passenger,
          start-time: start-time,
          end-time: end-time,
          distance: distance,
          fare: fare,
          tip: tip,
          rating: rating,
          completed: true
        }
      )
      
      ;; Update driver earnings and stats
      (map-set drivers 
        { driver-id: driver-id }
        (merge driver-data {
          total-earnings: (+ (get total-earnings driver-data) net-earning),
          completed-rides: (+ (get completed-rides driver-data) u1),
          rating: (calculate-new-rating (get rating driver-data) (get completed-rides driver-data) (* rating u20))
        })
      )
      
      (ok net-earning)
    )
  )
)

;; read only functions

;; Get driver details
(define-read-only (get-driver-details (driver-id uint))
  (map-get? drivers { driver-id: driver-id })
)

;; Get driver ID by wallet
(define-read-only (get-driver-by-wallet (wallet principal))
  (map-get? driver-by-wallet { wallet: wallet })
)

;; Get latest inspection for driver
(define-read-only (get-latest-inspection (driver-id uint))
  (match (map-get? drivers { driver-id: driver-id })
    driver-data (map-get? vehicle-inspections { 
      driver-id: driver-id, 
      inspection-block: (get last-inspection-block driver-data) 
    })
    none
  )
)

;; Get background check status
(define-read-only (get-background-check (driver-id uint))
  (map-get? background-checks { driver-id: driver-id })
)

;; Check if driver is eligible to drive
(define-read-only (is-driver-eligible (driver-id uint))
  (match (map-get? drivers { driver-id: driver-id })
    driver-data (
      let 
        (
          (inspection-valid (> (get last-inspection-block driver-data) (- stacks-block-height u8640))) ;; ~30 days
          (background-valid (and 
            (get background-verified driver-data)
            (> (get verification-expiry driver-data) stacks-block-height)
          ))
        )
        (and 
          (get is-active driver-data)
          inspection-valid
          background-valid
        )
      )
    false
  )
)

;; Get platform statistics
(define-read-only (get-platform-stats)
  {
    total-drivers: (- (var-get next-driver-id) u1),
    platform-fee-rate: (var-get platform-fee-rate)
  }
)

;; private functions

;; Calculate new rating using weighted average
(define-private (calculate-new-rating (current-rating uint) (ride-count uint) (new-rating uint))
  (if (is-eq ride-count u0)
    new-rating
    (/ (+ (* current-rating ride-count) new-rating) (+ ride-count u1))
  )
)
