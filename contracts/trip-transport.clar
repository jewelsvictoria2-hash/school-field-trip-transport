;; School Field Trip Transportation Contract
;; Manages trip planning, vehicle assignment, driver certification, and safety monitoring for educational transportation

;; ========== CONSTANTS ==========
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_TRIP_NOT_FOUND (err u101))
(define-constant ERR_VEHICLE_NOT_FOUND (err u102))
(define-constant ERR_DRIVER_NOT_FOUND (err u103))
(define-constant ERR_DRIVER_NOT_CERTIFIED (err u104))
(define-constant ERR_VEHICLE_UNAVAILABLE (err u105))
(define-constant ERR_TRIP_ALREADY_STARTED (err u106))
(define-constant ERR_INVALID_CAPACITY (err u107))
(define-constant ERR_CERTIFICATION_EXPIRED (err u108))
(define-constant ERR_TRIP_NOT_ACTIVE (err u109))
(define-constant ERR_VEHICLE_IN_USE (err u110))

;; Trip statuses
(define-constant STATUS_PLANNED u1)
(define-constant STATUS_IN_PROGRESS u2)
(define-constant STATUS_COMPLETED u3)
(define-constant STATUS_CANCELLED u4)

;; ========== DATA MAPS ==========
;; Trip management
(define-map trips
  { trip-id: uint }
  {
    school: principal,
    destination: (string-ascii 100),
    departure-time: uint,
    return-time: uint,
    student-count: uint,
    assigned-vehicle: (optional uint),
    assigned-driver: (optional principal),
    status: uint,
    safety-checklist-complete: bool,
    emergency-contacts: (string-ascii 200)
  }
)

;; Vehicle registry
(define-map vehicles
  { vehicle-id: uint }
  {
    license-plate: (string-ascii 20),
    capacity: uint,
    vehicle-type: (string-ascii 50),
    last-inspection: uint,
    is-available: bool,
    maintenance-due: uint
  }
)

;; Driver certification tracking
(define-map drivers
  { driver-address: principal }
  {
    name: (string-ascii 50),
    license-number: (string-ascii 30),
    certification-expiry: uint,
    background-check-date: uint,
    is-certified: bool,
    total-trips: uint
  }
)

;; Safety monitoring for active trips
(define-map trip-monitoring
  { trip-id: uint }
  {
    current-location: (string-ascii 100),
    speed: uint,
    last-check-in: uint,
    students-on-board: uint,
    emergency-alert: bool
  }
)

;; School authorization
(define-map authorized-schools
  { school: principal }
  { authorized: bool }
)

;; ========== DATA VARIABLES ==========
(define-data-var next-trip-id uint u1)
(define-data-var next-vehicle-id uint u1)
(define-data-var contract-admin principal CONTRACT_OWNER)

;; ========== PRIVATE FUNCTIONS ==========
(define-private (is-authorized-school (school principal))
  (default-to false (get authorized (map-get? authorized-schools { school: school })))
)

(define-private (is-driver-certified (driver principal))
  (match (map-get? drivers { driver-address: driver })
    driver-info 
      (and 
        (get is-certified driver-info)
        (> (get certification-expiry driver-info) stacks-block-height)
      )
    false
  )
)

(define-private (is-vehicle-available (vehicle-id uint))
  (match (map-get? vehicles { vehicle-id: vehicle-id })
    vehicle-info (get is-available vehicle-info)
    false
  )
)

(define-private (calculate-required-vehicles (student-count uint) (vehicle-capacity uint))
  (if (is-eq vehicle-capacity u0)
    u0
    (+ (/ student-count vehicle-capacity) (if (> (mod student-count vehicle-capacity) u0) u1 u0))
  )
)

;; ========== AUTHORIZATION FUNCTIONS ==========
(define-public (authorize-school (school principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-schools { school: school } { authorized: true }))
  )
)

(define-public (revoke-school-authorization (school principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-schools { school: school } { authorized: false }))
  )
)

;; ========== VEHICLE MANAGEMENT ==========
(define-public (register-vehicle (license-plate (string-ascii 20)) (capacity uint) (vehicle-type (string-ascii 50)))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (asserts! (> capacity u0) ERR_INVALID_CAPACITY)
    (let ((vehicle-id (var-get next-vehicle-id)))
      (map-set vehicles 
        { vehicle-id: vehicle-id }
        {
          license-plate: license-plate,
          capacity: capacity,
          vehicle-type: vehicle-type,
          last-inspection: stacks-block-height,
          is-available: true,
          maintenance-due: (+ stacks-block-height u8760) ;; ~1 year from now
        }
      )
      (var-set next-vehicle-id (+ vehicle-id u1))
      (ok vehicle-id)
    )
  )
)

(define-public (update-vehicle-availability (vehicle-id uint) (available bool))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? vehicles { vehicle-id: vehicle-id })) ERR_VEHICLE_NOT_FOUND)
    (ok (map-set vehicles 
      { vehicle-id: vehicle-id }
      (merge 
        (unwrap-panic (map-get? vehicles { vehicle-id: vehicle-id }))
        { is-available: available }
      )
    ))
  )
)

;; ========== DRIVER MANAGEMENT ==========
(define-public (register-driver (driver principal) (name (string-ascii 50)) (license-number (string-ascii 30)) (certification-expiry uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (ok (map-set drivers
      { driver-address: driver }
      {
        name: name,
        license-number: license-number,
        certification-expiry: certification-expiry,
        background-check-date: stacks-block-height,
        is-certified: true,
        total-trips: u0
      }
    ))
  )
)

(define-public (update-driver-certification (driver principal) (certification-expiry uint))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? drivers { driver-address: driver })) ERR_DRIVER_NOT_FOUND)
    (ok (map-set drivers
      { driver-address: driver }
      (merge 
        (unwrap-panic (map-get? drivers { driver-address: driver }))
        { 
          certification-expiry: certification-expiry,
          is-certified: (> certification-expiry stacks-block-height)
        }
      )
    ))
  )
)

;; ========== TRIP PLANNING ==========
(define-public (plan-trip 
  (destination (string-ascii 100)) 
  (departure-time uint) 
  (return-time uint) 
  (student-count uint)
  (emergency-contacts (string-ascii 200))
)
  (begin
    (asserts! (is-authorized-school tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> student-count u0) ERR_INVALID_CAPACITY)
    (let ((trip-id (var-get next-trip-id)))
      (map-set trips
        { trip-id: trip-id }
        {
          school: tx-sender,
          destination: destination,
          departure-time: departure-time,
          return-time: return-time,
          student-count: student-count,
          assigned-vehicle: none,
          assigned-driver: none,
          status: STATUS_PLANNED,
          safety-checklist-complete: false,
          emergency-contacts: emergency-contacts
        }
      )
      (var-set next-trip-id (+ trip-id u1))
      (ok trip-id)
    )
  )
)

(define-public (assign-vehicle-and-driver (trip-id uint) (vehicle-id uint) (driver principal))
  (begin
    (asserts! (is-eq tx-sender (var-get contract-admin)) ERR_NOT_AUTHORIZED)
    (let 
      (
        (trip-info (unwrap! (map-get? trips { trip-id: trip-id }) ERR_TRIP_NOT_FOUND))
        (vehicle-info (unwrap! (map-get? vehicles { vehicle-id: vehicle-id }) ERR_VEHICLE_NOT_FOUND))
      )
      (asserts! (is-eq (get status trip-info) STATUS_PLANNED) ERR_TRIP_ALREADY_STARTED)
      (asserts! (is-vehicle-available vehicle-id) ERR_VEHICLE_UNAVAILABLE)
      (asserts! (is-driver-certified driver) ERR_DRIVER_NOT_CERTIFIED)
      (asserts! (>= (get capacity vehicle-info) (get student-count trip-info)) ERR_INVALID_CAPACITY)
      
      ;; Update trip with assignments
      (map-set trips
        { trip-id: trip-id }
        (merge trip-info {
          assigned-vehicle: (some vehicle-id),
          assigned-driver: (some driver)
        })
      )
      
      ;; Mark vehicle as unavailable
      (map-set vehicles
        { vehicle-id: vehicle-id }
        (merge vehicle-info { is-available: false })
      )
      
      (ok true)
    )
  )
)

;; ========== TRIP EXECUTION ==========
(define-public (start-trip (trip-id uint))
  (begin
    (let ((trip-info (unwrap! (map-get? trips { trip-id: trip-id }) ERR_TRIP_NOT_FOUND)))
      (asserts! (is-eq tx-sender (unwrap! (get assigned-driver trip-info) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status trip-info) STATUS_PLANNED) ERR_TRIP_ALREADY_STARTED)
      (asserts! (get safety-checklist-complete trip-info) (err u111)) ;; ERR_SAFETY_CHECK_INCOMPLETE
      
      ;; Update trip status
      (map-set trips
        { trip-id: trip-id }
        (merge trip-info { status: STATUS_IN_PROGRESS })
      )
      
      ;; Initialize monitoring
      (map-set trip-monitoring
        { trip-id: trip-id }
        {
          current-location: "Starting Location",
          speed: u0,
          last-check-in: stacks-block-height,
          students-on-board: (get student-count trip-info),
          emergency-alert: false
        }
      )
      
      (ok true)
    )
  )
)

(define-public (complete-trip (trip-id uint))
  (begin
    (let 
      (
        (trip-info (unwrap! (map-get? trips { trip-id: trip-id }) ERR_TRIP_NOT_FOUND))
        (vehicle-id (unwrap! (get assigned-vehicle trip-info) ERR_VEHICLE_NOT_FOUND))
        (driver (unwrap! (get assigned-driver trip-info) ERR_DRIVER_NOT_FOUND))
      )
      (asserts! (is-eq tx-sender driver) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status trip-info) STATUS_IN_PROGRESS) ERR_TRIP_NOT_ACTIVE)
      
      ;; Update trip status
      (map-set trips
        { trip-id: trip-id }
        (merge trip-info { status: STATUS_COMPLETED })
      )
      
      ;; Make vehicle available again
      (map-set vehicles
        { vehicle-id: vehicle-id }
        (merge 
          (unwrap-panic (map-get? vehicles { vehicle-id: vehicle-id }))
          { is-available: true }
        )
      )
      
      ;; Update driver trip count
      (map-set drivers
        { driver-address: driver }
        (merge 
          (unwrap-panic (map-get? drivers { driver-address: driver }))
          { total-trips: (+ (get total-trips (unwrap-panic (map-get? drivers { driver-address: driver }))) u1) }
        )
      )
      
      (ok true)
    )
  )
)

;; ========== SAFETY MONITORING ==========
(define-public (complete-safety-checklist (trip-id uint))
  (begin
    (let ((trip-info (unwrap! (map-get? trips { trip-id: trip-id }) ERR_TRIP_NOT_FOUND)))
      (asserts! (is-eq tx-sender (unwrap! (get assigned-driver trip-info) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status trip-info) STATUS_PLANNED) ERR_TRIP_ALREADY_STARTED)
      
      (map-set trips
        { trip-id: trip-id }
        (merge trip-info { safety-checklist-complete: true })
      )
      (ok true)
    )
  )
)

(define-public (update-trip-location (trip-id uint) (location (string-ascii 100)) (speed uint))
  (begin
    (let ((trip-info (unwrap! (map-get? trips { trip-id: trip-id }) ERR_TRIP_NOT_FOUND)))
      (asserts! (is-eq tx-sender (unwrap! (get assigned-driver trip-info) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status trip-info) STATUS_IN_PROGRESS) ERR_TRIP_NOT_ACTIVE)
      
      (match (map-get? trip-monitoring { trip-id: trip-id })
        monitoring-info
          (ok (map-set trip-monitoring
            { trip-id: trip-id }
            (merge monitoring-info {
              current-location: location,
              speed: speed,
              last-check-in: stacks-block-height
            })
          ))
        (err u112) ;; ERR_MONITORING_NOT_FOUND
      )
    )
  )
)

(define-public (trigger-emergency-alert (trip-id uint))
  (begin
    (let ((trip-info (unwrap! (map-get? trips { trip-id: trip-id }) ERR_TRIP_NOT_FOUND)))
      (asserts! (is-eq tx-sender (unwrap! (get assigned-driver trip-info) ERR_NOT_AUTHORIZED)) ERR_NOT_AUTHORIZED)
      (asserts! (is-eq (get status trip-info) STATUS_IN_PROGRESS) ERR_TRIP_NOT_ACTIVE)
      
      (match (map-get? trip-monitoring { trip-id: trip-id })
        monitoring-info
          (ok (map-set trip-monitoring
            { trip-id: trip-id }
            (merge monitoring-info { emergency-alert: true })
          ))
        (err u112) ;; ERR_MONITORING_NOT_FOUND
      )
    )
  )
)

;; ========== READ-ONLY FUNCTIONS ==========
(define-read-only (get-trip-info (trip-id uint))
  (map-get? trips { trip-id: trip-id })
)

(define-read-only (get-vehicle-info (vehicle-id uint))
  (map-get? vehicles { vehicle-id: vehicle-id })
)

(define-read-only (get-driver-info (driver principal))
  (map-get? drivers { driver-address: driver })
)

(define-read-only (get-trip-monitoring (trip-id uint))
  (map-get? trip-monitoring { trip-id: trip-id })
)

(define-read-only (is-school-authorized (school principal))
  (is-authorized-school school)
)

(define-read-only (get-next-trip-id)
  (var-get next-trip-id)
)

(define-read-only (get-next-vehicle-id)
  (var-get next-vehicle-id)
)

