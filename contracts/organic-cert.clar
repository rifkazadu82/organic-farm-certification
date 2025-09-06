;; Organic Farm Certification Platform
;; A smart contract for managing organic farm certifications, inspections, and compliance tracking

;; Error codes
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_FARM_NOT_FOUND (err u101))
(define-constant ERR_INVALID_STATUS (err u102))
(define-constant ERR_INSPECTION_NOT_FOUND (err u103))
(define-constant ERR_ALREADY_CERTIFIED (err u104))
(define-constant ERR_RECORD_NOT_FOUND (err u105))

;; Contract owner
(define-constant CONTRACT_OWNER tx-sender)

;; Farm certification status
(define-constant STATUS_PENDING u0)
(define-constant STATUS_CERTIFIED u1)
(define-constant STATUS_SUSPENDED u2)
(define-constant STATUS_REVOKED u3)

;; Data structures
(define-map farms
  { farm-id: uint }
  {
    owner: principal,
    farm-name: (string-ascii 100),
    location: (string-ascii 200),
    certification-status: uint,
    certified-date: (optional uint),
    expiry-date: (optional uint),
    total-inspections: uint
  }
)

(define-map inspections
  { inspection-id: uint }
  {
    farm-id: uint,
    inspector: principal,
    scheduled-date: uint,
    completed-date: (optional uint),
    status: (string-ascii 20),
    compliance-score: (optional uint),
    notes: (string-ascii 500)
  }
)

(define-map compliance-records
  { record-id: uint }
  {
    farm-id: uint,
    record-type: (string-ascii 50),
    input-used: (string-ascii 100),
    quantity: uint,
    date-recorded: uint,
    verified: bool
  }
)

;; Counters
(define-data-var next-farm-id uint u1)
(define-data-var next-inspection-id uint u1)
(define-data-var next-record-id uint u1)

;; Register a new farm for certification
(define-public (register-farm (farm-name (string-ascii 100)) (location (string-ascii 200)))
  (let ((farm-id (var-get next-farm-id)))
    (map-set farms
      { farm-id: farm-id }
      {
        owner: tx-sender,
        farm-name: farm-name,
        location: location,
        certification-status: STATUS_PENDING,
        certified-date: none,
        expiry-date: none,
        total-inspections: u0
      }
    )
    (var-set next-farm-id (+ farm-id u1))
    (ok farm-id)
  )
)

;; Schedule an inspection
(define-public (schedule-inspection (farm-id uint) (inspector principal) (scheduled-date uint))
  (let ((inspection-id (var-get next-inspection-id)))
    (asserts! (is-some (map-get? farms { farm-id: farm-id })) ERR_FARM_NOT_FOUND)
    (asserts! (or (is-eq tx-sender CONTRACT_OWNER) (is-eq tx-sender inspector)) ERR_NOT_AUTHORIZED)
    
    (map-set inspections
      { inspection-id: inspection-id }
      {
        farm-id: farm-id,
        inspector: inspector,
        scheduled-date: scheduled-date,
        completed-date: none,
        status: "scheduled",
        compliance-score: none,
        notes: ""
      }
    )
    (var-set next-inspection-id (+ inspection-id u1))
    (ok inspection-id)
  )
)

;; Complete an inspection
(define-public (complete-inspection (inspection-id uint) (compliance-score uint) (notes (string-ascii 500)))
  (let ((inspection (unwrap! (map-get? inspections { inspection-id: inspection-id }) ERR_INSPECTION_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get inspector inspection)) ERR_NOT_AUTHORIZED)
    (asserts! (<= compliance-score u100) ERR_INVALID_STATUS)
    
    (map-set inspections
      { inspection-id: inspection-id }
      (merge inspection {
        completed-date: (some stacks-block-height),
        status: "completed",
        compliance-score: (some compliance-score),
        notes: notes
      })
    )
    
    ;; Update farm inspection count
    (let ((farm (unwrap! (map-get? farms { farm-id: (get farm-id inspection) }) ERR_FARM_NOT_FOUND)))
      (map-set farms
        { farm-id: (get farm-id inspection) }
        (merge farm { total-inspections: (+ (get total-inspections farm) u1) })
      )
    )
    (ok true)
  )
)

;; Grant certification
(define-public (grant-certification (farm-id uint) (validity-months uint))
  (let ((farm (unwrap! (map-get? farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq (get certification-status farm) STATUS_CERTIFIED)) ERR_ALREADY_CERTIFIED)
    
    (let ((expiry-block (+ stacks-block-height (* validity-months u4320)))) ;; Approximate blocks per month
      (map-set farms
        { farm-id: farm-id }
        (merge farm {
          certification-status: STATUS_CERTIFIED,
          certified-date: (some stacks-block-height),
          expiry-date: (some expiry-block)
        })
      )
    )
    (ok true)
  )
)

;; Record compliance input tracking
(define-public (record-input (farm-id uint) (record-type (string-ascii 50)) (input-used (string-ascii 100)) (quantity uint))
  (let ((record-id (var-get next-record-id)))
    (let ((farm (unwrap! (map-get? farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND)))
      (asserts! (is-eq tx-sender (get owner farm)) ERR_NOT_AUTHORIZED)
      
      (map-set compliance-records
        { record-id: record-id }
        {
          farm-id: farm-id,
          record-type: record-type,
          input-used: input-used,
          quantity: quantity,
          date-recorded: stacks-block-height,
          verified: false
        }
      )
      (var-set next-record-id (+ record-id u1))
      (ok record-id)
    )
  )
)

;; Verify a compliance record
(define-public (verify-record (record-id uint))
  (let ((record (unwrap! (map-get? compliance-records { record-id: record-id }) ERR_RECORD_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set compliance-records
      { record-id: record-id }
      (merge record { verified: true })
    )
    (ok true)
  )
)

;; Suspend certification
(define-public (suspend-certification (farm-id uint))
  (let ((farm (unwrap! (map-get? farms { farm-id: farm-id }) ERR_FARM_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    
    (map-set farms
      { farm-id: farm-id }
      (merge farm { certification-status: STATUS_SUSPENDED })
    )
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-farm (farm-id uint))
  (map-get? farms { farm-id: farm-id })
)

(define-read-only (get-inspection (inspection-id uint))
  (map-get? inspections { inspection-id: inspection-id })
)

(define-read-only (get-compliance-record (record-id uint))
  (map-get? compliance-records { record-id: record-id })
)

(define-read-only (is-farm-certified (farm-id uint))
  (match (map-get? farms { farm-id: farm-id })
    farm (and 
           (is-eq (get certification-status farm) STATUS_CERTIFIED)
           (match (get expiry-date farm)
             expiry (> expiry stacks-block-height)
             false
           )
         )
    false
  )
)

(define-read-only (get-farm-by-owner (owner principal))
  ;; This is a simplified version - in production, you'd want pagination
  (ok "Use off-chain indexing for owner-based queries")
)


;; title: organic-cert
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

