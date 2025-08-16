;; aerolog-maintenance.clar
;; An immutable log for aircraft maintenance records with enhanced security.

;; --- Constants and Errors ---
(define-constant CONTRACT_ADMIN tx-sender)
(define-constant MAX_TECHNICIANS u50)
(define-constant MAX_AIRCRAFT_ID u999999)
(define-constant MIN_NOTES_LENGTH u10)
(define-constant MAX_NOTES_LENGTH u256)
(define-constant MAX_LOGS_PER_AIRCRAFT u10000)

;; Error constants
(define-constant ERR_NOT_AUTHORIZED (err u101))
(define-constant ERR_TECHNICIAN_NOT_FOUND (err u102))
(define-constant ERR_INVALID_AIRCRAFT_ID (err u103))
(define-constant ERR_INVALID_LOG_INDEX (err u104))
(define-constant ERR_INVALID_NOTES (err u105))
(define-constant ERR_MAX_TECHNICIANS_REACHED (err u106))
(define-constant ERR_ADMIN_CANNOT_BE_REVOKED (err u107))
(define-constant ERR_TECHNICIAN_ALREADY_EXISTS (err u108))
(define-constant ERR_TECHNICIAN_NOT_AUTHORIZED (err u109))
(define-constant ERR_MAX_LOGS_REACHED (err u110))
(define-constant ERR_CONTRACT_PAUSED (err u111))
(define-constant ERR_INVALID_TIMESTAMP (err u112))

;; --- Data Storage ---
(define-map authorized-technicians principal {
  authorized: bool,
  authorized-at: uint,
  authorized-by: principal,
  total-logs: uint
})

(define-map maintenance-log { aircraft-id: uint, log-index: uint } {
  timestamp: uint,
  block-height: uint,
  technician: principal,
  notes: (string-ascii 256),
  verified: bool
})

(define-map aircraft-log-counter uint uint)
(define-map aircraft-metadata uint {
  first-log-timestamp: uint,
  last-log-timestamp: uint,
  total-maintenance-events: uint
})

;; Contract state
(define-data-var total-technicians uint u0)
(define-data-var contract-paused bool false)
(define-data-var emergency-admin (optional principal) none)

;; --- Initialization ---
(map-set authorized-technicians CONTRACT_ADMIN {
  authorized: true,
  authorized-at: stacks-block-height,
  authorized-by: CONTRACT_ADMIN,
  total-logs: u0
})
(var-set total-technicians u1)

;; --- Helper Functions ---
(define-private (is-authorized (user principal))
  (match (map-get? authorized-technicians user)
    tech-data (get authorized tech-data)
    false
  )
)

(define-private (is-valid-aircraft-id (aircraft-id uint))
  (and (> aircraft-id u0) (<= aircraft-id MAX_AIRCRAFT_ID))
)

(define-private (is-valid-notes (notes (string-ascii 256)))
  (let ((notes-len (len notes)))
    (and (>= notes-len MIN_NOTES_LENGTH) (<= notes-len MAX_NOTES_LENGTH))
  )
)

(define-private (is-contract-active)
  (not (var-get contract-paused))
)

(define-private (increment-technician-logs (technician principal))
  (match (map-get? authorized-technicians technician)
    tech-data (map-set authorized-technicians technician 
                       (merge tech-data { total-logs: (+ (get total-logs tech-data) u1) }))
    false
  )
)

(define-private (update-aircraft-metadata (aircraft-id uint) (timestamp uint))
  (let ((current-metadata (default-to 
                          { first-log-timestamp: timestamp, 
                            last-log-timestamp: timestamp, 
                            total-maintenance-events: u0 } 
                          (map-get? aircraft-metadata aircraft-id))))
    (map-set aircraft-metadata aircraft-id {
      first-log-timestamp: (if (< timestamp (get first-log-timestamp current-metadata))
                             timestamp
                             (get first-log-timestamp current-metadata)),
      last-log-timestamp: (if (> timestamp (get last-log-timestamp current-metadata))
                            timestamp
                            (get last-log-timestamp current-metadata)),
      total-maintenance-events: (+ (get total-maintenance-events current-metadata) u1)
    })
  )
)

;; --- Security Functions ---
(define-private (check-admin)
  (if (is-eq tx-sender CONTRACT_ADMIN)
    (ok true)
    ERR_NOT_AUTHORIZED
  )
)

(define-private (check-emergency-admin)
  (if (or (is-eq tx-sender CONTRACT_ADMIN)
          (is-eq (some tx-sender) (var-get emergency-admin)))
    (ok true)
    ERR_NOT_AUTHORIZED
  )
)

(define-private (check-contract-active)
  (if (is-contract-active)
    (ok true)
    ERR_CONTRACT_PAUSED
  )
)

(define-private (check-authorized-technician)
  (if (is-authorized tx-sender)
    (ok true)
    ERR_TECHNICIAN_NOT_AUTHORIZED
  )
)

;; --- Emergency Functions ---
;; @desc Pauses the contract in case of emergency (admin only).
(define-public (pause-contract)
  (begin
    (try! (check-admin))
    (var-set contract-paused true)
    (ok true)
  )
)

;; @desc Unpauses the contract (admin only).
(define-public (unpause-contract)
  (begin
    (try! (check-admin))
    (var-set contract-paused false)
    (ok true)
  )
)

;; @desc Sets an emergency admin (admin only).
;; @param emergency-admin-addr: Principal to grant emergency access.
(define-public (set-emergency-admin (emergency-admin-addr principal))
  (begin
    (try! (check-admin))
    
    ;; Validate inputs - prevent setting invalid or zero principal as emergency admin
    (asserts! (not (is-eq emergency-admin-addr 'SP000000000000000000002Q6VF78)) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq emergency-admin-addr CONTRACT_ADMIN)) ERR_NOT_AUTHORIZED)
    
    (var-set emergency-admin (some emergency-admin-addr))
    (ok true)
  )
)

;; --- Admin Functions ---
;; @desc Authorizes a new technician to add log entries.
;; @param technician: The principal of the technician to authorize.
(define-public (authorize-technician (technician principal))
  (begin
    (try! (check-admin))
    (try! (check-contract-active))
    
    ;; Validate inputs
    (asserts! (not (is-eq technician CONTRACT_ADMIN)) ERR_NOT_AUTHORIZED)
    (asserts! (< (var-get total-technicians) MAX_TECHNICIANS) ERR_MAX_TECHNICIANS_REACHED)
    (asserts! (not (is-authorized technician)) ERR_TECHNICIAN_ALREADY_EXISTS)
    
    ;; Authorize technician
    (map-set authorized-technicians technician {
      authorized: true,
      authorized-at: stacks-block-height,
      authorized-by: tx-sender,
      total-logs: u0
    })
    (var-set total-technicians (+ (var-get total-technicians) u1))
    (ok true)
  )
)

;; @desc Revokes authorization for a technician.
;; @param technician: The principal of the technician to revoke.
(define-public (revoke-technician (technician principal))
  (begin
    (try! (check-emergency-admin))
    
    ;; Validate inputs - check technician parameter is not zero/invalid
    (asserts! (not (is-eq technician 'SP000000000000000000002Q6VF78)) ERR_NOT_AUTHORIZED)
    (asserts! (not (is-eq technician CONTRACT_ADMIN)) ERR_ADMIN_CANNOT_BE_REVOKED)
    (asserts! (is-authorized technician) ERR_TECHNICIAN_NOT_FOUND)
    
    ;; Additional safety check for total-technicians count
    (let ((current-count (var-get total-technicians)))
      (asserts! (> current-count u0) ERR_TECHNICIAN_NOT_FOUND)
      
      ;; Revoke authorization
      (map-delete authorized-technicians technician)
      (var-set total-technicians (- current-count u1))
      (ok true)
    )
  )
)

;; --- Public Functions ---
;; @desc Adds a new maintenance log entry for a specific aircraft.
;; @param aircraft-id: The unique ID of the aircraft (1-999999).
;; @param notes: Details of the maintenance performed (10-256 chars).
(define-public (add-log-entry (aircraft-id uint) (notes (string-ascii 256)))
  (begin
    (try! (check-contract-active))
    (try! (check-authorized-technician))
    
    ;; Validate inputs
    (asserts! (is-valid-aircraft-id aircraft-id) ERR_INVALID_AIRCRAFT_ID)
    (asserts! (is-valid-notes notes) ERR_INVALID_NOTES)
    
    (let ((next-log-index (default-to u0 (map-get? aircraft-log-counter aircraft-id)))
          (current-timestamp stacks-block-height))
      
      ;; Check limits
      (asserts! (< next-log-index MAX_LOGS_PER_AIRCRAFT) ERR_MAX_LOGS_REACHED)
      
      ;; Add the maintenance log entry
      (map-set maintenance-log 
        { aircraft-id: aircraft-id, log-index: next-log-index } 
        {
          timestamp: current-timestamp,
          block-height: stacks-block-height,
          technician: tx-sender,
          notes: notes,
          verified: false
        }
      )
      
      ;; Update counters and metadata
      (map-set aircraft-log-counter aircraft-id (+ next-log-index u1))
      (update-aircraft-metadata aircraft-id current-timestamp)
      (increment-technician-logs tx-sender)
      
      (ok next-log-index)
    )
  )
)

;; @desc Verifies a maintenance log entry (admin only).
;; @param aircraft-id: The unique ID of the aircraft.
;; @param log-index: The index of the log entry to verify.
(define-public (verify-log-entry (aircraft-id uint) (log-index uint))
  (begin
    (try! (check-emergency-admin))
    
    ;; Validate inputs
    (asserts! (is-valid-aircraft-id aircraft-id) ERR_INVALID_AIRCRAFT_ID)
    (let ((total-logs (default-to u0 (map-get? aircraft-log-counter aircraft-id))))
      (asserts! (< log-index total-logs) ERR_INVALID_LOG_INDEX)
      
      (match (map-get? maintenance-log { aircraft-id: aircraft-id, log-index: log-index })
        log-entry (begin
                    (map-set maintenance-log 
                      { aircraft-id: aircraft-id, log-index: log-index }
                      (merge log-entry { verified: true }))
                    (ok true))
        ERR_INVALID_LOG_INDEX
      )
    )
  )
)

;; --- Read-Only Functions ---
;; @desc Retrieves a specific maintenance log entry.
;; @param aircraft-id: The unique ID of the aircraft.
;; @param log-index: The index of the log entry.
(define-read-only (get-log-entry (aircraft-id uint) (log-index uint))
  (map-get? maintenance-log { aircraft-id: aircraft-id, log-index: log-index })
)

;; @desc Gets the total number of log entries for an aircraft.
;; @param aircraft-id: The unique ID of the aircraft.
(define-read-only (get-log-count (aircraft-id uint))
  (ok (default-to u0 (map-get? aircraft-log-counter aircraft-id)))
)

;; @desc Checks if a technician is authorized.
;; @param technician: The principal to check.
(define-read-only (is-technician-authorized (technician principal))
  (ok (is-authorized technician))
)

;; @desc Gets detailed information about a technician.
;; @param technician: The principal to query.
(define-read-only (get-technician-info (technician principal))
  (ok (map-get? authorized-technicians technician))
)

;; @desc Gets a specific log entry by index with validation.
;; @param aircraft-id: The unique ID of the aircraft.
;; @param log-index: The index of the log entry to retrieve.
(define-read-only (get-log-by-index (aircraft-id uint) (log-index uint))
  (let ((total-logs (default-to u0 (map-get? aircraft-log-counter aircraft-id))))
    (if (>= log-index total-logs)
      (ok none)
      (ok (map-get? maintenance-log { aircraft-id: aircraft-id, log-index: log-index }))
    )
  )
)

;; @desc Gets the latest log entry for an aircraft.
;; @param aircraft-id: The unique ID of the aircraft.
(define-read-only (get-latest-log (aircraft-id uint))
  (let ((total-logs (default-to u0 (map-get? aircraft-log-counter aircraft-id))))
    (if (is-eq total-logs u0)
      (ok none)
      (ok (map-get? maintenance-log { aircraft-id: aircraft-id, log-index: (- total-logs u1) }))
    )
  )
)

;; @desc Gets aircraft metadata including maintenance statistics.
;; @param aircraft-id: The unique ID of the aircraft.
(define-read-only (get-aircraft-metadata (aircraft-id uint))
  (ok (map-get? aircraft-metadata aircraft-id))
)

;; @desc Gets contract statistics.
(define-read-only (get-contract-stats)
  (ok {
    total-technicians: (var-get total-technicians),
    contract-paused: (var-get contract-paused),
    admin: CONTRACT_ADMIN,
    emergency-admin: (var-get emergency-admin)
  })
)

;; @desc Gets basic information about logs for a technician on an aircraft.
;; @param aircraft-id: The unique ID of the aircraft.  
;; @param technician: The technician principal.
(define-read-only (get-technician-aircraft-info (aircraft-id uint) (technician principal))
  (let ((total-logs (default-to u0 (map-get? aircraft-log-counter aircraft-id)))
        (tech-info (map-get? authorized-technicians technician)))
    (ok {
      total-aircraft-logs: total-logs,
      technician-authorized: (match tech-info tech-data (get authorized tech-data) false),
      technician-total-logs: (match tech-info tech-data (get total-logs tech-data) u0)
    })
  )
)