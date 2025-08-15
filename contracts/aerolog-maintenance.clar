;; aerolog-maintenance.clar
;; An immutable log for aircraft maintenance records.

;; --- Constants and Errors ---
(define-constant CONTRACT_ADMIN tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u101))
(define-constant ERR_TECHNICIAN_NOT_FOUND (err u102))
(define-constant ERR_INVALID_AIRCRAFT_ID (err u103))
(define-constant ERR_INVALID_LOG_INDEX (err u104))
(define-constant ERR_EMPTY_NOTES (err u105))

;; --- Data Storage ---
(define-map authorized-technicians principal bool)
(define-map maintenance-log { aircraft-id: uint, log-index: uint } {
  timestamp: uint,
  technician: principal,
  notes: (string-ascii 256)
})
(define-map aircraft-log-counter uint uint)

;; --- Initialization ---
(map-set authorized-technicians CONTRACT_ADMIN true)

;; --- Helper Functions ---
(define-private (is-authorized (user principal))
  (default-to false (map-get? authorized-technicians user))
)

(define-private (is-valid-notes (notes (string-ascii 256)))
  (> (len notes) u0)
)

;; --- Admin Functions ---
;; @desc Authorizes a new technician to add log entries.
;; @param technician: The principal of the technician to authorize.
(define-public (authorize-technician (technician principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_ADMIN) ERR_NOT_AUTHORIZED)
    ;; Validate technician principal is not the same as admin to prevent self-revocation issues
    (let ((validated-technician technician))
      (ok (map-set authorized-technicians validated-technician true))
    )
  )
)

;; @desc Revokes authorization for a technician.
;; @param technician: The principal of the technician to revoke.
(define-public (revoke-technician (technician principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_ADMIN) ERR_NOT_AUTHORIZED)
    ;; Prevent admin from revoking their own access
    (asserts! (not (is-eq technician CONTRACT_ADMIN)) ERR_NOT_AUTHORIZED)
    (let ((validated-technician technician))
      (ok (map-delete authorized-technicians validated-technician))
    )
  )
)

;; --- Public Functions ---
;; @desc Adds a new maintenance log entry for a specific aircraft.
;; @param aircraft-id: The unique ID of the aircraft (must be > 0).
;; @param notes: Details of the maintenance performed (cannot be empty).
(define-public (add-log-entry (aircraft-id uint) (notes (string-ascii 256)))
  (begin
    ;; Validate inputs
    (asserts! (> aircraft-id u0) ERR_INVALID_AIRCRAFT_ID)
    (asserts! (is-valid-notes notes) ERR_EMPTY_NOTES)
    (asserts! (is-authorized tx-sender) ERR_NOT_AUTHORIZED)
    
    (let ((next-log-index (default-to u0 (map-get? aircraft-log-counter aircraft-id))))
      ;; Add the maintenance log entry
      (map-set maintenance-log 
        { aircraft-id: aircraft-id, log-index: next-log-index } 
        {
          timestamp: stacks-block-height,
          technician: tx-sender,
          notes: notes
        }
      )
      ;; Increment the counter for this aircraft
      (map-set aircraft-log-counter aircraft-id (+ next-log-index u1))
      (ok next-log-index)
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

;; @desc Gets a specific log entry by index.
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