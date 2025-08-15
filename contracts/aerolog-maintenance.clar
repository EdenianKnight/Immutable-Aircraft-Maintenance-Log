;; aerolog-maintenance.clar
;; An immutable log for aircraft maintenance records.

;; --- Constants and Errors
(define-constant CONTRACT_ADMIN tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u101))
(define-constant ERR_TECHNICIAN_NOT_FOUND (err u102))

;; --- Data Storage
(define-map authorized-technicians principal bool)
(define-map maintenance-log { aircraft-id: uint, log-index: uint } {
  timestamp: uint,
  technician: principal,
  notes: (string-ascii 256)
})
(define-map aircraft-log-counter uint uint)

;; --- Initialization
(map-set authorized-technicians CONTRACT_ADMIN true)

;; --- Admin Functions
;; @desc Authorizes a new technician to add log entries.
;; @param technician: The principal of the technician to authorize.
(define-public (authorize-technician (technician principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_ADMIN) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-technicians technician true))
  )
)

;; --- Public Functions
;; @desc Adds a new maintenance log entry for a specific aircraft.
;; @param aircraft-id: The unique ID of the aircraft.
;; @param notes: Details of the maintenance performed.
(define-public (add-log-entry (aircraft-id uint) (notes (string-ascii 256)))
  (begin
    (asserts! (is-some (map-get? authorized-technicians tx-sender)) ERR_NOT_AUTHORIZED)
    (let ((next-log-index (default-to u0 (map-get? aircraft-log-counter aircraft-id))))
      (map-set maintenance-log { aircraft-id: aircraft-id, log-index: next-log-index } {
        timestamp: block-height,
        technician: tx-sender,
        notes: notes
      })
      (map-set aircraft-log-counter aircraft-id (+ next-log-index u1))
      (ok next-log-index)
    )
  )
)

;; --- Read-Only Functions
;; @desc Retrieves a specific maintenance log entry.
(define-read-only (get-log-entry (aircraft-id uint) (log-index uint))
  (map-get? maintenance-log { aircraft-id: aircraft-id, log-index: log-index })
)

;; @desc Gets the total number of log entries for an aircraft.
(define-read-only (get-log-count (aircraft-id uint))
  (ok (default-to u0 (map-get? aircraft-log-counter aircraft-id)))
)