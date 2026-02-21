;; title: pilot_training_flight_hours_registry
;; version: 1.0.0
;; summary: Smart contract for Pilot Training Flight Hours Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-HOURS u400)
(define-constant ERR-DUPLICATE-ENTRY u409)

(define-data-var contract-owner principal tx-sender)
(define-data-var next-flight-id uint u1)

(define-map pilots { pilot-address: principal } { name: (string-ascii 64), license-number: (string-ascii 32), total-hours: uint, status: (string-ascii 16) })

(define-map flight-logs { flight-id: uint } { pilot: principal, aircraft-type: (string-ascii 32), flight-hours: uint, flight-date: uint, instructor: principal })

(define-map certifications { pilot-address: principal, cert-type: (string-ascii 32) } { achieved-date: uint, valid-until: uint })

(define-read-only (get-pilot-info (pilot-address principal))
  (map-get? pilots { pilot-address: pilot-address })
)

(define-read-only (get-flight-log (flight-id uint))
  (map-get? flight-logs { flight-id: flight-id })
)

(define-read-only (get-pilot-total-hours (pilot-address principal))
  (let ((pilot-data (map-get? pilots { pilot-address: pilot-address })))
    (if (is-some pilot-data)
      (ok (get total-hours (unwrap-panic pilot-data)))
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (register-pilot (pilot-address principal) (name (string-ascii 64)) (license-number (string-ascii 32)))
  (let ((existing-pilot (map-get? pilots { pilot-address: pilot-address })))
    (if (is-some existing-pilot)
      (err ERR-DUPLICATE-ENTRY)
      (begin
        (map-set pilots { pilot-address: pilot-address } { name: name, license-number: license-number, total-hours: u0, status: "active" })
        (ok true)
      )
    )
  )
)

(define-public (log-flight (pilot-address principal) (aircraft-type (string-ascii 32)) (flight-hours uint) (instructor principal))
  (let (
    (pilot-data (map-get? pilots { pilot-address: pilot-address }))
    (flight-id (var-get next-flight-id))
  )
    (if (is-none pilot-data)
      (err ERR-NOT-FOUND)
      (if (> flight-hours u0)
        (begin
          (map-set flight-logs { flight-id: flight-id } { pilot: pilot-address, aircraft-type: aircraft-type, flight-hours: flight-hours, flight-date: burn-block-height, instructor: instructor })
          (map-set pilots { pilot-address: pilot-address } { name: (get name (unwrap-panic pilot-data)), license-number: (get license-number (unwrap-panic pilot-data)), total-hours: (+ (get total-hours (unwrap-panic pilot-data)) flight-hours), status: (get status (unwrap-panic pilot-data)) })
          (var-set next-flight-id (+ flight-id u1))
          (ok flight-id)
        )
        (err ERR-INVALID-HOURS)
      )
    )
  )
)

(define-public (award-certification (pilot-address principal) (cert-type (string-ascii 32)) (valid-days uint))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((pilot-data (map-get? pilots { pilot-address: pilot-address })))
      (if (is-none pilot-data)
        (err ERR-NOT-FOUND)
        (begin
          (map-set certifications { pilot-address: pilot-address, cert-type: cert-type } { achieved-date: burn-block-height, valid-until: (+ burn-block-height valid-days) })
          (ok true)
        )
      )
    )
  )
)

(define-public (update-pilot-status (pilot-address principal) (new-status (string-ascii 16)))
  (if (not (is-eq tx-sender (var-get contract-owner)))
    (err ERR-UNAUTHORIZED)
    (let ((pilot-data (map-get? pilots { pilot-address: pilot-address })))
      (if (is-none pilot-data)
        (err ERR-NOT-FOUND)
        (begin
          (map-set pilots { pilot-address: pilot-address } { name: (get name (unwrap-panic pilot-data)), license-number: (get license-number (unwrap-panic pilot-data)), total-hours: (get total-hours (unwrap-panic pilot-data)), status: new-status })
          (ok true)
        )
      )
    )
  )
)
