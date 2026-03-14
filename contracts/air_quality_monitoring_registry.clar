;; title: air_quality_monitoring_registry
;; version: 1.0.0
;; summary: Smart contract for Air Quality Monitoring Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-READING u400)
(define-constant ERR-ALREADY-EXISTS u409)

(define-data-var next-station-id uint u0)
(define-data-var registry-owner principal tx-sender)

(define-map stations
  { station-id: uint }
  { name: (string-ascii 100), location: (string-ascii 150), owner: principal, created-at: uint, active: bool }
)

(define-map air-readings
  { station-id: uint, reading-id: uint }
  { pm25: uint, pm10: uint, co2: uint, temperature: uint, timestamp: uint }
)

(define-map station-reading-count
  { station-id: uint }
  { count: uint }
)

(define-public (register-station (name (string-ascii 100)) (location (string-ascii 150)))
  (let ((station-id (var-get next-station-id)))
    (map-set stations
      { station-id: station-id }
      { name: name, location: location, owner: tx-sender, created-at: burn-block-height, active: true }
    )
    (map-set station-reading-count { station-id: station-id } { count: u0 })
    (var-set next-station-id (+ station-id u1))
    (ok station-id)
  )
)

(define-public (submit-air-reading (station-id uint) (pm25 uint) (pm10 uint) (co2 uint) (temperature uint))
  (let ((station (map-get? stations { station-id: station-id })))
    (if (is-none station)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic station)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (let ((current-count (unwrap-panic (map-get? station-reading-count { station-id: station-id }))))
          (map-set air-readings
            { station-id: station-id, reading-id: (get count current-count) }
            { pm25: pm25, pm10: pm10, co2: co2, temperature: temperature, timestamp: burn-block-height }
          )
          (map-set station-reading-count
            { station-id: station-id }
            { count: (+ (get count current-count) u1) }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (deactivate-station (station-id uint))
  (let ((station (map-get? stations { station-id: station-id })))
    (if (is-none station)
      (err ERR-NOT-FOUND)
      (if (not (is-eq (get owner (unwrap-panic station)) tx-sender))
        (err ERR-UNAUTHORIZED)
        (begin
          (map-set stations
            { station-id: station-id }
            (merge (unwrap-panic station) { active: false })
          )
          (ok true)
        )
      )
    )
  )
)

(define-read-only (get-station (station-id uint))
  (map-get? stations { station-id: station-id })
)

(define-read-only (get-latest-reading (station-id uint))
  (let ((count-data (map-get? station-reading-count { station-id: station-id })))
    (if (is-none count-data)
      none
      (let ((count (get count (unwrap-panic count-data))))
        (if (is-eq count u0)
          none
          (map-get? air-readings { station-id: station-id, reading-id: (- count u1) })
        )
      )
    )
  )
)

(define-read-only (get-station-reading-count (station-id uint))
  (map-get? station-reading-count { station-id: station-id })
)
