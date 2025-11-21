;; soil-moisture-gaslighter
;; A Clarity contract that lets plant parents register plants, log soil
;; moisture reports, and enforce simple cooldown rules for watering.
;;
;; This contract is self-contained: it does not use traits or invoke
;; any other contracts. All data lives in this file only.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-PLANT-NOT-FOUND (err u100))
(define-constant ERR-NOT-OWNER (err u101))
(define-constant ERR-INVALID-MOISTURE (err u102))
(define-constant ERR-COOLDOWN-NOT-REACHED (err u103))

;; moisture levels as small integers for cheap storage
(define-constant MOISTURE-DRY u0)
(define-constant MOISTURE-OK u1)
(define-constant MOISTURE-SOGGY u2)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables and maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; monotonically increasing plant identifier
(define-data-var next-plant-id uint u0)

;; minimum number of logical ticks that must elapse between watering events
(define-data-var watering-cooldown uint u10)

;; simple logical time counter used instead of on-chain block height
(define-data-var logical-time uint u0)

;; core plant registry
(define-map plants
  { id: uint }
  {
    owner: principal,
    name: (string-utf8 48),
    species: (string-utf8 48),
    created-at: uint
  }
)

;; latest soil moisture report per plant
(define-map latest-moisture
  { plant-id: uint }
  {
    level: uint,
    reported-at: uint,
    reported-by: principal
  }
)

;; last watering information per plant
(define-map last-watering
  { plant-id: uint }
  {
    last-watered-at: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (is-valid-moisture (level uint))
  (or (is-eq level MOISTURE-DRY)
      (or (is-eq level MOISTURE-OK)
          (is-eq level MOISTURE-SOGGY))))

;; increments logical-time and returns the new value
(define-private (advance-time)
  (let
    (
      (current (var-get logical-time))
      (next (+ current u1))
    )
    (begin
      (var-set logical-time next)
      next)))

(define-private (plant-exists? (plant-id uint))
  (is-some (map-get? plants { id: plant-id })))

(define-private (ensure-plant-owner (plant-id uint))
  (match (map-get? plants { id: plant-id })
    plant
      (if (is-eq (get owner plant) tx-sender)
          (ok plant)
          ERR-NOT-OWNER)
    ERR-PLANT-NOT-FOUND))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions: plant registry
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-plant (name (string-utf8 48)) (species (string-utf8 48)))
  (let
    (
      (current-id (var-get next-plant-id))
      (new-id (+ current-id u1))
      (now (advance-time))
    )
    (begin
      (var-set next-plant-id new-id)
      (map-insert plants
        { id: new-id }
        {
          owner: tx-sender,
          name: name,
          species: species,
          created-at: now
        }
      )
      (ok new-id)
    )
  )
)

(define-public (update-plant-name (plant-id uint) (name (string-utf8 48)))
  (match (ensure-plant-owner plant-id)
    plant
      (begin
        (map-set plants
          { id: plant-id }
          {
            owner: (get owner plant),
            name: name,
            species: (get species plant),
            created-at: (get created-at plant)
          }
        )
        (ok true)
      )
    error-code (err error-code)))

(define-read-only (get-plant (plant-id uint))
  (map-get? plants { id: plant-id }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions: moisture reporting
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (report-moisture (plant-id uint) (level uint))
  (if (not (is-valid-moisture level))
      ERR-INVALID-MOISTURE
      (match (map-get? plants { id: plant-id })
        plant
          (let
            (
              (now (advance-time))
            )
            (begin
              (map-set latest-moisture
                { plant-id: plant-id }
                {
                  level: level,
                  reported-at: now,
                  reported-by: tx-sender
                }
              )
              (ok true)
            )
          )
        ERR-PLANT-NOT-FOUND)))

(define-read-only (get-latest-moisture (plant-id uint))
  (map-get? latest-moisture { plant-id: plant-id }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions: watering with basic gaslighting checks
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Attempts to water a plant.
;;
;; Returns an ok tuple with:
;; - watered: bool          ;; whether watering was recorded
;; - warning-code: (optional uint) ;; optional warning identifier
;;
;; Warning codes (when present):
;; - u1  => cooldown not yet reached
;; - u2  => last moisture report said "soggy" but watering attempted

(define-public (water-plant (plant-id uint))
  (match (ensure-plant-owner plant-id)
    plant
      (let
        (
          (now (advance-time))
          (cooldown (var-get watering-cooldown))
          (maybe-last (map-get? last-watering { plant-id: plant-id }))
          (maybe-moist (map-get? latest-moisture { plant-id: plant-id }))
        )
        (let
          (
            (too-soon
              (match maybe-last
                last
                  (< (- now (get last-watered-at last)) cooldown)
                false
              )
            )
            (soggy-warning
              (match maybe-moist
                latest
                  (is-eq (get level latest) MOISTURE-SOGGY)
                false
              )
            )
          )
          (if too-soon
              (ok { watered: false, warning-code: (some u1) })
              (begin
                (map-set last-watering
                  { plant-id: plant-id }
                  { last-watered-at: now }
                )
                (if soggy-warning
                    (ok { watered: true, warning-code: (some u2) })
                    (ok { watered: true, warning-code: none })
                )
              )
          )
        )
      )
    error-code (err error-code)))

(define-read-only (get-last-watering (plant-id uint))
  (map-get? last-watering { plant-id: plant-id }))
