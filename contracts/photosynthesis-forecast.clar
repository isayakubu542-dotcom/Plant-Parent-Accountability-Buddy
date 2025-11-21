;; photosynthesis-forecast
;; A Clarity contract that tracks simple sunlight exposure profiles and
;; rotation history for plants. It exposes a coarse "forecast" score
;; that tells the plant parent when a rotation is due.
;;
;; This contract is also fully self-contained and does not depend on
;; any traits or other contracts.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and configuration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-PLANT-NOT-FOUND (err u200))
(define-constant ERR-NOT-OWNER (err u201))
(define-constant ERR-INVALID-LIGHT-LEVEL (err u202))

;; allowed light profiles
(define-constant LIGHT-LOW u0)
(define-constant LIGHT-MEDIUM u1)
(define-constant LIGHT-HIGH u2)

;; how many blocks before we start nudging the user to rotate
(define-data-var gentle-threshold uint u20)
(define-data-var hard-threshold uint u50)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data storage
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var next-plant-id uint u0)

;; simple logical time counter used instead of on-chain block height
(define-data-var logical-time uint u0)

(define-map plants
  { id: uint }
  {
    owner: principal,
    nickname: (string-utf8 48),
    species: (string-utf8 48),
    created-at: uint
  }
)

(define-map light-profiles
  { plant-id: uint }
  {
    level: uint,
    last-rotated-at: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (valid-light-level (level uint))
  (or (is-eq level LIGHT-LOW)
      (or (is-eq level LIGHT-MEDIUM)
          (is-eq level LIGHT-HIGH))))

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

(define-private (ensure-plant-owner (plant-id uint))
  (match (map-get? plants { id: plant-id })
    plant
      (if (is-eq (get owner plant) tx-sender)
          (ok plant)
          ERR-NOT-OWNER)
    ERR-PLANT-NOT-FOUND))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions: plant registration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-plant (nickname (string-utf8 48)) (species (string-utf8 48)))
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
          nickname: nickname,
          species: species,
          created-at: now
        }
      )
      (map-insert light-profiles
        { plant-id: new-id }
        {
          level: LIGHT-MEDIUM,
          last-rotated-at: now
        }
      )
      (ok new-id)
    )
  )
)

(define-read-only (get-plant (plant-id uint))
  (map-get? plants { id: plant-id }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions: light profiles and rotation
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (set-light-level (plant-id uint) (level uint))
  (if (not (valid-light-level level))
      ERR-INVALID-LIGHT-LEVEL
      (match (ensure-plant-owner plant-id)
        plant-ok
          (begin
            (match (map-get? light-profiles { plant-id: plant-id })
              profile
                (map-set light-profiles
                  { plant-id: plant-id }
                  {
                    level: level,
                    last-rotated-at: (get last-rotated-at profile)
                  }
                )
              (map-insert light-profiles
                { plant-id: plant-id }
                {
                  level: level,
                  last-rotated-at: (var-get logical-time)
                }
              )
            )
            (ok true)
          )
        error-code (err error-code)
      )
  )
)

(define-public (mark-rotated (plant-id uint))
  (match (ensure-plant-owner plant-id)
    plant
      (let
        (
          (now (advance-time))
        )
        (begin
          (match (map-get? light-profiles { plant-id: plant-id })
            profile
              (map-set light-profiles
                { plant-id: plant-id }
                {
                  level: (get level profile),
                  last-rotated-at: now
                }
              )
            (map-insert light-profiles
              { plant-id: plant-id }
              {
                level: LIGHT-MEDIUM,
                last-rotated-at: now
              }
            )
          )
          (ok true)
        )
      )
    error-code (err error-code)))

(define-read-only (get-light-profile (plant-id uint))
  (map-get? light-profiles { plant-id: plant-id }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public function: forecast
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Returns a coarse forecast level:
;; - 0 => everything is fine
;; - 1 => consider rotating soon
;; - 2 => rotation overdue

(define-read-only (get-forecast (plant-id uint))
  (match (map-get? light-profiles { plant-id: plant-id })
    profile
      (let
        (
          (gentle (var-get gentle-threshold))
          (hard (var-get hard-threshold))
          (current-time (var-get logical-time))
          (blocks-since-rotation (- current-time (get last-rotated-at profile)))
        )
        (if (< blocks-since-rotation gentle)
            (ok u0)
            (if (< blocks-since-rotation hard)
                (ok u1)
                (ok u2)))
      )
    ERR-PLANT-NOT-FOUND))
