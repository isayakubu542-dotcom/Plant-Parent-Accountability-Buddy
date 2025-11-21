;; overwater-early-warning
;; A minimal contract that focuses on watering frequency. It does not
;; attempt to manage soil moisture or light exposure directly; instead
;; it logs watering events and derives a coarse "risk" level for each
;; plant based on how often it is watered.
;;
;; The contract is self-contained and uses no traits or cross-contract
;; calls.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Errors and configuration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-PLANT-NOT-FOUND (err u300))
(define-constant ERR-NOT-OWNER (err u301))

;; water more than this many times in a short window and we start
;; flagging the plant as at-risk.
(define-data-var short-window uint u30)
(define-data-var moderate-limit uint u3)
(define-data-var high-limit uint u6)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Storage
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-data-var next-plant-id uint u0)

;; simple logical time counter used instead of on-chain block height
(define-data-var logical-time uint u0)

(define-map plants
  { id: uint }
  {
    owner: principal,
    label: (string-utf8 48),
    created-at: uint
  }
)

;; Aggregate watering statistics per plant.
(define-map watering-stats
  { plant-id: uint }
  {
    total-events: uint,
    last-watered-at: uint
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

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
;; Public API: plant registration
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-plant (label (string-utf8 48)))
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
          label: label,
          created-at: now
        }
      )
      (ok new-id)
    )
  )
)

(define-read-only (get-plant (plant-id uint))
  (map-get? plants { id: plant-id }))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public API: watering events and risk level
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; records a watering event and returns the updated risk level
;;
;; risk scale:
;; - 0 => low risk
;; - 1 => moderate risk
;; - 2 => high risk

(define-public (record-watering (plant-id uint))
  (match (ensure-plant-owner plant-id)
    plant
      (let
        (
          (maybe-stats (map-get? watering-stats { plant-id: plant-id }))
          (window (var-get short-window))
          (now (advance-time))
        )
        (let
          (
            (stats
              (match maybe-stats
                existing existing
                { total-events: u0, last-watered-at: now }
              )
            )
            (new-total (+ (get total-events stats) u1))
            (blocks-since-last (- now (get last-watered-at stats)))
          )
          (begin
            (map-set watering-stats
              { plant-id: plant-id }
              {
                total-events: new-total,
                last-watered-at: now
              }
            )
            (ok (calculate-risk new-total blocks-since-last window))
          )
        )
      )
    error-code (err error-code)))

(define-read-only (get-watering-stats (plant-id uint))
  (map-get? watering-stats { plant-id: plant-id }))

;; core heuristic for risk calculation
(define-read-only (get-risk (plant-id uint))
  (let
    (
      (window (var-get short-window))
      (current-time (var-get logical-time))
    )
    (match (map-get? watering-stats { plant-id: plant-id })
      stats
        (let
          (
            (blocks-since-last (- current-time (get last-watered-at stats)))
          )
          (ok (calculate-risk (get total-events stats) blocks-since-last window))
        )
      ERR-PLANT-NOT-FOUND)))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private risk helper
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (calculate-risk (total uint) (blocks-since-last uint) (window uint))
  (let
    (
      (moderate (var-get moderate-limit))
      (high (var-get high-limit))
    )
    (if (> blocks-since-last window)
        u0
        (if (>= total high)
            u2
            (if (>= total moderate)
                u1
                u0)
        )
    )
  )
)
