;; title: bus_fleet_maintenance_scheduling
;; version: 1.0.0
;; summary: Smart contract for Bus Fleet Maintenance Scheduling

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-SCHEDULED u409)
(define-constant ERR-MAINTENANCE-IN-PROGRESS u422)

(define-map buses { bus-id: uint } { owner: principal, status: (string-ascii 20), mileage: uint })
(define-map maintenance-schedules { schedule-id: uint } { bus-id: uint, maintenance-type: (string-ascii 30), scheduled-block: uint, completed-block: (optional uint), assigned-to: principal })
(define-map maintenance-history { history-id: uint } { bus-id: uint, maintenance-type: (string-ascii 30), completed-at: uint, cost: uint })

(define-data-var next-schedule-id uint u1)
(define-data-var next-history-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-public (register-bus (bus-id uint) (initial-mileage uint))
  (if (is-eq (map-get? buses { bus-id: bus-id }) none)
    (begin
      (map-set buses { bus-id: bus-id } { owner: tx-sender, status: "active", mileage: initial-mileage })
      (ok true)
    )
    (err ERR-ALREADY-SCHEDULED)
  )
)

(define-public (schedule-maintenance (bus-id uint) (maintenance-type (string-ascii 30)) (scheduled-block uint))
  (let ((schedule-id (var-get next-schedule-id)))
    (match (map-get? buses { bus-id: bus-id })
      bus-data
      (begin
        (map-set maintenance-schedules { schedule-id: schedule-id } { bus-id: bus-id, maintenance-type: maintenance-type, scheduled-block: scheduled-block, completed-block: none, assigned-to: tx-sender })
        (var-set next-schedule-id (+ schedule-id u1))
        (ok schedule-id)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (complete-maintenance (schedule-id uint) (updated-mileage uint))
  (match (map-get? maintenance-schedules { schedule-id: schedule-id })
    schedule-data
    (if (is-eq (get assigned-to schedule-data) tx-sender)
      (let ((bus-id (get bus-id schedule-data)) (history-id (var-get next-history-id)))
        (map-set maintenance-schedules { schedule-id: schedule-id } (merge schedule-data { completed-block: (some burn-block-height) }))
        (map-set buses { bus-id: bus-id } (merge (unwrap! (map-get? buses { bus-id: bus-id }) (err ERR-NOT-FOUND)) { mileage: updated-mileage }))
        (map-set maintenance-history { history-id: history-id } { bus-id: bus-id, maintenance-type: (get maintenance-type schedule-data), completed-at: burn-block-height, cost: u0 })
        (var-set next-history-id (+ history-id u1))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-public (update-bus-status (bus-id uint) (new-status (string-ascii 20)))
  (match (map-get? buses { bus-id: bus-id })
    bus-data
    (if (is-eq (get owner bus-data) tx-sender)
      (begin
        (map-set buses { bus-id: bus-id } (merge bus-data { status: new-status }))
        (ok true)
      )
      (err ERR-UNAUTHORIZED)
    )
    (err ERR-NOT-FOUND)
  )
)

(define-read-only (get-bus-info (bus-id uint))
  (map-get? buses { bus-id: bus-id })
)

(define-read-only (get-schedule-info (schedule-id uint))
  (map-get? maintenance-schedules { schedule-id: schedule-id })
)

(define-read-only (get-maintenance-history (history-id uint))
  (map-get? maintenance-history { history-id: history-id })
)
