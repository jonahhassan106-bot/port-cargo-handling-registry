;; title: port_cargo_handling_registry
;; version: 1.0.0
;; summary: Smart contract for Port Cargo Handling Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-STATUS u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-VESSEL u411)

(define-constant PORT-ADMIN tx-sender)

(define-data-var next-cargo-id uint u1)
(define-data-var total-cargo-handled uint u0)

(define-map cargo
  { cargo-id: uint }
  {
    vessel-id: (string-ascii 20),
    cargo-type: (string-ascii 30),
    weight-tons: uint,
    status: (string-ascii 15),
    handler-address: principal,
    created-at: uint,
    completed-at: uint
  }
)

(define-map vessels
  { vessel-id: (string-ascii 20) }
  {
    vessel-name: (string-ascii 50),
    port-arrival: uint,
    total-cargo-count: uint,
    registered-at: uint
  }
)

(define-map handler-stats
  { handler: principal }
  {
    cargos-handled: uint,
    total-weight: uint,
    last-activity: uint
  }
)

(define-public (register-vessel (vessel-id (string-ascii 20)) (vessel-name (string-ascii 50)))
  (let ((existing (map-get? vessels { vessel-id: vessel-id })))
    (if (is-some existing)
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set vessels
          { vessel-id: vessel-id }
          {
            vessel-name: vessel-name,
            port-arrival: burn-block-height,
            total-cargo-count: u0,
            registered-at: burn-block-height
          }
        )
        (ok vessel-id)
      )
    )
  )
)

(define-public (create-cargo-entry (vessel-id (string-ascii 20)) (cargo-type (string-ascii 30)) (weight-tons uint))
  (let ((vessel (map-get? vessels { vessel-id: vessel-id })) (cargo-id (var-get next-cargo-id)))
    (if (is-none vessel)
      (err ERR-INVALID-VESSEL)
      (begin
        (map-set cargo
          { cargo-id: cargo-id }
          {
            vessel-id: vessel-id,
            cargo-type: cargo-type,
            weight-tons: weight-tons,
            status: "registered",
            handler-address: tx-sender,
            created-at: burn-block-height,
            completed-at: u0
          }
        )
        (var-set next-cargo-id (+ cargo-id u1))
        (var-set total-cargo-handled (+ (var-get total-cargo-handled) u1))
        (ok cargo-id)
      )
    )
  )
)

(define-public (update-cargo-status (cargo-id uint) (new-status (string-ascii 15)))
  (let ((cargo-record (map-get? cargo { cargo-id: cargo-id })))
    (if (is-none cargo-record)
      (err ERR-NOT-FOUND)
      (let ((cargo-data (unwrap-panic cargo-record)))
        (if (not (is-eq (get handler-address cargo-data) tx-sender))
          (err ERR-UNAUTHORIZED)
          (begin
            (map-set cargo
              { cargo-id: cargo-id }
              (merge cargo-data { status: new-status, completed-at: (if (is-eq new-status "completed") burn-block-height u0) })
            )
            (ok true)
          )
        )
      )
    )
  )
)

(define-public (record-handler-activity (weight-handled uint))
  (let ((handler-record (map-get? handler-stats { handler: tx-sender })))
    (if (is-some handler-record)
      (let ((current (unwrap-panic handler-record)))
        (map-set handler-stats
          { handler: tx-sender }
          {
            cargos-handled: (+ (get cargos-handled current) u1),
            total-weight: (+ (get total-weight current) weight-handled),
            last-activity: burn-block-height
          }
        )
      )
      (map-set handler-stats
        { handler: tx-sender }
        {
          cargos-handled: u1,
          total-weight: weight-handled,
          last-activity: burn-block-height
        }
      )
    )
    (ok true)
  )
)

(define-read-only (get-cargo-details (cargo-id uint))
  (map-get? cargo { cargo-id: cargo-id })
)

(define-read-only (get-vessel-info (vessel-id (string-ascii 20)))
  (map-get? vessels { vessel-id: vessel-id })
)

(define-read-only (get-handler-statistics (handler principal))
  (map-get? handler-stats { handler: handler })
)
