;; title: bus_terminal_operations_registry
;; version: 1.0.0
;; summary: Smart contract for Bus Terminal Operations Registry

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-INVALID-INPUT u400)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-OPERATION-CLOSED u410)

(define-data-var total-terminals uint u0)
(define-data-var total-operations uint u0)

(define-map terminals
  { terminal-id: uint }
  {
    name: (string-ascii 100),
    location: (string-ascii 150),
    capacity: uint,
    owner: principal,
    created-at: uint,
    is-active: bool
  }
)

(define-map operations
  { operation-id: uint }
  {
    terminal-id: uint,
    bus-route: (string-ascii 50),
    departure-time: uint,
    arrival-time: uint,
    driver: principal,
    status: (string-ascii 20),
    created-at: uint
  }
)

(define-map terminal-operators
  { terminal-id: uint, operator: principal }
  { approved: bool }
)

(define-read-only (get-terminal (terminal-id uint))
  (map-get? terminals { terminal-id: terminal-id })
)

(define-read-only (get-operation (operation-id uint))
  (map-get? operations { operation-id: operation-id })
)

(define-read-only (get-total-terminals)
  (var-get total-terminals)
)

(define-public (register-terminal (name (string-ascii 100)) (location (string-ascii 150)) (capacity uint))
  (let
    (
      (terminal-id (+ (var-get total-terminals) u1))
    )
    (if (> capacity u0)
      (begin
        (map-set terminals
          { terminal-id: terminal-id }
          {
            name: name,
            location: location,
            capacity: capacity,
            owner: tx-sender,
            created-at: burn-block-height,
            is-active: true
          }
        )
        (var-set total-terminals terminal-id)
        (ok terminal-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (create-operation (terminal-id uint) (bus-route (string-ascii 50)) (departure-time uint) (arrival-time uint))
  (let
    (
      (terminal (map-get? terminals { terminal-id: terminal-id }))
      (operation-id (+ (var-get total-operations) u1))
    )
    (match terminal
      terminal-data
      (if (is-eq (get owner terminal-data) tx-sender)
        (if (< departure-time arrival-time)
          (begin
            (map-set operations
              { operation-id: operation-id }
              {
                terminal-id: terminal-id,
                bus-route: bus-route,
                departure-time: departure-time,
                arrival-time: arrival-time,
                driver: tx-sender,
                status: "scheduled",
                created-at: burn-block-height
              }
            )
            (var-set total-operations operation-id)
            (ok operation-id)
          )
          (err ERR-INVALID-INPUT)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (approve-operator (terminal-id uint) (operator principal))
  (let
    (
      (terminal (map-get? terminals { terminal-id: terminal-id }))
    )
    (match terminal
      terminal-data
      (if (is-eq (get owner terminal-data) tx-sender)
        (begin
          (map-set terminal-operators
            { terminal-id: terminal-id, operator: operator }
            { approved: true }
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-operation-status (operation-id uint) (new-status (string-ascii 20)))
  (let
    (
      (operation (map-get? operations { operation-id: operation-id }))
    )
    (match operation
      op-data
      (if (is-eq (get driver op-data) tx-sender)
        (begin
          (map-set operations
            { operation-id: operation-id }
            (merge op-data { status: new-status })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (deactivate-terminal (terminal-id uint))
  (let
    (
      (terminal (map-get? terminals { terminal-id: terminal-id }))
    )
    (match terminal
      terminal-data
      (if (is-eq (get owner terminal-data) tx-sender)
        (begin
          (map-set terminals
            { terminal-id: terminal-id }
            (merge terminal-data { is-active: false })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
