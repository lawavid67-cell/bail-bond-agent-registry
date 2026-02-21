;; title: bail_bond_agent_registry
;; version: 1.0.0
;; summary: Smart contract for Bail Bond Agent Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-LICENSE u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-data-var agent-counter uint u0)

(define-map agents
  { agent-id: uint }
  {
    address: principal,
    name: (string-ascii 100),
    license-number: (string-ascii 50),
    bond-capacity: uint,
    active: bool,
    created-at: uint,
    updated-at: uint
  }
)

(define-map agent-by-address
  { address: principal }
  { agent-id: uint }
)

(define-map agent-bonds
  { agent-id: uint, bond-id: uint }
  {
    defendant-name: (string-ascii 100),
    bond-amount: uint,
    status: (string-ascii 20),
    posted-at: uint
  }
)

(define-map agent-bond-counter
  { agent-id: uint }
  { count: uint }
)

(define-read-only (get-agent (agent-id uint))
  (map-get? agents { agent-id: agent-id })
)

(define-read-only (get-agent-by-address (address principal))
  (let ((lookup (map-get? agent-by-address { address: address })))
    (match lookup
      agent-info (map-get? agents { agent-id: (get agent-id agent-info) })
      none
    )
  )
)

(define-read-only (get-agent-bonds (agent-id uint))
  (map-get? agent-bond-counter { agent-id: agent-id })
)

(define-public (register-agent (name (string-ascii 100)) (license-number (string-ascii 50)) (bond-capacity uint))
  (let ((new-id (+ (var-get agent-counter) u1)))
    (if (is-some (map-get? agent-by-address { address: tx-sender }))
      (err ERR-ALREADY-EXISTS)
      (begin
        (map-set agents
          { agent-id: new-id }
          {
            address: tx-sender,
            name: name,
            license-number: license-number,
            bond-capacity: bond-capacity,
            active: true,
            created-at: burn-block-height,
            updated-at: burn-block-height
          }
        )
        (map-set agent-by-address { address: tx-sender } { agent-id: new-id })
        (map-set agent-bond-counter { agent-id: new-id } { count: u0 })
        (var-set agent-counter new-id)
        (ok new-id)
      )
    )
  )
)

(define-public (post-bond (agent-id uint) (defendant-name (string-ascii 100)) (bond-amount uint))
  (let ((agent (map-get? agents { agent-id: agent-id }))
        (bond-counter (map-get? agent-bond-counter { agent-id: agent-id }))
        (current-count (match bond-counter counter-data (get count counter-data) u0))
        (new-bond-id (+ current-count u1)))
    (match agent
      agent-data
      (if (and (is-eq (get address agent-data) tx-sender) (get active agent-data))
        (if (<= bond-amount (get bond-capacity agent-data))
          (begin
            (map-set agent-bonds
              { agent-id: agent-id, bond-id: new-bond-id }
              {
                defendant-name: defendant-name,
                bond-amount: bond-amount,
                status: "active",
                posted-at: burn-block-height
              }
            )
            (map-set agent-bond-counter { agent-id: agent-id } { count: new-bond-id })
            (ok new-bond-id)
          )
          (err ERR-INVALID-LICENSE)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (update-agent-status (agent-id uint) (is-active bool))
  (let ((agent (map-get? agents { agent-id: agent-id })))
    (match agent
      agent-data
      (if (is-eq (get address agent-data) tx-sender)
        (begin
          (map-set agents
            { agent-id: agent-id }
            (merge agent-data { active: is-active, updated-at: burn-block-height })
          )
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (release-bond (agent-id uint) (bond-id uint))
  (let ((bond (map-get? agent-bonds { agent-id: agent-id, bond-id: bond-id })))
    (match bond
      bond-data
      (begin
        (map-set agent-bonds
          { agent-id: agent-id, bond-id: bond-id }
          (merge bond-data { status: "released" })
        )
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)
