;; Perpetual Ledger Management System 
;; Orchestrates decentralized data custody with hierarchical authorization protocols

(define-constant ERR_UNAUTHORIZED_CALLER (err u400))
(define-constant ERR_ENTITY_NOT_FOUND (err u401))
(define-constant ERR_DUPLICATE_ENTITY (err u402))
(define-constant ERR_INVALID_INPUT_SIZE (err u403))
(define-constant ERR_VALIDATION_FAILED (err u404))
(define-constant ERR_OPERATION_BLOCKED (err u405))
(define-constant ERR_INVALID_CREDENTIALS (err u406))
(define-constant ERR_CATEGORY_MISMATCH (err u407))
(define-constant ERR_INSUFFICIENT_RIGHTS (err u408))

(define-constant contract-deployer tx-sender)

(define-data-var entity-counter uint u0)

;; Metadata repository for registered entities
(define-map entity-registry
  { entity-id: uint }
  {
    entity-name: (string-ascii 64),
    controller: principal,
    data-size: uint,
    created-at: uint,
    entity-details: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Access rights configuration per entity
(define-map access-control-list
  { entity-id: uint, requester: principal }
  { has-access: bool }
)

;; Chronological event logging infrastructure
(define-map event-log
  { entity-id: uint, event-index: uint }
  {
    actor: principal,
    action-type: (string-ascii 32),
    timestamp: uint,
    metadata: (string-ascii 64)
  }
)

(define-map event-counter
  { entity-id: uint }
  { total-events: uint }
)

;; Integrity verification checkpoint system
(define-map integrity-checkpoints
  { entity-id: uint, checkpoint-id: uint }
  {
    hash-value: (buff 32),
    verifier: principal,
    verified-at: uint,
    status-label: (string-ascii 16)
  }
)

(define-map checkpoint-tracker
  { entity-id: uint }
  { checkpoint-count: uint }
)

;; Time-bound authorization framework
(define-map temporary-access-grants
  { entity-id: uint, grantee: principal }
  {
    is-granted: bool,
    valid-until: uint,
    access-level: uint
  }
)

;; User behavior monitoring datastore
(define-map activity-metrics
  { entity-id: uint, user: principal }
  {
    total-interactions: uint,
    first-interaction: uint,
    last-interaction: uint,
    consecutive-count: uint,
    max-burst-rate: uint
  }
)

;; Principal restriction management
(define-map blocked-principals
  { target-principal: principal }
  {
    is-blocked: bool,
    block-reason: (string-ascii 64),
    blocked-at: uint
  }
)

;; Multi-signature governance structure
(define-map governance-motions
  { motion-id: uint }
  {
    subject-entity: uint,
    proposer: principal,
    motion-type: (string-ascii 32),
    target-principal: (optional principal),
    required-votes: uint,
    current-votes: uint,
    deadline: uint,
    is-executed: bool
  }
)

(define-map vote-records
  { motion-id: uint, voter: principal }
  { has-voted: bool }
)

(define-data-var motion-counter uint u0)

;; Validates individual category tag format
(define-private (is-valid-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validates complete tag collection structure
(define-private (are-tags-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter is-valid-tag tags)) (len tags))
  )
)

;; Confirms entity existence in registry
(define-private (does-entity-exist (entity-id uint))
  (is-some (map-get? entity-registry { entity-id: entity-id }))
)

;; Verifies controller ownership of entity
(define-private (is-controller (entity-id uint) (caller principal))
  (match (map-get? entity-registry { entity-id: entity-id })
    record (is-eq (get controller record) caller)
    false
  )
)

;; Retrieves entity data size value
(define-private (get-entity-size (entity-id uint))
  (default-to u0
    (get data-size
      (map-get? entity-registry { entity-id: entity-id })
    )
  )
)

;; Core entity creation with metadata initialization
(define-public (register-new-entity 
  (entity-name (string-ascii 64))
  (data-size uint)
  (entity-details (string-ascii 128))
  (category-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (entity-id (+ (var-get entity-counter) u1))
    )
    (asserts! (> (len entity-name) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len entity-name) u65) ERR_INVALID_INPUT_SIZE)
    (asserts! (> data-size u0) ERR_VALIDATION_FAILED)
    (asserts! (< data-size u1000000000) ERR_VALIDATION_FAILED)
    (asserts! (> (len entity-details) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len entity-details) u129) ERR_INVALID_INPUT_SIZE)
    (asserts! (are-tags-valid category-tags) ERR_CATEGORY_MISMATCH)

    (map-insert entity-registry
      { entity-id: entity-id }
      {
        entity-name: entity-name,
        controller: tx-sender,
        data-size: data-size,
        created-at: block-height,
        entity-details: entity-details,
        category-tags: category-tags
      }
    )

    (map-insert access-control-list
      { entity-id: entity-id, requester: tx-sender }
      { has-access: true }
    )

    (var-set entity-counter entity-id)
    (ok entity-id)
  )
)

;; Controller transfer mechanism
(define-public (transfer-control (entity-id uint) (new-controller principal))
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (is-eq (get controller record) tx-sender) ERR_OPERATION_BLOCKED)

    (map-set entity-registry
      { entity-id: entity-id }
      (merge record { controller: new-controller })
    )
    (ok true)
  )
)

;; Entity metadata modification function
(define-public (update-entity-data 
  (entity-id uint)
  (new-name (string-ascii 64))
  (new-size uint)
  (new-details (string-ascii 128))
  (new-tags (list 10 (string-ascii 32)))
)
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (is-eq (get controller record) tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (> (len new-name) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len new-name) u65) ERR_INVALID_INPUT_SIZE)
    (asserts! (> new-size u0) ERR_VALIDATION_FAILED)
    (asserts! (< new-size u1000000000) ERR_VALIDATION_FAILED)
    (asserts! (> (len new-details) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len new-details) u129) ERR_INVALID_INPUT_SIZE)
    (asserts! (are-tags-valid new-tags) ERR_CATEGORY_MISMATCH)

    (map-set entity-registry
      { entity-id: entity-id }
      (merge record { 
        entity-name: new-name, 
        data-size: new-size, 
        entity-details: new-details, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Integrity checkpoint generation mechanism
(define-public (create-integrity-checkpoint 
  (entity-id uint) 
  (hash-value (buff 32)) 
  (annotation (string-ascii 64))
)
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
      (current-count (default-to u0 (get checkpoint-count (map-get? checkpoint-tracker { entity-id: entity-id }))))
      (checkpoint-id (+ current-count u1))
      (has-permission (is-some (map-get? access-control-list { entity-id: entity-id, requester: tx-sender })))
      (is-owner (is-eq (get controller record) tx-sender))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (or has-permission is-owner) ERR_OPERATION_BLOCKED)
    (asserts! (is-eq (len hash-value) u32) ERR_VALIDATION_FAILED)
    (asserts! (> (len annotation) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len annotation) u65) ERR_INVALID_INPUT_SIZE)

    (map-set integrity-checkpoints
      { entity-id: entity-id, checkpoint-id: checkpoint-id }
      {
        hash-value: hash-value,
        verifier: tx-sender,
        verified-at: block-height,
        status-label: "VERIFIED"
      }
    )

    (map-set checkpoint-tracker
      { entity-id: entity-id }
      { checkpoint-count: checkpoint-id }
    )
    (ok checkpoint-id)
  )
)

;; Behavioral pattern tracking and anomaly flagging
(define-public (track-user-activity (entity-id uint) (action-category (string-ascii 32)))
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
      (metrics (default-to 
        { total-interactions: u0, first-interaction: block-height, last-interaction: block-height, consecutive-count: u0, max-burst-rate: u0 }
        (map-get? activity-metrics { entity-id: entity-id, user: tx-sender })
      ))
      (time-gap (- block-height (get last-interaction metrics)))
      (is-consecutive (< time-gap u10))
      (new-consecutive (if is-consecutive (+ (get consecutive-count metrics) u1) u1))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (> (len action-category) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len action-category) u33) ERR_INVALID_INPUT_SIZE)

    (asserts! (not (default-to false (get is-blocked (map-get? blocked-principals { target-principal: tx-sender })))) ERR_OPERATION_BLOCKED)

    (map-set activity-metrics
      { entity-id: entity-id, user: tx-sender }
      {
        total-interactions: (+ (get total-interactions metrics) u1),
        first-interaction: (get first-interaction metrics),
        last-interaction: block-height,
        consecutive-count: new-consecutive,
        max-burst-rate: (if (> new-consecutive (get max-burst-rate metrics)) 
                             new-consecutive 
                             (get max-burst-rate metrics))
      }
    )

    (if (> new-consecutive u50)
      (map-set blocked-principals
        { target-principal: tx-sender }
        {
          is-blocked: true,
          block-reason: "Suspicious access pattern detected",
          blocked-at: block-height
        }
      )
      true
    )

    (ok (+ (get total-interactions metrics) u1))
  )
)

;; Event recording for audit trail
(define-public (log-entity-event 
  (entity-id uint) 
  (action-type (string-ascii 32)) 
  (metadata (string-ascii 64))
)
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
      (current-count (default-to u0 (get total-events (map-get? event-counter { entity-id: entity-id }))))
      (event-index (+ current-count u1))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (> (len action-type) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len action-type) u33) ERR_INVALID_INPUT_SIZE)
    (asserts! (> (len metadata) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len metadata) u65) ERR_INVALID_INPUT_SIZE)

    (map-set event-log
      { entity-id: entity-id, event-index: event-index }
      {
        actor: tx-sender,
        action-type: action-type,
        timestamp: block-height,
        metadata: metadata
      }
    )

    (map-set event-counter
      { entity-id: entity-id }
      { total-events: event-index }
    )

    (ok event-index)
  )
)

;; Time-limited access provisioning
(define-public (grant-temporary-access 
  (entity-id uint) 
  (grantee principal) 
  (duration uint) 
  (access-level uint)
)
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
      (valid-until (+ block-height duration))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (is-eq (get controller record) tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (> duration u0) ERR_VALIDATION_FAILED)
    (asserts! (<= duration u1000000) ERR_VALIDATION_FAILED)
    (asserts! (>= access-level u1) ERR_VALIDATION_FAILED)
    (asserts! (<= access-level u5) ERR_VALIDATION_FAILED)
    (ok valid-until)
  )
)

;; Multi-party governance motion initiation
(define-public (create-governance-motion 
  (subject-entity uint) 
  (motion-type (string-ascii 32)) 
  (target-principal (optional principal)) 
  (required-votes uint)
)
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: subject-entity }) ERR_ENTITY_NOT_FOUND))
      (motion-id (+ (var-get motion-counter) u1))
      (deadline (+ block-height u1440))
    )
    (asserts! (does-entity-exist subject-entity) ERR_ENTITY_NOT_FOUND)
    (asserts! (is-eq (get controller record) tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (> (len motion-type) u0) ERR_INVALID_INPUT_SIZE)
    (asserts! (< (len motion-type) u33) ERR_INVALID_INPUT_SIZE)
    (asserts! (>= required-votes u2) ERR_VALIDATION_FAILED)
    (asserts! (<= required-votes u10) ERR_VALIDATION_FAILED)

    (map-set vote-records
      { motion-id: motion-id, voter: tx-sender }
      { has-voted: true }
    )

    (var-set motion-counter motion-id)
    (ok motion-id)
  )
)

;; Individual permission assignment helper
(define-private (grant-single-access (grantee principal) (entity-id uint))
  (begin
    (map-set access-control-list
      { entity-id: entity-id, requester: grantee }
      { has-access: true }
    )
    entity-id
  )
)

;; Bulk permission distribution
(define-public (grant-bulk-access (entity-id uint) (grantee-list (list 20 principal)))
  (let
    (
      (record (unwrap! (map-get? entity-registry { entity-id: entity-id }) ERR_ENTITY_NOT_FOUND))
    )
    (asserts! (does-entity-exist entity-id) ERR_ENTITY_NOT_FOUND)
    (asserts! (is-eq (get controller record) tx-sender) ERR_OPERATION_BLOCKED)
    (asserts! (> (len grantee-list) u0) ERR_VALIDATION_FAILED)
    (asserts! (<= (len grantee-list) u20) ERR_VALIDATION_FAILED)

    (fold grant-single-access grantee-list entity-id)
    (ok (len grantee-list))
  )
)

