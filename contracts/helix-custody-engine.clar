;; Helix-Custody-Engine - DNA-inspired custody management

;; Protocol deployer reference
(define-constant VAULT_MASTER tx-sender)

;; Operational status codes for transaction outcomes
(define-constant ERR_ITEM_NOT_FOUND (err u301))
(define-constant ERR_ITEM_EXISTS (err u302))
(define-constant ERR_NAME_INVALID (err u303))
(define-constant ERR_WEIGHT_BOUNDS (err u304))
(define-constant ERR_ACCESS_DENIED (err u305))
(define-constant ERR_POSITION_INVALID (err u306))
(define-constant ERR_OPERATION_BLOCKED (err u307))
(define-constant ERR_CLEARANCE_MISSING (err u308))
(define-constant ERR_CHECK_FAILED (err u309))
(define-constant ERR_ADDRESS_INVALID (err u310))
(define-constant ERR_WATCH_EXISTS (err u311))
(define-constant ERR_WATCH_MISSING (err u312))

;; Sequential counter for vault entries
(define-data-var entry-counter uint u0)

;; Core storage structure for vault items
(define-map vault-items
  { item-key: uint }
  {
    item-title: (string-ascii 64),
    holder-principal: principal,
    weight-value: uint,
    creation-block: uint,
    position-code: (string-ascii 32),
    summary-text: (string-ascii 128),
    tag-collection: (list 10 (string-ascii 32))
  }
)

;; Observer tracking structure
(define-map observer-registry
  { observer-principal: principal, observed-item: uint }
  {
    observation-start: uint,
    observation-refresh: uint
  }
)

;; Access control structure
(define-map clearance-ledger
  { item-key: uint, accessor-principal: principal }
  { 
    clearance-active: bool,
    grantor-principal: principal,
    clearance-block: uint
  }
)

;; Tag element validation helper
(define-private (tag-element-valid (element (string-ascii 32)))
  (and 
    (> (len element) u0)
    (< (len element) u33)
  )
)

;; Tag collection validation helper
(define-private (tag-collection-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter tag-element-valid tags)) (len tags))
  )
)

;; Item existence checker
(define-private (item-registered? (key uint))
  (is-some (map-get? vault-items { item-key: key }))
)

;; Holder verification helper
(define-private (is-item-holder? (key uint) (caller principal))
  (match (map-get? vault-items { item-key: key })
    item-record (is-eq (get holder-principal item-record) caller)
    false
  )
)

;; Principal format validator
(define-private (principal-format-ok? (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Clearance status checker
(define-private (has-clearance? (key uint) (caller principal))
  (match (map-get? clearance-ledger { item-key: key, accessor-principal: caller })
    clearance-record (get clearance-active clearance-record)
    false
  )
)

;; Observer status checker
(define-private (is-observing? (key uint) (observer principal))
  (is-some (map-get? observer-registry { observer-principal: observer, observed-item: key }))
)

;; Public clearance query endpoint
(define-read-only (fetch-clearance-status (key uint) (caller principal))
  (ok (has-clearance? key caller))
)

;; New vault item creation endpoint
(define-public (create-vault-item (title (string-ascii 64)) (weight uint) (position (string-ascii 32)) 
                                  (summary (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-key (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len title) u0) ERR_NAME_INVALID)
    (asserts! (< (len title) u65) ERR_NAME_INVALID)
    (asserts! (> weight u0) ERR_WEIGHT_BOUNDS)
    (asserts! (< weight u1000000000) ERR_WEIGHT_BOUNDS)
    (asserts! (> (len position) u0) ERR_POSITION_INVALID)
    (asserts! (< (len position) u33) ERR_POSITION_INVALID)
    (asserts! (> (len summary) u0) ERR_NAME_INVALID)
    (asserts! (< (len summary) u129) ERR_NAME_INVALID)
    (asserts! (tag-collection-valid tags) ERR_NAME_INVALID)

    (map-insert vault-items
      { item-key: next-key }
      {
        item-title: title,
        holder-principal: tx-sender,
        weight-value: weight,
        creation-block: block-height,
        position-code: position,
        summary-text: summary,
        tag-collection: tags
      }
    )
    (map-insert clearance-ledger
      { item-key: next-key, accessor-principal: tx-sender }
      { 
        clearance-active: true,
        grantor-principal: tx-sender,
        clearance-block: block-height
      }
    )
    (var-set entry-counter next-key)
    (ok next-key)
  )
)

;; Vault item modification endpoint
(define-public (modify-vault-item (key uint) (updated-title (string-ascii 64)) (updated-weight uint) 
                                  (updated-position (string-ascii 32)) (updated-summary (string-ascii 128)) 
                                  (updated-tags (list 10 (string-ascii 32))))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (is-eq (get holder-principal item-record) tx-sender) ERR_ACCESS_DENIED)
    (asserts! (> (len updated-title) u0) ERR_NAME_INVALID)
    (asserts! (< (len updated-title) u65) ERR_NAME_INVALID)
    (asserts! (> updated-weight u0) ERR_WEIGHT_BOUNDS)
    (asserts! (< updated-weight u1000000000) ERR_WEIGHT_BOUNDS)
    (asserts! (> (len updated-position) u0) ERR_POSITION_INVALID)
    (asserts! (< (len updated-position) u33) ERR_POSITION_INVALID)
    (asserts! (> (len updated-summary) u0) ERR_NAME_INVALID)
    (asserts! (< (len updated-summary) u129) ERR_NAME_INVALID)
    (asserts! (tag-collection-valid updated-tags) ERR_NAME_INVALID)

    (map-set vault-items
      { item-key: key }
      (merge item-record { 
        item-title: updated-title, 
        weight-value: updated-weight, 
        position-code: updated-position, 
        summary-text: updated-summary, 
        tag-collection: updated-tags 
      })
    )
    (ok true)
  )
)

;; Holder reassignment endpoint
(define-public (reassign-holder (key uint) (incoming-holder principal))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-holder? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq incoming-holder tx-sender)) ERR_CHECK_FAILED)
    (asserts! (principal-format-ok? incoming-holder) ERR_ADDRESS_INVALID)

    (map-set vault-items
      { item-key: key }
      (merge item-record { holder-principal: incoming-holder })
    )
    (map-set clearance-ledger
      { item-key: key, accessor-principal: incoming-holder }
      {
        clearance-active: true,
        grantor-principal: tx-sender,
        clearance-block: block-height
      }
    )
    (ok true)
  )
)

;; Clearance provision endpoint
(define-public (provision-clearance (key uint) (beneficiary principal))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-holder? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq beneficiary tx-sender)) ERR_CHECK_FAILED)

    (map-set clearance-ledger
      { item-key: key, accessor-principal: beneficiary }
      { 
        clearance-active: true,
        grantor-principal: tx-sender,
        clearance-block: block-height
      }
    )
    (ok true)
  )
)

;; Clearance withdrawal endpoint
(define-public (withdraw-clearance (key uint) (subject principal))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
      (clearance-record (unwrap! (map-get? clearance-ledger { item-key: key, accessor-principal: subject }) ERR_ACCESS_DENIED))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-holder? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (not (is-eq subject tx-sender)) ERR_CHECK_FAILED)

    (map-delete clearance-ledger { item-key: key, accessor-principal: subject })
    (if (is-observing? key subject)
      (map-delete observer-registry { observer-principal: subject, observed-item: key })
      true
    )
    (ok true)
  )
)

;; Observer enrollment endpoint
(define-public (enroll-observer (key uint))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (has-clearance? key tx-sender) ERR_CLEARANCE_MISSING)
    (asserts! (not (is-observing? key tx-sender)) ERR_WATCH_EXISTS)

    (map-insert observer-registry
      { observer-principal: tx-sender, observed-item: key }
      {
        observation-start: block-height,
        observation-refresh: block-height
      }
    )
    (ok true)
  )
)

;; Item consistency check endpoint
(define-public (check-item-consistency (key uint))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
      (holder-clearance (map-get? clearance-ledger { item-key: key, accessor-principal: (get holder-principal item-record) }))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (is-item-holder? key tx-sender) ERR_ACCESS_DENIED)
    (asserts! (is-some holder-clearance) ERR_CLEARANCE_MISSING)
    (asserts! (and (> (len (get item-title item-record)) u0) (< (len (get item-title item-record)) u65)) ERR_NAME_INVALID)
    (asserts! (and (> (get weight-value item-record) u0) (< (get weight-value item-record) u1000000000)) ERR_WEIGHT_BOUNDS)
    (asserts! (and (> (len (get position-code item-record)) u0) (< (len (get position-code item-record)) u33)) ERR_POSITION_INVALID)
    (asserts! (and (> (len (get summary-text item-record)) u0) (< (len (get summary-text item-record)) u129)) ERR_NAME_INVALID)
    (asserts! (tag-collection-valid (get tag-collection item-record)) ERR_NAME_INVALID)
    (ok true)
  )
)

;; Challenge response verification endpoint
(define-public (process-challenge-response (key uint) (challenge-input uint) (operation-name (string-ascii 32)))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
      (clearance-record (unwrap! (map-get? clearance-ledger { item-key: key, accessor-principal: tx-sender }) ERR_CLEARANCE_MISSING))
      (derived-value (+ key block-height (get weight-value item-record)))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (has-clearance? key tx-sender) ERR_CLEARANCE_MISSING)
    (asserts! (> (len operation-name) u0) ERR_NAME_INVALID)
    (asserts! (< (len operation-name) u33) ERR_NAME_INVALID)
    (asserts! (> challenge-input u0) ERR_CHECK_FAILED)
    (asserts! (is-eq (mod derived-value u1000) (mod challenge-input u1000)) ERR_CHECK_FAILED)

    (map-set clearance-ledger
      { item-key: key, accessor-principal: tx-sender }
      (merge clearance-record { clearance-block: block-height })
    )
    (ok derived-value)
  )
)

;; Activity log entry endpoint
(define-public (log-activity-entry (key uint) (activity-type (string-ascii 32)) (activity-details (string-ascii 96)))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (has-clearance? key tx-sender) ERR_CLEARANCE_MISSING)
    (asserts! (> (len activity-type) u0) ERR_NAME_INVALID)
    (asserts! (< (len activity-type) u33) ERR_NAME_INVALID)
    (asserts! (> (len activity-details) u0) ERR_NAME_INVALID)
    (asserts! (< (len activity-details) u97) ERR_NAME_INVALID)

    (map-set clearance-ledger
      { item-key: key, accessor-principal: tx-sender }
      { 
        clearance-active: true,
        grantor-principal: tx-sender,
        clearance-block: block-height
      }
    )
    (ok block-height)
  )
)

;; Master override endpoint for holder reassignment
(define-public (master-reassign-holder (key uint) (replacement-holder principal) (justification (string-ascii 64)))
  (let
    (
      (item-record (unwrap! (map-get? vault-items { item-key: key }) ERR_ITEM_NOT_FOUND))
    )
    (asserts! (is-eq tx-sender VAULT_MASTER) ERR_ACCESS_DENIED)
    (asserts! (item-registered? key) ERR_ITEM_NOT_FOUND)
    (asserts! (principal-format-ok? replacement-holder) ERR_ADDRESS_INVALID)
    (asserts! (> (len justification) u0) ERR_NAME_INVALID)
    (asserts! (< (len justification) u65) ERR_NAME_INVALID)
    (asserts! (not (is-eq replacement-holder (get holder-principal item-record))) ERR_CHECK_FAILED)

    (map-set vault-items
      { item-key: key }
      (merge item-record { holder-principal: replacement-holder })
    )
    (map-set clearance-ledger
      { item-key: key, accessor-principal: replacement-holder }
      {
        clearance-active: true,
        grantor-principal: VAULT_MASTER,
        clearance-block: block-height
      }
    )
    (ok true)
  )
)

