;; extrasolar-fragment-ledger

;; Contract deployer has supreme authority
(define-constant CONTRACT_OWNER tx-sender)

;; ========================================
;; GLOBAL STATE TRACKING
;; ========================================

(define-data-var total-items-tracked uint u0)

;; ========================================
;; DATA STORAGE MAPS
;; ========================================

(define-map orbital-artifacts
  { artifact-id: uint }
  {
    label: (string-ascii 64),
    custodian: principal,
    mass-grams: uint,
    recorded-at: uint,
    source-region: (string-ascii 32),
    description: (string-ascii 128),
    classification: (list 10 (string-ascii 32))
  }
)

(define-map custodian-watchlists
  { watcher: principal, watched-artifact: uint }
  {
    added-at: uint,
    updated-at: uint
  }
)

(define-map access-permissions
  { artifact-id: uint, viewer: principal }
  {
    can-view: bool,
    granted-by: principal,
    granted-at: uint
  }
)


;; ========================================
;; ERROR CODES AND SYSTEM CONSTANTS
;; ========================================

(define-constant ERR_BLOCKED_VIEW (err u408))
(define-constant ERR_BAD_TOKEN (err u409))
(define-constant ERR_MALFORMED_ADDRESS (err u410))
(define-constant ERR_WATCHLIST_DUPLICATE (err u411))
(define-constant ERR_NO_WATCHLIST_ENTRY (err u412))
(define-constant ERR_BAD_ID (err u403))
(define-constant ERR_WEIGHT_BOUNDS (err u404))
(define-constant ERR_ITEM_ABSENT (err u401))
(define-constant ERR_DUPLICATE_RECORD (err u402))
(define-constant ERR_UNAUTHORIZED_CALLER (err u405))
(define-constant ERR_INVALID_LOCATION (err u406))
(define-constant ERR_FORBIDDEN_ACTION (err u407))

;; ========================================
;; PRIVATE VALIDATION HELPERS
;; ========================================

(define-private (artifact-record-exists (artifact-id uint))
  (is-some (map-get? orbital-artifacts { artifact-id: artifact-id }))
)

(define-private (is-artifact-custodian (artifact-id uint) (account principal))
  (match (map-get? orbital-artifacts { artifact-id: artifact-id })
    record (is-eq (get custodian record) account)
    false
  )
)

(define-private (validate-principal-address (account principal))
  (not (is-eq account 'ST000000000000000000002AMW42H))
)

(define-private (has-view-access (artifact-id uint) (account principal))
  (match (map-get? access-permissions { artifact-id: artifact-id, viewer: account })
    permission (get can-view permission)
    false
  )
)

(define-private (is-on-watchlist (artifact-id uint) (account principal))
  (is-some (map-get? custodian-watchlists { watcher: account, watched-artifact: artifact-id }))
)

(define-private (get-artifact-mass (artifact-id uint))
  (default-to u0 
    (get mass-grams 
      (map-get? orbital-artifacts { artifact-id: artifact-id })
    )
  )
)

;; ========================================
;; TAG VALIDATION SYSTEM
;; ========================================

(define-private (validate-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

(define-private (validate-tags (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-tag tags)) (len tags))
  )
)

;; ========================================
;; ARTIFACT CREATION AND MODIFICATION
;; ========================================

(define-public (register-new-artifact (label (string-ascii 64)) (mass-grams uint) (source-region (string-ascii 32)) 
                                     (description (string-ascii 128)) (classification (list 10 (string-ascii 32))))
  (let
    (
      (new-id (+ (var-get total-items-tracked) u1))
    )
    (asserts! (> (len label) u0) ERR_BAD_ID)
    (asserts! (< (len label) u65) ERR_BAD_ID)
    (asserts! (> mass-grams u0) ERR_WEIGHT_BOUNDS)
    (asserts! (< mass-grams u1000000000) ERR_WEIGHT_BOUNDS)
    (asserts! (> (len source-region) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len source-region) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len description) u0) ERR_BAD_ID)
    (asserts! (< (len description) u129) ERR_BAD_ID)
    (asserts! (validate-tags classification) ERR_BAD_ID)

    (map-insert orbital-artifacts
      { artifact-id: new-id }
      {
        label: label,
        custodian: tx-sender,
        mass-grams: mass-grams,
        recorded-at: block-height,
        source-region: source-region,
        description: description,
        classification: classification
      }
    )

    (map-insert access-permissions
      { artifact-id: new-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (var-set total-items-tracked new-id)
    (ok new-id)
  )
)

(define-public (update-artifact-details (artifact-id uint) (label (string-ascii 64)) (mass-grams uint) 
                                    (source-region (string-ascii 32)) (description (string-ascii 128)) 
                                    (classification (list 10 (string-ascii 32))))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-eq (get custodian existing) tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (> (len label) u0) ERR_BAD_ID)
    (asserts! (< (len label) u65) ERR_BAD_ID)
    (asserts! (> mass-grams u0) ERR_WEIGHT_BOUNDS)
    (asserts! (< mass-grams u1000000000) ERR_WEIGHT_BOUNDS)
    (asserts! (> (len source-region) u0) ERR_INVALID_LOCATION)
    (asserts! (< (len source-region) u33) ERR_INVALID_LOCATION)
    (asserts! (> (len description) u0) ERR_BAD_ID)
    (asserts! (< (len description) u129) ERR_BAD_ID)
    (asserts! (validate-tags classification) ERR_BAD_ID)

    (map-set orbital-artifacts
      { artifact-id: artifact-id }
      (merge existing { 
        label: label, 
        mass-grams: mass-grams, 
        source-region: source-region, 
        description: description, 
        classification: classification 
      })
    )
    (ok true)
  )
)

(define-public (delete-artifact-record (artifact-id uint))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-eq (get custodian existing) tx-sender) ERR_UNAUTHORIZED_CALLER)

    (map-delete orbital-artifacts { artifact-id: artifact-id })
    (ok true)
  )
)

;; ========================================
;; CUSTODIAN WATCHLIST MANAGEMENT
;; ========================================

(define-public (add-to-watchlist (artifact-id uint))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (has-view-access artifact-id tx-sender) ERR_BLOCKED_VIEW)
    (asserts! (not (is-on-watchlist artifact-id tx-sender)) ERR_WATCHLIST_DUPLICATE)

    (map-insert custodian-watchlists
      { watcher: tx-sender, watched-artifact: artifact-id }
      {
        added-at: block-height,
        updated-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (remove-from-watchlist (artifact-id uint))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-on-watchlist artifact-id tx-sender) ERR_NO_WATCHLIST_ENTRY)

    (map-delete custodian-watchlists { watcher: tx-sender, watched-artifact: artifact-id })
    (ok true)
  )
)

;; ========================================
;; ACCESS PERMISSION CONTROL
;; ========================================

(define-public (grant-view-access (artifact-id uint) (viewer principal))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-artifact-custodian artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer: viewer }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (revoke-view-access (artifact-id uint) (viewer principal))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
      (permission (unwrap! (map-get? access-permissions { artifact-id: artifact-id, viewer: viewer }) ERR_UNAUTHORIZED_CALLER))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-artifact-custodian artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq viewer tx-sender)) ERR_BAD_TOKEN)

    (map-delete access-permissions { artifact-id: artifact-id, viewer: viewer })
    (if (is-on-watchlist artifact-id viewer)
      (map-delete custodian-watchlists { watcher: viewer, watched-artifact: artifact-id })
      true
    )
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER OPERATIONS
;; ========================================

(define-public (transfer-custodianship (artifact-id uint) (new-custodian principal))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-artifact-custodian artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)
    (asserts! (not (is-eq new-custodian tx-sender)) ERR_BAD_TOKEN)
    (asserts! (validate-principal-address new-custodian) ERR_MALFORMED_ADDRESS)

    (map-set orbital-artifacts
      { artifact-id: artifact-id }
      (merge existing { custodian: new-custodian })
    )

    (map-set access-permissions
      { artifact-id: artifact-id, viewer: new-custodian }
      {
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION FUNCTIONS
;; ========================================

(define-public (verify-access-token (artifact-id uint) (token uint) (operation (string-ascii 32)))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
      (permission (unwrap! (map-get? access-permissions { artifact-id: artifact-id, viewer: tx-sender }) ERR_BLOCKED_VIEW))
      (computed-hash (+ artifact-id block-height (get mass-grams existing)))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (has-view-access artifact-id tx-sender) ERR_BLOCKED_VIEW)
    (asserts! (> (len operation) u0) ERR_BAD_ID)
    (asserts! (< (len operation) u33) ERR_BAD_ID)
    (asserts! (> token u0) ERR_BAD_TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod token u1000)) ERR_BAD_TOKEN)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer: tx-sender }
      (merge permission { granted-at: block-height })
    )

    (ok computed-hash)
  )
)

(define-public (log-access-event (artifact-id uint) (event-type (string-ascii 32)) (event-data (string-ascii 96)))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (has-view-access artifact-id tx-sender) ERR_BLOCKED_VIEW)
    (asserts! (> (len event-type) u0) ERR_BAD_ID)
    (asserts! (< (len event-type) u33) ERR_BAD_ID)
    (asserts! (> (len event-data) u0) ERR_BAD_ID)
    (asserts! (< (len event-data) u97) ERR_BAD_ID)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )

    (ok block-height)
  )
)

(define-public (verify-artifact-integrity (artifact-id uint))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
      (custodian-permission (map-get? access-permissions { artifact-id: artifact-id, viewer: (get custodian existing) }))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-artifact-custodian artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (asserts! (is-some custodian-permission) ERR_BLOCKED_VIEW)
    (asserts! (and (> (len (get label existing)) u0) (< (len (get label existing)) u65)) ERR_BAD_ID)
    (asserts! (and (> (get mass-grams existing) u0) (< (get mass-grams existing) u1000000000)) ERR_WEIGHT_BOUNDS)
    (asserts! (and (> (len (get source-region existing)) u0) (< (len (get source-region existing)) u33)) ERR_INVALID_LOCATION)
    (asserts! (and (> (len (get description existing)) u0) (< (len (get description existing)) u129)) ERR_BAD_ID)
    (asserts! (validate-tags (get classification existing)) ERR_BAD_ID)

    (ok true)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE OPERATIONS
;; ========================================

(define-public (emergency-custodian-override (artifact-id uint) (new-custodian principal) (reason (string-ascii 64)))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED_CALLER)
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (validate-principal-address new-custodian) ERR_MALFORMED_ADDRESS)
    (asserts! (> (len reason) u0) ERR_BAD_ID)
    (asserts! (< (len reason) u65) ERR_BAD_ID)
    (asserts! (not (is-eq new-custodian (get custodian existing))) ERR_BAD_TOKEN)

    (map-set orbital-artifacts
      { artifact-id: artifact-id }
      (merge existing { custodian: new-custodian })
    )

    (map-set access-permissions
      { artifact-id: artifact-id, viewer: new-custodian }
      {
        can-view: true,
        granted-by: CONTRACT_OWNER,
        granted-at: block-height
      }
    )
    (ok true)
  )
)

(define-public (purge-all-permissions (artifact-id uint))
  (let
    (
      (existing (unwrap! (map-get? orbital-artifacts { artifact-id: artifact-id }) ERR_ITEM_ABSENT))
    )
    (asserts! (artifact-record-exists artifact-id) ERR_ITEM_ABSENT)
    (asserts! (is-artifact-custodian artifact-id tx-sender) ERR_UNAUTHORIZED_CALLER)

    (map-set access-permissions
      { artifact-id: artifact-id, viewer: tx-sender }
      { 
        can-view: true,
        granted-by: tx-sender,
        granted-at: block-height
      }
    )
    (ok true)
  )
)


