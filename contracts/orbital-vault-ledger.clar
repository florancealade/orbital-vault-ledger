;; ============================================================
;; ORBITAL-VAULT-LEDGER
;; A distributed registry system for managing astronomical 
;; asset entries with granular access control mechanisms
;; ============================================================

;; ------------------------------------------------------------
;; SECTION: Core Configuration Constants
;; ------------------------------------------------------------

;; Deployer address captured at contract initialization
(define-constant SOVEREIGN_EXECUTOR tx-sender)

;; ------------------------------------------------------------
;; SECTION: Operational Status Codes
;; ------------------------------------------------------------

;; Entry retrieval failure indicator
(define-constant ERR_ENTRY_NOT_FOUND (err u301))

;; Duplicate entry prevention indicator
(define-constant ERR_ENTRY_PREEXISTS (err u302))

;; Designation string validation failure
(define-constant ERR_DESIGNATION_MALFORMED (err u303))

;; Magnitude parameter boundary violation
(define-constant ERR_MAGNITUDE_OVERFLOW (err u304))

;; Caller lacks required ownership status
(define-constant ERR_OWNERSHIP_REQUIRED (err u305))

;; Sector identifier format rejection
(define-constant ERR_SECTOR_MALFORMED (err u306))

;; Operation cannot proceed in current state
(define-constant ERR_OPERATION_HALTED (err u307))

;; Access rights not established for caller
(define-constant ERR_ACCESS_DENIED (err u308))

;; Credential verification process failed
(define-constant ERR_CREDENTIAL_MISMATCH (err u309))

;; Target address format is unacceptable
(define-constant ERR_ADDRESS_REJECTED (err u310))

;; Observation already registered for this pair
(define-constant ERR_OBSERVATION_EXISTS (err u311))

;; No observation record exists to modify
(define-constant ERR_OBSERVATION_ABSENT (err u312))

;; ------------------------------------------------------------
;; SECTION: State Management Variables
;; ------------------------------------------------------------

;; Sequential counter for entry generation
(define-data-var entry-counter uint u0)

;; ------------------------------------------------------------
;; SECTION: Primary Data Structures
;; ------------------------------------------------------------

;; Core storage structure for astronomical entries
(define-map vault-entries
  { entry-key: uint }
  {
    designation-str: (string-ascii 64),
    keeper-principal: principal,
    magnitude-val: uint,
    genesis-block: uint,
    sector-identifier: (string-ascii 32),
    synopsis-text: (string-ascii 128),
    marker-collection: (list 10 (string-ascii 32))
  }
)

;; Access control matrix linking entries to authorized viewers
(define-map access-registry
  { entry-key: uint, requester-principal: principal }
  { 
    access-enabled: bool,
    authorizer-principal: principal,
    authorization-block: uint
  }
)

;; Tracking structure for user observation interests
(define-map observation-tracker
  { observer-principal: principal, target-entry: uint }
  {
    tracking-start: uint,
    tracking-refresh: uint
  }
)

;; ------------------------------------------------------------
;; SECTION: Internal Validation Helpers
;; ------------------------------------------------------------

;; Determines if an entry key maps to existing data
(define-private (entry-exists-check (key-val uint))
  (is-some (map-get? vault-entries { entry-key: key-val }))
)

;; Confirms caller holds keeper status for specified entry
(define-private (verify-keeper-status (key-val uint) (candidate principal))
  (match (map-get? vault-entries { entry-key: key-val })
    retrieved-entry (is-eq (get keeper-principal retrieved-entry) candidate)
    false
  )
)

;; Rejects the burn address as invalid target
(define-private (validate-address-format (target principal))
  (not (is-eq target 'ST000000000000000000002AMW42H))
)

;; Checks if requester has been granted viewing rights
(define-private (check-access-rights (key-val uint) (candidate principal))
  (match (map-get? access-registry { entry-key: key-val, requester-principal: candidate })
    retrieved-access (get access-enabled retrieved-access)
    false
  )
)

;; Verifies observation tracking exists for given pair
(define-private (observation-active-check (key-val uint) (candidate principal))
  (is-some (map-get? observation-tracker { observer-principal: candidate, target-entry: key-val }))
)

;; Validates individual marker string meets requirements
(define-private (marker-format-valid (marker-str (string-ascii 32)))
  (and 
    (> (len marker-str) u0)
    (< (len marker-str) u33)
  )
)

;; Validates entire marker collection meets requirements
(define-private (marker-collection-valid (marker-list (list 10 (string-ascii 32))))
  (and
    (> (len marker-list) u0)
    (<= (len marker-list) u10)
    (is-eq (len (filter marker-format-valid marker-list)) (len marker-list))
  )
)

;; ------------------------------------------------------------
;; SECTION: Entry Registration Functions
;; ------------------------------------------------------------

;; Creates a new vault entry with provided parameters
(define-public (mint-vault-entry 
    (designation-input (string-ascii 64)) 
    (magnitude-input uint) 
    (sector-input (string-ascii 32)) 
    (synopsis-input (string-ascii 128)) 
    (markers-input (list 10 (string-ascii 32))))
  (let
    (
      (assigned-key (+ (var-get entry-counter) u1))
    )
    ;; Designation string boundary checks
    (asserts! (> (len designation-input) u0) ERR_DESIGNATION_MALFORMED)
    (asserts! (< (len designation-input) u65) ERR_DESIGNATION_MALFORMED)
    ;; Magnitude value boundary checks
    (asserts! (> magnitude-input u0) ERR_MAGNITUDE_OVERFLOW)
    (asserts! (< magnitude-input u1000000000) ERR_MAGNITUDE_OVERFLOW)
    ;; Sector identifier boundary checks
    (asserts! (> (len sector-input) u0) ERR_SECTOR_MALFORMED)
    (asserts! (< (len sector-input) u33) ERR_SECTOR_MALFORMED)
    ;; Synopsis text boundary checks
    (asserts! (> (len synopsis-input) u0) ERR_DESIGNATION_MALFORMED)
    (asserts! (< (len synopsis-input) u129) ERR_DESIGNATION_MALFORMED)
    ;; Marker collection validation
    (asserts! (marker-collection-valid markers-input) ERR_DESIGNATION_MALFORMED)

    ;; Insert entry into primary storage
    (map-insert vault-entries
      { entry-key: assigned-key }
      {
        designation-str: designation-input,
        keeper-principal: tx-sender,
        magnitude-val: magnitude-input,
        genesis-block: block-height,
        sector-identifier: sector-input,
        synopsis-text: synopsis-input,
        marker-collection: markers-input
      }
    )
    ;; Grant creator automatic access rights
    (map-insert access-registry
      { entry-key: assigned-key, requester-principal: tx-sender }
      { 
        access-enabled: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    ;; Increment global counter
    (var-set entry-counter assigned-key)
    (ok assigned-key)
  )
)

;; ------------------------------------------------------------
;; SECTION: Entry Modification Functions
;; ------------------------------------------------------------

;; Updates mutable fields of an existing vault entry
(define-public (revise-vault-entry 
    (key-val uint) 
    (revised-designation (string-ascii 64)) 
    (revised-magnitude uint) 
    (revised-sector (string-ascii 32)) 
    (revised-synopsis (string-ascii 128)) 
    (revised-markers (list 10 (string-ascii 32))))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller ownership
    (asserts! (is-eq (get keeper-principal current-entry) tx-sender) ERR_OWNERSHIP_REQUIRED)
    ;; Revised designation boundary checks
    (asserts! (> (len revised-designation) u0) ERR_DESIGNATION_MALFORMED)
    (asserts! (< (len revised-designation) u65) ERR_DESIGNATION_MALFORMED)
    ;; Revised magnitude boundary checks
    (asserts! (> revised-magnitude u0) ERR_MAGNITUDE_OVERFLOW)
    (asserts! (< revised-magnitude u1000000000) ERR_MAGNITUDE_OVERFLOW)
    ;; Revised sector boundary checks
    (asserts! (> (len revised-sector) u0) ERR_SECTOR_MALFORMED)
    (asserts! (< (len revised-sector) u33) ERR_SECTOR_MALFORMED)
    ;; Revised synopsis boundary checks
    (asserts! (> (len revised-synopsis) u0) ERR_DESIGNATION_MALFORMED)
    (asserts! (< (len revised-synopsis) u129) ERR_DESIGNATION_MALFORMED)
    ;; Revised markers validation
    (asserts! (marker-collection-valid revised-markers) ERR_DESIGNATION_MALFORMED)

    ;; Apply updates via merge operation
    (map-set vault-entries
      { entry-key: key-val }
      (merge current-entry { 
        designation-str: revised-designation, 
        magnitude-val: revised-magnitude, 
        sector-identifier: revised-sector, 
        synopsis-text: revised-synopsis, 
        marker-collection: revised-markers 
      })
    )
    (ok true)
  )
)

;; ------------------------------------------------------------
;; SECTION: Ownership Transfer Functions
;; ------------------------------------------------------------

;; Transfers keeper status to a different principal
(define-public (reassign-keeper (key-val uint) (successor principal))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller ownership
    (asserts! (verify-keeper-status key-val tx-sender) ERR_OWNERSHIP_REQUIRED)
    ;; Prevent self-transfer
    (asserts! (not (is-eq successor tx-sender)) ERR_CREDENTIAL_MISMATCH)
    ;; Validate successor address
    (asserts! (validate-address-format successor) ERR_ADDRESS_REJECTED)

    ;; Update keeper reference
    (map-set vault-entries
      { entry-key: key-val }
      (merge current-entry { keeper-principal: successor })
    )
    ;; Grant successor access rights
    (map-set access-registry
      { entry-key: key-val, requester-principal: successor }
      {
        access-enabled: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Administrative override for keeper reassignment
(define-public (sovereign-reassignment (key-val uint) (successor principal) (justification (string-ascii 64)))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Restrict to sovereign executor only
    (asserts! (is-eq tx-sender SOVEREIGN_EXECUTOR) ERR_OWNERSHIP_REQUIRED)
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Validate successor address
    (asserts! (validate-address-format successor) ERR_ADDRESS_REJECTED)
    ;; Justification lower boundary
    (asserts! (> (len justification) u0) ERR_DESIGNATION_MALFORMED)
    ;; Justification upper boundary
    (asserts! (< (len justification) u65) ERR_DESIGNATION_MALFORMED)
    ;; Prevent no-op reassignment
    (asserts! (not (is-eq successor (get keeper-principal current-entry))) ERR_CREDENTIAL_MISMATCH)

    ;; Execute keeper override
    (map-set vault-entries
      { entry-key: key-val }
      (merge current-entry { keeper-principal: successor })
    )
    ;; Establish access for new keeper
    (map-set access-registry
      { entry-key: key-val, requester-principal: successor }
      {
        access-enabled: true,
        authorizer-principal: SOVEREIGN_EXECUTOR,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; ------------------------------------------------------------
;; SECTION: Access Control Functions
;; ------------------------------------------------------------

;; Enables viewing rights for specified principal
(define-public (enable-viewer-access (key-val uint) (beneficiary principal))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller ownership
    (asserts! (verify-keeper-status key-val tx-sender) ERR_OWNERSHIP_REQUIRED)
    ;; Prevent self-grant
    (asserts! (not (is-eq beneficiary tx-sender)) ERR_CREDENTIAL_MISMATCH)

    ;; Record access grant
    (map-set access-registry
      { entry-key: key-val, requester-principal: beneficiary }
      { 
        access-enabled: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Removes viewing rights from specified principal
(define-public (disable-viewer-access (key-val uint) (target principal))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
      (existing-access (unwrap! (map-get? access-registry { entry-key: key-val, requester-principal: target }) ERR_OWNERSHIP_REQUIRED))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller ownership
    (asserts! (verify-keeper-status key-val tx-sender) ERR_OWNERSHIP_REQUIRED)
    ;; Prevent self-revocation
    (asserts! (not (is-eq target tx-sender)) ERR_CREDENTIAL_MISMATCH)

    ;; Remove access record
    (map-delete access-registry { entry-key: key-val, requester-principal: target })
    ;; Clean up any associated observation tracking
    (if (observation-active-check key-val target)
      (map-delete observation-tracker { observer-principal: target, target-entry: key-val })
      true
    )
    (ok true)
  )
)

;; Query function for access status verification
(define-read-only (query-access-status (key-val uint) (candidate principal))
  (ok (check-access-rights key-val candidate))
)

;; ------------------------------------------------------------
;; SECTION: Observation Tracking Functions
;; ------------------------------------------------------------

;; Registers caller interest in specified entry
(define-public (register-observation (key-val uint))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller has access rights
    (asserts! (check-access-rights key-val tx-sender) ERR_ACCESS_DENIED)
    ;; Prevent duplicate registration
    (asserts! (not (observation-active-check key-val tx-sender)) ERR_OBSERVATION_EXISTS)

    ;; Create observation record
    (map-insert observation-tracker
      { observer-principal: tx-sender, target-entry: key-val }
      {
        tracking-start: block-height,
        tracking-refresh: block-height
      }
    )
    (ok true)
  )
)

;; ------------------------------------------------------------
;; SECTION: Audit and Logging Functions
;; ------------------------------------------------------------

;; Records an audit event for specified entry
(define-public (log-audit-event (key-val uint) (event-category (string-ascii 32)) (event-details (string-ascii 96)))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller has access rights
    (asserts! (check-access-rights key-val tx-sender) ERR_ACCESS_DENIED)
    ;; Event category lower boundary
    (asserts! (> (len event-category) u0) ERR_DESIGNATION_MALFORMED)
    ;; Event category upper boundary
    (asserts! (< (len event-category) u33) ERR_DESIGNATION_MALFORMED)
    ;; Event details lower boundary
    (asserts! (> (len event-details) u0) ERR_DESIGNATION_MALFORMED)
    ;; Event details upper boundary
    (asserts! (< (len event-details) u97) ERR_DESIGNATION_MALFORMED)

    ;; Refresh access timestamp as side effect
    (map-set access-registry
      { entry-key: key-val, requester-principal: tx-sender }
      { 
        access-enabled: true,
        authorizer-principal: tx-sender,
        authorization-block: block-height
      }
    )
    (ok block-height)
  )
)

;; ------------------------------------------------------------
;; SECTION: Verification Functions
;; ------------------------------------------------------------

;; Performs comprehensive integrity check on entry data
(define-public (verify-entry-integrity (key-val uint))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
      (keeper-access (map-get? access-registry { entry-key: key-val, requester-principal: (get keeper-principal current-entry) }))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller ownership
    (asserts! (verify-keeper-status key-val tx-sender) ERR_OWNERSHIP_REQUIRED)
    ;; Verify keeper has access record
    (asserts! (is-some keeper-access) ERR_ACCESS_DENIED)
    ;; Designation integrity check
    (asserts! (and (> (len (get designation-str current-entry)) u0) (< (len (get designation-str current-entry)) u65)) ERR_DESIGNATION_MALFORMED)
    ;; Magnitude integrity check
    (asserts! (and (> (get magnitude-val current-entry) u0) (< (get magnitude-val current-entry) u1000000000)) ERR_MAGNITUDE_OVERFLOW)
    ;; Sector integrity check
    (asserts! (and (> (len (get sector-identifier current-entry)) u0) (< (len (get sector-identifier current-entry)) u33)) ERR_SECTOR_MALFORMED)
    ;; Synopsis integrity check
    (asserts! (and (> (len (get synopsis-text current-entry)) u0) (< (len (get synopsis-text current-entry)) u129)) ERR_DESIGNATION_MALFORMED)
    ;; Marker collection integrity check
    (asserts! (marker-collection-valid (get marker-collection current-entry)) ERR_DESIGNATION_MALFORMED)
    (ok true)
  )
)

;; Validates authentication token against computed hash
(define-public (authenticate-token (key-val uint) (token-input uint) (operation-label (string-ascii 32)))
  (let
    (
      (current-entry (unwrap! (map-get? vault-entries { entry-key: key-val }) ERR_ENTRY_NOT_FOUND))
      (current-access (unwrap! (map-get? access-registry { entry-key: key-val, requester-principal: tx-sender }) ERR_ACCESS_DENIED))
      (computed-hash (+ key-val block-height (get magnitude-val current-entry)))
    )
    ;; Verify entry existence
    (asserts! (entry-exists-check key-val) ERR_ENTRY_NOT_FOUND)
    ;; Verify caller has access rights
    (asserts! (check-access-rights key-val tx-sender) ERR_ACCESS_DENIED)
    ;; Operation label lower boundary
    (asserts! (> (len operation-label) u0) ERR_DESIGNATION_MALFORMED)
    ;; Operation label upper boundary
    (asserts! (< (len operation-label) u33) ERR_DESIGNATION_MALFORMED)
    ;; Token value must be positive
    (asserts! (> token-input u0) ERR_CREDENTIAL_MISMATCH)
    ;; Token hash verification
    (asserts! (is-eq (mod computed-hash u1000) (mod token-input u1000)) ERR_CREDENTIAL_MISMATCH)

    ;; Update authorization timestamp
    (map-set access-registry
      { entry-key: key-val, requester-principal: tx-sender }
      (merge current-access { authorization-block: block-height })
    )
    (ok computed-hash)
  )
)

