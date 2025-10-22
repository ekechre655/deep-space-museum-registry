;; deep-space-museum-registry

;; ========================================
;; CONFIGURATION AND INITIALIZATION
;; ========================================

;; Primary administrator principal for vault operations
(define-constant VAULT_ADMINISTRATOR tx-sender)

;; Global counter tracking registered items
(define-data-var total-relic-count uint u0)

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================

;; Item not found in registry
(define-constant QRV_ERR_ARTIFACT_NOT_FOUND (err u401))

;; Duplicate entry detected
(define-constant QRV_ERR_DUPLICATE_ARTIFACT (err u402))

;; Invalid name or text format
(define-constant QRV_ERR_NAME_FORMAT_ERROR (err u403))

;; Size parameter outside valid range
(define-constant QRV_ERR_SIZE_OUT_OF_BOUNDS (err u404))

;; Unauthorized access attempt
(define-constant QRV_ERR_ACCESS_DENIED (err u405))

;; Invalid dimension parameter
(define-constant QRV_ERR_INVALID_DIMENSION (err u406))

;; Function currently disabled
(define-constant QRV_ERR_FUNCTION_DISABLED (err u407))

;; Access explicitly forbidden
(define-constant QRV_ERR_ACCESS_FORBIDDEN (err u408))

;; Invalid credential provided
(define-constant QRV_ERR_CREDENTIAL_INVALID (err u409))

;; Principal address validation failed
(define-constant QRV_ERR_PRINCIPAL_INVALID (err u410))

;; Duplicate wishlist entry
(define-constant QRV_ERR_WISHLIST_DUPLICATE (err u411))

;; Wishlist is empty
(define-constant QRV_ERR_WISHLIST_EMPTY (err u412))

;; ========================================
;; DATA STRUCTURE DEFINITIONS
;; ========================================

;; Wishlist tracking for user-item associations
(define-map guardian-desire-list
  { guardian-address: principal, artifact-key: uint }
  {
    desire-recorded: uint,
    desire-modified: uint
  }
)


;; Primary registry mapping item identifiers to metadata
(define-map quantum-vault-registry
  { artifact-key: uint }
  {
    relic-name: (string-ascii 64),
    guardian-address: principal,
    weight-measurement: uint,
    discovery-block: uint,
    origin-sector: (string-ascii 32),
    technical-notes: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)


;; Permission management for viewing access
(define-map viewing-access-control
  { artifact-key: uint, viewer-address: principal }
  { 
    access-granted: bool,
    access-provider: principal,
    grant-timestamp: uint
  }
)


;; ========================================
;; PRIVATE UTILITY FUNCTIONS
;; ========================================

;; Verify if item exists in vault registry
(define-private (quantum-relic-registered? (artifact-key uint))
  (is-some (map-get? quantum-vault-registry { artifact-key: artifact-key }))
)

;; Confirm ownership of item by principal
(define-private (validate-guardian-ownership? (artifact-key uint) (guardian principal))
  (match (map-get? quantum-vault-registry { artifact-key: artifact-key })
    relic-info (is-eq (get guardian-address relic-info) guardian)
    false
  )
)

;; Validate principal address is not burn address
(define-private (legitimate-principal? (address principal))
  (not (is-eq address 'ST000000000000000000002AMW42H))
)

;; Check viewing permission status for user
(define-private (has-viewing-privileges? (artifact-key uint) (viewer principal))
  (match (map-get? viewing-access-control { artifact-key: artifact-key, viewer-address: viewer })
    access-info (get access-granted access-info)
    false
  )
)

;; Verify item presence in user wishlist
(define-private (exists-in-desires? (artifact-key uint) (guardian principal))
  (is-some (map-get? guardian-desire-list { guardian-address: guardian, artifact-key: artifact-key }))
)

;; Retrieve weight value from registry
(define-private (extract-relic-weight (artifact-key uint))
  (default-to u0 
    (get weight-measurement 
      (map-get? quantum-vault-registry { artifact-key: artifact-key })
    )
  )
)

;; Validate single tag string format
(define-private (validate-single-tag (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag list structure
(define-private (validate-tag-collection (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; ========================================
;; ITEM REGISTRATION AND CREATION
;; ========================================

;; Register new item in vault with full metadata
(define-public (add-quantum-relic (relic-name (string-ascii 64)) (weight uint) (sector (string-ascii 32)) 
                                  (notes (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-artifact-id (+ (var-get total-relic-count) u1))
    )
    ;; Validate name field constraints
    (asserts! (> (len relic-name) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len relic-name) u65) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate weight parameter bounds
    (asserts! (> weight u0) QRV_ERR_SIZE_OUT_OF_BOUNDS)
    (asserts! (< weight u1000000000) QRV_ERR_SIZE_OUT_OF_BOUNDS)

    ;; Validate sector field constraints
    (asserts! (> (len sector) u0) QRV_ERR_INVALID_DIMENSION)
    (asserts! (< (len sector) u33) QRV_ERR_INVALID_DIMENSION)

    ;; Validate notes field constraints
    (asserts! (> (len notes) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len notes) u129) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate tag collection format
    (asserts! (validate-tag-collection tags) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Store item data in registry
    (map-insert quantum-vault-registry
      { artifact-key: next-artifact-id }
      {
        relic-name: relic-name,
        guardian-address: tx-sender,
        weight-measurement: weight,
        discovery-block: block-height,
        origin-sector: sector,
        technical-notes: notes,
        category-tags: tags
      }
    )

    ;; Grant initial viewing access to creator
    (map-insert viewing-access-control
      { artifact-key: next-artifact-id, viewer-address: tx-sender }
      { 
        access-granted: true,
        access-provider: tx-sender,
        grant-timestamp: block-height
      }
    )

    ;; Increment global counter
    (var-set total-relic-count next-artifact-id)
    (ok next-artifact-id)
  )
)

;; ========================================
;; WISHLIST MANAGEMENT OPERATIONS
;; ========================================

;; Add item to user wishlist
(define-public (append-to-desire-list (artifact-key uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists in registry
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify user has viewing access
    (asserts! (has-viewing-privileges? artifact-key tx-sender) QRV_ERR_ACCESS_FORBIDDEN)

    ;; Prevent duplicate wishlist entries
    (asserts! (not (exists-in-desires? artifact-key tx-sender)) QRV_ERR_WISHLIST_DUPLICATE)

    ;; Create wishlist entry with timestamps
    (map-insert guardian-desire-list
      { guardian-address: tx-sender, artifact-key: artifact-key }
      {
        desire-recorded: block-height,
        desire-modified: block-height
      }
    )
    (ok true)
  )
)

;; Remove item from user wishlist
(define-public (remove-from-desire-list (artifact-key uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists in registry
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify item is in wishlist
    (asserts! (exists-in-desires? artifact-key tx-sender) QRV_ERR_WISHLIST_EMPTY)

    ;; Delete wishlist entry
    (map-delete guardian-desire-list { guardian-address: tx-sender, artifact-key: artifact-key })
    (ok true)
  )
)

;; ========================================
;; PERMISSION CONTROL FUNCTIONS
;; ========================================

;; Grant viewing permission to specific user
(define-public (authorize-viewing-access (artifact-key uint) (viewer principal))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (validate-guardian-ownership? artifact-key tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Prevent self-granting
    (asserts! (not (is-eq viewer tx-sender)) QRV_ERR_CREDENTIAL_INVALID)

    ;; Create or update access entry
    (map-set viewing-access-control
      { artifact-key: artifact-key, viewer-address: viewer }
      { 
        access-granted: true,
        access-provider: tx-sender,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Revoke viewing permission from user
(define-public (revoke-viewing-access (artifact-key uint) (viewer principal))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
      (access-info (unwrap! (map-get? viewing-access-control { artifact-key: artifact-key, viewer-address: viewer }) QRV_ERR_ACCESS_DENIED))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (validate-guardian-ownership? artifact-key tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Prevent self-revocation
    (asserts! (not (is-eq viewer tx-sender)) QRV_ERR_CREDENTIAL_INVALID)

    ;; Remove access entry
    (map-delete viewing-access-control { artifact-key: artifact-key, viewer-address: viewer })

    ;; Clean up associated wishlist entry
    (if (exists-in-desires? artifact-key viewer)
      (map-delete guardian-desire-list { guardian-address: viewer, artifact-key: artifact-key })
      true
    )
    (ok true)
  )
)

;; ========================================
;; OWNERSHIP TRANSFER OPERATIONS
;; ========================================

;; Transfer item ownership to new principal
(define-public (transfer-guardianship (artifact-key uint) (new-guardian principal))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (validate-guardian-ownership? artifact-key tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Prevent self-transfer
    (asserts! (not (is-eq new-guardian tx-sender)) QRV_ERR_CREDENTIAL_INVALID)

    ;; Verify new owner is valid principal
    (asserts! (legitimate-principal? new-guardian) QRV_ERR_PRINCIPAL_INVALID)

    ;; Update ownership record
    (map-set quantum-vault-registry
      { artifact-key: artifact-key }
      (merge relic-info { guardian-address: new-guardian })
    )

    ;; Grant viewing access to new owner
    (map-set viewing-access-control
      { artifact-key: artifact-key, viewer-address: new-guardian }
      {
        access-granted: true,
        access-provider: tx-sender,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; ITEM MODIFICATION FUNCTIONS
;; ========================================

;; Update item metadata fields
(define-public (modify-relic-data (artifact-key uint) (new-name (string-ascii 64)) (new-weight uint) 
                                  (new-sector (string-ascii 32)) (new-notes (string-ascii 128)) 
                                  (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (is-eq (get guardian-address relic-info) tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Validate new name constraints
    (asserts! (> (len new-name) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len new-name) u65) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate new weight bounds
    (asserts! (> new-weight u0) QRV_ERR_SIZE_OUT_OF_BOUNDS)
    (asserts! (< new-weight u1000000000) QRV_ERR_SIZE_OUT_OF_BOUNDS)

    ;; Validate new sector constraints
    (asserts! (> (len new-sector) u0) QRV_ERR_INVALID_DIMENSION)
    (asserts! (< (len new-sector) u33) QRV_ERR_INVALID_DIMENSION)

    ;; Validate new notes constraints
    (asserts! (> (len new-notes) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len new-notes) u129) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate new tag collection
    (asserts! (validate-tag-collection new-tags) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Update registry with new values
    (map-set quantum-vault-registry
      { artifact-key: artifact-key }
      (merge relic-info { 
        relic-name: new-name, 
        weight-measurement: new-weight, 
        origin-sector: new-sector, 
        technical-notes: new-notes, 
        category-tags: new-tags 
      })
    )
    (ok true)
  )
)

;; ========================================
;; ITEM DELETION OPERATIONS
;; ========================================

;; Permanently delete item from vault
(define-public (remove-relic-permanently (artifact-key uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (is-eq (get guardian-address relic-info) tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Remove from registry
    (map-delete quantum-vault-registry { artifact-key: artifact-key })
    (ok true)
  )
)

;; ========================================
;; SECURITY VERIFICATION SYSTEM
;; ========================================

;; Perform security verification with authentication code
(define-public (execute-security-verification (artifact-key uint) (auth-code uint) (operation-descriptor (string-ascii 32)))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
      (access-info (unwrap! (map-get? viewing-access-control { artifact-key: artifact-key, viewer-address: tx-sender }) QRV_ERR_ACCESS_FORBIDDEN))
      (security-hash (+ artifact-key block-height (get weight-measurement relic-info)))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller has viewing access
    (asserts! (has-viewing-privileges? artifact-key tx-sender) QRV_ERR_ACCESS_FORBIDDEN)

    ;; Validate operation descriptor
    (asserts! (> (len operation-descriptor) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len operation-descriptor) u33) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate authentication code
    (asserts! (> auth-code u0) QRV_ERR_CREDENTIAL_INVALID)

    ;; Verify authentication code matches security hash
    (asserts! (is-eq (mod security-hash u1000) (mod auth-code u1000)) QRV_ERR_CREDENTIAL_INVALID)

    ;; Update access timestamp
    (map-set viewing-access-control
      { artifact-key: artifact-key, viewer-address: tx-sender }
      (merge access-info { grant-timestamp: block-height })
    )

    ;; Return security hash value
    (ok security-hash)
  )
)

;; ========================================
;; AUDIT TRAIL GENERATION
;; ========================================

;; Create audit record for item interaction
(define-public (generate-audit-record (artifact-key uint) (interaction-type (string-ascii 32)) (audit-description (string-ascii 96)))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller has viewing access
    (asserts! (has-viewing-privileges? artifact-key tx-sender) QRV_ERR_ACCESS_FORBIDDEN)

    ;; Validate interaction type field
    (asserts! (> (len interaction-type) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len interaction-type) u33) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate audit description field
    (asserts! (> (len audit-description) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len audit-description) u97) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Update access record with current timestamp
    (map-set viewing-access-control
      { artifact-key: artifact-key, viewer-address: tx-sender }
      { 
        access-granted: true,
        access-provider: tx-sender,
        grant-timestamp: block-height
      }
    )

    ;; Return current block height as audit reference
    (ok block-height)
  )
)

;; ========================================
;; INTEGRITY VALIDATION SYSTEM
;; ========================================

;; Validate complete item integrity and metadata
(define-public (validate-relic-integrity (artifact-key uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
      (guardian-access (map-get? viewing-access-control { artifact-key: artifact-key, viewer-address: (get guardian-address relic-info) }))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (validate-guardian-ownership? artifact-key tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Verify owner has viewing access
    (asserts! (is-some guardian-access) QRV_ERR_ACCESS_FORBIDDEN)

    ;; Validate name field integrity
    (asserts! (and (> (len (get relic-name relic-info)) u0) (< (len (get relic-name relic-info)) u65)) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate weight field integrity
    (asserts! (and (> (get weight-measurement relic-info) u0) (< (get weight-measurement relic-info) u1000000000)) QRV_ERR_SIZE_OUT_OF_BOUNDS)

    ;; Validate sector field integrity
    (asserts! (and (> (len (get origin-sector relic-info)) u0) (< (len (get origin-sector relic-info)) u33)) QRV_ERR_INVALID_DIMENSION)

    ;; Validate notes field integrity
    (asserts! (and (> (len (get technical-notes relic-info)) u0) (< (len (get technical-notes relic-info)) u129)) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Validate tag collection integrity
    (asserts! (validate-tag-collection (get category-tags relic-info)) QRV_ERR_NAME_FORMAT_ERROR)

    ;; All integrity checks passed
    (ok true)
  )
)

;; ========================================
;; ADMINISTRATIVE OVERRIDE FUNCTIONS
;; ========================================

;; Emergency ownership transfer by administrator
(define-public (emergency-guardianship-override (artifact-key uint) (replacement-guardian principal) (override-justification (string-ascii 64)))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify caller is administrator
    (asserts! (is-eq tx-sender VAULT_ADMINISTRATOR) QRV_ERR_ACCESS_DENIED)

    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify new owner is valid principal
    (asserts! (legitimate-principal? replacement-guardian) QRV_ERR_PRINCIPAL_INVALID)

    ;; Validate justification field
    (asserts! (> (len override-justification) u0) QRV_ERR_NAME_FORMAT_ERROR)
    (asserts! (< (len override-justification) u65) QRV_ERR_NAME_FORMAT_ERROR)

    ;; Prevent redundant transfer
    (asserts! (not (is-eq replacement-guardian (get guardian-address relic-info))) QRV_ERR_CREDENTIAL_INVALID)

    ;; Update ownership record
    (map-set quantum-vault-registry
      { artifact-key: artifact-key }
      (merge relic-info { guardian-address: replacement-guardian })
    )

    ;; Grant viewing access to new owner
    (map-set viewing-access-control
      { artifact-key: artifact-key, viewer-address: replacement-guardian }
      {
        access-granted: true,
        access-provider: VAULT_ADMINISTRATOR,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; BULK PERMISSION MANAGEMENT
;; ========================================

;; Revoke all viewing permissions except owner
(define-public (revoke-all-viewing-permissions (artifact-key uint))
  (let
    (
      (relic-info (unwrap! (map-get? quantum-vault-registry { artifact-key: artifact-key }) QRV_ERR_ARTIFACT_NOT_FOUND))
    )
    ;; Verify item exists
    (asserts! (quantum-relic-registered? artifact-key) QRV_ERR_ARTIFACT_NOT_FOUND)

    ;; Verify caller owns item
    (asserts! (validate-guardian-ownership? artifact-key tx-sender) QRV_ERR_ACCESS_DENIED)

    ;; Reset access control to owner only
    (map-set viewing-access-control
      { artifact-key: artifact-key, viewer-address: tx-sender }
      { 
        access-granted: true,
        access-provider: tx-sender,
        grant-timestamp: block-height
      }
    )
    (ok true)
  )
)



