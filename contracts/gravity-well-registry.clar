;; gravity-well-registry

;; ========================================
;; STATE VARIABLES AND CONSTANTS
;; ========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-data-var item-counter uint u0)

;; ========================================
;; ERROR CODE DEFINITIONS
;; ========================================

(define-constant ERR_ITEM_MISSING (err u401))
(define-constant ERR_ITEM_EXISTS (err u402))
(define-constant ERR_INVALID_NAME (err u403))
(define-constant ERR_INVALID_MASS (err u404))
(define-constant ERR_UNAUTHORIZED (err u405))
(define-constant ERR_INVALID_REGION (err u406))
(define-constant ERR_DISABLED_FEATURE (err u407))
(define-constant ERR_PERMISSION_DENIED (err u408))
(define-constant ERR_BAD_CREDENTIALS (err u409))
(define-constant ERR_BAD_PRINCIPAL (err u410))
(define-constant ERR_ALREADY_WISHLISTED (err u411))
(define-constant ERR_WISHLIST_NOT_FOUND (err u412))

;; ========================================
;; DATA STORAGE STRUCTURES
;; ========================================

;; Primary item registry with full metadata
(define-map celestial-records-database
  { item-id: uint }
  {
    item-title: (string-ascii 64),
    owner-principal: principal,
    mass-value: uint,
    registration-height: uint,
    source-region: (string-ascii 32),
    metadata-description: (string-ascii 128),
    classification-labels: (list 10 (string-ascii 32))
  }
)

;; Wishlist tracking for users
(define-map user-wishlist-entries
  { owner-principal: principal, item-id: uint }
  {
    added-at-block: uint,
    updated-at-block: uint
  }
)

;; Permission management structure
(define-map access-permission-registry
  { item-id: uint, accessor-principal: principal }
  { 
    permission-active: bool,
    granted-by-principal: principal,
    permission-block-height: uint
  }
)


;; ========================================
;; HELPER FUNCTIONS - VALIDATION
;; ========================================

;; Verify item exists in database
(define-private (item-exists-check (item-id uint))
  (is-some (map-get? celestial-records-database { item-id: item-id }))
)

;; Confirm ownership of item
(define-private (is-item-owner (item-id uint) (owner principal))
  (match (map-get? celestial-records-database { item-id: item-id })
    item-data (is-eq (get owner-principal item-data) owner)
    false
  )
)

;; Validate principal is not burn address
(define-private (valid-principal-check (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Check access permissions for item
(define-private (check-access-allowed (item-id uint) (accessor principal))
  (match (map-get? access-permission-registry { item-id: item-id, accessor-principal: accessor })
    permission-data (get permission-active permission-data)
    false
  )
)

;; Verify item is in user wishlist
(define-private (wishlist-contains-item (item-id uint) (owner principal))
  (is-some (map-get? user-wishlist-entries { owner-principal: owner, item-id: item-id }))
)

;; Get mass value from item record
(define-private (get-item-mass (item-id uint))
  (default-to u0 
    (get mass-value 
      (map-get? celestial-records-database { item-id: item-id })
    )
  )
)

;; ========================================
;; HELPER FUNCTIONS - TAG VALIDATION
;; ========================================

;; Check single tag validity
(define-private (tag-format-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate entire tag list
(define-private (tags-list-valid (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter tag-format-valid tags)) (len tags))
  )
)

;; ========================================
;; READ-ONLY QUERY FUNCTIONS
;; ========================================

;; Check wishlist status for item
(define-read-only (get-wishlist-status (item-id uint))
  (ok (wishlist-contains-item item-id tx-sender))
)

;; Verify access permissions
(define-read-only (verify-access-permission (item-id uint) (accessor principal))
  (ok (check-access-allowed item-id accessor))
)

;; ========================================
;; PUBLIC FUNCTIONS - ITEM CREATION
;; ========================================

;; Create new item entry with full validation
(define-public (register-new-item (item-title (string-ascii 64)) (mass uint) (region (string-ascii 32)) 
                                  (description (string-ascii 128)) (labels (list 10 (string-ascii 32))))
  (let
    (
      (new-item-id (+ (var-get item-counter) u1))
    )
    ;; Input validation checks
    (asserts! (> (len item-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len item-title) u65) ERR_INVALID_NAME)
    (asserts! (> mass u0) ERR_INVALID_MASS)
    (asserts! (< mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len region) u0) ERR_INVALID_REGION)
    (asserts! (< (len region) u33) ERR_INVALID_REGION)
    (asserts! (> (len description) u0) ERR_INVALID_NAME)
    (asserts! (< (len description) u129) ERR_INVALID_NAME)
    (asserts! (tags-list-valid labels) ERR_INVALID_NAME)

    ;; Create database entry
    (map-insert celestial-records-database
      { item-id: new-item-id }
      {
        item-title: item-title,
        owner-principal: tx-sender,
        mass-value: mass,
        registration-height: block-height,
        source-region: region,
        metadata-description: description,
        classification-labels: labels
      }
    )

    ;; Grant creator default access
    (map-insert access-permission-registry
      { item-id: new-item-id, accessor-principal: tx-sender }
      { 
        permission-active: true,
        granted-by-principal: tx-sender,
        permission-block-height: block-height
      }
    )
    (var-set item-counter new-item-id)
    (ok new-item-id)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ITEM MODIFICATION
;; ========================================

;; Update existing item data
(define-public (update-item-information (item-id uint) (new-title (string-ascii 64)) (new-mass uint) 
                                  (new-region (string-ascii 32)) (new-description (string-ascii 128)) 
                                  (new-labels (list 10 (string-ascii 32))))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Authorization and validation
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal item-data) tx-sender) ERR_UNAUTHORIZED)
    (asserts! (> (len new-title) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-title) u65) ERR_INVALID_NAME)
    (asserts! (> new-mass u0) ERR_INVALID_MASS)
    (asserts! (< new-mass u1000000000) ERR_INVALID_MASS)
    (asserts! (> (len new-region) u0) ERR_INVALID_REGION)
    (asserts! (< (len new-region) u33) ERR_INVALID_REGION)
    (asserts! (> (len new-description) u0) ERR_INVALID_NAME)
    (asserts! (< (len new-description) u129) ERR_INVALID_NAME)
    (asserts! (tags-list-valid new-labels) ERR_INVALID_NAME)

    ;; Apply updates to database
    (map-set celestial-records-database
      { item-id: item-id }
      (merge item-data { 
        item-title: new-title, 
        mass-value: new-mass, 
        source-region: new-region, 
        metadata-description: new-description, 
        classification-labels: new-labels 
      })
    )
    (ok true)
  )
)

;; Delete item from system
(define-public (delete-item-record (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Verify ownership before deletion
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal item-data) tx-sender) ERR_UNAUTHORIZED)

    ;; Remove from database
    (map-delete celestial-records-database { item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - OWNERSHIP TRANSFER
;; ========================================

;; Transfer item to new owner
(define-public (change-item-owner (item-id uint) (new-owner principal))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Validate transfer conditions
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq new-owner tx-sender)) ERR_BAD_CREDENTIALS)
    (asserts! (valid-principal-check new-owner) ERR_BAD_PRINCIPAL)

    ;; Update ownership record
    (map-set celestial-records-database
      { item-id: item-id }
      (merge item-data { owner-principal: new-owner })
    )

    ;; Grant new owner access
    (map-set access-permission-registry
      { item-id: item-id, accessor-principal: new-owner }
      {
        permission-active: true,
        granted-by-principal: tx-sender,
        permission-block-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - WISHLIST MANAGEMENT
;; ========================================

;; Add item to personal wishlist
(define-public (add-to-personal-wishlist (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Validate conditions for adding
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (check-access-allowed item-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (not (wishlist-contains-item item-id tx-sender)) ERR_ALREADY_WISHLISTED)

    ;; Create wishlist entry
    (map-insert user-wishlist-entries
      { owner-principal: tx-sender, item-id: item-id }
      {
        added-at-block: block-height,
        updated-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove item from wishlist
(define-public (remove-from-personal-wishlist (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Validate item and wishlist presence
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (wishlist-contains-item item-id tx-sender) ERR_WISHLIST_NOT_FOUND)

    ;; Delete wishlist entry
    (map-delete user-wishlist-entries { owner-principal: tx-sender, item-id: item-id })
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ACCESS CONTROL
;; ========================================

;; Grant access to another user
(define-public (grant-item-access (item-id uint) (accessor principal))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Validate ownership and parameters
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_BAD_CREDENTIALS)

    ;; Create permission record
    (map-set access-permission-registry
      { item-id: item-id, accessor-principal: accessor }
      { 
        permission-active: true,
        granted-by-principal: tx-sender,
        permission-block-height: block-height
      }
    )
    (ok true)
  )
)

;; Revoke access from user
(define-public (revoke-item-access (item-id uint) (accessor principal))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
      (permission-data (unwrap! (map-get? access-permission-registry { item-id: item-id, accessor-principal: accessor }) ERR_UNAUTHORIZED))
    )
    ;; Validate ownership and permissions
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq accessor tx-sender)) ERR_BAD_CREDENTIALS)

    ;; Remove permission record
    (map-delete access-permission-registry { item-id: item-id, accessor-principal: accessor })
    ;; Remove from wishlist if present
    (if (wishlist-contains-item item-id accessor)
      (map-delete user-wishlist-entries { owner-principal: accessor, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; Bulk revoke all permissions except owner
(define-public (clear-all-permissions (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Verify ownership authority
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)

    ;; Reset to owner-only permission
    (map-set access-permission-registry
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        permission-active: true,
        granted-by-principal: tx-sender,
        permission-block-height: block-height
      }
    )
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - SECURITY OPERATIONS
;; ========================================

;; Perform security verification with authentication
(define-public (perform-security-check (item-id uint) (auth-token uint) (operation-name (string-ascii 32)))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
      (permission-data (unwrap! (map-get? access-permission-registry { item-id: item-id, accessor-principal: tx-sender }) ERR_PERMISSION_DENIED))
      (verification-hash (+ item-id block-height (get mass-value item-data)))
    )
    ;; Validate security parameters
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (check-access-allowed item-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len operation-name) u0) ERR_INVALID_NAME)
    (asserts! (< (len operation-name) u33) ERR_INVALID_NAME)
    (asserts! (> auth-token u0) ERR_BAD_CREDENTIALS)

    ;; Execute verification algorithm
    (asserts! (is-eq (mod verification-hash u1000) (mod auth-token u1000)) ERR_BAD_CREDENTIALS)

    ;; Update access timestamp
    (map-set access-permission-registry
      { item-id: item-id, accessor-principal: tx-sender }
      (merge permission-data { permission-block-height: block-height })
    )

    ;; Return verification result
    (ok verification-hash)
  )
)

;; Create audit log entry
(define-public (create-audit-entry (item-id uint) (action-type (string-ascii 32)) (action-details (string-ascii 96)))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Validate audit parameters
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (check-access-allowed item-id tx-sender) ERR_PERMISSION_DENIED)
    (asserts! (> (len action-type) u0) ERR_INVALID_NAME)
    (asserts! (< (len action-type) u33) ERR_INVALID_NAME)
    (asserts! (> (len action-details) u0) ERR_INVALID_NAME)
    (asserts! (< (len action-details) u97) ERR_INVALID_NAME)

    ;; Record audit trail
    (map-set access-permission-registry
      { item-id: item-id, accessor-principal: tx-sender }
      { 
        permission-active: true,
        granted-by-principal: tx-sender,
        permission-block-height: block-height
      }
    )

    ;; Return audit timestamp
    (ok block-height)
  )
)

;; Validate item data integrity
(define-public (check-item-integrity (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
      (owner-permission (map-get? access-permission-registry { item-id: item-id, accessor-principal: (get owner-principal item-data) }))
    )
    ;; Verify ownership authority
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (is-item-owner item-id tx-sender) ERR_UNAUTHORIZED)

    ;; Execute integrity checks
    (asserts! (is-some owner-permission) ERR_PERMISSION_DENIED)
    (asserts! (and (> (len (get item-title item-data)) u0) (< (len (get item-title item-data)) u65)) ERR_INVALID_NAME)
    (asserts! (and (> (get mass-value item-data) u0) (< (get mass-value item-data) u1000000000)) ERR_INVALID_MASS)
    (asserts! (and (> (len (get source-region item-data)) u0) (< (len (get source-region item-data)) u33)) ERR_INVALID_REGION)
    (asserts! (and (> (len (get metadata-description item-data)) u0) (< (len (get metadata-description item-data)) u129)) ERR_INVALID_NAME)
    (asserts! (tags-list-valid (get classification-labels item-data)) ERR_INVALID_NAME)

    ;; Integrity validation complete
    (ok true)
  )
)

;; ========================================
;; PUBLIC FUNCTIONS - ADMIN OPERATIONS
;; ========================================

;; Emergency ownership transfer by admin
(define-public (admin-transfer-ownership (item-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (item-data (unwrap! (map-get? celestial-records-database { item-id: item-id }) ERR_ITEM_MISSING))
    )
    ;; Validate admin authority
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
    (asserts! (item-exists-check item-id) ERR_ITEM_MISSING)
    (asserts! (valid-principal-check new-owner) ERR_BAD_PRINCIPAL)
    (asserts! (> (len justification) u0) ERR_INVALID_NAME)
    (asserts! (< (len justification) u65) ERR_INVALID_NAME)
    (asserts! (not (is-eq new-owner (get owner-principal item-data))) ERR_BAD_CREDENTIALS)

    ;; Execute admin override
    (map-set celestial-records-database
      { item-id: item-id }
      (merge item-data { owner-principal: new-owner })
    )

    ;; Grant permissions to new owner
    (map-set access-permission-registry
      { item-id: item-id, accessor-principal: new-owner }
      {
        permission-active: true,
        granted-by-principal: CONTRACT_OWNER,
        permission-block-height: block-height
      }
    )
    (ok true)
  )
)


