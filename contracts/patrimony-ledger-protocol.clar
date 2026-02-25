;; patrimony-ledger


;; Contract deployer principal
(define-constant SUPREME_ADMINISTRATOR tx-sender)

;; Total item counter
(define-data-var item-count-global uint u0)

;; Watcher registration storage
(define-map watcher-registry
  { watcher-principal: principal, item-id: uint }
  {
    registration-block: uint,
    last-update-block: uint
  }
)

;; Primary item data storage
(define-map item-repository
  { item-id: uint }
  {
    item-name: (string-ascii 64),
    owner-principal: principal,
    quantity-amount: uint,
    created-at-block: uint,
    region-code: (string-ascii 32),
    details-text: (string-ascii 128),
    category-tags: (list 10 (string-ascii 32))
  }
)

;; Status indicators
(define-constant STATUS_ITEM_MISSING (err u301))
(define-constant STATUS_ITEM_DUPLICATE (err u302))
(define-constant STATUS_NAME_FAILURE (err u303))
(define-constant STATUS_QUANTITY_ERROR (err u304))
(define-constant STATUS_OWNER_MISMATCH (err u305))
(define-constant STATUS_REGION_ERROR (err u306))
(define-constant STATUS_ACTION_DENIED (err u307))
(define-constant STATUS_ACCESS_DENIED (err u308))
(define-constant STATUS_VERIFICATION_FAIL (err u309))
(define-constant STATUS_PRINCIPAL_ERROR (err u310))
(define-constant STATUS_WATCH_DUPLICATE (err u311))
(define-constant STATUS_WATCH_MISSING (err u312))

;; Storage for item access permissions
(define-map access-control-ledger
  { item-id: uint, watcher-principal: principal }
  { 
    access-granted: bool,
    granted-by-principal: principal,
    granted-at-block: uint
  }
)

;; Check if item exists in repository
(define-private (item-present (item-id uint))
  (is-some (map-get? item-repository { item-id: item-id }))
)

;; Verify owner authorization
(define-private (confirm-ownership (item-id uint) (addr principal))
  (match (map-get? item-repository { item-id: item-id })
    item-data (is-eq (get owner-principal item-data) addr)
    false
  )
)

;; Check watcher access rights
(define-private (confirm-watcher-access (item-id uint) (addr principal))
  (match (map-get? access-control-ledger { item-id: item-id, watcher-principal: addr })
    access-data (get access-granted access-data)
    false
  )
)

;; Check watcher registration status
(define-private (confirm-watcher-registered (item-id uint) (addr principal))
  (is-some (map-get? watcher-registry { watcher-principal: addr, item-id: item-id }))
)

;; Validate single category tag
(define-private (check-tag-valid (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate category tags list
(define-private (check-tags-list (tags-list (list 10 (string-ascii 32))))
  (and
    (> (len tags-list) u0)
    (<= (len tags-list) u10)
    (is-eq (len (filter check-tag-valid tags-list)) (len tags-list))
  )
)

;; Validate principal address format
(define-private (check-principal-valid (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Register new item in system
(define-public (create-item-record (name (string-ascii 64)) (quantity uint) (region (string-ascii 32)) 
                                    (details (string-ascii 128)) (categories (list 10 (string-ascii 32))))
  (let
    (
      (next-item-id (+ (var-get item-count-global) u1))
    )
    (asserts! (> (len name) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len name) u65) STATUS_NAME_FAILURE)
    (asserts! (> quantity u0) STATUS_QUANTITY_ERROR)
    (asserts! (< quantity u1000000000) STATUS_QUANTITY_ERROR)
    (asserts! (> (len region) u0) STATUS_REGION_ERROR)
    (asserts! (< (len region) u33) STATUS_REGION_ERROR)
    (asserts! (> (len details) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len details) u129) STATUS_NAME_FAILURE)
    (asserts! (check-tags-list categories) STATUS_NAME_FAILURE)

    (map-insert item-repository
      { item-id: next-item-id }
      {
        item-name: name,
        owner-principal: tx-sender,
        quantity-amount: quantity,
        created-at-block: block-height,
        region-code: region,
        details-text: details,
        category-tags: categories
      }
    )

    (map-insert access-control-ledger
      { item-id: next-item-id, watcher-principal: tx-sender }
      { 
        access-granted: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )
    (var-set item-count-global next-item-id)
    (ok next-item-id)
  )
)

;; Modify existing item data
(define-public (modify-item-record (item-id uint) (name (string-ascii 64)) (quantity uint) 
                                    (region (string-ascii 32)) (details (string-ascii 128)) 
                                    (categories (list 10 (string-ascii 32))))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (is-eq (get owner-principal item-data) tx-sender) STATUS_OWNER_MISMATCH)
    (asserts! (> (len name) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len name) u65) STATUS_NAME_FAILURE)
    (asserts! (> quantity u0) STATUS_QUANTITY_ERROR)
    (asserts! (< quantity u1000000000) STATUS_QUANTITY_ERROR)
    (asserts! (> (len region) u0) STATUS_REGION_ERROR)
    (asserts! (< (len region) u33) STATUS_REGION_ERROR)
    (asserts! (> (len details) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len details) u129) STATUS_NAME_FAILURE)
    (asserts! (check-tags-list categories) STATUS_NAME_FAILURE)

    (map-set item-repository
      { item-id: item-id }
      (merge item-data { 
        item-name: name, 
        quantity-amount: quantity, 
        region-code: region, 
        details-text: details, 
        category-tags: categories 
      })
    )
    (ok true)
  )
)

;; Transfer item ownership
(define-public (reassign-item-owner (item-id uint) (new-owner principal))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-ownership item-id tx-sender) STATUS_OWNER_MISMATCH)
    (asserts! (not (is-eq new-owner tx-sender)) STATUS_VERIFICATION_FAIL)
    (asserts! (check-principal-valid new-owner) STATUS_PRINCIPAL_ERROR)

    (map-set item-repository
      { item-id: item-id }
      (merge item-data { owner-principal: new-owner })
    )

    (map-set access-control-ledger
      { item-id: item-id, watcher-principal: new-owner }
      {
        access-granted: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Administrative ownership override
(define-public (force-ownership-change (item-id uint) (new-owner principal) (justification (string-ascii 64)))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
    )
    (asserts! (is-eq tx-sender SUPREME_ADMINISTRATOR) STATUS_OWNER_MISMATCH)
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (check-principal-valid new-owner) STATUS_PRINCIPAL_ERROR)
    (asserts! (> (len justification) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len justification) u65) STATUS_NAME_FAILURE)
    (asserts! (not (is-eq new-owner (get owner-principal item-data))) STATUS_VERIFICATION_FAIL)

    (map-set item-repository
      { item-id: item-id }
      (merge item-data { owner-principal: new-owner })
    )

    (map-set access-control-ledger
      { item-id: item-id, watcher-principal: new-owner }
      {
        access-granted: true,
        granted-by-principal: SUPREME_ADMINISTRATOR,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Grant watcher access permission
(define-public (authorize-watcher (item-id uint) (watcher principal))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-ownership item-id tx-sender) STATUS_OWNER_MISMATCH)
    (asserts! (not (is-eq watcher tx-sender)) STATUS_VERIFICATION_FAIL)

    (map-set access-control-ledger
      { item-id: item-id, watcher-principal: watcher }
      { 
        access-granted: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )
    (ok true)
  )
)

;; Revoke watcher access permission
(define-public (deauthorize-watcher (item-id uint) (watcher principal))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
      (access-data (unwrap! (map-get? access-control-ledger { item-id: item-id, watcher-principal: watcher }) STATUS_OWNER_MISMATCH))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-ownership item-id tx-sender) STATUS_OWNER_MISMATCH)
    (asserts! (not (is-eq watcher tx-sender)) STATUS_VERIFICATION_FAIL)

    (map-delete access-control-ledger { item-id: item-id, watcher-principal: watcher })
    (if (confirm-watcher-registered item-id watcher)
      (map-delete watcher-registry { watcher-principal: watcher, item-id: item-id })
      true
    )
    (ok true)
  )
)

;; Register as watcher for item
(define-public (enroll-as-watcher (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-watcher-access item-id tx-sender) STATUS_ACCESS_DENIED)
    (asserts! (not (confirm-watcher-registered item-id tx-sender)) STATUS_WATCH_DUPLICATE)

    (map-insert watcher-registry
      { watcher-principal: tx-sender, item-id: item-id }
      {
        registration-block: block-height,
        last-update-block: block-height
      }
    )
    (ok true)
  )
)

;; Verify item data integrity
(define-public (perform-integrity-check (item-id uint))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
      (owner-access (map-get? access-control-ledger { item-id: item-id, watcher-principal: (get owner-principal item-data) }))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-ownership item-id tx-sender) STATUS_OWNER_MISMATCH)

    (asserts! (is-some owner-access) STATUS_ACCESS_DENIED)
    (asserts! (and (> (len (get item-name item-data)) u0) (< (len (get item-name item-data)) u65)) STATUS_NAME_FAILURE)
    (asserts! (and (> (get quantity-amount item-data) u0) (< (get quantity-amount item-data) u1000000000)) STATUS_QUANTITY_ERROR)
    (asserts! (and (> (len (get region-code item-data)) u0) (< (len (get region-code item-data)) u33)) STATUS_REGION_ERROR)
    (asserts! (and (> (len (get details-text item-data)) u0) (< (len (get details-text item-data)) u129)) STATUS_NAME_FAILURE)
    (asserts! (check-tags-list (get category-tags item-data)) STATUS_NAME_FAILURE)

    (ok true)
  )
)

;; Execute authentication verification process
(define-public (run-auth-protocol (item-id uint) (verification-code uint) (operation-name (string-ascii 32)))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
      (access-data (unwrap! (map-get? access-control-ledger { item-id: item-id, watcher-principal: tx-sender }) STATUS_ACCESS_DENIED))
      (computed-hash (+ item-id block-height (get quantity-amount item-data)))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-watcher-access item-id tx-sender) STATUS_ACCESS_DENIED)
    (asserts! (> (len operation-name) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len operation-name) u33) STATUS_NAME_FAILURE)
    (asserts! (> verification-code u0) STATUS_VERIFICATION_FAIL)

    (asserts! (is-eq (mod computed-hash u1000) (mod verification-code u1000)) STATUS_VERIFICATION_FAIL)

    (map-set access-control-ledger
      { item-id: item-id, watcher-principal: tx-sender }
      (merge access-data { granted-at-block: block-height })
    )

    (ok computed-hash)
  )
)

;; Generate audit log entry
(define-public (log-audit-event (item-id uint) (event-type (string-ascii 32)) (event-description (string-ascii 96)))
  (let
    (
      (item-data (unwrap! (map-get? item-repository { item-id: item-id }) STATUS_ITEM_MISSING))
    )
    (asserts! (item-present item-id) STATUS_ITEM_MISSING)
    (asserts! (confirm-watcher-access item-id tx-sender) STATUS_ACCESS_DENIED)
    (asserts! (> (len event-type) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len event-type) u33) STATUS_NAME_FAILURE)
    (asserts! (> (len event-description) u0) STATUS_NAME_FAILURE)
    (asserts! (< (len event-description) u97) STATUS_NAME_FAILURE)

    (map-set access-control-ledger
      { item-id: item-id, watcher-principal: tx-sender }
      { 
        access-granted: true,
        granted-by-principal: tx-sender,
        granted-at-block: block-height
      }
    )

    (ok block-height)
  )
)


