;; progeny-covenant-ledger

;; Core counter for unique identification
(define-data-var entry-counter uint u0)

;; Primary storage structure for heritage entries
(define-map heritage-entries
  { entry-id: uint }
  {
    title-text: (string-ascii 64),
    owner-address: principal,
    numeric-data: uint,
    creation-block: uint,
    region-marker: (string-ascii 32),
    notes-field: (string-ascii 128),
    tags-collection: (list 10 (string-ascii 32))
  }
)

;; Permission tracking for entry access
(define-map access-grants
  { entry-id: uint, accessor: principal }
  { 
    access-allowed: bool,
    authorized-by: principal,
    authorization-block: uint
  }
)

;; User favorites tracking system
(define-map user-favorites
  { user-addr: principal, entry-id: uint }
  {
    saved-at-block: uint,
    last-modified-block: uint
  }
)

;; Error response codes
(define-constant ERROR-NOT-FOUND (err u301))
(define-constant ERROR-ALREADY-EXISTS (err u302))
(define-constant ERROR-INVALID-TITLE (err u303))
(define-constant ERROR-NUMERIC-BOUNDS (err u304))
(define-constant ERROR-NOT-AUTHORIZED (err u305))
(define-constant ERROR-INVALID-REGION (err u306))
(define-constant ERROR-NOT-AVAILABLE (err u307))
(define-constant ERROR-ACCESS-DENIED (err u308))
(define-constant ERROR-INVALID-TOKEN (err u309))
(define-constant ERROR-INVALID-PRINCIPAL (err u310))
(define-constant ERROR-FAVORITE-EXISTS (err u311))
(define-constant ERROR-NO-FAVORITE (err u312))

;; Contract administrator
(define-constant ADMIN-ADDRESS tx-sender)

;; Verification helper for numeric boundaries
(define-private (check-numeric-bounds (val uint))
  (and (> val u0) (< val u1000000000))
)

;; Entry existence verification
(define-private (entry-exists-check (identifier uint))
  (is-some (map-get? heritage-entries { entry-id: identifier }))
)

;; Owner verification for entry
(define-private (verify-ownership (identifier uint) (caller-addr principal))
  (match (map-get? heritage-entries { entry-id: identifier })
    found-entry (is-eq (get owner-address found-entry) caller-addr)
    false
  )
)

;; Principal address validity check
(define-private (valid-principal-check (addr principal))
  (not (is-eq addr 'ST000000000000000000002AMW42H))
)

;; Access permission verification
(define-private (check-access-permission (identifier uint) (accessor-addr principal))
  (match (map-get? access-grants { entry-id: identifier, accessor: accessor-addr })
    found-permission (get access-allowed found-permission)
    false
  )
)

;; Favorite status check
(define-private (check-favorite-status (identifier uint) (user-addr principal))
  (is-some (map-get? user-favorites { user-addr: user-addr, entry-id: identifier }))
)

;; Extract numeric value from entry
(define-private (extract-numeric-value (identifier uint))
  (default-to u0 
    (get numeric-data 
      (map-get? heritage-entries { entry-id: identifier })
    )
  )
)

;; Single tag validation
(define-private (validate-single-tag (tag-item (string-ascii 32)))
  (and 
    (> (len tag-item) u0)
    (< (len tag-item) u33)
  )
)

;; Complete tag list validation
(define-private (validate-tag-collection (tag-items (list 10 (string-ascii 32))))
  (and
    (> (len tag-items) u0)
    (<= (len tag-items) u10)
    (is-eq (len (filter validate-single-tag tag-items)) (len tag-items))
  )
)

;; Primary entry creation function
(define-public (register-new-entry (title-input (string-ascii 64)) 
                                   (numeric-input uint) 
                                   (region-input (string-ascii 32)) 
                                   (notes-input (string-ascii 128)) 
                                   (tags-input (list 10 (string-ascii 32))))
  (let
    (
      (next-identifier (+ (var-get entry-counter) u1))
    )
    (asserts! (> (len title-input) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len title-input) u65) ERROR-INVALID-TITLE)
    (asserts! (check-numeric-bounds numeric-input) ERROR-NUMERIC-BOUNDS)
    (asserts! (> (len region-input) u0) ERROR-INVALID-REGION)
    (asserts! (< (len region-input) u33) ERROR-INVALID-REGION)
    (asserts! (> (len notes-input) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len notes-input) u129) ERROR-INVALID-TITLE)
    (asserts! (validate-tag-collection tags-input) ERROR-INVALID-TITLE)

    (map-insert heritage-entries
      { entry-id: next-identifier }
      {
        title-text: title-input,
        owner-address: tx-sender,
        numeric-data: numeric-input,
        creation-block: block-height,
        region-marker: region-input,
        notes-field: notes-input,
        tags-collection: tags-input
      }
    )

    (map-insert access-grants
      { entry-id: next-identifier, accessor: tx-sender }
      { 
        access-allowed: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )

    (var-set entry-counter next-identifier)
    (ok next-identifier)
  )
)

;; Entry modification function
(define-public (modify-existing-entry (identifier uint) 
                                      (title-input (string-ascii 64)) 
                                      (numeric-input uint) 
                                      (region-input (string-ascii 32)) 
                                      (notes-input (string-ascii 128)) 
                                      (tags-input (list 10 (string-ascii 32))))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (is-eq (get owner-address existing-entry) tx-sender) ERROR-NOT-AUTHORIZED)
    (asserts! (> (len title-input) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len title-input) u65) ERROR-INVALID-TITLE)
    (asserts! (check-numeric-bounds numeric-input) ERROR-NUMERIC-BOUNDS)
    (asserts! (> (len region-input) u0) ERROR-INVALID-REGION)
    (asserts! (< (len region-input) u33) ERROR-INVALID-REGION)
    (asserts! (> (len notes-input) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len notes-input) u129) ERROR-INVALID-TITLE)
    (asserts! (validate-tag-collection tags-input) ERROR-INVALID-TITLE)

    (map-set heritage-entries
      { entry-id: identifier }
      (merge existing-entry { 
        title-text: title-input, 
        numeric-data: numeric-input, 
        region-marker: region-input, 
        notes-field: notes-input, 
        tags-collection: tags-input 
      })
    )
    (ok true)
  )
)

;; Ownership transfer mechanism
(define-public (transfer-ownership-rights (identifier uint) (recipient-addr principal))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (verify-ownership identifier tx-sender) ERROR-NOT-AUTHORIZED)
    (asserts! (not (is-eq recipient-addr tx-sender)) ERROR-INVALID-TOKEN)
    (asserts! (valid-principal-check recipient-addr) ERROR-INVALID-PRINCIPAL)

    (map-set heritage-entries
      { entry-id: identifier }
      (merge existing-entry { owner-address: recipient-addr })
    )

    (map-set access-grants
      { entry-id: identifier, accessor: recipient-addr }
      {
        access-allowed: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Administrative override for ownership
(define-public (admin-override-ownership (identifier uint) 
                                         (recipient-addr principal) 
                                         (reason-text (string-ascii 64)))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
    )
    (asserts! (is-eq tx-sender ADMIN-ADDRESS) ERROR-NOT-AUTHORIZED)
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (valid-principal-check recipient-addr) ERROR-INVALID-PRINCIPAL)
    (asserts! (> (len reason-text) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len reason-text) u65) ERROR-INVALID-TITLE)
    (asserts! (not (is-eq recipient-addr (get owner-address existing-entry))) ERROR-INVALID-TOKEN)

    (map-set heritage-entries
      { entry-id: identifier }
      (merge existing-entry { owner-address: recipient-addr })
    )

    (map-set access-grants
      { entry-id: identifier, accessor: recipient-addr }
      {
        access-allowed: true,
        authorized-by: ADMIN-ADDRESS,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Grant viewing privileges
(define-public (authorize-viewer (identifier uint) (viewer-addr principal))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (verify-ownership identifier tx-sender) ERROR-NOT-AUTHORIZED)
    (asserts! (not (is-eq viewer-addr tx-sender)) ERROR-INVALID-TOKEN)

    (map-set access-grants
      { entry-id: identifier, accessor: viewer-addr }
      { 
        access-allowed: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )
    (ok true)
  )
)

;; Remove viewing privileges
(define-public (revoke-viewer-access (identifier uint) (viewer-addr principal))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
      (existing-permission (unwrap! (map-get? access-grants { entry-id: identifier, accessor: viewer-addr }) ERROR-NOT-AUTHORIZED))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (verify-ownership identifier tx-sender) ERROR-NOT-AUTHORIZED)
    (asserts! (not (is-eq viewer-addr tx-sender)) ERROR-INVALID-TOKEN)

    (map-delete access-grants { entry-id: identifier, accessor: viewer-addr })

    (if (check-favorite-status identifier viewer-addr)
      (map-delete user-favorites { user-addr: viewer-addr, entry-id: identifier })
      true
    )
    (ok true)
  )
)

;; Save entry to favorites
(define-public (save-to-favorites (identifier uint))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (check-access-permission identifier tx-sender) ERROR-ACCESS-DENIED)
    (asserts! (not (check-favorite-status identifier tx-sender)) ERROR-FAVORITE-EXISTS)

    (map-insert user-favorites
      { user-addr: tx-sender, entry-id: identifier }
      {
        saved-at-block: block-height,
        last-modified-block: block-height
      }
    )
    (ok true)
  )
)

;; Security token verification system
(define-public (verify-security-token (identifier uint) 
                                       (token-value uint) 
                                       (operation-name (string-ascii 32)))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
      (existing-permission (unwrap! (map-get? access-grants { entry-id: identifier, accessor: tx-sender }) ERROR-ACCESS-DENIED))
      (computed-hash (+ identifier block-height (get numeric-data existing-entry)))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (check-access-permission identifier tx-sender) ERROR-ACCESS-DENIED)
    (asserts! (> (len operation-name) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len operation-name) u33) ERROR-INVALID-TITLE)
    (asserts! (> token-value u0) ERROR-INVALID-TOKEN)

    (asserts! (is-eq (mod computed-hash u1000) (mod token-value u1000)) ERROR-INVALID-TOKEN)

    (map-set access-grants
      { entry-id: identifier, accessor: tx-sender }
      (merge existing-permission { authorization-block: block-height })
    )

    (ok computed-hash)
  )
)

;; Audit logging mechanism
(define-public (log-audit-event (identifier uint) 
                                (action-type (string-ascii 32)) 
                                (event-metadata (string-ascii 96)))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (check-access-permission identifier tx-sender) ERROR-ACCESS-DENIED)
    (asserts! (> (len action-type) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len action-type) u33) ERROR-INVALID-TITLE)
    (asserts! (> (len event-metadata) u0) ERROR-INVALID-TITLE)
    (asserts! (< (len event-metadata) u97) ERROR-INVALID-TITLE)

    (map-set access-grants
      { entry-id: identifier, accessor: tx-sender }
      { 
        access-allowed: true,
        authorized-by: tx-sender,
        authorization-block: block-height
      }
    )

    (ok block-height)
  )
)

;; Entry integrity validation
(define-public (validate-entry-data (identifier uint))
  (let
    (
      (existing-entry (unwrap! (map-get? heritage-entries { entry-id: identifier }) ERROR-NOT-FOUND))
      (owner-permission (map-get? access-grants { entry-id: identifier, accessor: (get owner-address existing-entry) }))
    )
    (asserts! (entry-exists-check identifier) ERROR-NOT-FOUND)
    (asserts! (verify-ownership identifier tx-sender) ERROR-NOT-AUTHORIZED)

    (asserts! (is-some owner-permission) ERROR-ACCESS-DENIED)
    (asserts! (and (> (len (get title-text existing-entry)) u0) (< (len (get title-text existing-entry)) u65)) ERROR-INVALID-TITLE)
    (asserts! (check-numeric-bounds (get numeric-data existing-entry)) ERROR-NUMERIC-BOUNDS)
    (asserts! (and (> (len (get region-marker existing-entry)) u0) (< (len (get region-marker existing-entry)) u33)) ERROR-INVALID-REGION)
    (asserts! (and (> (len (get notes-field existing-entry)) u0) (< (len (get notes-field existing-entry)) u129)) ERROR-INVALID-TITLE)
    (asserts! (validate-tag-collection (get tags-collection existing-entry)) ERROR-INVALID-TITLE)

    (ok true)
  )
)

