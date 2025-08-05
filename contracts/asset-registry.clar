;; ===========================================
;; SIMPLE ASSET REGISTRY CONTRACT
;; ===========================================
;; A comprehensive digital ownership record system for valuable items
;; Features: Asset registration, ownership transfers, history tracking, and insurance integration

;; ===========================================
;; CONSTANTS
;; ===========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_ASSET_NOT_FOUND (err u101))
(define-constant ERR_ASSET_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_OWNER (err u103))
(define-constant ERR_INVALID_TRANSFER (err u104))
(define-constant ERR_INSURANCE_ALREADY_ACTIVE (err u105))
(define-constant ERR_NO_ACTIVE_INSURANCE (err u106))
(define-constant ERR_INVALID_AMOUNT (err u107))

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var next-asset-id uint u1)
(define-data-var contract-active bool true)

;; ===========================================
;; DATA MAPS
;; ===========================================

;; Core asset registry
(define-map assets
  { asset-id: uint }
  {
    name: (string-ascii 100),
    description: (string-ascii 500),
    category: (string-ascii 50),
    estimated-value: uint,
    owner: principal,
    created-at: uint,
    last-updated: uint,
    status: (string-ascii 20)
  }
)

;; Asset metadata for additional properties
(define-map asset-metadata
  { asset-id: uint, key: (string-ascii 50) }
  { value: (string-ascii 200) }
)

;; Transfer history tracking
(define-map transfer-history
  { asset-id: uint, transfer-id: uint }
  {
    from-owner: principal,
    to-owner: principal,
    transfer-date: uint,
    transfer-reason: (string-ascii 200),
    verification-hash: (optional (buff 32))
  }
)

;; Track number of transfers per asset
(define-map asset-transfer-count
  { asset-id: uint }
  { count: uint }
)

;; Insurance integration
(define-map asset-insurance
  { asset-id: uint }
  {
    provider: principal,
    policy-number: (string-ascii 100),
    coverage-amount: uint,
    premium: uint,
    start-date: uint,
    end-date: uint,
    status: (string-ascii 20)
  }
)

;; Authorized registrars (can register assets on behalf of others)
(define-map authorized-registrars
  { registrar: principal }
  { authorized: bool, authorized-at: uint }
)

;; ===========================================
;; PRIVATE FUNCTIONS
;; ===========================================

(define-private (is-contract-owner (caller principal))
  (is-eq caller CONTRACT_OWNER)
)

(define-private (is-asset-owner (asset-id uint) (caller principal))
  (match (map-get? assets { asset-id: asset-id })
    asset (is-eq (get owner asset) caller)
    false
  )
)

(define-private (is-authorized-registrar (caller principal))
  (default-to false (get authorized (map-get? authorized-registrars { registrar: caller })))
)

(define-private (increment-transfer-count (asset-id uint))
  (let ((current-count (default-to u0 (get count (map-get? asset-transfer-count { asset-id: asset-id })))))
    (map-set asset-transfer-count
      { asset-id: asset-id }
      { count: (+ current-count u1) }
    )
    (+ current-count u1)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - ASSET MANAGEMENT
;; ===========================================

;; Register a new asset
(define-public (register-asset
  (name (string-ascii 100))
  (description (string-ascii 500))
  (category (string-ascii 50))
  (estimated-value uint)
  (owner principal))
  (let ((asset-id (var-get next-asset-id))
        (current-block burn-block-height))
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (> estimated-value u0) ERR_INVALID_AMOUNT)
    (asserts! (or (is-eq tx-sender owner)
                  (is-authorized-registrar tx-sender)
                  (is-contract-owner tx-sender)) ERR_UNAUTHORIZED)

    ;; Create the asset record
    (map-set assets
      { asset-id: asset-id }
      {
        name: name,
        description: description,
        category: category,
        estimated-value: estimated-value,
        owner: owner,
        created-at: current-block,
        last-updated: current-block,
        status: "active"
      }
    )

    ;; Initialize transfer count
    (map-set asset-transfer-count
      { asset-id: asset-id }
      { count: u0 }
    )

    ;; Increment next asset ID
    (var-set next-asset-id (+ asset-id u1))

    (print {
      event: "asset-registered",
      asset-id: asset-id,
      name: name,
      owner: owner,
      block-height: current-block
    })

    (ok asset-id)
  )
)

;; Transfer asset ownership
(define-public (transfer-asset
  (asset-id uint)
  (new-owner principal)
  (transfer-reason (string-ascii 200))
  (verification-hash (optional (buff 32))))
  (let ((asset (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
        (current-block burn-block-height)
        (transfer-id (increment-transfer-count asset-id)))

    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (not (is-eq (get owner asset) new-owner)) ERR_INVALID_TRANSFER)

    ;; Record transfer in history
    (map-set transfer-history
      { asset-id: asset-id, transfer-id: transfer-id }
      {
        from-owner: (get owner asset),
        to-owner: new-owner,
        transfer-date: current-block,
        transfer-reason: transfer-reason,
        verification-hash: verification-hash
      }
    )

    ;; Update asset ownership
    (map-set assets
      { asset-id: asset-id }
      (merge asset {
        owner: new-owner,
        last-updated: current-block
      })
    )

    (print {
      event: "asset-transferred",
      asset-id: asset-id,
      from-owner: (get owner asset),
      to-owner: new-owner,
      transfer-id: transfer-id,
      block-height: current-block
    })

    (ok transfer-id)
  )
)

;; Update asset information (owner only)
(define-public (update-asset
  (asset-id uint)
  (name (optional (string-ascii 100)))
  (description (optional (string-ascii 500)))
  (category (optional (string-ascii 50)))
  (estimated-value (optional uint)))
  (let ((asset (unwrap! (map-get? assets { asset-id: asset-id }) ERR_ASSET_NOT_FOUND))
        (current-block burn-block-height))

    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)

    ;; Update asset with new values where provided
    (map-set assets
      { asset-id: asset-id }
      {
        name: (default-to (get name asset) name),
        description: (default-to (get description asset) description),
        category: (default-to (get category asset) category),
        estimated-value: (default-to (get estimated-value asset) estimated-value),
        owner: (get owner asset),
        created-at: (get created-at asset),
        last-updated: current-block,
        status: (get status asset)
      }
    )

    (print {
      event: "asset-updated",
      asset-id: asset-id,
      updated-by: tx-sender,
      block-height: current-block
    })

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - METADATA MANAGEMENT
;; ===========================================

;; Add custom metadata to an asset
(define-public (set-asset-metadata
  (asset-id uint)
  (key (string-ascii 50))
  (value (string-ascii 200)))
  (begin
    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? assets { asset-id: asset-id })) ERR_ASSET_NOT_FOUND)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)

    (map-set asset-metadata
      { asset-id: asset-id, key: key }
      { value: value }
    )

    (print {
      event: "metadata-set",
      asset-id: asset-id,
      key: key,
      set-by: tx-sender
    })

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - INSURANCE INTEGRATION
;; ===========================================

;; Add insurance policy to an asset
(define-public (add-insurance
  (asset-id uint)
  (provider principal)
  (policy-number (string-ascii 100))
  (coverage-amount uint)
  (premium uint)
  (duration-blocks uint))
  (let ((current-block burn-block-height)
        (end-block (+ current-block duration-blocks)))

    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-some (map-get? assets { asset-id: asset-id })) ERR_ASSET_NOT_FOUND)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-none (map-get? asset-insurance { asset-id: asset-id })) ERR_INSURANCE_ALREADY_ACTIVE)
    (asserts! (> coverage-amount u0) ERR_INVALID_AMOUNT)
    (asserts! (> duration-blocks u0) ERR_INVALID_AMOUNT)

    (map-set asset-insurance
      { asset-id: asset-id }
      {
        provider: provider,
        policy-number: policy-number,
        coverage-amount: coverage-amount,
        premium: premium,
        start-date: current-block,
        end-date: end-block,
        status: "active"
      }
    )

    (print {
      event: "insurance-added",
      asset-id: asset-id,
      provider: provider,
      coverage-amount: coverage-amount,
      block-height: current-block
    })

    (ok true)
  )
)

;; Cancel insurance policy
(define-public (cancel-insurance (asset-id uint))
  (let ((insurance (unwrap! (map-get? asset-insurance { asset-id: asset-id }) ERR_NO_ACTIVE_INSURANCE)))

    (asserts! (var-get contract-active) ERR_UNAUTHORIZED)
    (asserts! (is-asset-owner asset-id tx-sender) ERR_UNAUTHORIZED)
    (asserts! (is-eq (get status insurance) "active") ERR_NO_ACTIVE_INSURANCE)

    (map-set asset-insurance
      { asset-id: asset-id }
      (merge insurance { status: "cancelled" })
    )

    (print {
      event: "insurance-cancelled",
      asset-id: asset-id,
      cancelled-by: tx-sender
    })

    (ok true)
  )
)

;; ===========================================
;; PUBLIC FUNCTIONS - ADMINISTRATIVE
;; ===========================================

;; Authorize a registrar (contract owner only)
(define-public (authorize-registrar (registrar principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)

    (map-set authorized-registrars
      { registrar: registrar }
      { authorized: true, authorized-at: burn-block-height }
    )

    (print {
      event: "registrar-authorized",
      registrar: registrar,
      authorized-by: tx-sender
    })

    (ok true)
  )
)

;; Revoke registrar authorization (contract owner only)
(define-public (revoke-registrar (registrar principal))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)

    (map-delete authorized-registrars { registrar: registrar })

    (print {
      event: "registrar-revoked",
      registrar: registrar,
      revoked-by: tx-sender
    })

    (ok true)
  )
)

;; Emergency pause/unpause contract (contract owner only)
(define-public (set-contract-status (active bool))
  (begin
    (asserts! (is-contract-owner tx-sender) ERR_UNAUTHORIZED)

    (var-set contract-active active)

    (print {
      event: "contract-status-changed",
      active: active,
      changed-by: tx-sender
    })

    (ok true)
  )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

;; Get asset details
(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

;; Get asset metadata
(define-read-only (get-asset-metadata (asset-id uint) (key (string-ascii 50)))
  (map-get? asset-metadata { asset-id: asset-id, key: key })
)

;; Get transfer history for an asset
(define-read-only (get-transfer-history (asset-id uint) (transfer-id uint))
  (map-get? transfer-history { asset-id: asset-id, transfer-id: transfer-id })
)

;; Get total number of transfers for an asset
(define-read-only (get-transfer-count (asset-id uint))
  (default-to u0 (get count (map-get? asset-transfer-count { asset-id: asset-id })))
)

;; Get insurance details for an asset
(define-read-only (get-asset-insurance (asset-id uint))
  (map-get? asset-insurance { asset-id: asset-id })
)

;; Check if insurance is active
(define-read-only (is-insurance-active (asset-id uint))
  (match (map-get? asset-insurance { asset-id: asset-id })
    insurance (and
                (is-eq (get status insurance) "active")
                (> (get end-date insurance) burn-block-height))
    false
  )
)

;; Check if principal is authorized registrar
(define-read-only (is-registrar-authorized (registrar principal))
  (is-authorized-registrar registrar)
)

;; Get next asset ID
(define-read-only (get-next-asset-id)
  (var-get next-asset-id)
)

;; Get contract status
(define-read-only (get-contract-status)
  {
    active: (var-get contract-active),
    owner: CONTRACT_OWNER,
    next-asset-id: (var-get next-asset-id)
  }
)

;; Verify asset ownership
(define-read-only (verify-ownership (asset-id uint) (claimed-owner principal))
  (match (map-get? assets { asset-id: asset-id })
    asset (is-eq (get owner asset) claimed-owner)
    false
  )
)
