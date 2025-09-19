;; celestial-gem-codex

;; -----------------------------
;; Error Response Definitions
;; -----------------------------
(define-constant ERR-VAULT-EMPTY (err u301))
(define-constant ERR-INVALID-ENERGY (err u304))
(define-constant ERR-ACCESS-DENIED (err u305))
(define-constant ERR-MALFORMED-ID (err u303))
(define-constant ERR-INVALID-TARGET (err u306))
(define-constant ERR-FORBIDDEN-ACTION (err u307))
(define-constant ERR-NO-VIEW-RIGHTS (err u308))
(define-constant ERR-ARTIFACT-EXISTS (err u302))

;; -----------------------------
;; System Configuration
;; -----------------------------
(define-constant VAULT-MASTER tx-sender)

;; -----------------------------
;; Storage Architecture
;; -----------------------------

;; Main artifact storage mapping
(define-map artifact-storage
  { artifact-id: uint }
  {
    identifier: (string-ascii 64),
    guardian: principal,
    energy-level: uint,
    creation-height: uint,
    lore: (string-ascii 128),
    tags: (list 10 (string-ascii 32))
  }
)

;; Access control matrix
(define-map access-matrix
  { artifact-id: uint, watcher: principal }
  { granted: bool }
)

;; Global artifact counter
(define-data-var total-artifacts uint u0)

;; -----------------------------
;; Internal Validation Functions
;; -----------------------------

;; Check if artifact exists in vault
(define-private (artifact-in-vault? (artifact-id uint))
  (is-some (map-get? artifact-storage { artifact-id: artifact-id }))
)

;; Validate single tag format
(define-private (valid-tag? (tag (string-ascii 32)))
  (and 
    (> (len tag) u0)
    (< (len tag) u33)
  )
)

;; Validate complete tag collection
(define-private (valid-tag-collection? (tags (list 10 (string-ascii 32))))
  (and
    (> (len tags) u0)
    (<= (len tags) u10)
    (is-eq (len (filter valid-tag? tags)) (len tags))
  )
)

;; Validate string length constraints
(define-private (check-string-limits (text (string-ascii 64)) (min-len uint) (max-len uint))
  (and 
    (>= (len text) min-len)
    (<= (len text) max-len)
  )
)

;; Verify guardian status
(define-private (is-guardian? (artifact-id uint) (potential-guardian principal))
  (match (map-get? artifact-storage { artifact-id: artifact-id })
    artifact-info (is-eq (get guardian artifact-info) potential-guardian)
    false
  )
)

;; Extract energy level from artifact
(define-private (get-energy-level (artifact-id uint))
  (default-to u0 
    (get energy-level 
      (map-get? artifact-storage { artifact-id: artifact-id })
    )
  )
)

;; Update artifact counter and return new ID
(define-private (increment-artifact-counter)
  (let ((current-count (var-get total-artifacts)))
    (var-set total-artifacts (+ current-count u1))
    (ok current-count)
  )
)

;; -----------------------------
;; Public Interface Functions
;; -----------------------------

;; Create new artifact in vault
(define-public (forge-artifact (identifier (string-ascii 64)) (energy-level uint) (lore (string-ascii 128)) (tags (list 10 (string-ascii 32))))
  (let
    (
      (next-id (+ (var-get total-artifacts) u1))
    )
    ;; Comprehensive input validation
    (asserts! (and (> (len identifier) u0) (< (len identifier) u65)) ERR-MALFORMED-ID)
    (asserts! (and (> energy-level u0) (< energy-level u1000000000)) ERR-INVALID-ENERGY)
    (asserts! (and (> (len lore) u0) (< (len lore) u129)) ERR-MALFORMED-ID)
    (asserts! (valid-tag-collection? tags) ERR-MALFORMED-ID)

    ;; Store artifact data
    (map-insert artifact-storage
      { artifact-id: next-id }
      {
        identifier: identifier,
        guardian: tx-sender,
        energy-level: energy-level,
        creation-height: block-height,
        lore: lore,
        tags: tags
      }
    )

    ;; Grant initial access to creator
    (map-insert access-matrix
      { artifact-id: next-id, watcher: tx-sender }
      { granted: true }
    )

    ;; Update counter
    (var-set total-artifacts next-id)
    (ok next-id)
  )
)

;; Transfer guardianship to new principal
(define-public (transfer-guardianship (artifact-id uint) (new-guardian principal))
  (let
    (
      (artifact-info (unwrap! (map-get? artifact-storage { artifact-id: artifact-id }) ERR-VAULT-EMPTY))
    )
    (asserts! (artifact-in-vault? artifact-id) ERR-VAULT-EMPTY)
    (asserts! (is-eq (get guardian artifact-info) tx-sender) ERR-ACCESS-DENIED)

    ;; Update guardian information
    (map-set artifact-storage
      { artifact-id: artifact-id }
      (merge artifact-info { guardian: new-guardian })
    )
    (ok true)
  )
)

;; Update artifact metadata
(define-public (modify-artifact (artifact-id uint) (new-identifier (string-ascii 64)) (new-energy uint) (new-lore (string-ascii 128)) (new-tags (list 10 (string-ascii 32))))
  (let
    (
      (artifact-info (unwrap! (map-get? artifact-storage { artifact-id: artifact-id }) ERR-VAULT-EMPTY))
    )
    ;; Authorization and validation checks
    (asserts! (artifact-in-vault? artifact-id) ERR-VAULT-EMPTY)
    (asserts! (is-eq (get guardian artifact-info) tx-sender) ERR-ACCESS-DENIED)
    (asserts! (and (> (len new-identifier) u0) (< (len new-identifier) u65)) ERR-MALFORMED-ID)
    (asserts! (and (> new-energy u0) (< new-energy u1000000000)) ERR-INVALID-ENERGY)
    (asserts! (and (> (len new-lore) u0) (< (len new-lore) u129)) ERR-MALFORMED-ID)
    (asserts! (valid-tag-collection? new-tags) ERR-MALFORMED-ID)

    ;; Apply updates
    (map-set artifact-storage
      { artifact-id: artifact-id }
      (merge artifact-info { 
        identifier: new-identifier, 
        energy-level: new-energy, 
        lore: new-lore, 
        tags: new-tags 
      })
    )
    (ok true)
  )
)

;; Remove artifact from vault
(define-public (destroy-artifact (artifact-id uint))
  (let
    (
      (artifact-info (unwrap! (map-get? artifact-storage { artifact-id: artifact-id }) ERR-VAULT-EMPTY))
    )
    (asserts! (artifact-in-vault? artifact-id) ERR-VAULT-EMPTY)
    (asserts! (is-eq (get guardian artifact-info) tx-sender) ERR-ACCESS-DENIED)

    ;; Remove from storage
    (map-delete artifact-storage { artifact-id: artifact-id })
    (ok true)
  )
)

;; Retrieve artifact lore
(define-public (read-artifact-lore (artifact-id uint))
  (let
    (
      (artifact-info (unwrap! (map-get? artifact-storage { artifact-id: artifact-id }) ERR-VAULT-EMPTY))
    )
    (ok (get lore artifact-info))
  )
)

;; Check watcher access permissions
(define-public (check-watcher-access (artifact-id uint) (watcher principal))
  (let
    (
      (access-info (map-get? access-matrix { artifact-id: artifact-id, watcher: watcher }))
    )
    (ok (is-some access-info))
  )
)

;; Count artifact tags
(define-public (count-artifact-tags (artifact-id uint))
  (let
    (
      (artifact-info (unwrap! (map-get? artifact-storage { artifact-id: artifact-id }) ERR-VAULT-EMPTY))
    )
    (ok (len (get tags artifact-info)))
  )
)

;; Validate identifier format
(define-public (check-identifier-format (identifier (string-ascii 64)))
  (ok (and (> (len identifier) u0) (<= (len identifier) u64)))
)

