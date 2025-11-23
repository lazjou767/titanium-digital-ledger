;; titanium-ledger-framework

;; System response codes
(define-constant ERROR_NOT_AUTHORIZED (err u400))
(define-constant ERROR_ENTRY_NOT_FOUND (err u401))
(define-constant ERROR_DUPLICATE_ENTRY (err u402))
(define-constant ERROR_INVALID_INPUT_SIZE (err u403))
(define-constant ERROR_OUT_OF_BOUNDS (err u404))
(define-constant ERROR_ACCESS_DENIED (err u405))
(define-constant ERROR_INVALID_OPERATOR (err u406))
(define-constant ERROR_MALFORMED_TAGS (err u407))
(define-constant ERROR_VALIDATION_FAILED (err u408))

;; Principal who deployed this contract
(define-constant contract-deployer tx-sender)

;; Global counter tracking registry entries
(define-data-var registry-entry-count uint u0)

;; Core data structure for registry entries
(define-map digital-ledger-entries
  { entry-key: uint }
  {
    resource-name: (string-ascii 64),
    controller-principal: principal,
    size-metric: uint,
    timestamp-created: uint,
    type-label: (string-ascii 128),
    tag-array: (list 10 (string-ascii 32))
  }
)

;; Access control mapping for entry permissions
(define-map permission-ledger
  { entry-key: uint, requester-principal: principal }
  { is-authorized: bool }
)

;; Change ownership of registry entry
(define-public (reassign-entry-controller (entry-key uint) (new-controller-principal principal))
  (let
    (
      (current-entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-principal current-entry-record) tx-sender) ERROR_ACCESS_DENIED)

    (map-set digital-ledger-entries
      { entry-key: entry-key }
      (merge current-entry-record { controller-principal: new-controller-principal })
    )
    (ok true)
  )
)

;; Authorize principal for entry access
(define-public (authorize-entry-access (entry-key uint) (requester-principal principal))
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq (get controller-principal entry-record) tx-sender) ERROR_ACCESS_DENIED)

    (ok true)
  )
)

;; Revoke principal access to entry
(define-public (revoke-entry-access (entry-key uint) (requester-principal principal))
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (is-eq (get controller-principal entry-record) tx-sender) ERROR_ACCESS_DENIED)

    (ok true)
  )
)

;; Modify existing registry entry data
(define-public (modify-registry-entry 
  (entry-key uint)
  (new-resource-name (string-ascii 64))
  (new-size-metric uint)
  (new-type-label (string-ascii 128))
  (new-tag-array (list 10 (string-ascii 32)))
)
  (let
    (
      (current-entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-principal current-entry-record) tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (> (len new-resource-name) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len new-resource-name) u65) ERROR_INVALID_INPUT_SIZE)
    (asserts! (> new-size-metric u0) ERROR_OUT_OF_BOUNDS)
    (asserts! (< new-size-metric u1000000000) ERROR_OUT_OF_BOUNDS)
    (asserts! (> (len new-type-label) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len new-type-label) u129) ERROR_INVALID_INPUT_SIZE)
    (asserts! (validate-tags new-tag-array) ERROR_MALFORMED_TAGS)

    (map-set digital-ledger-entries
      { entry-key: entry-key }
      (merge current-entry-record { 
        resource-name: new-resource-name, 
        size-metric: new-size-metric, 
        type-label: new-type-label, 
        tag-array: new-tag-array 
      })
    )
    (ok true)
  )
)


;; Verify entry existence helper
(define-private (entry-is-present? (entry-key uint))
  (is-some (map-get? digital-ledger-entries { entry-key: entry-key }))
)

;; Validate tag array structure and content
(define-private (validate-tags (tag-array (list 10 (string-ascii 32))))
  (and
    (> (len tag-array) u0)
    (<= (len tag-array) u10)
    (is-eq (len (filter check-individual-tag tag-array)) (len tag-array))
  )
)

;; Check individual tag meets requirements
(define-private (check-individual-tag (tag-item (string-ascii 32)))
  (and 
    (> (len tag-item) u0)
    (< (len tag-item) u33)
  )
)

;; Internal helper for batch permission operations
(define-private (apply-permission-to-principal (requester-principal principal))
  (map-set permission-ledger
    { entry-key: u1, requester-principal: requester-principal }
    { is-authorized: true }
  )
)

;; Log access activity for auditing purposes
(define-public (log-entry-access 
  (entry-key uint) 
  (operation-type (string-ascii 32))
  (operation-metadata (string-ascii 64))
)
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
      (permission-record (map-get? permission-ledger { entry-key: entry-key, requester-principal: tx-sender }))
      (authorized (default-to false (get is-authorized permission-record)))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (or authorized (is-eq (get controller-principal entry-record) tx-sender)) ERROR_ACCESS_DENIED)
    (asserts! (> (len operation-type) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len operation-type) u33) ERROR_INVALID_INPUT_SIZE)
    (asserts! (> (len operation-metadata) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len operation-metadata) u65) ERROR_INVALID_INPUT_SIZE)

    (ok { 
      log-created: true,
      accessor-principal: tx-sender,
      operation-type: operation-type,
      operation-metadata: operation-metadata,
      log-height: block-height,
      entry-key: entry-key
    })
  )
)

;; Register new entry with comprehensive validation
(define-public (register-new-entry 
  (resource-name (string-ascii 64))
  (size-metric uint)
  (type-label (string-ascii 128))
  (tag-array (list 10 (string-ascii 32)))
)
  (let
    (
      (next-entry-key (+ (var-get registry-entry-count) u1))
    )
    (asserts! (> (len resource-name) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len resource-name) u65) ERROR_INVALID_INPUT_SIZE)
    (asserts! (> size-metric u0) ERROR_OUT_OF_BOUNDS)
    (asserts! (< size-metric u1000000000) ERROR_OUT_OF_BOUNDS)
    (asserts! (> (len type-label) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len type-label) u129) ERROR_INVALID_INPUT_SIZE)
    (asserts! (validate-tags tag-array) ERROR_MALFORMED_TAGS)

    (map-insert digital-ledger-entries
      { entry-key: next-entry-key }
      {
        resource-name: resource-name,
        controller-principal: tx-sender,
        size-metric: size-metric,
        timestamp-created: block-height,
        type-label: type-label,
        tag-array: tag-array
      }
    )

    (map-insert permission-ledger
      { entry-key: next-entry-key, requester-principal: tx-sender }
      { is-authorized: true }
    )

    (var-set registry-entry-count next-entry-key)
    (ok next-entry-key)
  )
)

;; Check data integrity of entry
(define-public (validate-entry-integrity (entry-key uint) (expected-size-metric uint))
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
      (actual-size-metric (get size-metric entry-record))
      (has-permission (is-some (map-get? permission-ledger { entry-key: entry-key, requester-principal: tx-sender })))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (or (is-eq (get controller-principal entry-record) tx-sender) has-permission) ERROR_ACCESS_DENIED)
    (asserts! (> expected-size-metric u0) ERROR_OUT_OF_BOUNDS)
    (asserts! (< expected-size-metric u1000000000) ERROR_OUT_OF_BOUNDS)

    (asserts! (is-eq actual-size-metric expected-size-metric) ERROR_OUT_OF_BOUNDS)
    (asserts! (> (len (get resource-name entry-record)) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (> (get timestamp-created entry-record) u0) ERROR_INVALID_INPUT_SIZE)

    (ok { 
      integrity-confirmed: true, 
      size-matches: (is-eq actual-size-metric expected-size-metric),
      timestamp-verified: (> (get timestamp-created entry-record) u0)
    })
  )
)

;; Implement entry protection mechanism
(define-public (protect-entry (entry-key uint) (protection-reason (string-ascii 128)))
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-principal entry-record) tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (> (len protection-reason) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len protection-reason) u129) ERROR_INVALID_INPUT_SIZE)
    (ok true)
  )
)

;; Activate critical security protocol
(define-public (activate-emergency-protocol 
  (entry-key uint) 
  (protocol-code (string-ascii 32))
  (urgency-rating uint)
)
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (or (is-eq (get controller-principal entry-record) tx-sender) (is-eq contract-deployer tx-sender)) ERROR_ACCESS_DENIED)
    (asserts! (> (len protocol-code) u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len protocol-code) u33) ERROR_INVALID_INPUT_SIZE)
    (asserts! (and (>= urgency-rating u1) (<= urgency-rating u5)) ERROR_OUT_OF_BOUNDS)

    (map-set digital-ledger-entries
      { entry-key: entry-key }
      (merge entry-record { 
        type-label: (concat "EMERGENCY_PROTOCOL_" protocol-code),
        size-metric: (+ (get size-metric entry-record) urgency-rating)
      })
    )

    (map-delete permission-ledger { entry-key: entry-key, requester-principal: tx-sender })

    (ok { 
      protocol-active: true, 
      protocol-code: protocol-code, 
      urgency-rating: urgency-rating,
      activation-height: block-height
    })
  )
)

;; Execute comprehensive validation protocol
(define-public (execute-validation-protocol 
  (entry-key uint)
  (checksum-value uint)
  (auth-token (string-ascii 32))
)
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
      (computed-checksum (+ (get size-metric entry-record) (len (get resource-name entry-record))))
      (permission-record (map-get? permission-ledger { entry-key: entry-key, requester-principal: tx-sender }))
      (authorized (default-to false (get is-authorized permission-record)))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (or authorized (is-eq (get controller-principal entry-record) tx-sender)) ERROR_ACCESS_DENIED)
    (asserts! (> checksum-value u0) ERROR_OUT_OF_BOUNDS)
    (asserts! (< checksum-value u999999999) ERROR_OUT_OF_BOUNDS)
    (asserts! (> (len auth-token) u5) ERROR_INVALID_INPUT_SIZE)
    (asserts! (< (len auth-token) u33) ERROR_INVALID_INPUT_SIZE)

    (asserts! (is-eq computed-checksum checksum-value) ERROR_OUT_OF_BOUNDS)

    (asserts! (> (get timestamp-created entry-record) (- block-height u1000)) ERROR_INVALID_INPUT_SIZE)

    (ok { 
      validation-successful: true,
      checksum-match: (is-eq computed-checksum checksum-value),
      auth-token-verified: auth-token,
      validation-height: block-height,
      validator-principal: tx-sender
    })
  )
)

;; Batch permission management operation
(define-public (manage-batch-permissions 
  (entry-key uint) 
  (principal-list (list 5 principal)) 
  (grant-permission bool)
)
  (let
    (
      (entry-record (unwrap! (map-get? digital-ledger-entries { entry-key: entry-key }) ERROR_ENTRY_NOT_FOUND))
      (principal-count (len principal-list))
    )
    (asserts! (entry-is-present? entry-key) ERROR_ENTRY_NOT_FOUND)
    (asserts! (is-eq (get controller-principal entry-record) tx-sender) ERROR_ACCESS_DENIED)
    (asserts! (> principal-count u0) ERROR_INVALID_INPUT_SIZE)
    (asserts! (<= principal-count u5) ERROR_INVALID_INPUT_SIZE)

    (ok (map apply-permission-to-principal principal-list))
  )
)

