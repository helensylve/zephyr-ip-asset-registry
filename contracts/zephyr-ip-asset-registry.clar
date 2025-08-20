;; Zephyr Intellectual Asset Registry

;; Administrative Configuration
(define-constant PROTOCOL_STEWARD tx-sender)

;; Error Response Definitions
(define-constant ERR_FORBIDDEN_ACTION (err u300))
(define-constant ERR_MANUSCRIPT_NOT_FOUND (err u301))
(define-constant ERR_DUPLICATE_MANUSCRIPT (err u302))
(define-constant ERR_INVALID_TITLE_FORMAT (err u303))
(define-constant ERR_INVALID_DOCUMENT_SIZE (err u304))
(define-constant ERR_PERMISSION_DENIED (err u305))

;; Document Tracking State
(define-data-var manuscript-counter uint u0)

;; Core Data Storage Maps
(define-map manuscript-repository
  { document-key: uint }
  {
    document-title: (string-ascii 80),
    manuscript-creator: principal,
    document-byte-size: uint,
    registration-height: uint,
    content-summary: (string-ascii 256),
    topic-tags: (list 8 (string-ascii 40))
  }
)

(define-map researcher-permissions
  { document-key: uint, scholar: principal }
  { viewing-authorized: bool }
)

;; Document Existence Verification Functions

(define-private (manuscript-registered-check (document-key uint))
  (is-some (map-get? manuscript-repository { document-key: document-key }))
)

(define-private (verify-document-author (document-key uint) (creator principal))
  (match (map-get? manuscript-repository { document-key: document-key })
    manuscript-info (is-eq (get manuscript-creator manuscript-info) creator)
    false
  )
)

(define-private (extract-document-size (document-key uint))
  (default-to u0 
    (get document-byte-size 
      (map-get? manuscript-repository { document-key: document-key })
    )
  )
)

;; Tag Validation System

(define-private (validate-single-tag (tag (string-ascii 40)))
  (and 
    (> (len tag) u0)
    (< (len tag) u41)
  )
)

(define-private (validate-tag-collection (tags (list 8 (string-ascii 40))))
  (and
    (> (len tags) u0)
    (<= (len tags) u8)
    (is-eq (len (filter validate-single-tag tags)) (len tags))
  )
)

;; Primary Document Registration Interface

(define-public (archive-new-manuscript (title (string-ascii 80)) (byte-size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (let
    (
      (new-document-key (+ (var-get manuscript-counter) u1))
    )
    ;; Title validation constraints
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)

    ;; Size boundary validation
    (asserts! (> byte-size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< byte-size u2000000000) ERR_INVALID_DOCUMENT_SIZE)

    ;; Summary length constraints
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)

    ;; Tag format verification
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Repository entry creation
    (map-insert manuscript-repository
      { document-key: new-document-key }
      {
        document-title: title,
        manuscript-creator: tx-sender,
        document-byte-size: byte-size,
        registration-height: block-height,
        content-summary: summary,
        topic-tags: tags
      }
    )

    ;; Creator access permission setup
    (map-insert researcher-permissions
      { document-key: new-document-key, scholar: tx-sender }
      { viewing-authorized: true }
    )

    ;; Counter increment
    (var-set manuscript-counter new-document-key)
    (ok new-document-key)
  )
)

;; Secondary Registration Method

(define-public (register-scientific-paper (title (string-ascii 80)) (size uint) (abstract (string-ascii 256)) (keywords (list 8 (string-ascii 40))))
  (let
    (
      (paper-id (+ (var-get manuscript-counter) u1))
    )
    ;; Input validation block
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len abstract) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len abstract) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection keywords) ERR_INVALID_TITLE_FORMAT)

    ;; Store paper metadata in catalog
    (map-insert manuscript-repository
      { document-key: paper-id }
      {
        document-title: title,
        manuscript-creator: tx-sender,
        document-byte-size: size,
        registration-height: block-height,
        content-summary: abstract,
        topic-tags: keywords
      }
    )

    ;; Grant initial access permission to author
    (map-insert researcher-permissions
      { document-key: paper-id, scholar: tx-sender }
      { viewing-authorized: true }
    )

    ;; Update global sequence number
    (var-set manuscript-counter paper-id)
    (ok paper-id)
  )
)

;; Alternative Implementation Path

(define-public (catalog-new-paper (title (string-ascii 80)) (size uint) (abstract (string-ascii 256)) (keywords (list 8 (string-ascii 40))))
  (let
    (
      (paper-id (+ (var-get manuscript-counter) u1))
    )
    ;; Comprehensive validation suite
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len abstract) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len abstract) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection keywords) ERR_INVALID_TITLE_FORMAT)

    ;; Register paper in scientific database
    (map-insert manuscript-repository
      { document-key: paper-id }
      {
        document-title: title,
        manuscript-creator: tx-sender,
        document-byte-size: size,
        registration-height: block-height,
        content-summary: abstract,
        topic-tags: keywords
      }
    )

    ;; Configure initial access permissions
    (map-insert researcher-permissions
      { document-key: paper-id, scholar: tx-sender }
      { viewing-authorized: true }
    )

    ;; Update global sequence counter
    (var-set manuscript-counter paper-id)
    (ok paper-id)
  )
)

;; Document Information Retrieval Functions

(define-public (fetch-manuscript-essentials (document-key uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return core document information
    (ok {
      document-title: (get document-title manuscript-info),
      manuscript-creator: (get manuscript-creator manuscript-info),
      document-byte-size: (get document-byte-size manuscript-info)
    })
  )
)

(define-public (retrieve-paper-basic (paper-id uint))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return essential information only
    (ok {
      paper-title: (get document-title paper-data),
      paper-author: (get manuscript-creator paper-data),
      paper-size: (get document-byte-size paper-data)
    })
  )
)

;; Manuscript Summary Extraction

(define-public (extract-content-summary (document-key uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get content-summary manuscript-info))
  )
)

(define-public (retrieve-paper-abstract (paper-id uint))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    (ok (get content-summary paper-data))
  )
)

;; Minimal Data Retrieval Functions

(define-public (get-manuscript-minimal (document-key uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return identification essentials only
    (ok {
      document-title: (get document-title manuscript-info),
      manuscript-creator: (get manuscript-creator manuscript-info)
    })
  )
)

(define-public (retrieve-paper-minimal (paper-id uint))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Return only paper identification essentials for maximum efficiency
    (ok {
      paper-title: (get document-title paper-data),
      paper-author: (get manuscript-creator paper-data)
    })
  )
)

;; Document Metadata Modification System

(define-public (modify-manuscript-details (document-key uint) (updated-title (string-ascii 80)) (updated-size uint) (updated-summary (string-ascii 256)) (updated-tags (list 8 (string-ascii 40))))
  (let
    (
      (current-manuscript (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Existence verification
    (asserts! (manuscript-registered-check document-key) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Authority verification
    (asserts! (is-eq (get manuscript-creator current-manuscript) tx-sender) ERR_PERMISSION_DENIED)

    ;; Updated field validation
    (asserts! (> (len updated-title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len updated-title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> updated-size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< updated-size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len updated-summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len updated-summary) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection updated-tags) ERR_INVALID_TITLE_FORMAT)

    ;; Apply modifications while preserving core fields
    (map-set manuscript-repository
      { document-key: document-key }
      (merge current-manuscript { 
        document-title: updated-title, 
        document-byte-size: updated-size, 
        content-summary: updated-summary, 
        topic-tags: updated-tags 
      })
    )
    (ok true)
  )
)

(define-public (update-paper-metadata (paper-id uint) (revised-title (string-ascii 80)) (revised-size uint) (revised-abstract (string-ascii 256)) (revised-keywords (list 8 (string-ascii 40))))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Verify the paper exists in registry
    (asserts! (manuscript-registered-check paper-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Confirm requester is the original author
    (asserts! (is-eq (get manuscript-creator paper-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Validate updated metadata fields
    (asserts! (> (len revised-title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len revised-title) u81) ERR_INVALID_TITLE_FORMAT)
    (asserts! (> revised-size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< revised-size u2000000000) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (> (len revised-abstract) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len revised-abstract) u257) ERR_INVALID_TITLE_FORMAT)
    (asserts! (validate-tag-collection revised-keywords) ERR_INVALID_TITLE_FORMAT)

    ;; Apply metadata updates while preserving immutable fields
    (map-set manuscript-repository
      { document-key: paper-id }
      (merge paper-data { 
        document-title: revised-title, 
        document-byte-size: revised-size, 
        content-summary: revised-abstract, 
        topic-tags: revised-keywords 
      })
    )
    (ok true)
  )
)

;; Document Removal Operations

(define-public (remove-manuscript-entry (document-key uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Existence check
    (asserts! (manuscript-registered-check document-key) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Authority check
    (asserts! (is-eq (get manuscript-creator manuscript-info) tx-sender) ERR_PERMISSION_DENIED)

    ;; Remove from repository
    (map-delete manuscript-repository { document-key: document-key })
    (ok true)
  )
)

(define-public (withdraw-scientific-paper (paper-id uint))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Verify paper exists
    (asserts! (manuscript-registered-check paper-id) ERR_MANUSCRIPT_NOT_FOUND)
    ;; Verify requester has authority
    (asserts! (is-eq (get manuscript-creator paper-data) tx-sender) ERR_PERMISSION_DENIED)

    ;; Remove paper from scientific repository
    (map-delete manuscript-repository { document-key: paper-id })
    (ok true)
  )
)

;; Interface Display Generation Functions

(define-public (build-manuscript-display (document-key uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Generate display structure
    (ok {
      page-title: "Manuscript Repository View",
      document-title: (get document-title manuscript-info),
      manuscript-creator: (get manuscript-creator manuscript-info),
      content-summary: (get content-summary manuscript-info),
      topic-tags: (get topic-tags manuscript-info)
    })
  )
)

(define-public (create-paper-display (paper-id uint))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Construct UI display object
    (ok {
      page-title: "Scientific Paper Details",
      paper-title: (get document-title paper-data),
      paper-author: (get manuscript-creator paper-data),
      paper-abstract: (get content-summary paper-data),
      paper-keywords: (get topic-tags paper-data)
    })
  )
)

(define-public (generate-manuscript-view (document-key uint))
  (let
    (
      (manuscript-info (unwrap! (map-get? manuscript-repository { document-key: document-key }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Build comprehensive view structure
    (ok {
      title: (get document-title manuscript-info),
      author: (get manuscript-creator manuscript-info),
      size: (get document-byte-size manuscript-info),
      abstract: (get content-summary manuscript-info),
      keywords: (get topic-tags manuscript-info)
    })
  )
)

(define-public (generate-paper-view (paper-id uint))
  (let
    (
      (paper-data (unwrap! (map-get? manuscript-repository { document-key: paper-id }) ERR_MANUSCRIPT_NOT_FOUND))
    )
    ;; Construct presentation data structure
    (ok {
      title: (get document-title paper-data),
      author: (get manuscript-creator paper-data),
      size: (get document-byte-size paper-data),
      abstract: (get content-summary paper-data),
      keywords: (get topic-tags paper-data)
    })
  )
)

;; Input Validation Suite

(define-public (verify-manuscript-submission (title (string-ascii 80)) (size uint) (summary (string-ascii 256)) (tags (list 8 (string-ascii 40))))
  (begin
    ;; Title parameter validation
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)

    ;; Size parameter validation
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)

    ;; Summary length validation
    (asserts! (> (len summary) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len summary) u257) ERR_INVALID_TITLE_FORMAT)

    ;; Tag collection validation
    (asserts! (validate-tag-collection tags) ERR_INVALID_TITLE_FORMAT)

    ;; Validation complete
    (ok true)
  )
)

(define-public (validate-paper-submission (title (string-ascii 80)) (size uint) (abstract (string-ascii 256)) (keywords (list 8 (string-ascii 40))))
  (begin
    ;; Validate paper title parameters
    (asserts! (> (len title) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len title) u81) ERR_INVALID_TITLE_FORMAT)

    ;; Validate paper size parameters
    (asserts! (> size u0) ERR_INVALID_DOCUMENT_SIZE)
    (asserts! (< size u2000000000) ERR_INVALID_DOCUMENT_SIZE)

    ;; Validate abstract length constraints
    (asserts! (> (len abstract) u0) ERR_INVALID_TITLE_FORMAT)
    (asserts! (< (len abstract) u257) ERR_INVALID_TITLE_FORMAT)

    ;; Validate keyword format and constraints
    (asserts! (validate-tag-collection keywords) ERR_INVALID_TITLE_FORMAT)

    ;; All validations passed
    (ok true)
  )
)

