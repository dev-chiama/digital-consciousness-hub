;; Digital Consciousness Hub Protocol
;; Advanced framework for managing distributed digital knowledge repositories
;; with hierarchical access control and temporal-based permissions system

;; Error code definitions for system failures and access violations
(define-constant ERR_PERMISSION_DENIED (err u200))
(define-constant ERR_INVALID_DATA_FORMAT (err u201))
(define-constant ERR_REPOSITORY_NOT_FOUND (err u202))
(define-constant ERR_REPOSITORY_EXISTS (err u203))
(define-constant ERR_METADATA_VALIDATION_FAILED (err u204))
(define-constant ERR_UNAUTHORIZED_OPERATION (err u205))
(define-constant ERR_TIME_LIMIT_EXCEEDED (err u206))
(define-constant ERR_INVALID_ACCESS_LEVEL (err u207))
(define-constant ERR_CATEGORY_DESIGNATION_ERROR (err u208))

;; System administrator constant
(define-constant SYSTEM_ADMINISTRATOR tx-sender)

;; Access level constants for permission management
(define-constant ACCESS_LEVEL_VIEWER "read")
(define-constant ACCESS_LEVEL_EDITOR "write") 
(define-constant ACCESS_LEVEL_OWNER "admin")

;; Global counter for repository identification
(define-data-var repository-counter uint u0)

;; Primary data structure for storing digital knowledge repositories
(define-map knowledge-repositories
    { repository-id: uint }
    {
        title: (string-ascii 50),
        owner: principal,
        content-hash: (string-ascii 64),
        description: (string-ascii 200),
        created-at: uint,
        updated-at: uint,
        category: (string-ascii 20),
        tags: (list 5 (string-ascii 30))
    }
)

;; Secondary data structure for managing user permissions and access rights
(define-map user-permissions
    { repository-id: uint, user: principal }
    {
        permission-level: (string-ascii 10),
        granted-at: uint,
        expires-at: uint,
        can-modify: bool
    }
)

;; Alternative storage matrix for enhanced query capabilities
(define-map enhanced-repositories
    { repository-id: uint }
    {
        title: (string-ascii 50),
        owner: principal,
        content-hash: (string-ascii 64),
        description: (string-ascii 200),
        created-at: uint,
        updated-at: uint,
        category: (string-ascii 20),
        tags: (list 5 (string-ascii 30))
    }
)

;; Input validation functions for data integrity
(define-private (is-valid-title (title-input (string-ascii 50)))
    (and
        (> (len title-input) u0)
        (<= (len title-input) u50)
    )
)

(define-private (is-valid-hash (hash-input (string-ascii 64)))
    (and
        (is-eq (len hash-input) u64)
        (> (len hash-input) u0)
    )
)

(define-private (is-valid-description (desc-input (string-ascii 200)))
    (and
        (>= (len desc-input) u1)
        (<= (len desc-input) u200)
    )
)

(define-private (is-valid-category (category-input (string-ascii 20)))
    (and
        (>= (len category-input) u1)
        (<= (len category-input) u20)
    )
)

(define-private (is-valid-tag-list (tag-list (list 5 (string-ascii 30))))
    (and
        (>= (len tag-list) u1)
        (<= (len tag-list) u5)
        (is-eq (len (filter is-valid-tag tag-list)) (len tag-list))
    )
)

(define-private (is-valid-tag (tag-input (string-ascii 30)))
    (and
        (> (len tag-input) u0)
        (<= (len tag-input) u30)
    )
)

(define-private (is-valid-permission-level (level (string-ascii 10)))
    (or
        (is-eq level ACCESS_LEVEL_VIEWER)
        (is-eq level ACCESS_LEVEL_EDITOR)
        (is-eq level ACCESS_LEVEL_OWNER)
    )
)

(define-private (is-valid-duration (duration uint))
    (and
        (> duration u0)
        (<= duration u52560) ;; Maximum duration of one year in blocks
    )
)

(define-private (is-valid-user (user principal))
    (not (is-eq user tx-sender))
)

(define-private (is-repository-owner (repo-id uint) (user principal))
    (match (map-get? knowledge-repositories { repository-id: repo-id })
        repo-data (is-eq (get owner repo-data) user)
        false
    )
)

(define-private (repository-exists (repo-id uint))
    (is-some (map-get? knowledge-repositories { repository-id: repo-id }))
)

(define-private (is-valid-modification-flag (can-modify bool))
    (or (is-eq can-modify true) (is-eq can-modify false))
)

;; Primary function to create new knowledge repository
(define-public (create-knowledge-repository 
    (title (string-ascii 50))
    (content-hash (string-ascii 64))
    (description (string-ascii 200))
    (category (string-ascii 20))
    (tags (list 5 (string-ascii 30)))
)
    (let
        (
            (new-repo-id (+ (var-get repository-counter) u1))
            (current-block block-height)
        )
        ;; Validate all input parameters
        (asserts! (is-valid-title title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-hash content-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-category category) ERR_CATEGORY_DESIGNATION_ERROR)
        (asserts! (is-valid-tag-list tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Store repository data
        (map-set knowledge-repositories
            { repository-id: new-repo-id }
            {
                title: title,
                owner: tx-sender,
                content-hash: content-hash,
                description: description,
                created-at: current-block,
                updated-at: current-block,
                category: category,
                tags: tags
            }
        )

        ;; Update global counter
        (var-set repository-counter new-repo-id)
        (ok new-repo-id)
    )
)

;; Function to update existing repository metadata
(define-public (update-repository-metadata
    (repo-id uint)
    (new-title (string-ascii 50))
    (new-content-hash (string-ascii 64))
    (new-description (string-ascii 200))
    (new-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (repo-data (unwrap! (map-get? knowledge-repositories { repository-id: repo-id }) ERR_REPOSITORY_NOT_FOUND))
        )
        ;; Verify ownership
        (asserts! (is-repository-owner repo-id tx-sender) ERR_PERMISSION_DENIED)

        ;; Validate new data
        (asserts! (is-valid-title new-title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-hash new-content-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description new-description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-tag-list new-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Update repository with new data
        (map-set knowledge-repositories
            { repository-id: repo-id }
            (merge repo-data {
                title: new-title,
                content-hash: new-content-hash,
                description: new-description,
                updated-at: block-height,
                tags: new-tags
            })
        )
        (ok true)
    )
)

;; Function to grant access permissions to other users
(define-public (grant-user-access
    (repo-id uint)
    (target-user principal)
    (permission-level (string-ascii 10))
    (duration uint)
    (modification-allowed bool)
)
    (let
        (
            (current-block block-height)
            (expiration-block (+ current-block duration))
        )
        ;; Validate parameters and permissions
        (asserts! (repository-exists repo-id) ERR_REPOSITORY_NOT_FOUND)
        (asserts! (is-repository-owner repo-id tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (is-valid-user target-user) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-permission-level permission-level) ERR_INVALID_ACCESS_LEVEL)
        (asserts! (is-valid-duration duration) ERR_TIME_LIMIT_EXCEEDED)
        (asserts! (is-valid-modification-flag modification-allowed) ERR_INVALID_DATA_FORMAT)

        ;; Grant permission
        (map-set user-permissions
            { repository-id: repo-id, user: target-user }
            {
                permission-level: permission-level,
                granted-at: current-block,
                expires-at: expiration-block,
                can-modify: modification-allowed
            }
        )
        (ok true)
    )
)

;; Enhanced repository creation function with optimized workflow
(define-public (create-advanced-repository
    (title (string-ascii 50))
    (content-hash (string-ascii 64))
    (description (string-ascii 200))
    (category (string-ascii 20))
    (tags (list 5 (string-ascii 30)))
)
    (let
        (
            (new-repo-id (+ (var-get repository-counter) u1))
            (current-block block-height)
        )
        ;; Sequential validation for data integrity
        (asserts! (is-valid-title title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-hash content-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-category category) ERR_CATEGORY_DESIGNATION_ERROR)
        (asserts! (is-valid-tag-list tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Create repository entry in enhanced storage matrix
        (map-set enhanced-repositories
            { repository-id: new-repo-id }
            {
                title: title,
                owner: tx-sender,
                content-hash: content-hash,
                description: description,
                created-at: current-block,
                updated-at: current-block,
                category: category,
                tags: tags
            }
        )

        ;; Increment counter and return new ID
        (var-set repository-counter new-repo-id)
        (ok new-repo-id)
    )
)

;; Streamlined repository update function for performance
(define-public (quick-update-repository
    (repo-id uint)
    (new-title (string-ascii 50))
    (new-content-hash (string-ascii 64))
    (new-description (string-ascii 200))
    (new-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (repo-data (unwrap! (map-get? knowledge-repositories { repository-id: repo-id }) ERR_REPOSITORY_NOT_FOUND))
        )
        ;; Verify ownership
        (asserts! (is-repository-owner repo-id tx-sender) ERR_PERMISSION_DENIED)

        ;; Create updated repository structure
        (let
            (
                (updated-repo (merge repo-data {
                    title: new-title,
                    content-hash: new-content-hash,
                    description: new-description,
                    tags: new-tags
                }))
            )
            ;; Apply update
            (map-set knowledge-repositories { repository-id: repo-id } updated-repo)
            (ok true)
        )
    )
)

;; Secure repository modification with enhanced validation
(define-public (secure-repository-modification
    (repo-id uint)
    (new-title (string-ascii 50))
    (new-content-hash (string-ascii 64))
    (new-description (string-ascii 200))
    (new-tags (list 5 (string-ascii 30)))
)
    (let
        (
            (repo-data (unwrap! (map-get? knowledge-repositories { repository-id: repo-id }) ERR_REPOSITORY_NOT_FOUND))
            (current-owner (get owner repo-data))
        )
        ;; Multi-layer security validation
        (asserts! (is-eq current-owner tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (is-repository-owner repo-id tx-sender) ERR_PERMISSION_DENIED)

        ;; Comprehensive data validation
        (asserts! (is-valid-title new-title) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-hash new-content-hash) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-description new-description) ERR_METADATA_VALIDATION_FAILED)
        (asserts! (is-valid-tag-list new-tags) ERR_METADATA_VALIDATION_FAILED)

        ;; Apply secure modification with timestamp update
        (map-set knowledge-repositories
            { repository-id: repo-id }
            (merge repo-data {
                title: new-title,
                content-hash: new-content-hash,
                description: new-description,
                updated-at: block-height,
                tags: new-tags
            })
        )
        (ok true)
    )
)

;; Enhanced permission granting with comprehensive validation
(define-public (establish-enhanced-user-access
    (repo-id uint)
    (target-user principal)
    (permission-level (string-ascii 10))
    (duration uint)
    (modification-allowed bool)
)
    (let
        (
            (current-block block-height)
            (expiration-block (+ current-block duration))
            (repo-exists (repository-exists repo-id))
        )
        ;; Complete validation sequence
        (asserts! repo-exists ERR_REPOSITORY_NOT_FOUND)
        (asserts! (is-repository-owner repo-id tx-sender) ERR_PERMISSION_DENIED)
        (asserts! (is-valid-user target-user) ERR_INVALID_DATA_FORMAT)
        (asserts! (is-valid-permission-level permission-level) ERR_INVALID_ACCESS_LEVEL)
        (asserts! (is-valid-duration duration) ERR_TIME_LIMIT_EXCEEDED)
        (asserts! (is-valid-modification-flag modification-allowed) ERR_INVALID_DATA_FORMAT)

        ;; Establish comprehensive access permissions
        (map-set user-permissions
            { repository-id: repo-id, user: target-user }
            {
                permission-level: permission-level,
                granted-at: current-block,
                expires-at: expiration-block,
                can-modify: modification-allowed
            }
        )
        (ok true)
    )
)

