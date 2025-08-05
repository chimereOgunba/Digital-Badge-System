;; ===========================================
;; DIGITAL BADGE SYSTEM
;; ===========================================
;; A comprehensive skill verification platform for issuing and managing digital badges
;; with public verification and portfolio display capabilities.

;; ===========================================
;; CONTRACT 1: BADGE REGISTRY
;; ===========================================

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_BADGE_NOT_FOUND (err u101))
(define-constant ERR_ORGANIZATION_NOT_FOUND (err u102))
(define-constant ERR_ALREADY_EXISTS (err u103))
(define-constant ERR_INVALID_INPUT (err u104))
(define-constant ERR_BADGE_EXPIRED (err u105))

;; Data Variables
(define-data-var next-badge-id uint u1)
(define-data-var next-org-id uint u1)

;; Data Maps
(define-map organizations
  uint
  {
    name: (string-ascii 100),
    admin: principal,
    description: (string-ascii 500),
    website: (optional (string-ascii 200)),
    verified: bool,
    created-at: uint
  }
)

(define-map organization-admins principal uint)

(define-map badge-templates
  uint
  {
    org-id: uint,
    name: (string-ascii 100),
    description: (string-ascii 500),
    criteria: (string-ascii 1000),
    image-uri: (string-ascii 200),
    category: (string-ascii 50),
    skill-level: (string-ascii 20), ;; "beginner", "intermediate", "advanced", "expert"
    expires-after-blocks: (optional uint),
    is-active: bool,
    created-at: uint
  }
)

(define-map issued-badges
  uint
  {
    template-id: uint,
    recipient: principal,
    issuer: principal,
    issued-at: uint,
    expires-at: (optional uint),
    metadata: (optional (string-ascii 500)),
    verification-url: (optional (string-ascii 200)),
    is-revoked: bool
  }
)

(define-map user-badges principal (list 100 uint))
(define-map organization-badges uint (list 200 uint))

;; Public Functions

;; Register Organization
(define-public (register-organization
  (name (string-ascii 100))
  (description (string-ascii 500))
  (website (optional (string-ascii 200))))
  (let
    (
      (org-id (var-get next-org-id))
      (current-block burn-block-height)
    )
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)
    (asserts! (> (len description) u0) ERR_INVALID_INPUT)

    (map-set organizations org-id {
      name: name,
      admin: tx-sender,
      description: description,
      website: website,
      verified: false,
      created-at: current-block
    })

    (map-set organization-admins tx-sender org-id)
    (var-set next-org-id (+ org-id u1))

    (ok org-id)
  )
)

;; Create Badge Template
(define-public (create-badge-template
  (name (string-ascii 100))
  (description (string-ascii 500))
  (criteria (string-ascii 1000))
  (image-uri (string-ascii 200))
  (category (string-ascii 50))
  (skill-level (string-ascii 20))
  (expires-after-blocks (optional uint)))
  (let
    (
      (template-id (var-get next-badge-id))
      (org-id-result (map-get? organization-admins tx-sender))
      (current-block burn-block-height)
    )
    (asserts! (is-some org-id-result) ERR_NOT_AUTHORIZED)
    (asserts! (> (len name) u0) ERR_INVALID_INPUT)

    (let ((org-id (unwrap-panic org-id-result)))
      (map-set badge-templates template-id {
        org-id: org-id,
        name: name,
        description: description,
        criteria: criteria,
        image-uri: image-uri,
        category: category,
        skill-level: skill-level,
        expires-after-blocks: expires-after-blocks,
        is-active: true,
        created-at: current-block
      })

      ;; Add to organization's badge list
      (let ((current-badges (default-to (list) (map-get? organization-badges org-id))))
        (map-set organization-badges org-id (unwrap-panic (as-max-len? (append current-badges template-id) u200)))
      )

      (var-set next-badge-id (+ template-id u1))
      (ok template-id)
    )
  )
)

;; Issue Badge
(define-public (issue-badge
  (template-id uint)
  (recipient principal)
  (metadata (optional (string-ascii 500)))
  (verification-url (optional (string-ascii 200))))
  (let
    (
      (template (unwrap! (map-get? badge-templates template-id) ERR_BADGE_NOT_FOUND))
      (org-id-result (map-get? organization-admins tx-sender))
      (current-block burn-block-height)
      (badge-id (var-get next-badge-id))
    )
    (asserts! (is-some org-id-result) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get org-id template) (unwrap-panic org-id-result)) ERR_NOT_AUTHORIZED)
    (asserts! (get is-active template) ERR_BADGE_NOT_FOUND)

    (let
      (
        (expires-at
          (match (get expires-after-blocks template)
            blocks (some (+ current-block blocks))
            none
          )
        )
      )
      (map-set issued-badges badge-id {
        template-id: template-id,
        recipient: recipient,
        issuer: tx-sender,
        issued-at: current-block,
        expires-at: expires-at,
        metadata: metadata,
        verification-url: verification-url,
        is-revoked: false
      })

      ;; Add to recipient's badge list
      (let ((current-user-badges (default-to (list) (map-get? user-badges recipient))))
        (map-set user-badges recipient (unwrap-panic (as-max-len? (append current-user-badges badge-id) u100)))
      )

      (var-set next-badge-id (+ badge-id u1))
      (ok badge-id)
    )
  )
)

;; Revoke Badge
(define-public (revoke-badge (badge-id uint))
  (let
    (
      (badge (unwrap! (map-get? issued-badges badge-id) ERR_BADGE_NOT_FOUND))
      (template (unwrap! (map-get? badge-templates (get template-id badge)) ERR_BADGE_NOT_FOUND))
      (org-id-result (map-get? organization-admins tx-sender))
    )
    (asserts! (is-some org-id-result) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get org-id template) (unwrap-panic org-id-result)) ERR_NOT_AUTHORIZED)
    (asserts! (not (get is-revoked badge)) ERR_BADGE_NOT_FOUND)

    (map-set issued-badges badge-id (merge badge { is-revoked: true }))
    (ok true)
  )
)

;; Verify Organization (Contract Owner Only)
(define-public (verify-organization (org-id uint))
  (let ((org (unwrap! (map-get? organizations org-id) ERR_ORGANIZATION_NOT_FOUND)))
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (map-set organizations org-id (merge org { verified: true }))
    (ok true)
  )
)

;; Toggle Badge Template Status
(define-public (toggle-badge-template (template-id uint))
  (let
    (
      (template (unwrap! (map-get? badge-templates template-id) ERR_BADGE_NOT_FOUND))
      (org-id-result (map-get? organization-admins tx-sender))
    )
    (asserts! (is-some org-id-result) ERR_NOT_AUTHORIZED)
    (asserts! (is-eq (get org-id template) (unwrap-panic org-id-result)) ERR_NOT_AUTHORIZED)

    (map-set badge-templates template-id (merge template { is-active: (not (get is-active template)) }))
    (ok (not (get is-active template)))
  )
)

;; Read-Only Functions

;; Get Organization
(define-read-only (get-organization (org-id uint))
  (map-get? organizations org-id)
)

;; Get Badge Template
(define-read-only (get-badge-template (template-id uint))
  (map-get? badge-templates template-id)
)

;; Get Issued Badge
(define-read-only (get-issued-badge (badge-id uint))
  (map-get? issued-badges badge-id)
)

;; Get User Badges
(define-read-only (get-user-badges (user principal))
  (default-to (list) (map-get? user-badges user))
)

;; Get Organization Badges
(define-read-only (get-organization-badge-templates (org-id uint))
  (default-to (list) (map-get? organization-badges org-id))
)

;; Verify Badge (Check if valid and not expired)
(define-read-only (verify-badge (badge-id uint))
  (match (map-get? issued-badges badge-id)
    badge
      (let (        (current-block burn-block-height))
        (and
          (not (get is-revoked badge))
          (match (get expires-at badge)
            expiry (< current-block expiry)
            true
          )
        )
      )
    false
  )
)

;; Get Organization Admin
(define-read-only (get-organization-admin (admin principal))
  (map-get? organization-admins admin)
)

;; Check if user has specific badge template
(define-read-only (user-has-badge-template (user principal) (template-id uint))
  (let ((user-badge-ids (get-user-badges user)))
    (get found (fold check-user-has-template user-badge-ids { target-template: template-id, found: false }))
  )
)

;; Helper function for checking if user has template (used with fold)
(define-private (check-user-has-template (badge-id uint) (acc { target-template: uint, found: bool }))
  (if (get found acc)
    acc
    (let ((badge-template-id (get-badge-template-id badge-id)))
      {
        target-template: (get target-template acc),
        found: (is-eq badge-template-id (get target-template acc))
      }
    )
  )
)

;; Helper function to get template id from badge id
(define-private (get-badge-template-id (badge-id uint))
  (match (map-get? issued-badges badge-id)
    badge (get template-id badge)
    u0
  )
)

;; Get Badge Count for Organization
(define-read-only (get-organization-badge-count (org-id uint))
  (len (get-organization-badge-templates org-id))
)

;; Get User Badge Count
(define-read-only (get-user-badge-count (user principal))
  (len (get-user-badges user))
)

;; ===========================================
;; CONTRACT 2: BADGE MARKETPLACE & PORTFOLIO
;; ===========================================

;; Additional data for portfolio and marketplace features
(define-map user-profiles
  principal
  {
    display-name: (optional (string-ascii 50)),
    bio: (optional (string-ascii 300)),
    website: (optional (string-ascii 200)),
    public-portfolio: bool,
    featured-badges: (list 10 uint),
    created-at: uint,
    updated-at: uint
  }
)

(define-map badge-endorsements
  { badge-id: uint, endorser: principal }
  {
    message: (optional (string-ascii 200)),
    created-at: uint
  }
)

(define-map badge-endorsement-count uint uint)

;; Portfolio Management Functions

;; Create/Update User Profile
(define-public (update-profile
  (display-name (optional (string-ascii 50)))
  (bio (optional (string-ascii 300)))
  (website (optional (string-ascii 200)))
  (public-portfolio bool))
  (let
    (
      (current-block burn-block-height)
      (existing-profile (map-get? user-profiles tx-sender))
    )
    (map-set user-profiles tx-sender {
      display-name: display-name,
      bio: bio,
      website: website,
      public-portfolio: public-portfolio,
      featured-badges: (match existing-profile profile (get featured-badges profile) (list)),
      created-at: (match existing-profile profile (get created-at profile) current-block),
      updated-at: current-block
    })
    (ok true)
  )
)

;; Set Featured Badges
(define-public (set-featured-badges (badge-ids (list 10 uint)))
  (let ((profile (unwrap! (map-get? user-profiles tx-sender) ERR_NOT_AUTHORIZED)))
    ;; Verify user owns all badges
    (asserts! (fold verify-badge-ownership badge-ids true) ERR_NOT_AUTHORIZED)

    (map-set user-profiles tx-sender (merge profile {
      featured-badges: badge-ids,
      updated-at: burn-block-height
    }))
    (ok true)
  )
)

;; Endorse Badge
(define-public (endorse-badge
  (badge-id uint)
  (message (optional (string-ascii 200))))
  (let
    (
      (badge (unwrap! (map-get? issued-badges badge-id) ERR_BADGE_NOT_FOUND))
      (current-block burn-block-height)
      (endorsement-key { badge-id: badge-id, endorser: tx-sender })
    )
    ;; Can't endorse your own badge
    (asserts! (not (is-eq tx-sender (get recipient badge))) ERR_NOT_AUTHORIZED)
    ;; Badge must be valid
    (asserts! (verify-badge badge-id) ERR_BADGE_EXPIRED)

    ;; Add endorsement
    (map-set badge-endorsements endorsement-key {
      message: message,
      created-at: current-block
    })

    ;; Update endorsement count
    (let ((current-count (default-to u0 (map-get? badge-endorsement-count badge-id))))
      (map-set badge-endorsement-count badge-id (+ current-count u1))
    )

    (ok true)
  )
)

;; Read-Only Functions for Portfolio

;; Get User Profile
(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles user)
)

;; Get Badge Endorsement
(define-read-only (get-badge-endorsement (badge-id uint) (endorser principal))
  (map-get? badge-endorsements { badge-id: badge-id, endorser: endorser })
)

;; Get Badge Endorsement Count
(define-read-only (get-badge-endorsement-count (badge-id uint))
  (default-to u0 (map-get? badge-endorsement-count badge-id))
)

;; Get Public Portfolio (only if public)
(define-read-only (get-public-portfolio (user principal))
  (match (map-get? user-profiles user)
    profile
      (if (get public-portfolio profile)
        (some {
          profile: profile,
          badges: (get-user-badges user),
          badge-count: (get-user-badge-count user)
        })
        none
      )
    none
  )
)

;; Helper Functions

;; Verify badge ownership for featured badges
(define-private (verify-badge-ownership (badge-id uint) (acc bool))
  (and acc
    (match (map-get? issued-badges badge-id)
      badge (is-eq (get recipient badge) tx-sender)
      false
    )
  )
)

;; Get User's Valid Badges (non-revoked, non-expired)
(define-read-only (get-user-valid-badges (user principal))
  (let ((all-badges (get-user-badges user)))
    (filter is-badge-valid all-badges)
  )
)

;; Check if badge is valid (helper for filter)
(define-private (is-badge-valid (badge-id uint))
  (verify-badge badge-id)
)

;; Get Badge Statistics
(define-read-only (get-badge-stats (badge-id uint))
  (match (map-get? issued-badges badge-id)
    badge
      (some {
        is-valid: (verify-badge badge-id),
        endorsement-count: (get-badge-endorsement-count badge-id),
        issued-at: (get issued-at badge),
        expires-at: (get expires-at badge),
        is-revoked: (get is-revoked badge)
      })
    none
  )
)

;; Get Organization Statistics
(define-read-only (get-organization-stats (org-id uint))
  (some {
    badge-template-count: (get-organization-badge-count org-id),
    is-verified: (match (map-get? organizations org-id)
      org (get verified org)
      false
    )
  })
)
