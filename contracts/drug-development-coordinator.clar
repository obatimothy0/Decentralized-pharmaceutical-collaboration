;; Drug Development Coordinator
;; Manages R&D milestones, coordinates funding, handles IP sharing, and distributes royalties

(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-milestone-incomplete (err u104))

(define-data-var project-nonce uint u0)
(define-data-var milestone-nonce uint u0)

;; R&D Projects
(define-map projects
  { project-id: uint }
  {
    lead-company: principal,
    drug-name: (string-ascii 100),
    target-funding: uint,
    total-raised: uint,
    ip-pool: uint,
    status: (string-ascii 20),
    created-at: uint
  }
)

;; Company Participants
(define-map participants
  { project-id: uint, company: principal }
  {
    contribution: uint,
    ip-share: uint,
    royalty-share: uint,
    joined-at: uint
  }
)

;; Milestones
(define-map milestones
  { milestone-id: uint }
  {
    project-id: uint,
    description: (string-ascii 200),
    funding-required: uint,
    completed: bool,
    completion-date: uint,
    verified-by: (optional principal)
  }
)

;; IP Rights
(define-map ip-rights
  { project-id: uint, company: principal }
  {
    share-percentage: uint,
    access-granted: bool
  }
)

;; Royalty Distributions
(define-map royalty-payments
  { project-id: uint, payment-id: uint }
  {
    total-amount: uint,
    distribution-date: uint,
    distributed-by: principal
  }
)

;; Read-Only Functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-participant (project-id uint) (company principal))
  (map-get? participants { project-id: project-id, company: company })
)

(define-read-only (get-milestone (milestone-id uint))
  (map-get? milestones { milestone-id: milestone-id })
)

(define-read-only (get-ip-rights (project-id uint) (company principal))
  (map-get? ip-rights { project-id: project-id, company: company })
)

;; Public Functions

;; Create R&D Project
(define-public (create-project
  (drug-name (string-ascii 100))
  (target-funding uint))
  (let
    ((new-id (+ (var-get project-nonce) u1)))
    (asserts! (> target-funding u0) err-invalid-amount)
    (map-set projects
      { project-id: new-id }
      {
        lead-company: tx-sender,
        drug-name: drug-name,
        target-funding: target-funding,
        total-raised: u0,
        ip-pool: u0,
        status: "active",
        created-at: block-height
      }
    )
    (var-set project-nonce new-id)
    (ok new-id)
  )
)

;; Add Company Participant
(define-public (add-participant
  (project-id uint)
  (contribution uint)
  (ip-share uint))
  (let
    ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (> contribution u0) err-invalid-amount)
    (map-set participants
      { project-id: project-id, company: tx-sender }
      {
        contribution: contribution,
        ip-share: ip-share,
        royalty-share: u0,
        joined-at: block-height
      }
    )
    (map-set projects
      { project-id: project-id }
      (merge project {
        total-raised: (+ (get total-raised project) contribution),
        ip-pool: (+ (get ip-pool project) ip-share)
      })
    )
    (ok true)
  )
)

;; Create Milestone
(define-public (create-milestone
  (project-id uint)
  (description (string-ascii 200))
  (funding-required uint))
  (let
    ((new-id (+ (var-get milestone-nonce) u1))
     (project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-eq tx-sender (get lead-company project)) err-unauthorized)
    (map-set milestones
      { milestone-id: new-id }
      {
        project-id: project-id,
        description: description,
        funding-required: funding-required,
        completed: false,
        completion-date: u0,
        verified-by: none
      }
    )
    (var-set milestone-nonce new-id)
    (ok new-id)
  )
)

;; Complete Milestone
(define-public (complete-milestone (milestone-id uint))
  (let
    ((milestone (unwrap! (get-milestone milestone-id) err-not-found))
     (project (unwrap! (get-project (get project-id milestone)) err-not-found)))
    (asserts! (is-eq tx-sender (get lead-company project)) err-unauthorized)
    (map-set milestones
      { milestone-id: milestone-id }
      (merge milestone {
        completed: true,
        completion-date: block-height,
        verified-by: (some tx-sender)
      })
    )
    (ok true)
  )
)

;; Grant IP Access
(define-public (grant-ip-access
  (project-id uint)
  (company principal)
  (share-percentage uint))
  (let
    ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-eq tx-sender (get lead-company project)) err-unauthorized)
    (map-set ip-rights
      { project-id: project-id, company: company }
      {
        share-percentage: share-percentage,
        access-granted: true
      }
    )
    (ok true)
  )
)

;; Distribute Royalties
(define-public (distribute-royalties
  (project-id uint)
  (payment-id uint)
  (total-amount uint))
  (let
    ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-eq tx-sender (get lead-company project)) err-unauthorized)
    (asserts! (> total-amount u0) err-invalid-amount)
    (map-set royalty-payments
      { project-id: project-id, payment-id: payment-id }
      {
        total-amount: total-amount,
        distribution-date: block-height,
        distributed-by: tx-sender
      }
    )
    (ok true)
  )
)

;; Update Project Status
(define-public (update-project-status
  (project-id uint)
  (new-status (string-ascii 20)))
  (let
    ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-eq tx-sender (get lead-company project)) err-unauthorized)
    (map-set projects
      { project-id: project-id }
      (merge project { status: new-status })
    )
    (ok true)
  )
)
