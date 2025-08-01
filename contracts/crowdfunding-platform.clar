;; Basic Crowdfunding Contract
;; A comprehensive fundraising platform with goal-based funding, automatic refunds, and milestone releases

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-amount (err u103))
(define-constant err-deadline-passed (err u104))
(define-constant err-already-funded (err u105))
(define-constant err-funding-active (err u106))
(define-constant err-goal-not-met (err u107))
(define-constant err-already-claimed (err u108))
(define-constant err-milestone-not-ready (err u109))
(define-constant err-invalid-milestone (err u110))

;; Data Variables
(define-data-var next-project-id uint u1)
(define-data-var platform-fee-rate uint u250) ;; 2.5% (250 basis points)

;; Project Status
(define-constant status-active u1)
(define-constant status-funded u2)
(define-constant status-failed u3)
(define-constant status-completed u4)

;; Data Maps
(define-map projects
  { project-id: uint }
  {
    creator: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    goal-amount: uint,
    current-amount: uint,
    deadline: uint,
    status: uint,
    milestone-count: uint,
    released-milestones: uint,
    created-at: uint
  }
)

(define-map contributions
  { project-id: uint, contributor: principal }
  { amount: uint, claimed-refund: bool }
)

(define-map project-contributors
  { project-id: uint }
  { contributor-list: (list 100 principal) }
)

(define-map milestones
  { project-id: uint, milestone-id: uint }
  {
    title: (string-ascii 64),
    description: (string-ascii 256),
    amount: uint,
    released: bool,
    release-date: (optional uint)
  }
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-contribution (project-id uint) (contributor principal))
  (map-get? contributions { project-id: project-id, contributor: contributor })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
  (map-get? milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-next-project-id)
  (var-get next-project-id)
)

(define-read-only (get-platform-fee-rate)
  (var-get platform-fee-rate)
)

(define-read-only (calculate-platform-fee (amount uint))
  (/ (* amount (var-get platform-fee-rate)) u10000)
)

(define-read-only (is-project-active (project-id uint))
  (match (get-project project-id)
    project (and
              (is-eq (get status project) status-active)
              (> (get deadline project) stacks-block-height))
    false
  )
)

(define-read-only (is-goal-met (project-id uint))
  (match (get-project project-id)
    project (>= (get current-amount project) (get goal-amount project))
    false
  )
)

(define-read-only (get-project-contributors (project-id uint))
  (default-to (list) (get contributor-list (map-get? project-contributors { project-id: project-id })))
)

;; Public functions

;; Create a new crowdfunding project
(define-public (create-project
  (title (string-ascii 64))
  (description (string-ascii 256))
  (goal-amount uint)
  (duration-blocks uint)
  (milestone-titles (list 10 (string-ascii 64)))
  (milestone-descriptions (list 10 (string-ascii 256)))
  (milestone-amounts (list 10 uint)))

  (let ((project-id (var-get next-project-id))
        (deadline (+ stacks-block-height duration-blocks))
        (milestone-count (len milestone-titles)))

    ;; Validate inputs
    (asserts! (> goal-amount u0) err-invalid-amount)
    (asserts! (> duration-blocks u0) err-invalid-amount)
    (asserts! (is-eq (len milestone-titles) (len milestone-descriptions)) err-invalid-milestone)
    (asserts! (is-eq (len milestone-titles) (len milestone-amounts)) err-invalid-milestone)
    (asserts! (> milestone-count u0) err-invalid-milestone)
    (asserts! (<= milestone-count u10) err-invalid-milestone)

    ;; Validate milestone amounts sum to goal
    (asserts! (is-eq (fold + milestone-amounts u0) goal-amount) err-invalid-amount)

    ;; Create project
    (map-set projects
      { project-id: project-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        goal-amount: goal-amount,
        current-amount: u0,
        deadline: deadline,
        status: status-active,
        milestone-count: milestone-count,
        released-milestones: u0,
        created-at: stacks-block-height
      }
    )

    ;; Initialize contributor list
    (map-set project-contributors
      { project-id: project-id }
      { contributor-list: (list) }
    )

    ;; Create milestones
    (create-milestones project-id milestone-titles milestone-descriptions milestone-amounts u0)

    ;; Increment project counter
    (var-set next-project-id (+ project-id u1))

    (ok project-id)
  )
)

;; Helper function to create milestones recursively
(define-private (create-milestones
  (project-id uint)
  (titles (list 10 (string-ascii 64)))
  (descriptions (list 10 (string-ascii 256)))
  (amounts (list 10 uint))
  (milestone-id uint))

  (match (as-list titles)
    nil true
    titles-list (match (as-list descriptions)
      nil false
      desc-list (match (as-list amounts)
        nil false
        amount-list (begin
          (map-set milestones
            { project-id: project-id, milestone-id: milestone-id }
            {
              title: (unwrap-panic (element-at titles-list u0)),
              description: (unwrap-panic (element-at desc-list u0)),
              amount: (unwrap-panic (element-at amount-list u0)),
              released: false,
              release-date: none
            }
          )
          (if (> (len titles) u1)
            (create-milestones
              project-id
              (default-to (list) (as-max-len? (slice titles u1 (len titles)) u10))
              (default-to (list) (as-max-len? (slice descriptions u1 (len descriptions)) u10))
              (default-to (list) (as-max-len? (slice amounts u1 (len amounts)) u10))
              (+ milestone-id u1))
            true)
        )
      )
    )
  )
)

;; Contribute to a project
(define-public (contribute (project-id uint) (amount uint))
  (let ((project (unwrap! (get-project project-id) err-not-found))
        (existing-contribution (default-to { amount: u0, claimed-refund: false }
                                           (get-contribution project-id tx-sender)))
        (contributors (get-project-contributors project-id)))

    ;; Validate contribution
    (asserts! (> amount u0) err-invalid-amount)
    (asserts! (is-project-active project-id) err-deadline-passed)
    (asserts! (is-eq (get status project) status-active) err-funding-active)

    ;; Transfer STX to contract
    (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))

    ;; Update contribution
    (map-set contributions
      { project-id: project-id, contributor: tx-sender }
      {
        amount: (+ (get amount existing-contribution) amount),
        claimed-refund: false
      }
    )

    ;; Add contributor to list if new
    (if (is-eq (get amount existing-contribution) u0)
      (map-set project-contributors
        { project-id: project-id }
        { contributor-list: (unwrap! (as-max-len? (append contributors tx-sender) u100) err-invalid-amount) })
      true
    )

    ;; Update project current amount
    (map-set projects
      { project-id: project-id }
      (merge project { current-amount: (+ (get current-amount project) amount) })
    )

    ;; Check if goal is met and update status
    (let ((updated-project (unwrap-panic (get-project project-id))))
      (if (>= (get current-amount updated-project) (get goal-amount updated-project))
        (map-set projects
          { project-id: project-id }
          (merge updated-project { status: status-funded }))
        true
      )
    )

    (ok true)
  )
)

;; Claim refund if project failed
(define-public (claim-refund (project-id uint))
  (let ((project (unwrap! (get-project project-id) err-not-found))
        (contribution (unwrap! (get-contribution project-id tx-sender) err-not-found)))

    ;; Validate refund conditions
    (asserts! (not (get claimed-refund contribution)) err-already-claimed)
    (asserts! (or (and (is-eq (get status project) status-active)
                       (<= (get deadline project) stacks-block-height)
                       (< (get current-amount project) (get goal-amount project)))
                  (is-eq (get status project) status-failed)) err-goal-not-met)

    ;; Mark refund as claimed
    (map-set contributions
      { project-id: project-id, contributor: tx-sender }
      (merge contribution { claimed-refund: true })
    )

    ;; Update project status to failed if deadline passed
    (if (and (is-eq (get status project) status-active)
             (<= (get deadline project) stacks-block-height))
      (map-set projects
        { project-id: project-id }
        (merge project { status: status-failed }))
      true
    )

    ;; Transfer refund
    (as-contract (stx-transfer? (get amount contribution) tx-sender tx-sender))
  )
)

;; Release milestone funds (creator only)
(define-public (release-milestone (project-id uint) (milestone-id uint))
  (let ((project (unwrap! (get-project project-id) err-not-found))
        (milestone (unwrap! (get-milestone project-id milestone-id) err-not-found)))

    ;; Validate authorization and conditions
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (asserts! (is-eq (get status project) status-funded) err-goal-not-met)
    (asserts! (not (get released milestone)) err-already-claimed)
    (asserts! (is-eq milestone-id (get released-milestones project)) err-milestone-not-ready)

    ;; Calculate amounts
    (let ((milestone-amount (get amount milestone))
          (platform-fee (calculate-platform-fee milestone-amount))
          (creator-amount (- milestone-amount platform-fee)))

      ;; Update milestone
      (map-set milestones
        { project-id: project-id, milestone-id: milestone-id }
        (merge milestone {
          released: true,
          release-date: (some stacks-block-height)
        })
      )

      ;; Update project
      (map-set projects
        { project-id: project-id }
        (merge project {
          released-milestones: (+ (get released-milestones project) u1)
        })
      )

      ;; Check if all milestones released
      (if (is-eq (+ (get released-milestones project) u1) (get milestone-count project))
        (map-set projects
          { project-id: project-id }
          (merge project { status: status-completed }))
        true
      )

      ;; Transfer funds
      (try! (as-contract (stx-transfer? creator-amount tx-sender (get creator project))))
      (try! (as-contract (stx-transfer? platform-fee tx-sender contract-owner)))

      (ok true)
    )
  )
)

;; Admin functions

;; Update platform fee rate (owner only)
(define-public (set-platform-fee-rate (new-rate uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (<= new-rate u1000) err-invalid-amount) ;; Max 10%
    (var-set platform-fee-rate new-rate)
    (ok true)
  )
)

;; Emergency project cancellation (owner only)
(define-public (cancel-project (project-id uint))
  (let ((project (unwrap! (get-project project-id) err-not-found)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (not (is-eq (get status project) status-completed)) err-invalid-amount)

    (map-set projects
      { project-id: project-id }
      (merge project { status: status-failed })
    )

    (ok true)
  )
)
