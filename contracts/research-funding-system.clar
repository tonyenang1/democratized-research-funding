;; Research Funding System Smart Contract
;; Collect research funding, track milestones, and ensure open access to research data

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-insufficient-funds (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-milestone-not-ready (err u105))
(define-constant err-already-funded (err u106))
(define-constant err-research-not-active (err u107))
(define-constant err-invalid-milestone (err u108))
(define-constant err-already-reviewed (err u109))

;; Research status constants
(define-constant status-proposed u1)
(define-constant status-active u2)
(define-constant status-completed u3)
(define-constant status-cancelled u4)

;; Milestone status constants
(define-constant milestone-pending u1)
(define-constant milestone-completed u2)
(define-constant milestone-verified u3)
(define-constant milestone-paid u4)

;; Platform parameters
(define-constant minimum-funding-goal u1000000) ;; 1 STX minimum
(define-constant platform-fee u250) ;; 2.5% fee
(define-constant review-threshold u3) ;; Minimum reviews needed

;; Data Variables
(define-data-var research-counter uint u0)
(define-data-var total-funding-raised uint u0)
(define-data-var total-research-projects uint u0)
(define-data-var platform-fees-collected uint u0)

;; Data Maps

;; Research projects
(define-map research-projects uint {
    researcher: principal,
    title: (string-ascii 256),
    description: (string-ascii 512),
    funding-goal: uint,
    current-funding: uint,
    status: uint,
    creation-block: uint,
    completion-block: uint,
    milestone-count: uint,
    data-url: (string-ascii 256),
    is-open-access: bool
})

;; Research milestones
(define-map milestones {project-id: uint, milestone-id: uint} {
    title: (string-ascii 128),
    description: (string-ascii 256),
    funding-amount: uint,
    completion-block: uint,
    status: uint,
    review-count: uint,
    positive-reviews: uint
})

;; Funding contributions
(define-map contributions {project-id: uint, funder: principal} {
    amount: uint,
    contribution-block: uint,
    rewards-claimed: bool
})

;; Milestone reviews
(define-map reviews {project-id: uint, milestone-id: uint, reviewer: principal} {
    approved: bool,
    review-block: uint,
    notes: (string-ascii 256)
})

;; User statistics
(define-map user-stats principal {
    projects-funded: uint,
    total-contributed: uint,
    projects-created: uint,
    reviews-completed: uint,
    reputation-score: uint
})

;; Helper Functions

;; Check if project exists
(define-private (project-exists (project-id uint))
    (is-some (map-get? research-projects project-id))
)

;; Check if milestone exists
(define-private (milestone-exists (project-id uint) (milestone-id uint))
    (is-some (map-get? milestones {project-id: project-id, milestone-id: milestone-id}))
)

;; Calculate platform fee
(define-private (calculate-fee (amount uint))
    (/ (* amount platform-fee) u10000)
)

;; Update user stats after contribution
(define-private (update-contributor-stats (contributor principal) (amount uint))
    (let 
        ((current-stats (default-to {projects-funded: u0, total-contributed: u0, projects-created: u0, reviews-completed: u0, reputation-score: u0} 
                                   (map-get? user-stats contributor))))
        (map-set user-stats contributor 
            (merge current-stats {
                projects-funded: (+ (get projects-funded current-stats) u1),
                total-contributed: (+ (get total-contributed current-stats) amount),
                reputation-score: (+ (get reputation-score current-stats) u1)
            })
        )
    )
)

;; Public Functions

;; Submit a research proposal
(define-public (submit-research-proposal (title (string-ascii 256)) (description (string-ascii 512)) (funding-goal uint))
    (let 
        ((new-project-id (+ (var-get research-counter) u1)))
        (asserts! (>= funding-goal minimum-funding-goal) err-invalid-amount)
        
        ;; Create research project
        (map-set research-projects new-project-id {
            researcher: tx-sender,
            title: title,
            description: description,
            funding-goal: funding-goal,
            current-funding: u0,
            status: status-proposed,
            creation-block: stacks-block-height,
            completion-block: u0,
            milestone-count: u0,
            data-url: "",
            is-open-access: true
        })
        
        ;; Update counters
        (var-set research-counter new-project-id)
        (var-set total-research-projects (+ (var-get total-research-projects) u1))
        
        ;; Update user stats
        (let 
            ((current-stats (default-to {projects-funded: u0, total-contributed: u0, projects-created: u0, reviews-completed: u0, reputation-score: u0} 
                                       (map-get? user-stats tx-sender))))
            (map-set user-stats tx-sender 
                (merge current-stats {
                    projects-created: (+ (get projects-created current-stats) u1),
                    reputation-score: (+ (get reputation-score current-stats) u5)
                })
            )
        )
        
        (ok new-project-id)
    )
)

;; Add milestone to research project
(define-public (add-milestone (project-id uint) (title (string-ascii 128)) (description (string-ascii 256)) (funding-amount uint))
    (let 
        ((project-data (unwrap! (map-get? research-projects project-id) err-not-found))
         (current-milestone-count (get milestone-count project-data))
         (new-milestone-id (+ current-milestone-count u1)))
        
        (asserts! (is-eq tx-sender (get researcher project-data)) err-unauthorized)
        (asserts! (is-eq (get status project-data) status-proposed) err-research-not-active)
        (asserts! (> funding-amount u0) err-invalid-amount)
        
        ;; Create milestone
        (map-set milestones {project-id: project-id, milestone-id: new-milestone-id} {
            title: title,
            description: description,
            funding-amount: funding-amount,
            completion-block: u0,
            status: milestone-pending,
            review-count: u0,
            positive-reviews: u0
        })
        
        ;; Update project milestone count
        (map-set research-projects project-id 
            (merge project-data {
                milestone-count: new-milestone-id
            })
        )
        
        (ok new-milestone-id)
    )
)

;; Fund a research project
(define-public (fund-research (project-id uint) (amount uint))
    (let 
        ((project-data (unwrap! (map-get? research-projects project-id) err-not-found))
         (fee (calculate-fee amount))
         (net-amount (- amount fee)))
        
        (asserts! (> amount u0) err-invalid-amount)
        (asserts! (is-eq (get status project-data) status-proposed) err-research-not-active)
        
        ;; Transfer funds to contract
        (try! (stx-transfer? net-amount tx-sender (as-contract tx-sender)))
        (try! (stx-transfer? fee tx-sender (as-contract tx-sender)))
        
        ;; Record contribution
        (let 
            ((existing-contribution (map-get? contributions {project-id: project-id, funder: tx-sender})))
            (if (is-some existing-contribution)
                (let 
                    ((contribution-data (unwrap-panic existing-contribution)))
                    (map-set contributions {project-id: project-id, funder: tx-sender}
                        (merge contribution-data {
                            amount: (+ (get amount contribution-data) net-amount)
                        })
                    )
                )
                (map-set contributions {project-id: project-id, funder: tx-sender} {
                    amount: net-amount,
                    contribution-block: stacks-block-height,
                    rewards-claimed: false
                })
            )
        )
        
        ;; Update project funding
        (let 
            ((new-funding (+ (get current-funding project-data) net-amount))
             (new-status (if (>= new-funding (get funding-goal project-data)) status-active status-proposed)))
            
            (map-set research-projects project-id 
                (merge project-data {
                    current-funding: new-funding,
                    status: new-status
                })
            )
        )
        
        ;; Update statistics
        (update-contributor-stats tx-sender net-amount)
        (var-set total-funding-raised (+ (var-get total-funding-raised) net-amount))
        (var-set platform-fees-collected (+ (var-get platform-fees-collected) fee))
        
        (ok true)
    )
)

;; Complete a milestone
(define-public (complete-milestone (project-id uint) (milestone-id uint) (data-url (string-ascii 256)))
    (let 
        ((project-data (unwrap! (map-get? research-projects project-id) err-not-found))
         (milestone-data (unwrap! (map-get? milestones {project-id: project-id, milestone-id: milestone-id}) err-not-found)))
        
        (asserts! (is-eq tx-sender (get researcher project-data)) err-unauthorized)
        (asserts! (is-eq (get status project-data) status-active) err-research-not-active)
        (asserts! (is-eq (get status milestone-data) milestone-pending) err-milestone-not-ready)
        
        ;; Update milestone
        (map-set milestones {project-id: project-id, milestone-id: milestone-id}
            (merge milestone-data {
                completion-block: stacks-block-height,
                status: milestone-completed
            })
        )
        
        ;; Update project data URL if provided
        (if (> (len data-url) u0)
            (map-set research-projects project-id 
                (merge project-data {data-url: data-url})
            )
            true
        )
        
        (ok true)
    )
)

;; Review a completed milestone
(define-public (review-milestone (project-id uint) (milestone-id uint) (approved bool) (notes (string-ascii 256)))
    (let 
        ((milestone-data (unwrap! (map-get? milestones {project-id: project-id, milestone-id: milestone-id}) err-not-found))
         (existing-review (map-get? reviews {project-id: project-id, milestone-id: milestone-id, reviewer: tx-sender})))
        
        (asserts! (is-none existing-review) err-already-reviewed)
        (asserts! (is-eq (get status milestone-data) milestone-completed) err-milestone-not-ready)
        
        ;; Record review
        (map-set reviews {project-id: project-id, milestone-id: milestone-id, reviewer: tx-sender} {
            approved: approved,
            review-block: stacks-block-height,
            notes: notes
        })
        
        ;; Update milestone review stats
        (map-set milestones {project-id: project-id, milestone-id: milestone-id}
            (merge milestone-data {
                review-count: (+ (get review-count milestone-data) u1),
                positive-reviews: (if approved 
                    (+ (get positive-reviews milestone-data) u1)
                    (get positive-reviews milestone-data)
                )
            })
        )
        
        ;; Update reviewer stats
        (let 
            ((current-stats (default-to {projects-funded: u0, total-contributed: u0, projects-created: u0, reviews-completed: u0, reputation-score: u0} 
                                       (map-get? user-stats tx-sender))))
            (map-set user-stats tx-sender 
                (merge current-stats {
                    reviews-completed: (+ (get reviews-completed current-stats) u1),
                    reputation-score: (+ (get reputation-score current-stats) u2)
                })
            )
        )
        
        (ok true)
    )
)

;; Process milestone payment after verification
(define-public (process-milestone-payment (project-id uint) (milestone-id uint))
    (let 
        ((project-data (unwrap! (map-get? research-projects project-id) err-not-found))
         (milestone-data (unwrap! (map-get? milestones {project-id: project-id, milestone-id: milestone-id}) err-not-found)))
        
        (asserts! (is-eq (get status milestone-data) milestone-completed) err-milestone-not-ready)
        (asserts! (>= (get review-count milestone-data) review-threshold) err-milestone-not-ready)
        
        ;; Check if majority approved
        (let 
            ((approval-rate (/ (* (get positive-reviews milestone-data) u100) (get review-count milestone-data))))
            (asserts! (>= approval-rate u60) err-milestone-not-ready) ;; 60% approval needed
            
            ;; Transfer milestone payment
            (try! (as-contract (stx-transfer? (get funding-amount milestone-data) tx-sender (get researcher project-data))))
            
            ;; Update milestone status
            (map-set milestones {project-id: project-id, milestone-id: milestone-id}
                (merge milestone-data {status: milestone-paid})
            )
            
            (ok true)
        )
    )
)

;; Complete research project
(define-public (complete-research (project-id uint) (final-data-url (string-ascii 256)))
    (let 
        ((project-data (unwrap! (map-get? research-projects project-id) err-not-found)))
        
        (asserts! (is-eq tx-sender (get researcher project-data)) err-unauthorized)
        (asserts! (is-eq (get status project-data) status-active) err-research-not-active)
        
        ;; Update project status
        (map-set research-projects project-id 
            (merge project-data {
                status: status-completed,
                completion-block: stacks-block-height,
                data-url: final-data-url
            })
        )
        
        (ok true)
    )
)

;; Read-Only Functions

;; Get project details
(define-read-only (get-project-details (project-id uint))
    (map-get? research-projects project-id)
)

;; Get milestone details
(define-read-only (get-milestone-details (project-id uint) (milestone-id uint))
    (map-get? milestones {project-id: project-id, milestone-id: milestone-id})
)

;; Get user contribution
(define-read-only (get-user-contribution (project-id uint) (funder principal))
    (map-get? contributions {project-id: project-id, funder: funder})
)

;; Get platform statistics
(define-read-only (get-platform-stats)
    {
        total-projects: (var-get total-research-projects),
        total-funding: (var-get total-funding-raised),
        fees-collected: (var-get platform-fees-collected)
    }
)

;; Get user statistics
(define-read-only (get-user-stats (user principal))
    (map-get? user-stats user)
)

;; Get review details
(define-read-only (get-review (project-id uint) (milestone-id uint) (reviewer principal))
    (map-get? reviews {project-id: project-id, milestone-id: milestone-id, reviewer: reviewer})
)
