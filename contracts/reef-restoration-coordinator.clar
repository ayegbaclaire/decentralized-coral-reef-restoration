
;; title: reef-restoration-coordinator
;; version: 1.0
;; summary: Coordinates coral reef restoration projects and 3D coral printing initiatives
;; description: Marine conservation platform managing restoration efforts and environmental impact verification

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u700))
(define-constant ERR-NOT-FOUND (err u701))
(define-constant ERR-INSUFFICIENT-FUNDS (err u702))
(define-constant ERR-PROJECT-COMPLETE (err u703))
(define-constant ERR-INVALID-MILESTONE (err u704))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var project-counter uint u0)
(define-data-var total-restoration-area uint u0)
(define-data-var total-funding-allocated uint u0)
(define-data-var coral-printing-sites uint u0)

;; Project status constants
(define-constant PROJECT-PROPOSED u0)
(define-constant PROJECT-FUNDED u1)
(define-constant PROJECT-ACTIVE u2)
(define-constant PROJECT-MONITORING u3)
(define-constant PROJECT-COMPLETE u4)

;; Data maps
(define-map restoration-projects
    { project-id: uint }
    {
        coordinator: principal,
        site-location: { lat: uint, lon: uint, depth: uint },
        target-area: uint,
        restoration-method: (string-ascii 50),
        funding-required: uint,
        funding-received: uint,
        status: uint,
        start-date: uint,
        expected-completion: uint,
        coral-species: (list 5 (string-ascii 30)),
        environmental-assessment: (string-ascii 200),
        milestone-count: uint,
        completed-milestones: uint
    }
)

(define-map project-milestones
    { project-id: uint, milestone-id: uint }
    {
        description: (string-ascii 150),
        target-date: uint,
        completion-criteria: (string-ascii 100),
        is-completed: bool,
        completion-date: uint,
        verifier: (optional principal),
        environmental-impact: uint
    }
)

(define-map coral-printing-facilities
    { facility-id: uint }
    {
        operator: principal,
        location: { lat: uint, lon: uint },
        printing-capacity: uint,
        active-projects: uint,
        total-corals-printed: uint,
        success-rate: uint,
        available-species: (list 10 (string-ascii 30))
    }
)

(define-map conservation-organizations
    { organization: principal }
    {
        name: (string-ascii 100),
        specialization: (string-ascii 50),
        active-projects: uint,
        total-area-restored: uint,
        success-rating: uint,
        certification-level: uint,
        is-verified: bool
    }
)

;; Public functions
(define-public (register-organization
    (name (string-ascii 100))
    (specialization (string-ascii 50))
)
    (let (
        (org tx-sender)
    )
        (map-set conservation-organizations
            { organization: org }
            {
                name: name,
                specialization: specialization,
                active-projects: u0,
                total-area-restored: u0,
                success-rating: u100,
                certification-level: u1,
                is-verified: false
            }
        )
        (ok true)
    )
)

(define-public (propose-restoration-project
    (site-location { lat: uint, lon: uint, depth: uint })
    (target-area uint)
    (restoration-method (string-ascii 50))
    (funding-required uint)
    (coral-species (list 5 (string-ascii 30)))
    (environmental-assessment (string-ascii 200))
)
    (let (
        (project-id (+ (var-get project-counter) u1))
        (coordinator tx-sender)
    )
        ;; Create restoration project
        (map-set restoration-projects
            { project-id: project-id }
            {
                coordinator: coordinator,
                site-location: site-location,
                target-area: target-area,
                restoration-method: restoration-method,
                funding-required: funding-required,
                funding-received: u0,
                status: PROJECT-PROPOSED,
                start-date: u0,
                expected-completion: (+ block-height u5000), ;; ~1 year estimate
                coral-species: coral-species,
                environmental-assessment: environmental-assessment,
                milestone-count: u0,
                completed-milestones: u0
            }
        )
        
        ;; Update counter
        (var-set project-counter project-id)
        
        (ok project-id)
    )
)

(define-public (fund-project (project-id uint) (amount uint))
    (let (
        (project (unwrap! (map-get? restoration-projects { project-id: project-id }) ERR-NOT-FOUND))
        (funder tx-sender)
        (current-funding (get funding-received project))
        (new-funding (+ current-funding amount))
        (funding-target (get funding-required project))
    )
        ;; Transfer funding
        (try! (stx-transfer? amount funder (as-contract tx-sender)))
        
        ;; Update project funding
        (map-set restoration-projects
            { project-id: project-id }
            (merge project { 
                funding-received: new-funding,
                status: (if (>= new-funding funding-target) PROJECT-FUNDED (get status project))
            })
        )
        
        ;; Update global stats
        (var-set total-funding-allocated (+ (var-get total-funding-allocated) amount))
        
        (ok new-funding)
    )
)

(define-public (start-project (project-id uint))
    (let (
        (project (unwrap! (map-get? restoration-projects { project-id: project-id }) ERR-NOT-FOUND))
        (coordinator (get coordinator project))
    )
        ;; Verify authorization
        (asserts! (is-eq tx-sender coordinator) ERR-UNAUTHORIZED)
        
        ;; Check funding status
        (asserts! (is-eq (get status project) PROJECT-FUNDED) ERR-INSUFFICIENT-FUNDS)
        
        ;; Update project status
        (map-set restoration-projects
            { project-id: project-id }
            (merge project { 
                status: PROJECT-ACTIVE,
                start-date: block-height
            })
        )
        
        ;; Update global restoration area
        (var-set total-restoration-area (+ (var-get total-restoration-area) (get target-area project)))
        
        (ok true)
    )
)

(define-public (add-milestone
    (project-id uint)
    (milestone-id uint)
    (description (string-ascii 150))
    (target-date uint)
    (completion-criteria (string-ascii 100))
)
    (let (
        (project (unwrap! (map-get? restoration-projects { project-id: project-id }) ERR-NOT-FOUND))
        (coordinator (get coordinator project))
    )
        ;; Verify authorization
        (asserts! (is-eq tx-sender coordinator) ERR-UNAUTHORIZED)
        
        ;; Create milestone
        (map-set project-milestones
            { project-id: project-id, milestone-id: milestone-id }
            {
                description: description,
                target-date: target-date,
                completion-criteria: completion-criteria,
                is-completed: false,
                completion-date: u0,
                verifier: none,
                environmental-impact: u0
            }
        )
        
        ;; Update milestone count
        (map-set restoration-projects
            { project-id: project-id }
            (merge project { milestone-count: (+ (get milestone-count project) u1) })
        )
        
        (ok true)
    )
)

(define-public (complete-milestone
    (project-id uint)
    (milestone-id uint)
    (environmental-impact uint)
)
    (let (
        (project (unwrap! (map-get? restoration-projects { project-id: project-id }) ERR-NOT-FOUND))
        (milestone (unwrap! (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id }) ERR-NOT-FOUND))
        (coordinator (get coordinator project))
    )
        ;; Verify authorization
        (asserts! (is-eq tx-sender coordinator) ERR-UNAUTHORIZED)
        
        ;; Check if already completed
        (asserts! (not (get is-completed milestone)) ERR-INVALID-MILESTONE)
        
        ;; Update milestone
        (map-set project-milestones
            { project-id: project-id, milestone-id: milestone-id }
            (merge milestone {
                is-completed: true,
                completion-date: block-height,
                verifier: (some tx-sender),
                environmental-impact: environmental-impact
            })
        )
        
        ;; Update project completed milestones
        (let (
            (new-completed (+ (get completed-milestones project) u1))
            (total-milestones (get milestone-count project))
        )
            (map-set restoration-projects
                { project-id: project-id }
                (merge project { 
                    completed-milestones: new-completed,
                    status: (if (is-eq new-completed total-milestones) PROJECT-COMPLETE (get status project))
                })
            )
        )
        
        (ok true)
    )
)

(define-public (register-coral-facility
    (location { lat: uint, lon: uint })
    (printing-capacity uint)
    (available-species (list 10 (string-ascii 30)))
)
    (let (
        (facility-id (+ (var-get coral-printing-sites) u1))
        (operator tx-sender)
    )
        (map-set coral-printing-facilities
            { facility-id: facility-id }
            {
                operator: operator,
                location: location,
                printing-capacity: printing-capacity,
                active-projects: u0,
                total-corals-printed: u0,
                success-rate: u100,
                available-species: available-species
            }
        )
        
        ;; Update counter
        (var-set coral-printing-sites facility-id)
        
        (ok facility-id)
    )
)

;; Read-only functions
(define-read-only (get-project (project-id uint))
    (map-get? restoration-projects { project-id: project-id })
)

(define-read-only (get-milestone (project-id uint) (milestone-id uint))
    (map-get? project-milestones { project-id: project-id, milestone-id: milestone-id })
)

(define-read-only (get-organization-info (org principal))
    (map-get? conservation-organizations { organization: org })
)

(define-read-only (get-coral-facility (facility-id uint))
    (map-get? coral-printing-facilities { facility-id: facility-id })
)

(define-read-only (get-platform-stats)
    {
        total-projects: (var-get project-counter),
        total-area: (var-get total-restoration-area),
        total-funding: (var-get total-funding-allocated),
        coral-facilities: (var-get coral-printing-sites)
    }
)

