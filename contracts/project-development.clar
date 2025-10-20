(define-data-var contract-owner principal tx-sender)

(define-map project-sites
    { site-id: uint }
    {
        developer: principal,
        location: (string-ascii 100),
        project-type: (string-ascii 50),
        capacity: uint,
        site-area: uint,
        resource-assessment: uint,
        identification-date: uint,
        status: (string-ascii 20)
    }
)

(define-map feasibility-studies
    { study-id: uint, site-id: uint }
    {
        technical-feasibility: bool,
        economic-feasibility: bool,
        environmental-feasibility: bool,
        grid-connection-cost: uint,
        estimated-capex: uint,
        estimated-annual-revenue: uint,
        payback-period: uint,
        study-date: uint
    }
)

(define-map permit-coordination
    { permit-id: uint, site-id: uint }
    {
        permit-type: (string-ascii 100),
        regulatory-body: (string-ascii 100),
        application-date: uint,
        status: (string-ascii 20),
        approval-date: uint,
        conditions: (list 5 (string-ascii 200)),
        fees-paid: uint
    }
)

(define-map construction-management
    { construction-id: uint, site-id: uint }
    {
        contractor: principal,
        project-phase: (string-ascii 50),
        start-date: uint,
        planned-completion: uint,
        actual-completion: uint,
        budget-allocated: uint,
        budget-spent: uint,
        completion-percentage: uint
    }
)

(define-data-var next-site-id uint u1)
(define-data-var next-study-id uint u1)
(define-data-var next-permit-id uint u1)
(define-data-var next-construction-id uint u1)

(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-SITE-NOT-FOUND (err u404))
(define-constant ERR-INVALID-DATA (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-public (identify-project-site (location (string-ascii 100))
                                     (project-type (string-ascii 50))
                                     (capacity uint)
                                     (site-area uint)
                                     (resource-assessment uint))
    (let ((site-id (var-get next-site-id)))
        (map-set project-sites
            { site-id: site-id }
            {
                developer: tx-sender,
                location: location,
                project-type: project-type,
                capacity: capacity,
                site-area: site-area,
                resource-assessment: resource-assessment,
                identification-date: stacks-block-height,
                status: "identified"
            }
        )
        (var-set next-site-id (+ site-id u1))
        (ok site-id)
    )
)

(define-public (conduct-feasibility-analysis (site-id uint)
                                            (technical-feasibility bool)
                                            (economic-feasibility bool)
                                            (environmental-feasibility bool)
                                            (grid-connection-cost uint)
                                            (estimated-capex uint)
                                            (estimated-annual-revenue uint))
    (let ((study-id (var-get next-study-id)))
        (match (map-get? project-sites { site-id: site-id })
            site-data
            (if (is-eq (get developer site-data) tx-sender)
                (begin
                    (map-set feasibility-studies
                        { study-id: study-id, site-id: site-id }
                        {
                            technical-feasibility: technical-feasibility,
                            economic-feasibility: economic-feasibility,
                            environmental-feasibility: environmental-feasibility,
                            grid-connection-cost: grid-connection-cost,
                            estimated-capex: estimated-capex,
                            estimated-annual-revenue: estimated-annual-revenue,
                            payback-period: (if (> estimated-annual-revenue u0)
                                              (/ estimated-capex estimated-annual-revenue)
                                              u999),
                            study-date: stacks-block-height
                        }
                    )
                    (var-set next-study-id (+ study-id u1))
                    (ok study-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-SITE-NOT-FOUND
        )
    )
)

(define-public (coordinate-permitting (site-id uint)
                                    (permit-type (string-ascii 100))
                                    (regulatory-body (string-ascii 100))
                                    (conditions (list 5 (string-ascii 200)))
                                    (fees-paid uint))
    (let ((permit-id (var-get next-permit-id)))
        (match (map-get? project-sites { site-id: site-id })
            site-data
            (if (is-eq (get developer site-data) tx-sender)
                (begin
                    (map-set permit-coordination
                        { permit-id: permit-id, site-id: site-id }
                        {
                            permit-type: permit-type,
                            regulatory-body: regulatory-body,
                            application-date: stacks-block-height,
                            status: "submitted",
                            approval-date: u0,
                            conditions: conditions,
                            fees-paid: fees-paid
                        }
                    )
                    (var-set next-permit-id (+ permit-id u1))
                    (ok permit-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-SITE-NOT-FOUND
        )
    )
)

(define-public (manage-construction (site-id uint)
                                  (contractor principal)
                                  (project-phase (string-ascii 50))
                                  (planned-completion uint)
                                  (budget-allocated uint))
    (let ((construction-id (var-get next-construction-id)))
        (match (map-get? project-sites { site-id: site-id })
            site-data
            (if (is-eq (get developer site-data) tx-sender)
                (begin
                    (map-set construction-management
                        { construction-id: construction-id, site-id: site-id }
                        {
                            contractor: contractor,
                            project-phase: project-phase,
                            start-date: stacks-block-height,
                            planned-completion: planned-completion,
                            actual-completion: u0,
                            budget-allocated: budget-allocated,
                            budget-spent: u0,
                            completion-percentage: u0
                        }
                    )
                    (var-set next-construction-id (+ construction-id u1))
                    (ok construction-id)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-SITE-NOT-FOUND
        )
    )
)

(define-public (update-permit-status (permit-id uint)
                                   (site-id uint)
                                   (status (string-ascii 20))
                                   (approval-date uint))
    (if (is-eq tx-sender (var-get contract-owner))
        (match (map-get? permit-coordination { permit-id: permit-id, site-id: site-id })
            permit-data
            (begin
                (map-set permit-coordination
                    { permit-id: permit-id, site-id: site-id }
                    (merge permit-data {
                        status: status,
                        approval-date: approval-date
                    })
                )
                (ok true)
            )
            ERR-SITE-NOT-FOUND
        )
        ERR-NOT-AUTHORIZED
    )
)

(define-public (update-construction-progress (construction-id uint)
                                           (site-id uint)
                                           (budget-spent uint)
                                           (completion-percentage uint))
    (match (map-get? construction-management { construction-id: construction-id, site-id: site-id })
        construction-data
        (match (map-get? project-sites { site-id: site-id })
            site-data
            (if (or (is-eq (get developer site-data) tx-sender)
                   (is-eq (get contractor construction-data) tx-sender))
                (begin
                    (map-set construction-management
                        { construction-id: construction-id, site-id: site-id }
                        (merge construction-data {
                            budget-spent: budget-spent,
                            completion-percentage: completion-percentage,
                            actual-completion: (if (>= completion-percentage u100)
                                                 stacks-block-height
                                                 u0)
                        })
                    )
                    (ok true)
                )
                ERR-NOT-AUTHORIZED
            )
            ERR-SITE-NOT-FOUND
        )
        ERR-SITE-NOT-FOUND
    )
)

(define-read-only (get-project-site (site-id uint))
    (map-get? project-sites { site-id: site-id })
)

(define-read-only (get-feasibility-study (study-id uint) (site-id uint))
    (map-get? feasibility-studies { study-id: study-id, site-id: site-id })
)

(define-read-only (get-permit-coordination (permit-id uint) (site-id uint))
    (map-get? permit-coordination { permit-id: permit-id, site-id: site-id })
)

(define-read-only (get-construction-management (construction-id uint) (site-id uint))
    (map-get? construction-management { construction-id: construction-id, site-id: site-id })
)

(define-read-only (get-contract-owner)
    (var-get contract-owner)
)
