(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-PROJECT (err u2))
(define-constant ERR-INVALID-AMOUNT (err u3))
(define-constant ERR-PROJECT-COMPLETE (err u4))
(define-constant ERR-INSUFFICIENT-FUNDS (err u5))
(define-constant ERR-INVALID-STATUS (err u6))

(define-data-var next-project-id uint u0)
(define-data-var project-management-fee-bps uint u300)

(define-map renovation-projects
  { project-id: uint }
  {
    retailer: principal,
    location: (string-ascii 150),
    budget: uint,
    spent: uint,
    start-date: uint,
    completion-target: uint,
    actual-completion: uint,
    status: uint,
    design-approved: bool
  }
)

(define-map contractor-assignments
  { project-id: uint, contractor-index: uint }
  {
    contractor: principal,
    contract-type: uint,
    assigned-budget: uint,
    paid-amount: uint,
    work-status: uint,
    completion-date: uint
  }
)

(define-map fixture-inventory
  { project-id: uint, fixture-index: uint }
  {
    fixture-type: (string-ascii 100),
    quantity: uint,
    unit-cost: uint,
    total-cost: uint,
    installed-quantity: uint,
    installation-date: uint
  }
)

(define-map retailer-balances
  { retailer: principal }
  { allocated-budget: uint, spent-to-date: uint }
)

(define-public (create-project
  (location (string-ascii 150))
  (total-budget uint)
  (timeline-days uint)
)
  (begin
    (asserts! (> (string-len location) u0) ERR-INVALID-PROJECT)
    (asserts! (> total-budget u0) ERR-INVALID-AMOUNT)
    (asserts! (> timeline-days u0) ERR-INVALID-PROJECT)
    
    (let ((project-id (var-get next-project-id)))
      (let ((completion-target (+ block-height (* timeline-days u144))))
        (map-set renovation-projects
          { project-id: project-id }
          {
            retailer: tx-sender,
            location: location,
            budget: total-budget,
            spent: u0,
            start-date: block-height,
            completion-target: completion-target,
            actual-completion: u0,
            status: u0,
            design-approved: false
          }
        )
        
        (map-set retailer-balances
          { retailer: tx-sender }
          { allocated-budget: total-budget, spent-to-date: u0 }
        )
        
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
      )
    )
  )
)

(define-public (approve-design (project-id uint))
  (begin
    (let ((project (unwrap! (map-get? renovation-projects { project-id: project-id }) ERR-INVALID-PROJECT)))
      (asserts! (is-eq (get retailer project) tx-sender) ERR-UNAUTHORIZED)
      (asserts! (is-eq (get status project) u0) ERR-PROJECT-COMPLETE)
      
      (map-set renovation-projects
        { project-id: project-id }
        (merge project { design-approved: true, status: u1 })
      )
      (ok true)
    )
  )
)

(define-public (assign-contractor
  (project-id uint)
  (contractor-index uint)
  (contractor principal)
  (contract-type uint)
  (assigned-budget uint)
)
  (begin
    (asserts! (> assigned-budget u0) ERR-INVALID-AMOUNT)
    (let ((project (unwrap! (map-get? renovation-projects { project-id: project-id }) ERR-INVALID-PROJECT)))
      (asserts! (is-eq (get retailer project) tx-sender) ERR-UNAUTHORIZED)
      (asserts! (get design-approved project) ERR-INVALID-STATUS)
      (asserts! (<= (+ (get spent project) assigned-budget) (get budget project)) ERR-INSUFFICIENT-FUNDS)
      
      (map-set contractor-assignments
        { project-id: project-id, contractor-index: contractor-index }
        {
          contractor: contractor,
          contract-type: contract-type,
          assigned-budget: assigned-budget,
          paid-amount: u0,
          work-status: u0,
          completion-date: u0
        }
      )
      (ok true)
    )
  )
)

(define-public (record-fixture-installation
  (project-id uint)
  (fixture-index uint)
  (fixture-type (string-ascii 100))
  (quantity uint)
  (unit-cost uint)
)
  (begin
    (asserts! (> (string-len fixture-type) u0) ERR-INVALID-PROJECT)
    (asserts! (> quantity u0) ERR-INVALID-AMOUNT)
    (asserts! (> unit-cost u0) ERR-INVALID-AMOUNT)
    
    (let ((project (unwrap! (map-get? renovation-projects { project-id: project-id }) ERR-INVALID-PROJECT)))
      (asserts! (is-eq (get retailer project) tx-sender) ERR-UNAUTHORIZED)
      
      (let ((total-cost (* quantity unit-cost)))
        (asserts! (<= (+ (get spent project) total-cost) (get budget project)) ERR-INSUFFICIENT-FUNDS)
        
        (map-set fixture-inventory
          { project-id: project-id, fixture-index: fixture-index }
          {
            fixture-type: fixture-type,
            quantity: quantity,
            unit-cost: unit-cost,
            total-cost: total-cost,
            installed-quantity: u0,
            installation-date: u0
          }
        )
        (ok true)
      )
    )
  )
)

(define-public (record-spending
  (project-id uint)
  (amount uint)
)
  (begin
    (asserts! (> amount u0) ERR-INVALID-AMOUNT)
    (let ((project (unwrap! (map-get? renovation-projects { project-id: project-id }) ERR-INVALID-PROJECT)))
      (asserts! (is-eq (get retailer project) tx-sender) ERR-UNAUTHORIZED)
      (asserts! (< (get spent project) (get budget project)) ERR-PROJECT-COMPLETE)
      
      (let ((new-spent (+ (get spent project) amount)))
        (asserts! (<= new-spent (get budget project)) ERR-INSUFFICIENT-FUNDS)
        
        (map-set renovation-projects
          { project-id: project-id }
          (merge project { spent: new-spent })
        )
        
        (let ((balance (map-get? retailer-balances { retailer: tx-sender })))
          (map-set retailer-balances
            { retailer: tx-sender }
            {
              allocated-budget: (get allocated-budget (default-to { allocated-budget: u0, spent-to-date: u0 } balance)),
              spent-to-date: (+ (get spent-to-date (default-to { allocated-budget: u0, spent-to-date: u0 } balance)) amount)
            }
          )
        )
        (ok true)
      )
    )
  )
)

(define-public (complete-project (project-id uint))
  (begin
    (let ((project (unwrap! (map-get? renovation-projects { project-id: project-id }) ERR-INVALID-PROJECT)))
      (asserts! (is-eq (get retailer project) tx-sender) ERR-UNAUTHORIZED)
      (asserts! (not (is-eq (get status project) u2)) ERR-PROJECT-COMPLETE)
      
      (map-set renovation-projects
        { project-id: project-id }
        (merge project { status: u2, actual-completion: block-height })
      )
      (ok true)
    )
  )
)

(define-read-only (get-project (project-id uint))
  (map-get? renovation-projects { project-id: project-id })
)

(define-read-only (get-contractor (project-id uint) (contractor-index uint))
  (map-get? contractor-assignments { project-id: project-id, contractor-index: contractor-index })
)

(define-read-only (get-fixture (project-id uint) (fixture-index uint))
  (map-get? fixture-inventory { project-id: project-id, fixture-index: fixture-index })
)

(define-read-only (get-retailer-budget (retailer principal))
  (default-to { allocated-budget: u0, spent-to-date: u0 } (map-get? retailer-balances { retailer: retailer }))
)

