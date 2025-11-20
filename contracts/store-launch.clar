(define-data-var next-project-id uint u0)
(define-data-var total-revenue uint u0)

(define-map projects
  { project-id: uint }
  {
    store-name: (string-ascii 100),
    consultant-principal: principal,
    status: (string-ascii 20),
    site-prep-complete: bool,
    inventory-complete: bool,
    staff-training-complete: bool,
    grand-opening-date: uint,
    budget: uint,
    spent: uint
  }
)

(define-map milestones
  { project-id: uint, milestone-index: uint }
  {
    name: (string-ascii 50),
    completed: bool,
    completion-date: uint
  }
)

(define-public (create-project (store-name (string-ascii 100)) (budget uint))
  (let ((project-id (var-get next-project-id)))
    (if (> budget u0)
      (begin
        (map-insert projects
          { project-id: project-id }
          {
            store-name: store-name,
            consultant-principal: tx-sender,
            status: "planning",
            site-prep-complete: false,
            inventory-complete: false,
            staff-training-complete: false,
            grand-opening-date: u0,
            budget: budget,
            spent: u0
          }
        )
        (var-set next-project-id (+ project-id u1))
        (ok project-id)
      )
      (err u1)
    )
  )
)

(define-public (update-site-prep (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project (begin
      (map-insert projects
        { project-id: project-id }
        (merge project { site-prep-complete: true })
      )
      (ok true)
    )
    (err u2)
  )
)

(define-public (update-inventory (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project (begin
      (map-insert projects
        { project-id: project-id }
        (merge project { inventory-complete: true })
      )
      (ok true)
    )
    (err u2)
  )
)

(define-public (update-staff-training (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project (begin
      (map-insert projects
        { project-id: project-id }
        (merge project { staff-training-complete: true })
      )
      (ok true)
    )
    (err u2)
  )
)

(define-public (set-grand-opening-date (project-id uint) (date uint))
  (match (map-get? projects { project-id: project-id })
    project (if (and
      (get site-prep-complete project)
      (get inventory-complete project)
      (get staff-training-complete project)
    )
      (begin
        (map-insert projects
          { project-id: project-id }
          (merge project { grand-opening-date: date, status: "ready" })
        )
        (ok true)
      )
      (err u3)
    )
    (err u2)
  )
)

(define-public (record-expense (project-id uint) (amount uint))
  (match (map-get? projects { project-id: project-id })
    project (if (<= (+ (get spent project) amount) (get budget project))
      (begin
        (map-insert projects
          { project-id: project-id }
          (merge project { spent: (+ (get spent project) amount) })
        )
        (var-set total-revenue (+ (var-get total-revenue) amount))
        (ok true)
      )
      (err u4)
    )
    (err u2)
  )
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-project-status (project-id uint))
  (match (map-get? projects { project-id: project-id })
    project (ok (get status project))
    (err u2)
  )
)

(define-read-only (get-total-revenue)
  (ok (var-get total-revenue))
)

