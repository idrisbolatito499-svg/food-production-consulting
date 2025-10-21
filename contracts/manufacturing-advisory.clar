;; Food Production Consulting Contract

(define-constant CONTRACT_ADMIN tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_FACILITY_NOT_FOUND (err u101))
(define-constant ERR_ASSESSMENT_NOT_FOUND (err u102))
(define-constant ERR_EQUIPMENT_NOT_FOUND (err u103))
(define-constant ERR_INVALID_EFFICIENCY_SCORE (err u104))
(define-constant ERR_PROJECT_NOT_FOUND (err u105))

(define-data-var next-facility-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var next-equipment-id uint u1)
(define-data-var next-project-id uint u1)

(define-map production-facilities
  uint
  {
    owner: principal,
    facility-name: (string-ascii 100),
    location: (string-ascii 150),
    facility-type: (string-ascii 50),
    production-capacity: uint,
    current-efficiency: uint,
    compliance-status: bool,
    registered-at: uint
  }
)

(define-map process-assessments
  uint
  {
    facility-id: uint,
    consultant: principal,
    assessment-date: uint,
    efficiency-score: uint,
    bottlenecks-identified: (list 10 (string-ascii 100)),
    improvement-areas: (list 10 (string-ascii 100)),
    cost-savings-potential: uint,
    recommendations: (string-ascii 500),
    status: (string-ascii 20)
  }
)

(define-map equipment-recommendations
  uint
  {
    assessment-id: uint,
    equipment-type: (string-ascii 100),
    manufacturer: (string-ascii 100),
    model: (string-ascii 100),
    estimated-cost: uint,
    efficiency-improvement: uint,
    payback-period: uint,
    priority-level: uint
  }
)

(define-map facility-designs
  uint
  {
    facility-id: uint,
    designer: principal,
    design-type: (string-ascii 50),
    layout-optimization: (string-ascii 300),
    workflow-improvements: (string-ascii 300),
    safety-enhancements: (string-ascii 300),
    estimated-timeline: uint,
    project-cost: uint,
    approval-status: (string-ascii 20)
  }
)

(define-map authorized-consultants principal bool)
(define-map facility-access-permissions {facility-id: uint, consultant: principal} bool)

(define-public (add-consultant (consultant principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT_ADMIN) ERR_NOT_AUTHORIZED)
    (ok (map-set authorized-consultants consultant true))
  )
)

(define-public (register-facility
  (facility-name (string-ascii 100))
  (location (string-ascii 150))
  (facility-type (string-ascii 50))
  (production-capacity uint)
  (current-efficiency uint)
)
  (let ((facility-id (var-get next-facility-id)))
    (map-set production-facilities facility-id {
      owner: tx-sender,
      facility-name: facility-name,
      location: location,
      facility-type: facility-type,
      production-capacity: production-capacity,
      current-efficiency: current-efficiency,
      compliance-status: true,
      registered-at: stacks-block-height
    })
    (var-set next-facility-id (+ facility-id u1))
    (ok facility-id)
  )
)

(define-public (grant-facility-access (facility-id uint) (consultant principal))
  (let ((facility-data (unwrap! (map-get? production-facilities facility-id) ERR_FACILITY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner facility-data)) ERR_NOT_AUTHORIZED)
    (ok (map-set facility-access-permissions {facility-id: facility-id, consultant: consultant} true))
  )
)

(define-public (conduct-process-assessment
  (facility-id uint)
  (efficiency-score uint)
  (bottlenecks-identified (list 10 (string-ascii 100)))
  (improvement-areas (list 10 (string-ascii 100)))
  (cost-savings-potential uint)
  (recommendations (string-ascii 500))
)
  (begin
    (asserts! (default-to false (map-get? authorized-consultants tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? facility-access-permissions {facility-id: facility-id, consultant: tx-sender})) ERR_NOT_AUTHORIZED)
    (asserts! (<= efficiency-score u100) ERR_INVALID_EFFICIENCY_SCORE)
    (let ((assessment-id (var-get next-assessment-id)))
      (map-set process-assessments assessment-id {
        facility-id: facility-id,
        consultant: tx-sender,
        assessment-date: stacks-block-height,
        efficiency-score: efficiency-score,
        bottlenecks-identified: bottlenecks-identified,
        improvement-areas: improvement-areas,
        cost-savings-potential: cost-savings-potential,
        recommendations: recommendations,
        status: "COMPLETED"
      })
      (var-set next-assessment-id (+ assessment-id u1))
      (ok assessment-id)
    )
  )
)

(define-public (recommend-equipment
  (assessment-id uint)
  (equipment-type (string-ascii 100))
  (manufacturer (string-ascii 100))
  (model (string-ascii 100))
  (estimated-cost uint)
  (efficiency-improvement uint)
  (payback-period uint)
  (priority-level uint)
)
  (let ((assessment-data (unwrap! (map-get? process-assessments assessment-id) ERR_ASSESSMENT_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get consultant assessment-data)) ERR_NOT_AUTHORIZED)
    (let ((equipment-id (var-get next-equipment-id)))
      (map-set equipment-recommendations equipment-id {
        assessment-id: assessment-id,
        equipment-type: equipment-type,
        manufacturer: manufacturer,
        model: model,
        estimated-cost: estimated-cost,
        efficiency-improvement: efficiency-improvement,
        payback-period: payback-period,
        priority-level: priority-level
      })
      (var-set next-equipment-id (+ equipment-id u1))
      (ok equipment-id)
    )
  )
)

(define-public (create-facility-design
  (facility-id uint)
  (design-type (string-ascii 50))
  (layout-optimization (string-ascii 300))
  (workflow-improvements (string-ascii 300))
  (safety-enhancements (string-ascii 300))
  (estimated-timeline uint)
  (project-cost uint)
)
  (begin
    (asserts! (default-to false (map-get? authorized-consultants tx-sender)) ERR_NOT_AUTHORIZED)
    (asserts! (default-to false (map-get? facility-access-permissions {facility-id: facility-id, consultant: tx-sender})) ERR_NOT_AUTHORIZED)
    (let ((project-id (var-get next-project-id)))
      (map-set facility-designs project-id {
        facility-id: facility-id,
        designer: tx-sender,
        design-type: design-type,
        layout-optimization: layout-optimization,
        workflow-improvements: workflow-improvements,
        safety-enhancements: safety-enhancements,
        estimated-timeline: estimated-timeline,
        project-cost: project-cost,
        approval-status: "PENDING"
      })
      (var-set next-project-id (+ project-id u1))
      (ok project-id)
    )
  )
)

(define-public (approve-facility-design (project-id uint))
  (let ((design-data (unwrap! (map-get? facility-designs project-id) ERR_PROJECT_NOT_FOUND)))
    (let ((facility-data (unwrap! (map-get? production-facilities (get facility-id design-data)) ERR_FACILITY_NOT_FOUND)))
      (asserts! (is-eq tx-sender (get owner facility-data)) ERR_NOT_AUTHORIZED)
      (ok (map-set facility-designs project-id
        (merge design-data { approval-status: "APPROVED" })
      ))
    )
  )
)

(define-public (update-facility-efficiency (facility-id uint) (new-efficiency uint))
  (let ((facility-data (unwrap! (map-get? production-facilities facility-id) ERR_FACILITY_NOT_FOUND)))
    (asserts! (is-eq tx-sender (get owner facility-data)) ERR_NOT_AUTHORIZED)
    (asserts! (<= new-efficiency u100) ERR_INVALID_EFFICIENCY_SCORE)
    (ok (map-set production-facilities facility-id
      (merge facility-data { current-efficiency: new-efficiency })
    ))
  )
)

(define-read-only (get-facility-info (facility-id uint))
  (map-get? production-facilities facility-id)
)

(define-read-only (get-assessment-details (assessment-id uint))
  (map-get? process-assessments assessment-id)
)

(define-read-only (get-equipment-recommendation (equipment-id uint))
  (map-get? equipment-recommendations equipment-id)
)

(define-read-only (get-facility-design (project-id uint))
  (map-get? facility-designs project-id)
)

(define-read-only (check-facility-access (facility-id uint) (consultant principal))
  (default-to false (map-get? facility-access-permissions {facility-id: facility-id, consultant: consultant}))
)

(define-read-only (is-authorized-consultant (consultant principal))
  (default-to false (map-get? authorized-consultants consultant))
)

(define-read-only (calculate-roi-projection
  (efficiency-improvement uint)
  (cost-savings uint)
  (equipment-cost uint)
)
  (if (> equipment-cost u0)
    (/ (* cost-savings u100) equipment-cost)
    u0
  )
)
