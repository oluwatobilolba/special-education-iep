;; title: iep-resource-manager
;; version: 1.0.0
;; summary: Special Education IEP Resource Allocation System
;; description: Smart contract for managing individualized education programs (IEPs)
;;              with resource assignment, progress monitoring, and compliance tracking

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))

;; data vars
(define-data-var next-student-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-iep-id uint u1)

;; data maps
(define-map students 
  uint 
  {
    name: (string-ascii 100),
    grade-level: uint,
    disability-category: (string-ascii 50),
    guardian: principal,
    active: bool
  }
)

(define-map resources
  uint
  {
    name: (string-ascii 100),
    resource-type: (string-ascii 50),
    capacity: uint,
    allocated: uint,
    cost-per-hour: uint,
    active: bool
  }
)

(define-map iep-plans
  uint
  {
    student-id: uint,
    start-date: uint,
    end-date: uint,
    goals: (string-ascii 500),
    accommodations: (string-ascii 500),
    created-by: principal,
    status: (string-ascii 20)
  }
)

(define-map resource-allocations
  {iep-id: uint, resource-id: uint}
  {
    hours-per-week: uint,
    start-date: uint,
    end-date: uint,
    assigned-staff: (string-ascii 100)
  }
)

(define-map progress-reports
  {student-id: uint, report-id: uint}
  {
    reporting-period: (string-ascii 50),
    goal-progress: (string-ascii 1000),
    behavioral-notes: (string-ascii 1000),
    next-steps: (string-ascii 500),
    created-date: uint,
    created-by: principal
  }
)

(define-map compliance-tracking
  uint
  {
    student-id: uint,
    last-evaluation-date: uint,
    next-evaluation-due: uint,
    iep-meeting-dates: (list 10 uint),
    compliance-status: (string-ascii 20)
  }
)

;; public functions

;; Register a new student
(define-public (register-student 
  (name (string-ascii 100))
  (grade-level uint)
  (disability-category (string-ascii 50))
  (guardian principal)
  )
  (let ((student-id (var-get next-student-id)))
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> grade-level u0) ERR-INVALID-INPUT)
    (map-set students student-id {
      name: name,
      grade-level: grade-level,
      disability-category: disability-category,
      guardian: guardian,
      active: true
    })
    (var-set next-student-id (+ student-id u1))
    (ok student-id)
  )
)

;; Add a resource to the system
(define-public (add-resource
  (name (string-ascii 100))
  (resource-type (string-ascii 50))
  (capacity uint)
  (cost-per-hour uint)
  )
  (let ((resource-id (var-get next-resource-id)))
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> (len name) u0) ERR-INVALID-INPUT)
    (asserts! (> capacity u0) ERR-INVALID-INPUT)
    (map-set resources resource-id {
      name: name,
      resource-type: resource-type,
      capacity: capacity,
      allocated: u0,
      cost-per-hour: cost-per-hour,
      active: true
    })
    (var-set next-resource-id (+ resource-id u1))
    (ok resource-id)
  )
)

;; Create an IEP plan
(define-public (create-iep
  (student-id uint)
  (start-date uint)
  (end-date uint)
  (goals (string-ascii 500))
  (accommodations (string-ascii 500))
  )
  (let ((iep-id (var-get next-iep-id)))
    (asserts! (is-some (map-get? students student-id)) ERR-NOT-FOUND)
    (asserts! (> end-date start-date) ERR-INVALID-INPUT)
    (asserts! (> (len goals) u0) ERR-INVALID-INPUT)
    (map-set iep-plans iep-id {
      student-id: student-id,
      start-date: start-date,
      end-date: end-date,
      goals: goals,
      accommodations: accommodations,
      created-by: tx-sender,
      status: "active"
    })
    (var-set next-iep-id (+ iep-id u1))
    (ok iep-id)
  )
)

;; Allocate resource to IEP
(define-public (allocate-resource
  (iep-id uint)
  (resource-id uint)
  (hours-per-week uint)
  (start-date uint)
  (end-date uint)
  (assigned-staff (string-ascii 100))
  )
  (let (
    (resource (unwrap! (map-get? resources resource-id) ERR-NOT-FOUND))
    (new-allocated (+ (get allocated resource) hours-per-week))
  )
    (asserts! (is-some (map-get? iep-plans iep-id)) ERR-NOT-FOUND)
    (asserts! (<= new-allocated (get capacity resource)) ERR-INVALID-INPUT)
    (asserts! (> end-date start-date) ERR-INVALID-INPUT)
    (asserts! (> hours-per-week u0) ERR-INVALID-INPUT)
    
    ;; Update resource allocation
    (map-set resources resource-id 
      (merge resource {allocated: new-allocated})
    )
    
    ;; Create allocation record
    (map-set resource-allocations {iep-id: iep-id, resource-id: resource-id} {
      hours-per-week: hours-per-week,
      start-date: start-date,
      end-date: end-date,
      assigned-staff: assigned-staff
    })
    (ok true)
  )
)

;; Add progress report
(define-public (add-progress-report
  (student-id uint)
  (report-id uint)
  (reporting-period (string-ascii 50))
  (goal-progress (string-ascii 1000))
  (behavioral-notes (string-ascii 1000))
  (next-steps (string-ascii 500))
  )
  (begin
    (asserts! (is-some (map-get? students student-id)) ERR-NOT-FOUND)
    (asserts! (> (len goal-progress) u0) ERR-INVALID-INPUT)
    (map-set progress-reports {student-id: student-id, report-id: report-id} {
      reporting-period: reporting-period,
      goal-progress: goal-progress,
      behavioral-notes: behavioral-notes,
      next-steps: next-steps,
      created-date: stacks-block-height,
      created-by: tx-sender
    })
    (ok true)
  )
)

;; Update compliance tracking
(define-public (update-compliance
  (student-id uint)
  (last-evaluation-date uint)
  (next-evaluation-due uint)
  (meeting-dates (list 10 uint))
  (compliance-status (string-ascii 20))
  )
  (begin
    (asserts! (is-some (map-get? students student-id)) ERR-NOT-FOUND)
    (asserts! (> next-evaluation-due last-evaluation-date) ERR-INVALID-INPUT)
    (map-set compliance-tracking student-id {
      student-id: student-id,
      last-evaluation-date: last-evaluation-date,
      next-evaluation-due: next-evaluation-due,
      iep-meeting-dates: meeting-dates,
      compliance-status: compliance-status
    })
    (ok true)
  )
)

;; read only functions

;; Get student information
(define-read-only (get-student (student-id uint))
  (map-get? students student-id)
)

;; Get resource information
(define-read-only (get-resource (resource-id uint))
  (map-get? resources resource-id)
)

;; Get IEP plan
(define-read-only (get-iep (iep-id uint))
  (map-get? iep-plans iep-id)
)

;; Get resource allocation
(define-read-only (get-allocation (iep-id uint) (resource-id uint))
  (map-get? resource-allocations {iep-id: iep-id, resource-id: resource-id})
)

;; Get progress report
(define-read-only (get-progress-report (student-id uint) (report-id uint))
  (map-get? progress-reports {student-id: student-id, report-id: report-id})
)

;; Get compliance status
(define-read-only (get-compliance (student-id uint))
  (map-get? compliance-tracking student-id)
)

;; Get resource utilization percentage
(define-read-only (get-resource-utilization (resource-id uint))
  (match (map-get? resources resource-id)
    resource (if (is-eq (get capacity resource) u0)
               u0
               (/ (* (get allocated resource) u100) (get capacity resource)))
    u0
  )
)

;; Calculate total allocation cost for IEP
(define-read-only (calculate-iep-cost (iep-id uint) (resource-id uint))
  (match (map-get? resource-allocations {iep-id: iep-id, resource-id: resource-id})
    allocation
      (match (map-get? resources resource-id)
        resource (* (get hours-per-week allocation) (get cost-per-hour resource))
        u0
      )
    u0
  )
)
