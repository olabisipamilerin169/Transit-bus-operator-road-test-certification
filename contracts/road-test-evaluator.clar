;; title: road-test-evaluator
;; version: 1.0.0
;; summary: Transit bus operator road test certification and skills assessment system
;; description: Conduct driving assessments, evaluate skills, test route knowledge, certify competency,
;;              and ensure passenger safety

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-invalid-input (err u103))
(define-constant err-unauthorized (err u104))
(define-constant err-invalid-status (err u105))
(define-constant err-not-qualified (err u106))
(define-constant err-expired (err u107))

;; Assessment status codes
(define-constant status-scheduled u1)
(define-constant status-in-progress u2)
(define-constant status-completed u3)
(define-constant status-passed u4)
(define-constant status-failed u5)

;; Certification status
(define-constant cert-active u1)
(define-constant cert-expired u2)
(define-constant cert-suspended u3)
(define-constant cert-revoked u4)

;; Minimum passing scores
(define-constant min-driving-score u70)
(define-constant min-route-knowledge-score u80)
(define-constant min-safety-score u90)
(define-constant min-overall-score u75)

;; Data Variables
(define-data-var assessment-counter uint u0)
(define-data-var operator-counter uint u0)
(define-data-var evaluator-counter uint u0)
(define-data-var certification-counter uint u0)

;; Data Maps

;; Bus operators
(define-map operators
  { operator-id: uint }
  {
    operator-principal: principal,
    full-name: (string-ascii 100),
    license-number: (string-ascii 50),
    hire-date: uint,
    status: (string-ascii 20),
    registered-at: uint,
    active: bool
  }
)

;; Principal to operator ID mapping
(define-map operator-principals
  { operator-principal: principal }
  { operator-id: uint }
)

;; Evaluators
(define-map evaluators
  { evaluator-id: uint }
  {
    evaluator-principal: principal,
    full-name: (string-ascii 100),
    certification-number: (string-ascii 50),
    specializations: (string-ascii 200),
    registered-at: uint,
    active: bool
  }
)

;; Principal to evaluator ID mapping
(define-map evaluator-principals
  { evaluator-principal: principal }
  { evaluator-id: uint }
)

;; Road test assessments
(define-map assessments
  { assessment-id: uint }
  {
    operator-id: uint,
    evaluator-id: uint,
    scheduled-date: uint,
    assessment-date: (optional uint),
    route-id: (string-ascii 50),
    status: uint,
    driving-score: (optional uint),
    route-knowledge-score: (optional uint),
    safety-score: (optional uint),
    vehicle-operation-score: (optional uint),
    passenger-interaction-score: (optional uint),
    overall-score: (optional uint),
    passed: (optional bool),
    notes: (string-utf8 1000),
    created-at: uint
  }
)

;; Route knowledge tests
(define-map route-tests
  { assessment-id: uint }
  {
    route-id: (string-ascii 50),
    total-stops: uint,
    correct-stops: uint,
    navigation-accuracy: uint,
    schedule-knowledge: uint,
    transfer-points-known: uint,
    score: uint,
    tested-at: uint
  }
)

;; Skills evaluation details
(define-map skills-evaluation
  { assessment-id: uint }
  {
    vehicle-control: uint,
    braking-smoothness: uint,
    turning-precision: uint,
    mirror-usage: uint,
    signal-compliance: uint,
    speed-management: uint,
    parking-accuracy: uint,
    door-operation: uint,
    emergency-procedures: uint,
    evaluated-at: uint
  }
)

;; Certifications
(define-map certifications
  { certification-id: uint }
  {
    operator-id: uint,
    assessment-id: uint,
    issued-date: uint,
    expiration-date: uint,
    certification-level: (string-ascii 50),
    authorized-routes: (string-ascii 500),
    status: uint,
    issued-by: principal,
    notes: (string-utf8 500)
  }
)

;; Operator to current certification mapping
(define-map operator-certifications
  { operator-id: uint }
  { certification-id: uint, issued-at: uint }
)

;; Public Functions

;; Register a bus operator
(define-public (register-operator (full-name (string-ascii 100))
                                  (license-number (string-ascii 50))
                                  (hire-date uint))
  (let
    (
      (operator-id (+ (var-get operator-counter) u1))
    )
    (asserts! (> (len full-name) u0) err-invalid-input)
    (asserts! (> (len license-number) u0) err-invalid-input)
    (asserts! (is-none (map-get? operator-principals { operator-principal: tx-sender })) err-already-exists)
    
    (map-set operators
      { operator-id: operator-id }
      {
        operator-principal: tx-sender,
        full-name: full-name,
        license-number: license-number,
        hire-date: hire-date,
        status: "trainee",
        registered-at: block-height,
        active: true
      }
    )
    
    (map-set operator-principals
      { operator-principal: tx-sender }
      { operator-id: operator-id }
    )
    
    (var-set operator-counter operator-id)
    (ok operator-id)
  )
)

;; Register an evaluator
(define-public (register-evaluator (full-name (string-ascii 100))
                                   (certification-number (string-ascii 50))
                                   (specializations (string-ascii 200)))
  (let
    (
      (evaluator-id (+ (var-get evaluator-counter) u1))
    )
    (asserts! (> (len full-name) u0) err-invalid-input)
    (asserts! (> (len certification-number) u0) err-invalid-input)
    (asserts! (is-none (map-get? evaluator-principals { evaluator-principal: tx-sender })) err-already-exists)
    
    (map-set evaluators
      { evaluator-id: evaluator-id }
      {
        evaluator-principal: tx-sender,
        full-name: full-name,
        certification-number: certification-number,
        specializations: specializations,
        registered-at: block-height,
        active: true
      }
    )
    
    (map-set evaluator-principals
      { evaluator-principal: tx-sender }
      { evaluator-id: evaluator-id }
    )
    
    (var-set evaluator-counter evaluator-id)
    (ok evaluator-id)
  )
)

;; Schedule a road test assessment
(define-public (schedule-assessment (operator-id uint)
                                    (evaluator-id uint)
                                    (scheduled-date uint)
                                    (route-id (string-ascii 50)))
  (let
    (
      (assessment-id (+ (var-get assessment-counter) u1))
      (evaluator-data (unwrap! (map-get? evaluator-principals { evaluator-principal: tx-sender }) err-unauthorized))
    )
    (asserts! (is-some (map-get? operators { operator-id: operator-id })) err-not-found)
    (asserts! (is-eq (get evaluator-id evaluator-data) evaluator-id) err-unauthorized)
    (asserts! (> (len route-id) u0) err-invalid-input)
    
    (map-set assessments
      { assessment-id: assessment-id }
      {
        operator-id: operator-id,
        evaluator-id: evaluator-id,
        scheduled-date: scheduled-date,
        assessment-date: none,
        route-id: route-id,
        status: status-scheduled,
        driving-score: none,
        route-knowledge-score: none,
        safety-score: none,
        vehicle-operation-score: none,
        passenger-interaction-score: none,
        overall-score: none,
        passed: none,
        notes: u"",
        created-at: block-height
      }
    )
    
    (var-set assessment-counter assessment-id)
    (ok assessment-id)
  )
)

;; Start an assessment
(define-public (start-assessment (assessment-id uint))
  (let
    (
      (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
      (evaluator-data (unwrap! (map-get? evaluator-principals { evaluator-principal: tx-sender }) err-unauthorized))
    )
    (asserts! (is-eq (get evaluator-id evaluator-data) (get evaluator-id assessment)) err-unauthorized)
    (asserts! (is-eq (get status assessment) status-scheduled) err-invalid-status)
    
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment {
        status: status-in-progress,
        assessment-date: (some block-height)
      })
    )
    (ok true)
  )
)

;; Record route knowledge test results
(define-public (record-route-test (assessment-id uint)
                                  (total-stops uint)
                                  (correct-stops uint)
                                  (navigation-accuracy uint)
                                  (schedule-knowledge uint)
                                  (transfer-points-known uint))
  (let
    (
      (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
      (evaluator-data (unwrap! (map-get? evaluator-principals { evaluator-principal: tx-sender }) err-unauthorized))
      (score (/ (+ (/ (* correct-stops u100) total-stops)
                   navigation-accuracy
                   schedule-knowledge
                   transfer-points-known) u4))
    )
    (asserts! (is-eq (get evaluator-id evaluator-data) (get evaluator-id assessment)) err-unauthorized)
    (asserts! (is-eq (get status assessment) status-in-progress) err-invalid-status)
    (asserts! (<= navigation-accuracy u100) err-invalid-input)
    (asserts! (<= schedule-knowledge u100) err-invalid-input)
    (asserts! (<= transfer-points-known u100) err-invalid-input)
    
    (map-set route-tests
      { assessment-id: assessment-id }
      {
        route-id: (get route-id assessment),
        total-stops: total-stops,
        correct-stops: correct-stops,
        navigation-accuracy: navigation-accuracy,
        schedule-knowledge: schedule-knowledge,
        transfer-points-known: transfer-points-known,
        score: score,
        tested-at: block-height
      }
    )
    
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment { route-knowledge-score: (some score) })
    )
    (ok score)
  )
)

;; Record skills evaluation
(define-public (record-skills-evaluation (assessment-id uint)
                                         (vehicle-control uint)
                                         (braking-smoothness uint)
                                         (turning-precision uint)
                                         (mirror-usage uint)
                                         (signal-compliance uint)
                                         (speed-management uint)
                                         (parking-accuracy uint)
                                         (door-operation uint)
                                         (emergency-procedures uint))
  (let
    (
      (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
      (evaluator-data (unwrap! (map-get? evaluator-principals { evaluator-principal: tx-sender }) err-unauthorized))
    )
    (asserts! (is-eq (get evaluator-id evaluator-data) (get evaluator-id assessment)) err-unauthorized)
    (asserts! (is-eq (get status assessment) status-in-progress) err-invalid-status)
    (asserts! (<= vehicle-control u100) err-invalid-input)
    (asserts! (<= braking-smoothness u100) err-invalid-input)
    (asserts! (<= turning-precision u100) err-invalid-input)
    (asserts! (<= mirror-usage u100) err-invalid-input)
    (asserts! (<= signal-compliance u100) err-invalid-input)
    (asserts! (<= speed-management u100) err-invalid-input)
    (asserts! (<= parking-accuracy u100) err-invalid-input)
    (asserts! (<= door-operation u100) err-invalid-input)
    (asserts! (<= emergency-procedures u100) err-invalid-input)
    
    (map-set skills-evaluation
      { assessment-id: assessment-id }
      {
        vehicle-control: vehicle-control,
        braking-smoothness: braking-smoothness,
        turning-precision: turning-precision,
        mirror-usage: mirror-usage,
        signal-compliance: signal-compliance,
        speed-management: speed-management,
        parking-accuracy: parking-accuracy,
        door-operation: door-operation,
        emergency-procedures: emergency-procedures,
        evaluated-at: block-height
      }
    )
    (ok true)
  )
)

;; Complete assessment and calculate final scores
(define-public (complete-assessment (assessment-id uint)
                                    (driving-score uint)
                                    (safety-score uint)
                                    (vehicle-operation-score uint)
                                    (passenger-interaction-score uint)
                                    (notes (string-utf8 1000)))
  (let
    (
      (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
      (evaluator-data (unwrap! (map-get? evaluator-principals { evaluator-principal: tx-sender }) err-unauthorized))
      (route-knowledge (default-to u0 (get route-knowledge-score assessment)))
      (overall (/ (+ driving-score route-knowledge safety-score vehicle-operation-score passenger-interaction-score) u5))
      (passed (and (>= driving-score min-driving-score)
                   (>= route-knowledge min-route-knowledge-score)
                   (>= safety-score min-safety-score)
                   (>= overall min-overall-score)))
    )
    (asserts! (is-eq (get evaluator-id evaluator-data) (get evaluator-id assessment)) err-unauthorized)
    (asserts! (is-eq (get status assessment) status-in-progress) err-invalid-status)
    (asserts! (<= driving-score u100) err-invalid-input)
    (asserts! (<= safety-score u100) err-invalid-input)
    (asserts! (<= vehicle-operation-score u100) err-invalid-input)
    (asserts! (<= passenger-interaction-score u100) err-invalid-input)
    
    (map-set assessments
      { assessment-id: assessment-id }
      (merge assessment {
        status: (if passed status-passed status-failed),
        driving-score: (some driving-score),
        safety-score: (some safety-score),
        vehicle-operation-score: (some vehicle-operation-score),
        passenger-interaction-score: (some passenger-interaction-score),
        overall-score: (some overall),
        passed: (some passed),
        notes: notes
      })
    )
    (ok { passed: passed, overall-score: overall })
  )
)

;; Issue certification to qualified operator
(define-public (issue-certification (operator-id uint)
                                    (assessment-id uint)
                                    (expiration-date uint)
                                    (certification-level (string-ascii 50))
                                    (authorized-routes (string-ascii 500))
                                    (notes (string-utf8 500)))
  (let
    (
      (certification-id (+ (var-get certification-counter) u1))
      (assessment (unwrap! (map-get? assessments { assessment-id: assessment-id }) err-not-found))
      (passed (unwrap! (get passed assessment) err-not-qualified))
    )
    (asserts! passed err-not-qualified)
    (asserts! (is-eq (get operator-id assessment) operator-id) err-invalid-input)
    (asserts! (> expiration-date block-height) err-invalid-input)
    
    (map-set certifications
      { certification-id: certification-id }
      {
        operator-id: operator-id,
        assessment-id: assessment-id,
        issued-date: block-height,
        expiration-date: expiration-date,
        certification-level: certification-level,
        authorized-routes: authorized-routes,
        status: cert-active,
        issued-by: tx-sender,
        notes: notes
      }
    )
    
    (map-set operator-certifications
      { operator-id: operator-id }
      { certification-id: certification-id, issued-at: block-height }
    )
    
    (var-set certification-counter certification-id)
    (ok certification-id)
  )
)

;; Update certification status
(define-public (update-certification-status (certification-id uint) (new-status uint))
  (let
    (
      (cert (unwrap! (map-get? certifications { certification-id: certification-id }) err-not-found))
    )
    (asserts! (or (is-eq new-status cert-active)
                  (is-eq new-status cert-expired)
                  (is-eq new-status cert-suspended)
                  (is-eq new-status cert-revoked)) err-invalid-input)
    
    (map-set certifications
      { certification-id: certification-id }
      (merge cert { status: new-status })
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get operator details
(define-read-only (get-operator (operator-id uint))
  (map-get? operators { operator-id: operator-id })
)

;; Get operator by principal
(define-read-only (get-operator-by-principal (operator-principal principal))
  (match (map-get? operator-principals { operator-principal: operator-principal })
    op-data (map-get? operators { operator-id: (get operator-id op-data) })
    none
  )
)

;; Get evaluator details
(define-read-only (get-evaluator (evaluator-id uint))
  (map-get? evaluators { evaluator-id: evaluator-id })
)

;; Get assessment details
(define-read-only (get-assessment (assessment-id uint))
  (map-get? assessments { assessment-id: assessment-id })
)

;; Get route test results
(define-read-only (get-route-test (assessment-id uint))
  (map-get? route-tests { assessment-id: assessment-id })
)

;; Get skills evaluation
(define-read-only (get-skills-evaluation (assessment-id uint))
  (map-get? skills-evaluation { assessment-id: assessment-id })
)

;; Get certification details
(define-read-only (get-certification (certification-id uint))
  (map-get? certifications { certification-id: certification-id })
)

;; Get operator's current certification
(define-read-only (get-operator-certification (operator-id uint))
  (match (map-get? operator-certifications { operator-id: operator-id })
    cert-data (map-get? certifications { certification-id: (get certification-id cert-data) })
    none
  )
)

;; Check if operator is certified
(define-read-only (is-operator-certified (operator-id uint))
  (match (map-get? operator-certifications { operator-id: operator-id })
    cert-data
      (match (map-get? certifications { certification-id: (get certification-id cert-data) })
        cert (ok (and (is-eq (get status cert) cert-active)
                      (> (get expiration-date cert) block-height)))
        err-not-found
      )
    err-not-found
  )
)

;; Get counters
(define-read-only (get-assessment-count)
  (ok (var-get assessment-counter))
)

(define-read-only (get-operator-count)
  (ok (var-get operator-counter))
)

(define-read-only (get-evaluator-count)
  (ok (var-get evaluator-counter))
)

(define-read-only (get-certification-count)
  (ok (var-get certification-counter))
)

