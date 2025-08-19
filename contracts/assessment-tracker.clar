;; Assessment Tracker Contract
;; Manages organizational assessments and improvement initiatives

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-ASSESSMENT-NOT-FOUND (err u101))
(define-constant ERR-INVALID-INPUT (err u102))
(define-constant ERR-INITIATIVE-NOT-FOUND (err u103))

;; Data Variables
(define-data-var assessment-counter uint u0)
(define-data-var initiative-counter uint u0)

;; Data Maps
(define-map assessments uint {
  organization: principal,
  assessment-type: (string-ascii 50),
  score: uint,
  recommendations: (string-utf8 500),
  assessor: principal,
  created-at: uint,
  status: (string-ascii 20)
})

(define-map improvement-initiatives uint {
  assessment-id: uint,
  title: (string-utf8 100),
  description: (string-utf8 500),
  target-score: uint,
  current-progress: uint,
  responsible-party: principal,
  deadline: uint,
  status: (string-ascii 20),
  created-at: uint
})

(define-map assessment-permissions principal bool)

;; Authorization Functions
(define-private (is-authorized (user principal))
  (or (is-eq user CONTRACT-OWNER)
      (default-to false (map-get? assessment-permissions user))))

;; Validation Functions
(define-private (is-valid-score (score uint))
  (and (>= score u0) (<= score u100)))

(define-private (is-valid-progress (progress uint))
  (and (>= progress u0) (<= progress u100)))

;; Public Functions
(define-public (create-assessment (assessment-type (string-ascii 50)) (score uint) (recommendations (string-utf8 500)))
  (let ((assessment-id (+ (var-get assessment-counter) u1)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-score score) ERR-INVALID-INPUT)
    (asserts! (> (len assessment-type) u0) ERR-INVALID-INPUT)

    (map-set assessments assessment-id {
      organization: tx-sender,
      assessment-type: assessment-type,
      score: score,
      recommendations: recommendations,
      assessor: tx-sender,
      created-at: block-height,
      status: "active"
    })

    (var-set assessment-counter assessment-id)
    (ok assessment-id)))

(define-public (update-assessment-score (assessment-id uint) (new-score uint))
  (let ((assessment (unwrap! (map-get? assessments assessment-id) ERR-ASSESSMENT-NOT-FOUND)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-score new-score) ERR-INVALID-INPUT)

    (map-set assessments assessment-id (merge assessment { score: new-score }))
    (ok true)))

(define-public (create-improvement-initiative
  (assessment-id uint)
  (title (string-utf8 100))
  (description (string-utf8 500))
  (target-score uint)
  (deadline uint))
  (let ((initiative-id (+ (var-get initiative-counter) u1)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-some (map-get? assessments assessment-id)) ERR-ASSESSMENT-NOT-FOUND)
    (asserts! (is-valid-score target-score) ERR-INVALID-INPUT)
    (asserts! (> deadline block-height) ERR-INVALID-INPUT)

    (map-set improvement-initiatives initiative-id {
      assessment-id: assessment-id,
      title: title,
      description: description,
      target-score: target-score,
      current-progress: u0,
      responsible-party: tx-sender,
      deadline: deadline,
      status: "planning",
      created-at: block-height
    })

    (var-set initiative-counter initiative-id)
    (ok initiative-id)))

(define-public (update-initiative-progress (initiative-id uint) (progress uint))
  (let ((initiative (unwrap! (map-get? improvement-initiatives initiative-id) ERR-INITIATIVE-NOT-FOUND)))
    (asserts! (is-authorized tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-valid-progress progress) ERR-INVALID-INPUT)

    (map-set improvement-initiatives initiative-id
      (merge initiative { current-progress: progress }))
    (ok true)))

(define-public (grant-assessment-permission (user principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-NOT-AUTHORIZED)
    (map-set assessment-permissions user true)
    (ok true)))

;; Read-only Functions
(define-read-only (get-assessment (assessment-id uint))
  (map-get? assessments assessment-id))

(define-read-only (get-improvement-initiative (initiative-id uint))
  (map-get? improvement-initiatives initiative-id))

(define-read-only (get-assessment-count)
  (var-get assessment-counter))

(define-read-only (get-initiative-count)
  (var-get initiative-counter))
