(define-map system-selection
  { selection-id: uint }
  {
    client: principal,
    vendor: (string-ascii 100),
    system-type: (string-ascii 100),
    implementation-stage: (string-ascii 50),
    cost-estimate: uint,
    selection-date: uint
  }
)

(define-map installation-tracking
  { install-id: uint }
  {
    selection-id: uint,
    installation-status: (string-ascii 50),
    percent-complete: uint,
    start-date: uint,
    expected-completion: uint,
    technician: principal
  }
)

(define-map training-delivery
  { training-id: uint }
  {
    install-id: uint,
    training-topic: (string-ascii 100),
    participants-count: uint,
    completion-status: (string-ascii 50),
    trainer: principal,
    delivery-date: uint
  }
)

(define-map support-tracking
  { support-id: uint }
  {
    install-id: uint,
    support-ticket: (string-ascii 50),
    issue-description: (string-ascii 200),
    resolution-status: (string-ascii 50),
    support-level: uint,
    ticket-date: uint
  }
)

(define-data-var selection-counter uint u0)
(define-data-var install-counter uint u0)
(define-data-var training-counter uint u0)
(define-data-var support-counter uint u0)
(define-data-var sequence-id uint u0)

(define-constant min-cost u1000)
(define-constant max-percent u100)
(define-constant max-support-level u5)

(define-public (select-system
  (vendor (string-ascii 100))
  (system-type (string-ascii 100))
  (cost-estimate uint)
)
  (let ((selection-id (var-get selection-counter)))
    (asserts! (>= cost-estimate min-cost) (err u101))
    (map-set system-selection
      { selection-id: selection-id }
      {
        client: tx-sender,
        vendor: vendor,
        system-type: system-type,
        implementation-stage: "selected",
        cost-estimate: cost-estimate,
        selection-date: (var-get sequence-id)
      }
    )
    (var-set selection-counter (+ selection-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok selection-id)
  )
)

(define-public (start-installation
  (selection-id uint)
  (expected-completion uint)
)
  (let ((install-id (var-get install-counter)))
    (map-set installation-tracking
      { install-id: install-id }
      {
        selection-id: selection-id,
        installation-status: "in-progress",
        percent-complete: u0,
        start-date: (var-get sequence-id),
        expected-completion: expected-completion,
        technician: tx-sender
      }
    )
    (var-set install-counter (+ install-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok install-id)
  )
)

(define-public (update-installation-progress
  (install-id uint)
  (percent-complete uint)
)
  (let ((existing (map-get? installation-tracking { install-id: install-id })))
    (asserts! (<= percent-complete max-percent) (err u201))
    (asserts! (is-some existing) (err u202))
    (map-set installation-tracking
      { install-id: install-id }
      {
        selection-id: (get selection-id (unwrap! existing (err u203))),
        installation-status: (if (= percent-complete max-percent) "completed" "in-progress"),
        percent-complete: percent-complete,
        start-date: (get start-date (unwrap! existing (err u204))),
        expected-completion: (get expected-completion (unwrap! existing (err u205))),
        technician: (get technician (unwrap! existing (err u206)))
      }
    )
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok install-id)
  )
)

(define-public (deliver-training
  (install-id uint)
  (training-topic (string-ascii 100))
  (participants-count uint)
)
  (let ((training-id (var-get training-counter)))
    (asserts! (> participants-count u0) (err u301))
    (map-set training-delivery
      { training-id: training-id }
      {
        install-id: install-id,
        training-topic: training-topic,
        participants-count: participants-count,
        completion-status: "completed",
        trainer: tx-sender,
        delivery-date: (var-get sequence-id)
      }
    )
    (var-set training-counter (+ training-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok training-id)
  )
)

(define-public (create-support-ticket
  (install-id uint)
  (issue-description (string-ascii 200))
  (support-level uint)
)
  (let ((support-id (var-get support-counter)))
    (asserts! (<= support-level max-support-level) (err u401))
    (map-set support-tracking
      { support-id: support-id }
      {
        install-id: install-id,
        support-ticket: (concat "TICKET" (uint-to-ascii support-id)),
        issue-description: issue-description,
        resolution-status: "open",
        support-level: support-level,
        ticket-date: (var-get sequence-id)
      }
    )
    (var-set support-counter (+ support-id u1))
    (var-set sequence-id (+ (var-get sequence-id) u1))
    (ok support-id)
  )
)

(define-read-only (get-system-selection (selection-id uint))
  (map-get? system-selection { selection-id: selection-id })
)

(define-read-only (get-installation (install-id uint))
  (map-get? installation-tracking { install-id: install-id })
)

(define-read-only (get-training (training-id uint))
  (map-get? training-delivery { training-id: training-id })
)

(define-read-only (get-support-ticket (support-id uint))
  (map-get? support-tracking { support-id: support-id })
)

(define-private (concat (a (string-ascii 50)) (b (string-ascii 50)))
  (unwrap! (as-max-len? (concat a b) u100) "")
)

(define-private (uint-to-ascii (n uint))
  (if (= n u0)
    "0"
    (if (< n u10)
      (if (= n u1) "1" (if (= n u2) "2" (if (= n u3) "3" (if (= n u4) "4" (if (= n u5) "5" (if (= n u6) "6" (if (= n u7) "7" (if (= n u8) "8" "9"))))))))
      "NUM"
    )
  )
)

