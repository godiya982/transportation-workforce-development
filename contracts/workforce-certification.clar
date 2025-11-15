
(define-map workers
  { worker-id: principal }
  { name: (string-ascii 50), cert-count: uint, completion-date: uint, status: (string-ascii 20) }
)

(define-map worker-certifications
  { worker-id: principal, cert-index: uint }
  { cert-name: (string-ascii 30), achieved-date: uint }
)

(define-map training-programs
  { program-id: uint }
  { title: (string-ascii 50), curriculum-hours: uint, pass-rate: uint, instructor: principal }
)

(define-map job-placements
  { placement-id: uint }
  { worker: principal, employer: principal, position: (string-ascii 40), salary: uint, start-date: uint }
)

(define-data-var program-counter uint u0)
(define-data-var placement-counter uint u0)

(define-public (register-worker (worker-id principal) (name (string-ascii 50)))
  (begin
    (map-insert workers { worker-id: worker-id } { name: name, cert-count: u0, completion-date: u0, status: "registered" })
    (ok true)
  )
)

(define-public (add-certification (worker-id principal) (cert-name (string-ascii 30)))
  (match (map-get? workers { worker-id: worker-id })
    entry (begin
      (let ((cert-count (get cert-count entry)))
        (if (>= cert-count u10)
          (err u1)
          (begin
            (map-insert worker-certifications { worker-id: worker-id, cert-index: cert-count } { cert-name: cert-name, achieved-date: u0 })
            (map-set workers { worker-id: worker-id } (merge entry { cert-count: (+ cert-count u1) }))
            (ok true)
          )
        )
      )
    )
    (err u2)
  )
)

(define-public (create-training-program (title (string-ascii 50)) (hours uint) (pass-rate uint) (instructor principal))
  (begin
    (let ((program-id (var-get program-counter)))
      (map-insert training-programs { program-id: program-id } { title: title, curriculum-hours: hours, pass-rate: pass-rate, instructor: instructor })
      (var-set program-counter (+ program-id u1))
      (ok program-id)
    )
  )
)

(define-public (record-job-placement (worker principal) (employer principal) (position (string-ascii 40)) (salary uint) (start-date uint))
  (begin
    (let ((placement-id (var-get placement-counter)))
      (map-insert job-placements { placement-id: placement-id } { worker: worker, employer: employer, position: position, salary: salary, start-date: start-date })
      (var-set placement-counter (+ placement-id u1))
      (ok placement-id)
    )
  )
)

(define-read-only (get-worker-info (worker-id principal))
  (map-get? workers { worker-id: worker-id })
)

(define-read-only (get-training-program (program-id uint))
  (map-get? training-programs { program-id: program-id })
)

(define-read-only (get-job-placement (placement-id uint))
  (map-get? job-placements { placement-id: placement-id })
)

