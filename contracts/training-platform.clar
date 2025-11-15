
(define-constant contract-owner tx-sender)
(define-constant training-fee u10000)
(define-constant min-performance-score u70)
(define-constant max-trainees u500)

(define-data-var total-trainees uint u0)
(define-data-var active-trainers uint u0)
(define-data-var platform-revenue uint u0)

(define-map trainee-registry principal { enrolled: bool, completion-score: uint, modules-completed: uint })
(define-map trainer-credentials principal { verified: bool, specialization: (string-ascii 64), total-trainees: uint })
(define-map training-modules { module-id: uint } { title: (string-ascii 100), duration-hours: uint, difficulty-level: uint })
(define-map progress-tracking { trainee: principal, module: uint } { started: bool, completed: bool, score: uint })

(define-public (enroll-trainee)
  (let ((current-trainees (var-get total-trainees)))
    (asserts! (< current-trainees max-trainees) (err u1))
    (asserts! (is-none (map-get? trainee-registry tx-sender)) (err u2))
    (map-set trainee-registry tx-sender { enrolled: true, completion-score: u0, modules-completed: u0 })
    (var-set total-trainees (+ current-trainees u1))
    (ok true)))

(define-public (register-trainer (specialization (string-ascii 64)))
  (begin
    (asserts! (is-none (map-get? trainer-credentials tx-sender)) (err u3))
    (map-set trainer-credentials tx-sender { verified: false, specialization: specialization, total-trainees: u0 })
    (ok true)))

(define-public (verify-trainer (trainer principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) (err u4))
    (match (map-get? trainer-credentials trainer)
      trainer-data
        (begin
          (map-set trainer-credentials trainer (merge trainer-data { verified: true }))
          (var-set active-trainers (+ (var-get active-trainers) u1))
          (ok true))
      (err u5))))

(define-public (complete-module (module-id uint) (score uint))
  (begin
    (asserts! (>= score min-performance-score) (err u6))
    (match (map-get? trainee-registry tx-sender)
      trainee-data
        (let ((current-completed (get modules-completed trainee-data)))
          (map-set progress-tracking { trainee: tx-sender, module: module-id } { started: true, completed: true, score: score })
          (map-set trainee-registry tx-sender (merge trainee-data { modules-completed: (+ current-completed u1), completion-score: score }))
          (ok true))
      (err u7))))

(define-public (process-payment (amount uint))
  (begin
    (asserts! (is-eq amount training-fee) (err u8))
    (asserts! (is-some (map-get? trainee-registry tx-sender)) (err u9))
    (var-set platform-revenue (+ (var-get platform-revenue) amount))
    (ok true)))

(define-read-only (get-trainee-info (trainee principal))
  (map-get? trainee-registry trainee))

(define-read-only (get-trainer-status (trainer principal))
  (map-get? trainer-credentials trainer))

(define-read-only (get-module-details (module-id uint))
  (map-get? training-modules { module-id: module-id }))

(define-read-only (get-platform-stats)
  { total-trainees: (var-get total-trainees), active-trainers: (var-get active-trainers), revenue: (var-get platform-revenue) })

(define-read-only (get-trainee-progress (trainee principal) (module-id uint))
  (map-get? progress-tracking { trainee: trainee, module: module-id }))

