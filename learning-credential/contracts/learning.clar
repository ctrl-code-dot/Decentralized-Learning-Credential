;; SkillVault - Decentralized Learning Credential System

(define-trait achievement-badge
  ((transfer (uint principal principal) (response bool uint))
   (get-owner (uint) (response (optional principal) uint))
   (get-last-token-id () (response uint uint))
   (get-token-uri (uint) (response (optional (string-utf8 256)) uint))))

(define-constant ERR-ACCESS-DENIED (err u300))
(define-constant ERR-COURSE-FEE-LOW (err u301))
(define-constant ERR-UNAUTHORIZED-VERIFY (err u302))
(define-constant ERR-MILESTONE-COMPLETE (err u303))
(define-constant ERR-REGISTRY-LOCKED (err u304))
(define-constant ERR-VERIFICATION-FAIL (err u305))
(define-constant ERR-NO-QUALIFICATIONS (err u306))
(define-constant ERR-LEARNER-UNKNOWN (err u307))
(define-constant ERR-EMPTY-ENROLLMENT (err u308))
(define-constant ERR-INSUFFICIENT-TOKENS (err u309))
(define-constant ERR-INVALID-RECIPIENT (err u310))
(define-constant ERR-INACTIVE-LEARNER (err u311))

(define-constant platform-admin tx-sender)
(define-constant credential-metadata "https://skillvault.learn/certificate")
(define-constant mastery-threshold u8)
(define-constant excellence-bonus u12)
(define-constant monthly-cycle u4320)

(define-data-var enrollment-fee uint u750000)
(define-data-var knowledge-accumulated uint u0)
(define-data-var learner-population uint u0)
(define-data-var registry-active bool true)
(define-data-var enrollment-index uint u0)

(define-map learner-profile principal 
  {mastery-points: uint, courses-finished: uint, recent-activity: uint, 
   milestone-achieved: bool, learning-momentum: uint})

(define-map course-records uint 
  {learner: principal, investment: uint, timestamp: uint, 
   certificate-id: uint, subject: (optional (string-ascii 64))})

(define-fungible-token skill-token)

(define-private (admin-check) (is-eq tx-sender platform-admin))

(define-private (fetch-learner (addr principal))
  (default-to {mastery-points: u0, courses-finished: u0, recent-activity: u0, 
               milestone-achieved: false, learning-momentum: u0}
              (map-get? learner-profile addr)))

(define-private (progress-tracking (addr principal) (points uint))
  (let ((profile (fetch-learner addr))
        (updated-courses (+ (get courses-finished profile) u1))
        (updated-points (+ (get mastery-points profile) points))
        (last-activity (get recent-activity profile))
        (momentum (if (< (- block-height last-activity) monthly-cycle)
                     (+ (get learning-momentum profile) u1) u1)))
    (map-set learner-profile addr
      {mastery-points: updated-points, courses-finished: updated-courses, 
       recent-activity: block-height, milestone-achieved: (get milestone-achieved profile), 
       learning-momentum: momentum})))

(define-public (enroll-course (investment uint) (subject (optional (string-ascii 64))))
  (begin
    (asserts! (var-get registry-active) ERR-REGISTRY-LOCKED)
    (asserts! (> investment u0) ERR-EMPTY-ENROLLMENT)
    (asserts! (>= investment (var-get enrollment-fee)) ERR-COURSE-FEE-LOW)
    (try! (stx-transfer? investment tx-sender (as-contract tx-sender)))
    (var-set knowledge-accumulated (+ (var-get knowledge-accumulated) investment))
    (progress-tracking tx-sender investment)
    (try! (ft-mint? skill-token investment tx-sender))
    (map-set course-records (var-get enrollment-index)
      {learner: tx-sender, investment: investment, timestamp: block-height, 
       certificate-id: (var-get enrollment-index), subject: subject})
    (var-set enrollment-index (+ (var-get enrollment-index) u1))
    (if (is-eq (get courses-finished (fetch-learner tx-sender)) u1)
        (var-set learner-population (+ (var-get learner-population) u1)) true)
    (ok true)))

(define-public (validate-mastery)
  (let ((profile (fetch-learner tx-sender)))
    (begin
      (asserts! (var-get registry-active) ERR-REGISTRY-LOCKED)
      (asserts! (>= (get mastery-points profile) 
        (* (var-get enrollment-fee) mastery-threshold)) ERR-NO-QUALIFICATIONS)
      (asserts! (not (get milestone-achieved profile)) ERR-MILESTONE-COMPLETE)
      (map-set learner-profile tx-sender (merge profile {milestone-achieved: true}))
      (try! (ft-mint? skill-token 
        (/ (get mastery-points profile) excellence-bonus) tx-sender))
      (ok true))))

(define-public (adjust-fee (new-fee uint))
  (begin
    (asserts! (admin-check) ERR-ACCESS-DENIED)
    (asserts! (> new-fee u0) ERR-EMPTY-ENROLLMENT)
    (var-set enrollment-fee new-fee)
    (ok true)))

(define-public (toggle-registry)
  (begin
    (asserts! (admin-check) ERR-ACCESS-DENIED)
    (var-set registry-active (not (var-get registry-active)))
    (ok true)))

(define-public (treasury-withdrawal (sum uint))
  (begin
    (asserts! (admin-check) ERR-ACCESS-DENIED)
    (asserts! (> sum u0) ERR-EMPTY-ENROLLMENT)
    (try! (as-contract (stx-transfer? sum tx-sender platform-admin)))
    (ok true)))

;; NEW FUNCTION 1: Transfer skill tokens between learners
(define-public (transfer-skill-tokens (amount uint) (recipient principal))
  (begin
    (asserts! (> amount u0) ERR-EMPTY-ENROLLMENT)
    (asserts! (not (is-eq tx-sender recipient)) ERR-INVALID-RECIPIENT)
    (asserts! (>= (ft-get-balance skill-token tx-sender) amount) ERR-INSUFFICIENT-TOKENS)
    (try! (ft-transfer? skill-token amount tx-sender recipient))
    (ok true)))

;; NEW FUNCTION 2: Batch enroll in multiple courses
(define-public (batch-enroll (investments (list 10 uint)) (subjects (list 10 (optional (string-ascii 64)))))
  (let ((total-investment (fold + investments u0)))
    (begin
      (asserts! (var-get registry-active) ERR-REGISTRY-LOCKED)
      (asserts! (> total-investment u0) ERR-EMPTY-ENROLLMENT)
      (asserts! (>= total-investment (* (var-get enrollment-fee) (len investments))) ERR-COURSE-FEE-LOW)
      (try! (stx-transfer? total-investment tx-sender (as-contract tx-sender)))
      (var-set knowledge-accumulated (+ (var-get knowledge-accumulated) total-investment))
      (try! (ft-mint? skill-token total-investment tx-sender))
      (map process-batch-enrollment investments subjects)
      (ok true))))

(define-private (process-batch-enrollment (investment uint) (subject (optional (string-ascii 64))))
  (begin
    (progress-tracking tx-sender investment)
    (map-set course-records (var-get enrollment-index)
      {learner: tx-sender, investment: investment, timestamp: block-height, 
       certificate-id: (var-get enrollment-index), subject: subject})
    (var-set enrollment-index (+ (var-get enrollment-index) u1))
    true))

;; NEW FUNCTION 3: Get learner activity status (active/inactive based on recent activity)
(define-read-only (check-learner-activity (addr principal))
  (let ((profile (fetch-learner addr)))
    (if (is-eq (get courses-finished profile) u0)
        (ok {status: "no-enrollment", active: false, last-activity: u0, momentum: u0})
        (let ((blocks-since-activity (- block-height (get recent-activity profile)))
              (is-active (< blocks-since-activity monthly-cycle)))
          (ok {status: (if is-active "active" "inactive"), 
               active: is-active, 
               last-activity: (get recent-activity profile),
               momentum: (get learning-momentum profile)})))))

(define-read-only (learner-dashboard (addr principal))
  (match (map-get? learner-profile addr)
    info (ok info)
    ERR-LEARNER-UNKNOWN))

(define-read-only (course-details (id uint))
  (match (map-get? course-records id)
    data (ok data)
    ERR-LEARNER-UNKNOWN))

(define-read-only (platform-metrics)
  (ok {total-knowledge: (var-get knowledge-accumulated),
       total-learners: (var-get learner-population),
       current-fee: (var-get enrollment-fee),
       active-status: (var-get registry-active),
       enrollment-count: (var-get enrollment-index)}))

(define-read-only (get-skill-token-balance (addr principal))
  (ok (ft-get-balance skill-token addr)))