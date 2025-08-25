;; EduVerify - Educational credential verification for teachers and tutors
;; Educators earn tokens through credential verification and student feedback

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ALREADY_VERIFIED (err u104))
(define-constant ERR_ALREADY_REVIEWED (err u105))
(define-constant ERR_SELF_REVIEW (err u106))
(define-constant ERR_EMPTY_STRING (err u107))
(define-constant ERR_INVALID_SCORE (err u108))
(define-constant ERR_INVALID_CERTIFICATE_ID (err u109))
(define-constant ERR_EMPTY_HASH (err u110))

;; Constants
(define-constant MAX_SCORE u10)
(define-constant LESSON_REWARD u15)
(define-constant EXCELLENCE_BONUS u25)
(define-constant CERTIFICATION_REWARD u75)

;; Data maps
(define-map educators
  { educator-id: principal }
  { name: (string-ascii 50), subject: (string-ascii 50), experience: uint, tokens: uint, certified: bool }
)

(define-map certificates
  { certificate-id: uint }
  { 
    educator: principal, 
    title: (string-ascii 500), 
    certificate-hash: (buff 32),
    issued-at: uint, 
    verified: bool,
    endorsement-count: uint,
    lesson-count: uint,
    teaching-score: uint,
    review-count: uint
  }
)

(define-map certificate-endorsements
  { certificate-id: uint, endorser: principal }
  { endorsed: bool }
)

(define-map lessons
  { certificate-id: uint, student: principal }
  { completed: bool, lesson-summary: (string-ascii 100) }
)

(define-map student-reviews
  { certificate-id: uint, reviewer: principal }
  { score: uint }
)

;; Variables
(define-data-var next-certificate-id uint u1)
(define-data-var timestamp-counter uint u0)

;; Helper functions
(define-private (is-valid-certificate-id (certificate-id uint))
  (< certificate-id (var-get next-certificate-id))
)

;; Educator functions
(define-public (register-educator (name (string-ascii 50)) (subject (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (> (len name) u0) ERR_EMPTY_STRING)
    (asserts! (> (len subject) u0) ERR_EMPTY_STRING)
    (asserts! (is-none (map-get? educators {educator-id: caller})) ERR_ALREADY_EXISTS)
    (ok (map-set educators 
      {educator-id: caller} 
      {name: name, subject: subject, experience: u0, tokens: u50, certified: false}))
  )
)

(define-public (update-educator-profile (name (string-ascii 50)) (subject (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (> (len name) u0) ERR_EMPTY_STRING)
    (asserts! (> (len subject) u0) ERR_EMPTY_STRING)
    (asserts! (is-some (map-get? educators {educator-id: caller})) ERR_NOT_FOUND)
    (ok (map-set educators 
      {educator-id: caller} 
      (merge (unwrap! (map-get? educators {educator-id: caller}) ERR_NOT_FOUND)
             {name: name, subject: subject})))
  )
)

;; Certificate functions
(define-public (submit-certificate (title (string-ascii 500)) (certificate-hash (buff 32)))
  (let ((caller tx-sender)
        (certificate-id (var-get next-certificate-id)))
    (asserts! (> (len title) u0) ERR_EMPTY_STRING)
    (asserts! (> (len certificate-hash) u0) ERR_EMPTY_HASH)
    (asserts! (is-some (map-get? educators {educator-id: caller})) ERR_NOT_FOUND)
    (var-set timestamp-counter (+ (var-get timestamp-counter) u1))
    
    (map-set certificates 
      {certificate-id: certificate-id} 
      { 
        educator: caller, 
        title: title, 
        certificate-hash: certificate-hash,
        issued-at: (var-get timestamp-counter), 
        verified: false,
        endorsement-count: u0,
        lesson-count: u0,
        teaching-score: u0,
        review-count: u0
      })
    (var-set next-certificate-id (+ certificate-id u1))
    (ok certificate-id)
  )
)

(define-public (endorse-certificate (certificate-id uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-certificate-id certificate-id) ERR_INVALID_CERTIFICATE_ID)
    (asserts! (is-some (map-get? educators {educator-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? certificates {certificate-id: certificate-id})) ERR_NOT_FOUND)
    
    (let ((certificate (unwrap! (map-get? certificates {certificate-id: certificate-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get educator certificate))) ERR_SELF_REVIEW)
      (asserts! (is-none (map-get? certificate-endorsements {certificate-id: certificate-id, endorser: caller})) ERR_ALREADY_VERIFIED)
      
      (map-set certificate-endorsements 
        {certificate-id: certificate-id, endorser: caller} 
        {endorsed: true})
      
      (let ((new-endorsement-count (+ (get endorsement-count certificate) u1))
            (certificate-educator (unwrap! (map-get? educators {educator-id: (get educator certificate)}) ERR_NOT_FOUND))
            (endorser-educator (unwrap! (map-get? educators {educator-id: caller}) ERR_NOT_FOUND)))
        
        (map-set certificates 
          {certificate-id: certificate-id} 
          (merge certificate {
            endorsement-count: new-endorsement-count,
            verified: (>= new-endorsement-count u3)
          }))
        
        (map-set educators 
          {educator-id: caller} 
          (merge endorser-educator {
            tokens: (+ (get tokens endorser-educator) u8),
            experience: (+ (get experience endorser-educator) u1)
          }))
        
        (if (and (>= new-endorsement-count u3) (not (get verified certificate)))
          (map-set educators 
            {educator-id: (get educator certificate)} 
            (merge certificate-educator {
              tokens: (+ (get tokens certificate-educator) CERTIFICATION_REWARD),
              experience: (+ (get experience certificate-educator) u15),
              certified: true
            }))
          true)
        
        (ok new-endorsement-count)
      )
    )
  )
)

(define-public (complete-lesson (certificate-id uint) (lesson-summary (string-ascii 100)))
  (let ((caller tx-sender))
    (asserts! (is-valid-certificate-id certificate-id) ERR_INVALID_CERTIFICATE_ID)
    (asserts! (> (len lesson-summary) u0) ERR_EMPTY_STRING)
    (asserts! (is-some (map-get? certificates {certificate-id: certificate-id})) ERR_NOT_FOUND)
    
    (let ((certificate (unwrap! (map-get? certificates {certificate-id: certificate-id}) ERR_NOT_FOUND)))
      (asserts! (is-none (map-get? lessons {certificate-id: certificate-id, student: caller})) ERR_ALREADY_EXISTS)
      
      (map-set lessons 
        {certificate-id: certificate-id, student: caller} 
        {completed: true, lesson-summary: lesson-summary})
      
      (let ((new-lesson-count (+ (get lesson-count certificate) u1))
            (certificate-educator (unwrap! (map-get? educators {educator-id: (get educator certificate)}) ERR_NOT_FOUND)))
        
        (map-set certificates 
          {certificate-id: certificate-id} 
          (merge certificate {lesson-count: new-lesson-count}))
        
        (map-set educators 
          {educator-id: (get educator certificate)} 
          (merge certificate-educator {
            tokens: (+ (get tokens certificate-educator) LESSON_REWARD)
          }))
        
        (ok new-lesson-count)
      )
    )
  )
)

(define-public (review-teaching (certificate-id uint) (score uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-certificate-id certificate-id) ERR_INVALID_CERTIFICATE_ID)
    (asserts! (and (>= score u1) (<= score MAX_SCORE)) ERR_INVALID_SCORE)
    (asserts! (is-some (map-get? certificates {certificate-id: certificate-id})) ERR_NOT_FOUND)
    
    (let ((certificate (unwrap! (map-get? certificates {certificate-id: certificate-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get educator certificate))) ERR_SELF_REVIEW)
      (asserts! (is-some (map-get? lessons {certificate-id: certificate-id, student: caller})) ERR_NOT_FOUND)
      (asserts! (is-none (map-get? student-reviews {certificate-id: certificate-id, reviewer: caller})) ERR_ALREADY_REVIEWED)
      
      (map-set student-reviews 
        {certificate-id: certificate-id, reviewer: caller} 
        {score: score})
      
      (let ((current-total-score (* (get teaching-score certificate) (get review-count certificate)))
            (new-review-count (+ (get review-count certificate) u1))
            (new-total-score (+ current-total-score score))
            (new-average-score (/ new-total-score new-review-count))
            (certificate-educator (unwrap! (map-get? educators {educator-id: (get educator certificate)}) ERR_NOT_FOUND)))
        
        (map-set certificates 
          {certificate-id: certificate-id} 
          (merge certificate {
            teaching-score: new-average-score,
            review-count: new-review-count
          }))
        
        (if (>= score u8)
          (map-set educators 
            {educator-id: (get educator certificate)} 
            (merge certificate-educator {
              tokens: (+ (get tokens certificate-educator) EXCELLENCE_BONUS),
              experience: (+ (get experience certificate-educator) u5)
            }))
          true)
        
        (ok new-average-score)
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-educator-info (educator-id principal))
  (map-get? educators {educator-id: educator-id})
)

(define-read-only (get-certificate (certificate-id uint))
  (map-get? certificates {certificate-id: certificate-id})
)

(define-read-only (get-certificate-endorsement (certificate-id uint) (endorser principal))
  (map-get? certificate-endorsements {certificate-id: certificate-id, endorser: endorser})
)

(define-read-only (get-lesson (certificate-id uint) (student principal))
  (map-get? lessons {certificate-id: certificate-id, student: student})
)

(define-read-only (get-student-review (certificate-id uint) (reviewer principal))
  (map-get? student-reviews {certificate-id: certificate-id, reviewer: reviewer})
)

(define-read-only (get-total-certificates)
  (- (var-get next-certificate-id) u1)
)
