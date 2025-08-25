# EduVerify

A blockchain-based educational credential verification platform that enables educators to showcase their qualifications and earn tokens through peer endorsements and student feedback.

## Features

- **Educator Registration**: Teachers and tutors can register with their subject expertise
- **Certificate Submission**: Upload educational credentials with cryptographic verification
- **Peer Endorsement**: Fellow educators can endorse certificates for authenticity
- **Student Lessons**: Track completed lessons and learning outcomes
- **Teaching Reviews**: Students provide feedback and ratings on teaching quality
- **Token Rewards**: Earn tokens for verified credentials, successful lessons, and excellent reviews

## Smart Contract Functions

### Public Functions
- `register-educator`: Register as an educator with name and subject
- `submit-certificate`: Submit educational credentials for verification
- `endorse-certificate`: Endorse another educator's certificate
- `complete-lesson`: Record a completed lesson with a student
- `review-teaching`: Rate an educator's teaching performance

### Read-Only Functions
- `get-educator-info`: Retrieve educator profile information
- `get-certificate`: Get certificate details and verification status
- `get-total-certificates`: Get the total number of certificates in the system

## Token Economics

- **Initial Tokens**: 50 tokens upon registration
- **Lesson Completion**: 15 tokens per completed lesson
- **Excellence Bonus**: 25 tokens for high ratings (8+ out of 10)
- **Certification Reward**: 75 tokens for verified certificates (3+ endorsements)
- **Endorsement Reward**: 8 tokens for endorsing other educators

## Getting Started

1. Deploy the smart contract to Stacks blockchain
2. Register as an educator using `register-educator`
3. Submit your educational certificates
4. Start teaching and earning tokens through the platform

## License

MIT License
\`\`\`

```clarity file="project-2-skillchain/contracts/skillchain.clar"
;; SkillChain - Professional skill verification platform for freelancers
;; Freelancers earn tokens through skill demonstrations and client feedback

;; Error codes
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ALREADY_VALIDATED (err u104))
(define-constant ERR_ALREADY_RATED (err u105))
(define-constant ERR_SELF_RATING (err u106))
(define-constant ERR_EMPTY_STRING (err u107))
(define-constant ERR_INVALID_RATING (err u108))
(define-constant ERR_INVALID_SKILL_ID (err u109))
(define-constant ERR_EMPTY_HASH (err u110))

;; Constants
(define-constant MAX_RATING u5)
(define-constant PROJECT_REWARD u20)
(define-constant QUALITY_BONUS u30)
(define-constant MASTERY_REWARD u100)

;; Data maps
(define-map freelancers
  { freelancer-id: principal }
  { name: (string-ascii 50), specialty: (string-ascii 50), skill-level: uint, tokens: uint, master: bool }
)

(define-map skills
  { skill-id: uint }
  { 
    freelancer: principal, 
    description: (string-ascii 500), 
    proof-hash: (buff 32),
    created-at: uint, 
    validated: bool,
    validation-count: uint,
    project-count: uint,
    quality-rating: uint,
    rating-count: uint
  }
)

(define-map skill-validations
  { skill-id: uint, validator: principal }
  { validated: bool }
)

(define-map projects
  { skill-id: uint, client: principal }
  { completed: bool, project-details: (string-ascii 100) }
)

(define-map client-ratings
  { skill-id: uint, rater: principal }
  { rating: uint }
)

;; Variables
(define-data-var next-skill-id uint u1)
(define-data-var sequence-counter uint u0)

;; Helper functions
(define-private (is-valid-skill-id (skill-id uint))
  (&lt; skill-id (var-get next-skill-id))
)

;; Freelancer functions
(define-public (register-freelancer (name (string-ascii 50)) (specialty (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (> (len name) u0) ERR_EMPTY_STRING)
    (asserts! (> (len specialty) u0) ERR_EMPTY_STRING)
    (asserts! (is-none (map-get? freelancers {freelancer-id: caller})) ERR_ALREADY_EXISTS)
    (ok (map-set freelancers 
      {freelancer-id: caller} 
      {name: name, specialty: specialty, skill-level: u0, tokens: u75, master: false}))
  )
)

(define-public (update-freelancer-profile (name (string-ascii 50)) (specialty (string-ascii 50)))
  (let ((caller tx-sender))
    (asserts! (> (len name) u0) ERR_EMPTY_STRING)
    (asserts! (> (len specialty) u0) ERR_EMPTY_STRING)
    (asserts! (is-some (map-get? freelancers {freelancer-id: caller})) ERR_NOT_FOUND)
    (ok (map-set freelancers 
      {freelancer-id: caller} 
      (merge (unwrap! (map-get? freelancers {freelancer-id: caller}) ERR_NOT_FOUND)
             {name: name, specialty: specialty})))
  )
)

;; Skill functions
(define-public (demonstrate-skill (description (string-ascii 500)) (proof-hash (buff 32)))
  (let ((caller tx-sender)
        (skill-id (var-get next-skill-id)))
    (asserts! (> (len description) u0) ERR_EMPTY_STRING)
    (asserts! (> (len proof-hash) u0) ERR_EMPTY_HASH)
    (asserts! (is-some (map-get? freelancers {freelancer-id: caller})) ERR_NOT_FOUND)
    (var-set sequence-counter (+ (var-get sequence-counter) u1))
    
    (map-set skills 
      {skill-id: skill-id} 
      { 
        freelancer: caller, 
        description: description, 
        proof-hash: proof-hash,
        created-at: (var-get sequence-counter), 
        validated: false,
        validation-count: u0,
        project-count: u0,
        quality-rating: u0,
        rating-count: u0
      })
    (var-set next-skill-id (+ skill-id u1))
    (ok skill-id)
  )
)

(define-public (validate-skill (skill-id uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-skill-id skill-id) ERR_INVALID_SKILL_ID)
    (asserts! (is-some (map-get? freelancers {freelancer-id: caller})) ERR_NOT_FOUND)
    (asserts! (is-some (map-get? skills {skill-id: skill-id})) ERR_NOT_FOUND)
    
    (let ((skill (unwrap! (map-get? skills {skill-id: skill-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get freelancer skill))) ERR_SELF_RATING)
      (asserts! (is-none (map-get? skill-validations {skill-id: skill-id, validator: caller})) ERR_ALREADY_VALIDATED)
      
      (map-set skill-validations 
        {skill-id: skill-id, validator: caller} 
        {validated: true})
      
      (let ((new-validation-count (+ (get validation-count skill) u1))
            (skill-freelancer (unwrap! (map-get? freelancers {freelancer-id: (get freelancer skill)}) ERR_NOT_FOUND))
            (validator-freelancer (unwrap! (map-get? freelancers {freelancer-id: caller}) ERR_NOT_FOUND)))
        
        (map-set skills 
          {skill-id: skill-id} 
          (merge skill {
            validation-count: new-validation-count,
            validated: (>= new-validation-count u3)
          }))
        
        (map-set freelancers 
          {freelancer-id: caller} 
          (merge validator-freelancer {
            tokens: (+ (get tokens validator-freelancer) u10),
            skill-level: (+ (get skill-level validator-freelancer) u1)
          }))
        
        (if (and (>= new-validation-count u3) (not (get validated skill)))
          (map-set freelancers 
            {freelancer-id: (get freelancer skill)} 
            (merge skill-freelancer {
              tokens: (+ (get tokens skill-freelancer) MASTERY_REWARD),
              skill-level: (+ (get skill-level skill-freelancer) u20),
              master: true
            }))
          true)
        
        (ok new-validation-count)
      )
    )
  )
)

(define-public (complete-project (skill-id uint) (project-details (string-ascii 100)))
  (let ((caller tx-sender))
    (asserts! (is-valid-skill-id skill-id) ERR_INVALID_SKILL_ID)
    (asserts! (> (len project-details) u0) ERR_EMPTY_STRING)
    (asserts! (is-some (map-get? skills {skill-id: skill-id})) ERR_NOT_FOUND)
    
    (let ((skill (unwrap! (map-get? skills {skill-id: skill-id}) ERR_NOT_FOUND)))
      (asserts! (is-none (map-get? projects {skill-id: skill-id, client: caller})) ERR_ALREADY_EXISTS)
      
      (map-set projects 
        {skill-id: skill-id, client: caller} 
        {completed: true, project-details: project-details})
      
      (let ((new-project-count (+ (get project-count skill) u1))
            (skill-freelancer (unwrap! (map-get? freelancers {freelancer-id: (get freelancer skill)}) ERR_NOT_FOUND)))
        
        (map-set skills 
          {skill-id: skill-id} 
          (merge skill {project-count: new-project-count}))
        
        (map-set freelancers 
          {freelancer-id: (get freelancer skill)} 
          (merge skill-freelancer {
            tokens: (+ (get tokens skill-freelancer) PROJECT_REWARD)
          }))
        
        (ok new-project-count)
      )
    )
  )
)

(define-public (rate-work-quality (skill-id uint) (rating uint))
  (let ((caller tx-sender))
    (asserts! (is-valid-skill-id skill-id) ERR_INVALID_SKILL_ID)
    (asserts! (and (>= rating u1) (&lt;= rating MAX_RATING)) ERR_INVALID_RATING)
    (asserts! (is-some (map-get? skills {skill-id: skill-id})) ERR_NOT_FOUND)
    
    (let ((skill (unwrap! (map-get? skills {skill-id: skill-id}) ERR_NOT_FOUND)))
      (asserts! (not (is-eq caller (get freelancer skill))) ERR_SELF_RATING)
      (asserts! (is-some (map-get? projects {skill-id: skill-id, client: caller})) ERR_NOT_FOUND)
      (asserts! (is-none (map-get? client-ratings {skill-id: skill-id, rater: caller})) ERR_ALREADY_RATED)
      
      (map-set client-ratings 
        {skill-id: skill-id, rater: caller} 
        {rating: rating})
      
      (let ((current-total-rating (* (get quality-rating skill) (get rating-count skill)))
            (new-rating-count (+ (get rating-count skill) u1))
            (new-total-rating (+ current-total-rating rating))
            (new-average-rating (/ new-total-rating new-rating-count))
            (skill-freelancer (unwrap! (map-get? freelancers {freelancer-id: (get freelancer skill)}) ERR_NOT_FOUND)))
        
        (map-set skills 
          {skill-id: skill-id} 
          (merge skill {
            quality-rating: new-average-rating,
            rating-count: new-rating-count
          }))
        
        (if (>= rating u4)
          (map-set freelancers 
            {freelancer-id: (get freelancer skill)} 
            (merge skill-freelancer {
              tokens: (+ (get tokens skill-freelancer) QUALITY_BONUS),
              skill-level: (+ (get skill-level skill-freelancer) u3)
            }))
          true)
        
        (ok new-average-rating)
      )
    )
  )
)

;; Read-only functions
(define-read-only (get-freelancer-info (freelancer-id principal))
  (map-get? freelancers {freelancer-id: freelancer-id})
)

(define-read-only (get-skill (skill-id uint))
  (map-get? skills {skill-id: skill-id})
)

(define-read-only (get-skill-validation (skill-id uint) (validator principal))
  (map-get? skill-validations {skill-id: skill-id, validator: validator})
)

(define-read-only (get-project (skill-id uint) (client principal))
  (map-get? projects {skill-id: skill-id, client: client})
)

(define-read-only (get-client-rating (skill-id uint) (rater principal))
  (map-get? client-ratings {skill-id: skill-id, rater: rater})
)

(define-read-only (get-total-skills)
  (- (var-get next-skill-id) u1)
)
