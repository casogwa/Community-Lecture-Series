;; Community Lecture Series Smart Contract
;; A decentralized platform for local experts to share knowledge and issue attendance tokens

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_LECTURE_NOT_FOUND (err u101))
(define-constant ERR_LECTURE_NOT_ACTIVE (err u102))
(define-constant ERR_ALREADY_REGISTERED (err u103))
(define-constant ERR_NOT_REGISTERED (err u104))
(define-constant ERR_LECTURE_FULL (err u105))
(define-constant ERR_INVALID_CAPACITY (err u106))
(define-constant ERR_LECTURE_ENDED (err u107))
(define-constant ERR_INVALID_TIME (err u108))
(define-constant ERR_ATTENDANCE_CLOSED (err u109))

;; Data Variables
(define-data-var next-lecture-id uint u1)
(define-data-var platform-fee uint u1000000) ;; 1 STX in microSTX

;; Data Maps
(define-map lectures uint {
    expert: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    start-time: uint,
    end-time: uint,
    capacity: uint,
    registered-count: uint,
    attendance-count: uint,
    is-active: bool,
    fee: uint,
    attendance-window-end: uint
})

(define-map lecture-registrations {lecture-id: uint, attendee: principal} {
    registered-at: uint,
    attended: bool,
    token-claimed: bool
})

(define-map expert-profiles principal {
    name: (string-ascii 50),
    expertise: (string-ascii 100),
    total-lectures: uint,
    total-attendees: uint,
    rating-sum: uint,
    rating-count: uint
})

(define-map attendance-tokens {lecture-id: uint, attendee: principal} {
    issued-at: uint,
    token-id: uint,
    metadata-uri: (optional (string-ascii 200))
})

(define-map lecture-ratings {lecture-id: uint, rater: principal} uint)

;; Private Functions
(define-private (is-contract-owner)
    (is-eq tx-sender CONTRACT_OWNER))

(define-private (is-lecture-expert (lecture-id uint))
    (match (map-get? lectures lecture-id)
        lecture (is-eq tx-sender (get expert lecture))
        false))

(define-private (calculate-average-rating (sum uint) (count uint))
    (if (> count u0)
        (/ sum count)
        u0))

;; Read-only Functions
(define-read-only (get-lecture (lecture-id uint))
    (map-get? lectures lecture-id))

(define-read-only (get-expert-profile (expert principal))
    (map-get? expert-profiles expert))

(define-read-only (is-registered (lecture-id uint) (attendee principal))
    (is-some (map-get? lecture-registrations {lecture-id: lecture-id, attendee: attendee})))

(define-read-only (get-attendance-token (lecture-id uint) (attendee principal))
    (map-get? attendance-tokens {lecture-id: lecture-id, attendee: attendee}))

(define-read-only (get-registration-details (lecture-id uint) (attendee principal))
    (map-get? lecture-registrations {lecture-id: lecture-id, attendee: attendee}))

(define-read-only (get-platform-fee)
    (var-get platform-fee))

(define-read-only (get-next-lecture-id)
    (var-get next-lecture-id))

(define-read-only (can-attend-lecture (lecture-id uint))
    (match (map-get? lectures lecture-id)
        lecture (and 
            (get is-active lecture)
            (>= block-height (get start-time lecture))
            (<= block-height (get attendance-window-end lecture)))
        false))

;; Public Functions

;; Create Expert Profile
(define-public (create-expert-profile (name (string-ascii 50)) (expertise (string-ascii 100)))
    (begin
        (map-set expert-profiles tx-sender {
            name: name,
            expertise: expertise,
            total-lectures: u0,
            total-attendees: u0,
            rating-sum: u0,
            rating-count: u0
        })
        (ok true)))

;; Create Lecture
(define-public (create-lecture 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (start-time uint)
    (end-time uint)
    (capacity uint)
    (fee uint)
    (attendance-window-hours uint))
    (let (
        (lecture-id (var-get next-lecture-id))
        (attendance-window-end (+ end-time (* attendance-window-hours u144)))) ;; 144 blocks ≈ 24 hours
        
        (asserts! (> capacity u0) ERR_INVALID_CAPACITY)
        (asserts! (> end-time start-time) ERR_INVALID_TIME)
        (asserts! (> start-time block-height) ERR_INVALID_TIME)
        
        ;; Pay platform fee
        (try! (stx-transfer? (var-get platform-fee) tx-sender CONTRACT_OWNER))
        
        ;; Create lecture
        (map-set lectures lecture-id {
            expert: tx-sender,
            title: title,
            description: description,
            start-time: start-time,
            end-time: end-time,
            capacity: capacity,
            registered-count: u0,
            attendance-count: u0,
            is-active: true,
            fee: fee,
            attendance-window-end: attendance-window-end
        })
        
        ;; Update expert profile
        (match (map-get? expert-profiles tx-sender)
            profile (map-set expert-profiles tx-sender
                (merge profile {total-lectures: (+ (get total-lectures profile) u1)}))
            (map-set expert-profiles tx-sender {
                name: "",
                expertise: "",
                total-lectures: u1,
                total-attendees: u0,
                rating-sum: u0,
                rating-count: u0
            }))
        
        (var-set next-lecture-id (+ lecture-id u1))
        (ok lecture-id)))

;; Register for Lecture
(define-public (register-for-lecture (lecture-id uint))
    (let ((lecture (unwrap! (map-get? lectures lecture-id) ERR_LECTURE_NOT_FOUND)))
        
        (asserts! (get is-active lecture) ERR_LECTURE_NOT_ACTIVE)
        (asserts! (< block-height (get start-time lecture)) ERR_LECTURE_ENDED)
        (asserts! (< (get registered-count lecture) (get capacity lecture)) ERR_LECTURE_FULL)
        (asserts! (is-none (map-get? lecture-registrations {lecture-id: lecture-id, attendee: tx-sender})) ERR_ALREADY_REGISTERED)
        
        ;; Pay lecture fee
        (if (> (get fee lecture) u0)
            (try! (stx-transfer? (get fee lecture) tx-sender (get expert lecture)))
            true)
        
        ;; Register attendee
        (map-set lecture-registrations {lecture-id: lecture-id, attendee: tx-sender} {
            registered-at: block-height,
            attended: false,
            token-claimed: false
        })
        
        ;; Update lecture registration count
        (map-set lectures lecture-id 
            (merge lecture {registered-count: (+ (get registered-count lecture) u1)}))
        
        (ok true)))

;; Mark Attendance (only by expert during lecture time)
(define-public (mark-attendance (lecture-id uint) (attendee principal))
    (let ((lecture (unwrap! (map-get? lectures lecture-id) ERR_LECTURE_NOT_FOUND))
          (registration (unwrap! (map-get? lecture-registrations {lecture-id: lecture-id, attendee: attendee}) ERR_NOT_REGISTERED)))
        
        (asserts! (is-lecture-expert lecture-id) ERR_UNAUTHORIZED)
        (asserts! (get is-active lecture) ERR_LECTURE_NOT_ACTIVE)
        (asserts! (can-attend-lecture lecture-id) ERR_ATTENDANCE_CLOSED)
        
        ;; Mark as attended
        (map-set lecture-registrations {lecture-id: lecture-id, attendee: attendee}
            (merge registration {attended: true}))
        
        ;; Update attendance count
        (map-set lectures lecture-id 
            (merge lecture {attendance-count: (+ (get attendance-count lecture) u1)}))
        
        ;; Issue attendance token
        (map-set attendance-tokens {lecture-id: lecture-id, attendee: attendee} {
            issued-at: block-height,
            token-id: (+ (* lecture-id u1000000) (get attendance-count lecture)),
            metadata-uri: none
        })
        
        (ok true)))

;; Claim Attendance Token (self-service after lecture)
(define-public (claim-attendance-token (lecture-id uint))
    (let ((lecture (unwrap! (map-get? lectures lecture-id) ERR_LECTURE_NOT_FOUND))
          (registration (unwrap! (map-get? lecture-registrations {lecture-id: lecture-id, attendee: tx-sender}) ERR_NOT_REGISTERED)))
        
        (asserts! (get attended registration) ERR_UNAUTHORIZED)
        (asserts! (not (get token-claimed registration)) ERR_ALREADY_REGISTERED)
        
        ;; Mark token as claimed
        (map-set lecture-registrations {lecture-id: lecture-id, attendee: tx-sender}
            (merge registration {token-claimed: true}))
        
        (ok true)))

;; Rate Lecture (only by attendees who have tokens)
(define-public (rate-lecture (lecture-id uint) (rating uint))
    (let ((lecture (unwrap! (map-get? lectures lecture-id) ERR_LECTURE_NOT_FOUND))
          (token (unwrap! (map-get? attendance-tokens {lecture-id: lecture-id, attendee: tx-sender}) ERR_UNAUTHORIZED)))
        
        (asserts! (and (>= rating u1) (<= rating u5)) ERR_UNAUTHORIZED)
        (asserts! (is-none (map-get? lecture-ratings {lecture-id: lecture-id, rater: tx-sender})) ERR_ALREADY_REGISTERED)
        
        ;; Record rating
        (map-set lecture-ratings {lecture-id: lecture-id, rater: tx-sender} rating)
        
        ;; Update expert profile rating
        (match (map-get? expert-profiles (get expert lecture))
            profile (map-set expert-profiles (get expert lecture)
                (merge profile {
                    rating-sum: (+ (get rating-sum profile) rating),
                    rating-count: (+ (get rating-count profile) u1),
                    total-attendees: (+ (get total-attendees profile) u1)
                }))
            false)
        
        (ok true)))

;; Cancel Lecture (only by expert or contract owner)
(define-public (cancel-lecture (lecture-id uint))
    (let ((lecture (unwrap! (map-get? lectures lecture-id) ERR_LECTURE_NOT_FOUND)))
        
        (asserts! (or (is-lecture-expert lecture-id) (is-contract-owner)) ERR_UNAUTHORIZED)
        (asserts! (get is-active lecture) ERR_LECTURE_NOT_ACTIVE)
        
        ;; Deactivate lecture
        (map-set lectures lecture-id (merge lecture {is-active: false}))
        
        (ok true)))

;; Update Platform Fee (only contract owner)
(define-public (update-platform-fee (new-fee uint))
    (begin
        (asserts! (is-contract-owner) ERR_UNAUTHORIZED)
        (var-set platform-fee new-fee)
        (ok true)))

;; Get Lecture Statistics
(define-read-only (get-lecture-stats (lecture-id uint))
    (match (map-get? lectures lecture-id)
        lecture (some {
            registered: (get registered-count lecture),
            attended: (get attendance-count lecture),
            capacity: (get capacity lecture),
            attendance-rate: (if (> (get registered-count lecture) u0)
                (/ (* (get attendance-count lecture) u100) (get registered-count lecture))
                u0)
        })
        none))

;; Get Expert Rating
(define-read-only (get-expert-rating (expert principal))
    (match (map-get? expert-profiles expert)
        profile (some (calculate-average-rating (get rating-sum profile) (get rating-count profile)))
        none))