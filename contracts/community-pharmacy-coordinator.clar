;; Community Pharmacy Coordinator Contract
;; Manages community medication access programs and health screening coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-unavailable (err u104))

;; Program status
(define-constant status-active u1)
(define-constant status-completed u2)
(define-constant status-cancelled u3)

;; Data Variables
(define-data-var program-nonce uint u0)
(define-data-var screening-nonce uint u0)
(define-data-var assistance-nonce uint u0)
(define-data-var total-served uint u0)

;; Data Maps

;; Medication access programs
(define-map access-programs
    uint
    {
        coordinator: principal,
        name: (string-ascii 100),
        description: (string-ascii 300),
        location: (string-ascii 100),
        capacity: uint,
        enrolled: uint,
        status: uint,
        created-at: uint
    }
)

;; Program enrollment
(define-map program-enrollments
    { program-id: uint, participant: principal }
    { enrolled-at: uint, active: bool, visits: uint }
)

;; Health screenings
(define-map health-screenings
    uint
    {
        organizer: principal,
        screening-type: (string-ascii 50),
        location: (string-ascii 100),
        scheduled-at: uint,
        participants: uint,
        completed: bool
    }
)

;; Screening participants
(define-map screening-participants
    { screening-id: uint, participant: principal }
    { registered-at: uint, attended: bool, results-recorded: bool }
)

;; Prescription assistance
(define-map prescription-assistance
    uint
    {
        recipient: principal,
        medication: (string-ascii 100),
        quantity: uint,
        provided-by: principal,
        provided-at: uint,
        notes: (string-ascii 200)
    }
)

;; Patient profiles
(define-map patient-profiles
    principal
    {
        registered-at: uint,
        programs-joined: uint,
        screenings-attended: uint,
        assistance-received: uint,
        verified: bool
    }
)

;; Education sessions
(define-map education-sessions
    uint
    {
        educator: principal,
        topic: (string-ascii 100),
        description: (string-ascii 200),
        scheduled-at: uint,
        attendees: uint
    }
)

;; Pharmacy resources
(define-map pharmacy-resources
    (string-ascii 50)
    { available: uint, distributed: uint }
)

;; Read-only functions

(define-read-only (get-program (program-id uint))
    (map-get? access-programs program-id)
)

(define-read-only (get-enrollment (program-id uint) (participant principal))
    (map-get? program-enrollments { program-id: program-id, participant: participant })
)

(define-read-only (get-screening (screening-id uint))
    (map-get? health-screenings screening-id)
)

(define-read-only (get-screening-record (screening-id uint) (participant principal))
    (map-get? screening-participants { screening-id: screening-id, participant: participant })
)

(define-read-only (get-assistance (assistance-id uint))
    (map-get? prescription-assistance assistance-id)
)

(define-read-only (get-patient (patient principal))
    (map-get? patient-profiles patient)
)

(define-read-only (get-education-session (session-id uint))
    (map-get? education-sessions session-id)
)

(define-read-only (get-resource (resource-type (string-ascii 50)))
    (map-get? pharmacy-resources resource-type)
)

(define-read-only (get-total-served)
    (var-get total-served)
)

(define-read-only (is-patient (user principal))
    (is-some (map-get? patient-profiles user))
)

;; Public functions

;; Register as patient
(define-public (register-patient)
    (let
        ((existing (map-get? patient-profiles tx-sender)))
        (asserts! (is-none existing) err-already-exists)
        (map-set patient-profiles tx-sender
            {
                registered-at: stacks-block-height,
                programs-joined: u0,
                screenings-attended: u0,
                assistance-received: u0,
                verified: false
            }
        )
        (ok true)
    )
)

;; Create medication access program
(define-public (create-access-program (name (string-ascii 100)) (description (string-ascii 300)) 
                                      (location (string-ascii 100)) (capacity uint))
    (let
        ((program-id (+ (var-get program-nonce) u1)))
        (asserts! (is-patient tx-sender) err-unauthorized)
        (map-set access-programs program-id
            {
                coordinator: tx-sender,
                name: name,
                description: description,
                location: location,
                capacity: capacity,
                enrolled: u0,
                status: status-active,
                created-at: stacks-block-height
            }
        )
        (var-set program-nonce program-id)
        (ok program-id)
    )
)

;; Enroll in program
(define-public (enroll-in-program (program-id uint))
    (let
        (
            (program (unwrap! (map-get? access-programs program-id) err-not-found))
            (patient (unwrap! (map-get? patient-profiles tx-sender) err-unauthorized))
            (existing (map-get? program-enrollments { program-id: program-id, participant: tx-sender }))
        )
        (asserts! (is-none existing) err-already-exists)
        (asserts! (< (get enrolled program) (get capacity program)) err-unavailable)
        (asserts! (is-eq (get status program) status-active) err-unavailable)
        (map-set program-enrollments { program-id: program-id, participant: tx-sender }
            { enrolled-at: stacks-block-height, active: true, visits: u0 }
        )
        (map-set access-programs program-id
            (merge program { enrolled: (+ (get enrolled program) u1) })
        )
        (map-set patient-profiles tx-sender
            (merge patient { programs-joined: (+ (get programs-joined patient) u1) })
        )
        (ok true)
    )
)

;; Schedule health screening
(define-public (schedule-screening (screening-type (string-ascii 50)) (location (string-ascii 100)) (scheduled-at uint))
    (let
        ((screening-id (+ (var-get screening-nonce) u1)))
        (asserts! (is-patient tx-sender) err-unauthorized)
        (map-set health-screenings screening-id
            {
                organizer: tx-sender,
                screening-type: screening-type,
                location: location,
                scheduled-at: scheduled-at,
                participants: u0,
                completed: false
            }
        )
        (var-set screening-nonce screening-id)
        (ok screening-id)
    )
)

;; Register for screening
(define-public (register-for-screening (screening-id uint))
    (let
        (
            (screening (unwrap! (map-get? health-screenings screening-id) err-not-found))
            (existing (map-get? screening-participants { screening-id: screening-id, participant: tx-sender }))
        )
        (asserts! (is-patient tx-sender) err-unauthorized)
        (asserts! (is-none existing) err-already-exists)
        (map-set screening-participants { screening-id: screening-id, participant: tx-sender }
            { registered-at: stacks-block-height, attended: false, results-recorded: false }
        )
        (map-set health-screenings screening-id
            (merge screening { participants: (+ (get participants screening) u1) })
        )
        (ok true)
    )
)

;; Mark screening attendance
(define-public (mark-screening-attendance (screening-id uint) (participant principal))
    (let
        (
            (screening (unwrap! (map-get? health-screenings screening-id) err-not-found))
            (record (unwrap! (map-get? screening-participants { screening-id: screening-id, participant: participant }) err-not-found))
            (patient (unwrap! (map-get? patient-profiles participant) err-not-found))
        )
        (asserts! (is-eq tx-sender (get organizer screening)) err-unauthorized)
        (map-set screening-participants { screening-id: screening-id, participant: participant }
            (merge record { attended: true })
        )
        (map-set patient-profiles participant
            (merge patient { screenings-attended: (+ (get screenings-attended patient) u1) })
        )
        (ok true)
    )
)

;; Provide prescription assistance
(define-public (provide-assistance (recipient principal) (medication (string-ascii 100)) 
                                   (quantity uint) (notes (string-ascii 200)))
    (let
        (
            (assistance-id (+ (var-get assistance-nonce) u1))
            (patient (unwrap! (map-get? patient-profiles recipient) err-not-found))
        )
        (asserts! (is-patient tx-sender) err-unauthorized)
        (map-set prescription-assistance assistance-id
            {
                recipient: recipient,
                medication: medication,
                quantity: quantity,
                provided-by: tx-sender,
                provided-at: stacks-block-height,
                notes: notes
            }
        )
        (map-set patient-profiles recipient
            (merge patient { assistance-received: (+ (get assistance-received patient) u1) })
        )
        (var-set assistance-nonce assistance-id)
        (var-set total-served (+ (var-get total-served) u1))
        (ok assistance-id)
    )
)

;; Create education session
(define-public (create-education-session (topic (string-ascii 100)) (description (string-ascii 200)) (scheduled-at uint))
    (let
        ((session-id (+ (var-get program-nonce) u1)))
        (asserts! (is-patient tx-sender) err-unauthorized)
        (map-set education-sessions session-id
            {
                educator: tx-sender,
                topic: topic,
                description: description,
                scheduled-at: scheduled-at,
                attendees: u0
            }
        )
        (ok session-id)
    )
)

;; Update pharmacy resources (owner only)
(define-public (update-resources (resource-type (string-ascii 50)) (available uint))
    (let
        ((existing (map-get? pharmacy-resources resource-type)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (match existing
            resource
            (map-set pharmacy-resources resource-type
                (merge resource { available: (+ (get available resource) available) })
            )
            (map-set pharmacy-resources resource-type
                { available: available, distributed: u0 }
            )
        )
        (ok true)
    )
)

;; Verify patient (owner only)
(define-public (verify-patient-status (patient principal))
    (let
        ((patient-data (unwrap! (map-get? patient-profiles patient) err-not-found)))
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (map-set patient-profiles patient (merge patient-data { verified: true }))
        (ok true)
    )
)

;; Update program status
(define-public (update-program-status (program-id uint) (new-status uint))
    (let
        ((program (unwrap! (map-get? access-programs program-id) err-not-found)))
        (asserts! (is-eq tx-sender (get coordinator program)) err-unauthorized)
        (map-set access-programs program-id (merge program { status: new-status }))
        (ok true)
    )
)
