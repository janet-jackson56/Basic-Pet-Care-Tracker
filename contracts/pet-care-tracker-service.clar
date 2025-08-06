;; Pet Care Tracker - Main Contract
;; A comprehensive pet sitting coordination system with caregiver matching and task management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-booking-exists (err u104))
(define-constant err-invalid-dates (err u105))
(define-constant err-insufficient-payment (err u106))

;; Data Variables
(define-data-var next-pet-id uint u1)
(define-data-var next-booking-id uint u1)
(define-data-var next-task-id uint u1)
(define-data-var platform-fee uint u50) ;; 5% platform fee (in basis points)

;; Data Maps
(define-map pets
    { pet-id: uint }
    {
        owner: principal,
        name: (string-ascii 50),
        species: (string-ascii 20),
        breed: (string-ascii 30),
        age: uint,
        weight: uint, ;; in pounds
        medical-notes: (string-ascii 500),
        feeding-instructions: (string-ascii 500),
        special-needs: (string-ascii 500),
        emergency-contact: (string-ascii 100),
        created-at: uint
    }
)

(define-map caregiver-profiles
    { caregiver: principal }
    {
        name: (string-ascii 50),
        experience-years: uint,
        rate-per-day: uint, ;; in microSTX
        available-species: (list 10 (string-ascii 20)),
        bio: (string-ascii 1000),
        rating: uint, ;; out of 100
        total-bookings: uint,
        is-active: bool,
        created-at: uint
    }
)

(define-map bookings
    { booking-id: uint }
    {
        pet-id: uint,
        owner: principal,
        caregiver: principal,
        start-date: uint, ;; block height
        end-date: uint,   ;; block height
        daily-rate: uint,
        total-cost: uint,
        status: (string-ascii 20), ;; "pending", "confirmed", "active", "completed", "cancelled"
        created-at: uint,
        confirmed-at: (optional uint),
        completed-at: (optional uint)
    }
)

(define-map booking-tasks
    { task-id: uint }
    {
        booking-id: uint,
        task-name: (string-ascii 100),
        description: (string-ascii 500),
        frequency: (string-ascii 20), ;; "daily", "twice-daily", "weekly", "as-needed"
        is-completed: bool,
        completed-at: (optional uint),
        completed-by: (optional principal),
        notes: (optional (string-ascii 500))
    }
)

(define-map caregiver-availability
    { caregiver: principal, date: uint }
    { is-available: bool }
)

;; Pet Management Functions
(define-public (register-pet (name (string-ascii 50))
                            (species (string-ascii 20))
                            (breed (string-ascii 30))
                            (age uint)
                            (weight uint)
                            (medical-notes (string-ascii 500))
                            (feeding-instructions (string-ascii 500))
                            (special-needs (string-ascii 500))
                            (emergency-contact (string-ascii 100)))
    (let ((pet-id (var-get next-pet-id)))
        (map-set pets
            { pet-id: pet-id }
            {
                owner: tx-sender,
                name: name,
                species: species,
                breed: breed,
                age: age,
                weight: weight,
                medical-notes: medical-notes,
                feeding-instructions: feeding-instructions,
                special-needs: special-needs,
                emergency-contact: emergency-contact,
                created-at: stacks-block-height
            }
        )
        (var-set next-pet-id (+ pet-id u1))
        (ok pet-id)
    )
)

(define-public (update-pet-profile (pet-id uint)
                                  (medical-notes (string-ascii 500))
                                  (feeding-instructions (string-ascii 500))
                                  (special-needs (string-ascii 500))
                                  (emergency-contact (string-ascii 100)))
    (match (map-get? pets { pet-id: pet-id })
        pet-data (if (is-eq (get owner pet-data) tx-sender)
            (begin
                (map-set pets
                    { pet-id: pet-id }
                    (merge pet-data {
                        medical-notes: medical-notes,
                        feeding-instructions: feeding-instructions,
                        special-needs: special-needs,
                        emergency-contact: emergency-contact
                    })
                )
                (ok true)
            )
            err-unauthorized
        )
        err-not-found
    )
)

;; Caregiver Management Functions
(define-public (register-caregiver (name (string-ascii 50))
                                  (experience-years uint)
                                  (rate-per-day uint)
                                  (available-species (list 10 (string-ascii 20)))
                                  (bio (string-ascii 1000)))
    (begin
        (map-set caregiver-profiles
            { caregiver: tx-sender }
            {
                name: name,
                experience-years: experience-years,
                rate-per-day: rate-per-day,
                available-species: available-species,
                bio: bio,
                rating: u0,
                total-bookings: u0,
                is-active: true,
                created-at: stacks-block-height
            }
        )
        (ok true)
    )
)

(define-public (update-caregiver-rates (new-rate uint))
    (match (map-get? caregiver-profiles { caregiver: tx-sender })
        profile (begin
            (map-set caregiver-profiles
                { caregiver: tx-sender }
                (merge profile { rate-per-day: new-rate })
            )
            (ok true)
        )
        err-not-found
    )
)

(define-public (set-caregiver-availability (date uint) (available bool))
    (begin
        (asserts! (>= date stacks-block-height) err-invalid-dates)
        (map-set caregiver-availability
            { caregiver: tx-sender, date: date }
            { is-available: available }
        )
        (ok true)
    )
)

;; Booking Functions
(define-public (create-booking (pet-id uint)
                              (caregiver principal)
                              (start-date uint)
                              (end-date uint))
    (let (
        (booking-id (var-get next-booking-id))
        (pet-data (unwrap! (map-get? pets { pet-id: pet-id }) err-not-found))
        (caregiver-data (unwrap! (map-get? caregiver-profiles { caregiver: caregiver }) err-not-found))
        (daily-rate (get rate-per-day caregiver-data))
        (days (- end-date start-date))
        (total-cost (* daily-rate days))
    )
        (asserts! (is-eq (get owner pet-data) tx-sender) err-unauthorized)
        (asserts! (> end-date start-date) err-invalid-dates)
        (asserts! (>= start-date stacks-block-height) err-invalid-dates)
        (asserts! (get is-active caregiver-data) err-unauthorized)

        ;; Create booking
        (map-set bookings
            { booking-id: booking-id }
            {
                pet-id: pet-id,
                owner: tx-sender,
                caregiver: caregiver,
                start-date: start-date,
                end-date: end-date,
                daily-rate: daily-rate,
                total-cost: total-cost,
                status: "pending",
                created-at: stacks-block-height,
                confirmed-at: none,
                completed-at: none
            }
        )

        (var-set next-booking-id (+ booking-id u1))
        (ok booking-id)
    )
)

(define-public (confirm-booking (booking-id uint))
    (match (map-get? bookings { booking-id: booking-id })
        booking-data (if (is-eq (get caregiver booking-data) tx-sender)
            (if (is-eq (get status booking-data) "pending")
                (begin
                    (map-set bookings
                        { booking-id: booking-id }
                        (merge booking-data {
                            status: "confirmed",
                            confirmed-at: (some stacks-block-height)
                        })
                    )
                    (ok true)
                )
                err-invalid-status
            )
            err-unauthorized
        )
        err-not-found
    )
)

(define-public (start-booking (booking-id uint))
    (match (map-get? bookings { booking-id: booking-id })
        booking-data (if (is-eq (get caregiver booking-data) tx-sender)
            (if (and (is-eq (get status booking-data) "confirmed")
                    (>= stacks-block-height (get start-date booking-data)))
                (begin
                    (map-set bookings
                        { booking-id: booking-id }
                        (merge booking-data { status: "active" })
                    )
                    (ok true)
                )
                err-invalid-status
            )
            err-unauthorized
        )
        err-not-found
    )
)

(define-public (complete-booking (booking-id uint))
    (match (map-get? bookings { booking-id: booking-id })
        booking-data (if (is-eq (get caregiver booking-data) tx-sender)
            (if (is-eq (get status booking-data) "active")
                (let ((caregiver-data (unwrap! (map-get? caregiver-profiles { caregiver: tx-sender }) err-not-found)))
                    (map-set bookings
                        { booking-id: booking-id }
                        (merge booking-data {
                            status: "completed",
                            completed-at: (some stacks-block-height)
                        })
                    )
                    ;; Update caregiver stats
                    (map-set caregiver-profiles
                        { caregiver: tx-sender }
                        (merge caregiver-data {
                            total-bookings: (+ (get total-bookings caregiver-data) u1)
                        })
                    )
                    (ok true)
                )
                err-invalid-status
            )
            err-unauthorized
        )
        err-not-found
    )
)

;; Task Management Functions
(define-public (add-booking-task (booking-id uint)
                                (task-name (string-ascii 100))
                                (description (string-ascii 500))
                                (frequency (string-ascii 20)))
    (let ((task-id (var-get next-task-id))
          (booking-data (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found)))
        (asserts! (is-eq (get owner booking-data) tx-sender) err-unauthorized)

        (map-set booking-tasks
            { task-id: task-id }
            {
                booking-id: booking-id,
                task-name: task-name,
                description: description,
                frequency: frequency,
                is-completed: false,
                completed-at: none,
                completed-by: none,
                notes: none
            }
        )
        (var-set next-task-id (+ task-id u1))
        (ok task-id)
    )
)

(define-public (complete-task (task-id uint) (notes (optional (string-ascii 500))))
    (match (map-get? booking-tasks { task-id: task-id })
        task-data (let ((booking-data (unwrap! (map-get? bookings { booking-id: (get booking-id task-data) }) err-not-found)))
            (asserts! (is-eq (get caregiver booking-data) tx-sender) err-unauthorized)
            (asserts! (not (get is-completed task-data)) err-invalid-status)

            (map-set booking-tasks
                { task-id: task-id }
                (merge task-data {
                    is-completed: true,
                    completed-at: (some stacks-block-height),
                    completed-by: (some tx-sender),
                    notes: notes
                })
            )
            (ok true)
        )
        err-not-found
    )
)

;; Read-only functions
(define-read-only (get-pet (pet-id uint))
    (map-get? pets { pet-id: pet-id })
)

(define-read-only (get-caregiver-profile (caregiver principal))
    (map-get? caregiver-profiles { caregiver: caregiver })
)

(define-read-only (get-booking (booking-id uint))
    (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-task (task-id uint))
    (map-get? booking-tasks { task-id: task-id })
)

(define-read-only (is-caregiver-available (caregiver principal) (date uint))
    (default-to true (get is-available (map-get? caregiver-availability { caregiver: caregiver, date: date })))
)

(define-read-only (get-platform-fee)
    (var-get platform-fee)
)

;; Admin functions
(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (<= new-fee u1000) (err u107)) ;; Max 10% fee
        (var-set platform-fee new-fee)
        (ok true)
    )
)
