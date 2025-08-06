;; ============================================================================
;; DIGITAL POTLUCK ORGANIZER - MAIN CONTRACT
;; ============================================================================
;; A comprehensive event food coordination system that prevents duplicate dishes
;; and manages dietary restrictions with serving size planning.

;; ============================================================================
;; CONSTANTS & ERROR CODES
;; ============================================================================

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u1001))
(define-constant ERR-EVENT-NOT-FOUND (err u1002))
(define-constant ERR-DISH-NOT-FOUND (err u1003))
(define-constant ERR-DISH-ALREADY-EXISTS (err u1004))
(define-constant ERR-EVENT-ALREADY-EXISTS (err u1005))
(define-constant ERR-INVALID-SERVING-SIZE (err u1006))
(define-constant ERR-EVENT-PAST-DEADLINE (err u1007))
(define-constant ERR-ATTENDEE-ALREADY-REGISTERED (err u1008))
(define-constant ERR-ATTENDEE-NOT-REGISTERED (err u1009))
(define-constant ERR-INVALID-EVENT-DATE (err u1010))

;; Dietary restriction flags (bitwise)
(define-constant DIETARY-VEGETARIAN u1)
(define-constant DIETARY-VEGAN u2)
(define-constant DIETARY-GLUTEN-FREE u4)
(define-constant DIETARY-DAIRY-FREE u8)
(define-constant DIETARY-NUT-FREE u16)
(define-constant DIETARY-KETO u32)

;; ============================================================================
;; DATA STRUCTURES
;; ============================================================================

;; Event data structure
(define-map events
    { event-id: uint }
    {
        organizer: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        event-date: uint,
        signup-deadline: uint,
        max-attendees: uint,
        current-attendees: uint,
        is-active: bool,
        created-at: uint
    }
)

;; Dish signup data structure
(define-map dishes
    { event-id: uint, dish-name: (string-ascii 50) }
    {
        contributor: principal,
        category: (string-ascii 20),
        serving-size: uint,
        dietary-flags: uint,
        notes: (string-ascii 200),
        signed-up-at: uint
    }
)

;; Event attendee registration
(define-map event-attendees
    { event-id: uint, attendee: principal }
    {
        dietary-restrictions: uint,
        registered-at: uint,
        dish-count: uint
    }
)

;; Track dishes per contributor per event
(define-map contributor-dishes
    { event-id: uint, contributor: principal }
    { dish-names: (list 10 (string-ascii 50)) }
)

;; Global counters
(define-data-var next-event-id uint u1)

;; ============================================================================
;; READ-ONLY FUNCTIONS
;; ============================================================================

;; Get event details
(define-read-only (get-event (event-id uint))
    (map-get? events { event-id: event-id })
)

;; Get dish details
(define-read-only (get-dish (event-id uint) (dish-name (string-ascii 50)))
    (map-get? dishes { event-id: event-id, dish-name: dish-name })
)

;; Check if attendee is registered for event
(define-read-only (is-attendee-registered (event-id uint) (attendee principal))
    (is-some (map-get? event-attendees { event-id: event-id, attendee: attendee }))
)

;; Get attendee details
(define-read-only (get-attendee (event-id uint) (attendee principal))
    (map-get? event-attendees { event-id: event-id, attendee: attendee })
)

;; Get contributor's dishes for an event
(define-read-only (get-contributor-dishes (event-id uint) (contributor principal))
    (map-get? contributor-dishes { event-id: event-id, contributor: contributor })
)

;; Check dietary compatibility
(define-read-only (is-dietary-compatible (dish-flags uint) (restriction-flags uint))
    (is-eq (bit-and dish-flags restriction-flags) restriction-flags)
)

;; Get current block height (for time-based validations)
(define-read-only (get-current-time)
    stacks-block-height
)

;; ============================================================================
;; PRIVATE FUNCTIONS
;; ============================================================================

;; Validate event exists and is active
(define-private (validate-active-event (event-id uint))
    (match (get-event event-id)
        event-data (if (get is-active event-data)
                      (ok event-data)
                      ERR-EVENT-NOT-FOUND)
        ERR-EVENT-NOT-FOUND
    )
)

;; Check if signup deadline has passed
(define-private (is-before-deadline (event-id uint))
    (match (get-event event-id)
        event-data (< stacks-block-height (get signup-deadline event-data))
        false
    )
)

;; Add dish to contributor's list
(define-private (add-dish-to-contributor (event-id uint) (contributor principal) (dish-name (string-ascii 50)))
    (let ((current-dishes (default-to { dish-names: (list) }
                                    (map-get? contributor-dishes { event-id: event-id, contributor: contributor }))))
        (map-set contributor-dishes
                { event-id: event-id, contributor: contributor }
                { dish-names: (unwrap-panic (as-max-len? (append (get dish-names current-dishes) dish-name) u10)) }
        )
    )
)

;; ============================================================================
;; PUBLIC FUNCTIONS - EVENT MANAGEMENT
;; ============================================================================

;; Create a new potluck event
(define-public (create-event
    (title (string-ascii 100))
    (description (string-ascii 500))
    (event-date uint)
    (signup-deadline uint)
    (max-attendees uint))
    (let ((event-id (var-get next-event-id)))
        (asserts! (> event-date stacks-block-height) ERR-INVALID-EVENT-DATE)
        (asserts! (> signup-deadline stacks-block-height) ERR-INVALID-EVENT-DATE)
        (asserts! (< signup-deadline event-date) ERR-INVALID-EVENT-DATE)

        (map-set events
            { event-id: event-id }
            {
                organizer: tx-sender,
                title: title,
                description: description,
                event-date: event-date,
                signup-deadline: signup-deadline,
                max-attendees: max-attendees,
                current-attendees: u0,
                is-active: true,
                created-at: stacks-block-height
            }
        )

        (var-set next-event-id (+ event-id u1))
        (ok event-id)
    )
)

;; Register as attendee for an event
(define-public (register-for-event (event-id uint) (dietary-restrictions uint))
    (let ((event-data (try! (validate-active-event event-id))))
        (asserts! (is-before-deadline event-id) ERR-EVENT-PAST-DEADLINE)
        (asserts! (not (is-attendee-registered event-id tx-sender)) ERR-ATTENDEE-ALREADY-REGISTERED)
        (asserts! (< (get current-attendees event-data) (get max-attendees event-data)) ERR-NOT-AUTHORIZED)

        (map-set event-attendees
            { event-id: event-id, attendee: tx-sender }
            {
                dietary-restrictions: dietary-restrictions,
                registered-at: stacks-block-height,
                dish-count: u0
            }
        )

        (map-set events
            { event-id: event-id }
            (merge event-data { current-attendees: (+ (get current-attendees event-data) u1) })
        )

        (ok true)
    )
)

;; ============================================================================
;; PUBLIC FUNCTIONS - DISH MANAGEMENT
;; ============================================================================

;; Sign up to bring a dish
(define-public (signup-dish
    (event-id uint)
    (dish-name (string-ascii 50))
    (category (string-ascii 20))
    (serving-size uint)
    (dietary-flags uint)
    (notes (string-ascii 200)))
    (let ((event-data (try! (validate-active-event event-id))))
        (asserts! (is-before-deadline event-id) ERR-EVENT-PAST-DEADLINE)
        (asserts! (is-attendee-registered event-id tx-sender) ERR-ATTENDEE-NOT-REGISTERED)
        (asserts! (> serving-size u0) ERR-INVALID-SERVING-SIZE)
        (asserts! (is-none (get-dish event-id dish-name)) ERR-DISH-ALREADY-EXISTS)

        ;; Record the dish
        (map-set dishes
            { event-id: event-id, dish-name: dish-name }
            {
                contributor: tx-sender,
                category: category,
                serving-size: serving-size,
                dietary-flags: dietary-flags,
                notes: notes,
                signed-up-at: stacks-block-height
            }
        )

        ;; Add to contributor's dish list
        (add-dish-to-contributor event-id tx-sender dish-name)

        ;; Update attendee dish count
        (match (get-attendee event-id tx-sender)
            attendee-data (map-set event-attendees
                            { event-id: event-id, attendee: tx-sender }
                            (merge attendee-data { dish-count: (+ (get dish-count attendee-data) u1) }))
            false ;; Should not happen due to earlier check
        )

        (ok true)
    )
)

;; Update dish details (only by original contributor)
(define-public (update-dish
    (event-id uint)
    (dish-name (string-ascii 50))
    (new-serving-size uint)
    (new-dietary-flags uint)
    (new-notes (string-ascii 200)))
    (let ((dish-data (unwrap! (get-dish event-id dish-name) ERR-DISH-NOT-FOUND)))
        (asserts! (is-before-deadline event-id) ERR-EVENT-PAST-DEADLINE)
        (asserts! (is-eq (get contributor dish-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (> new-serving-size u0) ERR-INVALID-SERVING-SIZE)

        (map-set dishes
            { event-id: event-id, dish-name: dish-name }
            (merge dish-data {
                serving-size: new-serving-size,
                dietary-flags: new-dietary-flags,
                notes: new-notes
            })
        )

        (ok true)
    )
)

;; Remove a dish (only by contributor or organizer)
(define-public (remove-dish (event-id uint) (dish-name (string-ascii 50)))
    (let ((dish-data (unwrap! (get-dish event-id dish-name) ERR-DISH-NOT-FOUND))
          (event-data (try! (validate-active-event event-id))))
        (asserts! (is-before-deadline event-id) ERR-EVENT-PAST-DEADLINE)
        (asserts! (or (is-eq (get contributor dish-data) tx-sender)
                     (is-eq (get organizer event-data) tx-sender)) ERR-NOT-AUTHORIZED)

        ;; Remove the dish
        (map-delete dishes { event-id: event-id, dish-name: dish-name })

        ;; Update contributor's dish count
        (match (get-attendee event-id (get contributor dish-data))
            attendee-data (map-set event-attendees
                            { event-id: event-id, attendee: (get contributor dish-data) }
                            (merge attendee-data { dish-count: (- (get dish-count attendee-data) u1) }))
            false
        )

        (ok true)
    )
)

;; ============================================================================
;; PUBLIC FUNCTIONS - EVENT ADMINISTRATION
;; ============================================================================

;; Close event signup (organizer only)
(define-public (close-event-signup (event-id uint))
    (let ((event-data (try! (validate-active-event event-id))))
        (asserts! (is-eq (get organizer event-data) tx-sender) ERR-NOT-AUTHORIZED)

        (map-set events
            { event-id: event-id }
            (merge event-data { is-active: false })
        )

        (ok true)
    )
)

;; Update event details (organizer only)
(define-public (update-event
    (event-id uint)
    (new-title (string-ascii 100))
    (new-description (string-ascii 500))
    (new-event-date uint)
    (new-signup-deadline uint))
    (let ((event-data (try! (validate-active-event event-id))))
        (asserts! (is-eq (get organizer event-data) tx-sender) ERR-NOT-AUTHORIZED)
        (asserts! (> new-event-date stacks-block-height) ERR-INVALID-EVENT-DATE)
        (asserts! (> new-signup-deadline stacks-block-height) ERR-INVALID-EVENT-DATE)
        (asserts! (< new-signup-deadline new-event-date) ERR-INVALID-EVENT-DATE)

        (map-set events
            { event-id: event-id }
            (merge event-data {
                title: new-title,
                description: new-description,
                event-date: new-event-date,
                signup-deadline: new-signup-deadline
            })
        )

        (ok true)
    )
)
