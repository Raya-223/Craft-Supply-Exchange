

;; ===========================================
;; CONSTANTS & ERROR CODES
;; ===========================================

(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_ALREADY_EXISTS (err u102))
(define-constant ERR_INVALID_INPUT (err u103))
(define-constant ERR_ITEM_NOT_AVAILABLE (err u104))
(define-constant ERR_ALREADY_BORROWED (err u105))
(define-constant ERR_NOT_BORROWER (err u106))
(define-constant ERR_LENDING_PERIOD_EXPIRED (err u107))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u108))

;; ===========================================
;; DATA STRUCTURES
;; ===========================================

;; Item Categories
(define-constant CATEGORY_TOOLS u1)
(define-constant CATEGORY_MATERIALS u2)
(define-constant CATEGORY_EQUIPMENT u3)
(define-constant CATEGORY_BOOKS u4)
(define-constant CATEGORY_OTHER u5)

;; Item Status
(define-constant STATUS_AVAILABLE u1)
(define-constant STATUS_BORROWED u2)
(define-constant STATUS_MAINTENANCE u3)

;; Project Status
(define-constant PROJECT_ACTIVE u1)
(define-constant PROJECT_COMPLETED u2)
(define-constant PROJECT_ARCHIVED u3)

;; ===========================================
;; DATA MAPS
;; ===========================================

;; User profiles with reputation system
(define-map users
    { user: principal }
    {
        username: (string-ascii 50),
        reputation: uint,
        items-lent: uint,
        items-borrowed: uint,
        projects-shared: uint,
        joined-at: uint
    }
)

;; Craft supply items
(define-map items
    { item-id: uint }
    {
        owner: principal,
        name: (string-ascii 100),
        description: (string-ascii 500),
        category: uint,
        condition: (string-ascii 50),
        status: uint,
        lending-period-days: uint,
        deposit-required: uint,
        times-borrowed: uint,
        created-at: uint
    }
)

;; Active lending transactions
(define-map lending-records
    { item-id: uint }
    {
        borrower: principal,
        lender: principal,
        borrowed-at: uint,
        due-date: uint,
        deposit-paid: uint,
        returned: bool
    }
)

;; Project ideas and tutorials
(define-map projects
    { project-id: uint }
    {
        creator: principal,
        title: (string-ascii 100),
        description: (string-ascii 1000),
        difficulty-level: uint,
        estimated-time: uint,
        materials-needed: (string-ascii 500),
        tutorial-link: (string-ascii 200),
        likes: uint,
        status: uint,
        created-at: uint
    }
)

;; Project likes tracking
(define-map project-likes
    { project-id: uint, user: principal }
    { liked: bool }
)

;; Tutorial resources
(define-map tutorials
    { tutorial-id: uint }
    {
        creator: principal,
        title: (string-ascii 100),
        description: (string-ascii 500),
        url: (string-ascii 200),
        category: uint,
        rating: uint,
        views: uint,
        created-at: uint
    }
)

;; ===========================================
;; DATA VARIABLES
;; ===========================================

(define-data-var next-item-id uint u1)
(define-data-var next-project-id uint u1)
(define-data-var next-tutorial-id uint u1)
(define-data-var platform-fee-percentage uint u2) ;; 2% platform fee
(define-data-var minimum-reputation uint u10)

;; ===========================================
;; PRIVATE FUNCTIONS
;; ===========================================

(define-private (is-valid-category (category uint))
    (and (>= category CATEGORY_TOOLS) (<= category CATEGORY_OTHER))
)

(define-private (is-valid-status (status uint))
    (and (>= status STATUS_AVAILABLE) (<= status STATUS_MAINTENANCE))
)

(define-private (calculate-reputation-bonus (user principal))
    (let ((user-data (unwrap! (map-get? users { user: user }) u0)))
        (+ (* (get items-lent user-data) u2)
           (* (get projects-shared user-data) u1)
           (/ (get reputation user-data) u10))
    )
)

(define-private (update-user-reputation (user principal) (points int))
    (let ((user-data (unwrap! (map-get? users { user: user }) false)))
        (map-set users
            { user: user }
            (merge user-data {
                reputation: (if (> points 0)
                    (+ (get reputation user-data) (to-uint points))
                    (if (> (get reputation user-data) (to-uint (- 0 points)))
                        (- (get reputation user-data) (to-uint (- 0 points)))
                        u0
                    )
                )
            })
        )
        true
    )
)

;; ===========================================
;; USER MANAGEMENT
;; ===========================================

(define-public (register-user (username (string-ascii 50)))
    (let ((user tx-sender))
        (asserts! (is-none (map-get? users { user: user })) ERR_ALREADY_EXISTS)
        (asserts! (> (len username) u0) ERR_INVALID_INPUT)

        (map-set users
            { user: user }
            {
                username: username,
                reputation: u100, ;; Starting reputation
                items-lent: u0,
                items-borrowed: u0,
                projects-shared: u0,
                joined-at: stacks-block-height
            }
        )
        (ok true)
    )
)

(define-read-only (get-user-profile (user principal))
    (map-get? users { user: user })
)

(define-read-only (get-user-reputation (user principal))
    (match (map-get? users { user: user })
        user-data (ok (get reputation user-data))
        ERR_NOT_FOUND
    )
)

;; ===========================================
;; ITEM MANAGEMENT
;; ===========================================

(define-public (add-item
    (name (string-ascii 100))
    (description (string-ascii 500))
    (category uint)
    (condition (string-ascii 50))
    (lending-period-days uint)
    (deposit-required uint))

    (let ((item-id (var-get next-item-id))
          (owner tx-sender))

        ;; Validations
        (asserts! (is-some (map-get? users { user: owner })) ERR_UNAUTHORIZED)
        (asserts! (is-valid-category category) ERR_INVALID_INPUT)
        (asserts! (> (len name) u0) ERR_INVALID_INPUT)
        (asserts! (and (> lending-period-days u0) (<= lending-period-days u365)) ERR_INVALID_INPUT)

        ;; Create item
        (map-set items
            { item-id: item-id }
            {
                owner: owner,
                name: name,
                description: description,
                category: category,
                condition: condition,
                status: STATUS_AVAILABLE,
                lending-period-days: lending-period-days,
                deposit-required: deposit-required,
                times-borrowed: u0,
                created-at: stacks-block-height
            }
        )

        ;; Update counters
        (var-set next-item-id (+ item-id u1))

        ;; Update user stats
        (let ((user-data (unwrap! (map-get? users { user: owner }) ERR_NOT_FOUND)))
            (map-set users
                { user: owner }
                (merge user-data { items-lent: (+ (get items-lent user-data) u1) })
            )
        )

        (ok item-id)
    )
)

(define-public (update-item-status (item-id uint) (new-status uint))
    (let ((item-data (unwrap! (map-get? items { item-id: item-id }) ERR_NOT_FOUND)))
        (asserts! (is-eq (get owner item-data) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-valid-status new-status) ERR_INVALID_INPUT)

        (map-set items
            { item-id: item-id }
            (merge item-data { status: new-status })
        )
        (ok true)
    )
)

(define-read-only (get-item-details (item-id uint))
    (map-get? items { item-id: item-id })
)

(define-read-only (get-items-by-category (category uint))
    (ok category) ;; Simplified - in production, implement proper filtering
)

;; ===========================================
;; LENDING SYSTEM
;; ===========================================

(define-public (borrow-item (item-id uint))
    (let ((item-data (unwrap! (map-get? items { item-id: item-id }) ERR_NOT_FOUND))
          (borrower tx-sender)
          (borrower-data (unwrap! (map-get? users { user: borrower }) ERR_UNAUTHORIZED)))

        ;; Validations
        (asserts! (not (is-eq (get owner item-data) borrower)) ERR_INVALID_INPUT)
        (asserts! (is-eq (get status item-data) STATUS_AVAILABLE) ERR_ITEM_NOT_AVAILABLE)
        (asserts! (>= (get reputation borrower-data) (var-get minimum-reputation)) ERR_INSUFFICIENT_REPUTATION)
        (asserts! (is-none (map-get? lending-records { item-id: item-id })) ERR_ALREADY_BORROWED)

        ;; Calculate due date
        (let ((due-date (+ stacks-block-height (* (get lending-period-days item-data) u144)))) ;; Approx blocks per day

            ;; Create lending record
            (map-set lending-records
                { item-id: item-id }
                {
                    borrower: borrower,
                    lender: (get owner item-data),
                    borrowed-at: stacks-block-height,
                    due-date: due-date,
                    deposit-paid: (get deposit-required item-data),
                    returned: false
                }
            )

            ;; Update item status
            (map-set items
                { item-id: item-id }
                (merge item-data {
                    status: STATUS_BORROWED,
                    times-borrowed: (+ (get times-borrowed item-data) u1)
                })
            )

            ;; Update user stats
            (map-set users
                { user: borrower }
                (merge borrower-data { items-borrowed: (+ (get items-borrowed borrower-data) u1) })
            )

            (ok true)
        )
    )
)

(define-public (return-item (item-id uint))
    (let ((lending-record (unwrap! (map-get? lending-records { item-id: item-id }) ERR_NOT_FOUND))
          (item-data (unwrap! (map-get? items { item-id: item-id }) ERR_NOT_FOUND)))

        ;; Validations
        (asserts! (is-eq (get borrower lending-record) tx-sender) ERR_NOT_BORROWER)
        (asserts! (not (get returned lending-record)) ERR_INVALID_INPUT)

        ;; Update lending record
        (map-set lending-records
            { item-id: item-id }
            (merge lending-record { returned: true })
        )

        ;; Update item status
        (map-set items
            { item-id: item-id }
            (merge item-data { status: STATUS_AVAILABLE })
        )

        ;; Update reputation based on timely return
        (let ((reputation-bonus (if (<= stacks-block-height (get due-date lending-record)) 5 -2)))
            (update-user-reputation tx-sender reputation-bonus)
            (update-user-reputation (get lender lending-record) 2)
        )

        (ok true)
    )
)

(define-read-only (get-lending-record (item-id uint))
    (map-get? lending-records { item-id: item-id })
)

;; ===========================================
;; PROJECT SHARING SYSTEM
;; ===========================================

(define-public (create-project
    (title (string-ascii 100))
    (description (string-ascii 1000))
    (difficulty-level uint)
    (estimated-time uint)
    (materials-needed (string-ascii 500))
    (tutorial-link (string-ascii 200)))

    (let ((project-id (var-get next-project-id))
          (creator tx-sender))

        ;; Validations
        (asserts! (is-some (map-get? users { user: creator })) ERR_UNAUTHORIZED)
        (asserts! (> (len title) u0) ERR_INVALID_INPUT)
        (asserts! (and (>= difficulty-level u1) (<= difficulty-level u5)) ERR_INVALID_INPUT)

        ;; Create project
        (map-set projects
            { project-id: project-id }
            {
                creator: creator,
                title: title,
                description: description,
                difficulty-level: difficulty-level,
                estimated-time: estimated-time,
                materials-needed: materials-needed,
                tutorial-link: tutorial-link,
                likes: u0,
                status: PROJECT_ACTIVE,
                created-at: stacks-block-height
            }
        )

        ;; Update counters
        (var-set next-project-id (+ project-id u1))

        ;; Update user stats and reputation
        (let ((user-data (unwrap! (map-get? users { user: creator }) ERR_NOT_FOUND)))
            (map-set users
                { user: creator }
                (merge user-data {
                    projects-shared: (+ (get projects-shared user-data) u1)
                })
            )
            (update-user-reputation creator 5)
        )

        (ok project-id)
    )
)

(define-public (like-project (project-id uint))
    (let ((project-data (unwrap! (map-get? projects { project-id: project-id }) ERR_NOT_FOUND))
          (user tx-sender))

        ;; Check if already liked
        (asserts! (is-none (map-get? project-likes { project-id: project-id, user: user })) ERR_ALREADY_EXISTS)
        (asserts! (is-some (map-get? users { user: user })) ERR_UNAUTHORIZED)

        ;; Add like
        (map-set project-likes
            { project-id: project-id, user: user }
            { liked: true }
        )

        ;; Update project like count
        (map-set projects
            { project-id: project-id }
            (merge project-data { likes: (+ (get likes project-data) u1) })
        )

        ;; Give reputation bonus to project creator
        (update-user-reputation (get creator project-data) 1)

        (ok true)
    )
)

(define-read-only (get-project-details (project-id uint))
    (map-get? projects { project-id: project-id })
)

(define-read-only (has-user-liked-project (project-id uint) (user principal))
    (is-some (map-get? project-likes { project-id: project-id, user: user }))
)

;; ===========================================
;; TUTORIAL MANAGEMENT
;; ===========================================

(define-public (add-tutorial
    (title (string-ascii 100))
    (description (string-ascii 500))
    (url (string-ascii 200))
    (category uint))

    (let ((tutorial-id (var-get next-tutorial-id))
          (creator tx-sender))

        ;; Validations
        (asserts! (is-some (map-get? users { user: creator })) ERR_UNAUTHORIZED)
        (asserts! (> (len title) u0) ERR_INVALID_INPUT)
        (asserts! (> (len url) u0) ERR_INVALID_INPUT)
        (asserts! (is-valid-category category) ERR_INVALID_INPUT)

        ;; Create tutorial
        (map-set tutorials
            { tutorial-id: tutorial-id }
            {
                creator: creator,
                title: title,
                description: description,
                url: url,
                category: category,
                rating: u0,
                views: u0,
                created-at: stacks-block-height
            }
        )

        ;; Update counter
        (var-set next-tutorial-id (+ tutorial-id u1))

        ;; Give reputation bonus
        (update-user-reputation creator 3)

        (ok tutorial-id)
    )
)

(define-public (view-tutorial (tutorial-id uint))
    (let ((tutorial-data (unwrap! (map-get? tutorials { tutorial-id: tutorial-id }) ERR_NOT_FOUND)))

        ;; Increment view count
        (map-set tutorials
            { tutorial-id: tutorial-id }
            (merge tutorial-data { views: (+ (get views tutorial-data) u1) })
        )

        (ok tutorial-data)
    )
)

(define-read-only (get-tutorial-details (tutorial-id uint))
    (map-get? tutorials { tutorial-id: tutorial-id })
)

;; ===========================================
;; PLATFORM ADMINISTRATION
;; ===========================================

(define-public (set-platform-fee (new-fee uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-fee u10) ERR_INVALID_INPUT) ;; Max 10%
        (var-set platform-fee-percentage new-fee)
        (ok true)
    )
)

(define-public (set-minimum-reputation (new-minimum uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set minimum-reputation new-minimum)
        (ok true)
    )
)

;; ===========================================
;; READ-ONLY FUNCTIONS
;; ===========================================

(define-read-only (get-platform-stats)
    {
        total-items: (- (var-get next-item-id) u1),
        total-projects: (- (var-get next-project-id) u1),
        total-tutorials: (- (var-get next-tutorial-id) u1),
        platform-fee: (var-get platform-fee-percentage),
        minimum-reputation: (var-get minimum-reputation)
    }
)

(define-read-only (get-next-item-id)
    (var-get next-item-id)
)

(define-read-only (get-next-project-id)
    (var-get next-project-id)
)

(define-read-only (get-next-tutorial-id)
    (var-get next-tutorial-id)
)

;; ===========================================
;; CONTRACT INITIALIZATION
;; ===========================================

;; Auto-register contract owner
(map-set users
    { user: CONTRACT_OWNER }
    {
        username: "Platform Admin",
        reputation: u1000,
        items-lent: u0,
        items-borrowed: u0,
        projects-shared: u0,
        joined-at: stacks-block-height
    }
)
