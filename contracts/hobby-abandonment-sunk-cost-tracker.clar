;; Hobby Abandonment Sunk Cost Tracker
;; Catalogs expensive equipment purchases for activities you tried exactly twice

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u200))
(define-constant ERR_NOT_FOUND (err u201))
(define-constant ERR_INVALID_AMOUNT (err u202))
(define-constant ERR_HOBBY_EXISTS (err u203))
(define-constant ERR_ALREADY_ABANDONED (err u204))
(define-constant ERR_TOO_EARLY_TO_ABANDON (err u205))

;; Data Variables
(define-data-var total-hobbies uint u0)
(define-data-var total-abandoned uint u0)
(define-data-var global-sunk-cost uint u0)
(define-data-var abandonment-rate uint u0)

;; Data Maps
(define-map hobby-registry
    { hobby-id: uint }
    {
        name: (string-ascii 100),
        category: (string-ascii 50),
        owner: principal,
        start-date: uint,
        abandonment-date: (optional uint),
        total-investment: uint,
        usage-sessions: uint,
        last-activity: uint,
        excitement-level: uint,
        abandonment-stage: (string-ascii 20),
        regret-intensity: uint
    }
)

(define-map equipment-purchases
    { purchase-id: uint }
    {
        hobby-id: uint,
        item-name: (string-ascii 100),
        cost: uint,
        purchase-date: uint,
        usage-count: uint,
        current-value: uint,
        justification: (string-ascii 200),
        seller-remorse: bool
    }
)

(define-map user-abandonment-stats
    { user: principal }
    {
        total-hobbies: uint,
        abandoned-hobbies: uint,
        total-sunk-cost: uint,
        average-abandonment-time: uint,
        serial-abandoner-score: uint,
        current-active-hobbies: uint,
        denial-level: uint
    }
)

(define-map abandonment-patterns
    { pattern-id: uint }
    {
        description: (string-ascii 150),
        frequency: uint,
        average-cost: uint,
        abandonment-speed: uint
    }
)

(define-map regret-testimonials
    { testimonial-id: uint }
    {
        hobby-category: (string-ascii 50),
        testimonial: (string-ascii 250),
        regret-score: uint,
        upvotes: uint
    }
)

;; Initialize abandonment patterns
(define-private (initialize-patterns)
    (begin
        (map-set abandonment-patterns
            { pattern-id: u1 }
            {
                description: "Bought expensive camera, took 12 photos, now it's a shelf decoration",
                frequency: u85,
                average-cost: u2500,
                abandonment-speed: u30
            }
        )
        (map-set abandonment-patterns
            { pattern-id: u2 }
            {
                description: "Purchased full woodworking setup, made one wonky birdhouse",
                frequency: u72,
                average-cost: u3200,
                abandonment-speed: u45
            }
        )
        (map-set abandonment-patterns
            { pattern-id: u3 }
            {
                description: "Invested in home gym, used it as expensive clothing rack",
                frequency: u90,
                average-cost: u1800,
                abandonment-speed: u21
            }
        )
        (ok true)
    )
)

;; Initialize regret testimonials
(define-private (initialize-testimonials)
    (begin
        (map-set regret-testimonials
            { testimonial-id: u1 }
            {
                hobby-category: "photography",
                testimonial: "I convinced myself I needed a $4000 camera to take better Instagram photos. Turns out my phone was fine.",
                regret-score: u95,
                upvotes: u127
            }
        )
        (map-set regret-testimonials
            { testimonial-id: u2 }
            {
                hobby-category: "fitness",
                testimonial: "Bought a Peloton to get fit. It's now the most expensive coat hanger I own.",
                regret-score: u88,
                upvotes: u203
            }
        )
        (ok true)
    )
)

;; Public Functions

;; Start tracking a new hobby
(define-public (start-hobby (name (string-ascii 100)) (category (string-ascii 50)) (initial-excitement uint))
    (let
        (
            (hobby-id (+ (var-get total-hobbies) u1))
            (hobby-data {
                name: name,
                category: category,
                owner: tx-sender,
                start-date: stacks-block-height,
                abandonment-date: none,
                total-investment: u0,
                usage-sessions: u0,
                last-activity: stacks-block-height,
                excitement-level: initial-excitement,
                abandonment-stage: "honeymoon",
                regret-intensity: u0
            })
        )
        (asserts! (<= initial-excitement u100) ERR_INVALID_AMOUNT)
        (map-set hobby-registry { hobby-id: hobby-id } hobby-data)
        (var-set total-hobbies hobby-id)
        (unwrap-panic (update-user-stats tx-sender u1 u0 u0))
        (ok hobby-id)
    )
)

;; Record equipment purchase for a hobby
(define-public (record-purchase 
    (hobby-id uint) 
    (item-name (string-ascii 100)) 
    (cost uint) 
    (justification (string-ascii 200)))
    (let
        (
            (hobby (unwrap! (map-get? hobby-registry { hobby-id: hobby-id }) ERR_NOT_FOUND))
            (purchase-id (generate-purchase-id hobby-id))
            (purchase-data {
                hobby-id: hobby-id,
                item-name: item-name,
                cost: cost,
                purchase-date: stacks-block-height,
                usage-count: u0,
                current-value: (calculate-depreciation cost u0),
                justification: justification,
                seller-remorse: false
            })
            (updated-hobby (merge hobby { 
                total-investment: (+ (get total-investment hobby) cost) 
            }))
        )
        (asserts! (is-eq (get owner hobby) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (> cost u0) ERR_INVALID_AMOUNT)
        (map-set equipment-purchases { purchase-id: purchase-id } purchase-data)
        (map-set hobby-registry { hobby-id: hobby-id } updated-hobby)
        (ok purchase-id)
    )
)

;; Update hobby activity (or lack thereof)
(define-public (log-activity (hobby-id uint) (session-duration uint))
    (let
        (
            (hobby (unwrap! (map-get? hobby-registry { hobby-id: hobby-id }) ERR_NOT_FOUND))
            (new-sessions (+ (get usage-sessions hobby) u1))
            (excitement-decay (calculate-excitement-decay (get excitement-level hobby) session-duration))
            (abandonment-stage (determine-abandonment-stage new-sessions excitement-decay))
            (updated-hobby (merge hobby {
                usage-sessions: new-sessions,
                last-activity: stacks-block-height,
                excitement-level: excitement-decay,
                abandonment-stage: abandonment-stage
            }))
        )
        (asserts! (is-eq (get owner hobby) tx-sender) ERR_UNAUTHORIZED)
        (map-set hobby-registry { hobby-id: hobby-id } updated-hobby)
        (ok true)
    )
)

;; Officially abandon a hobby (the inevitable outcome)
(define-public (abandon-hobby (hobby-id uint) (abandonment-reason (string-ascii 100)))
    (let
        (
            (hobby (unwrap! (map-get? hobby-registry { hobby-id: hobby-id }) ERR_NOT_FOUND))
            (time-since-start (- stacks-block-height (get start-date hobby)))
            (regret-level (calculate-regret-intensity hobby))
            (abandoned-hobby (merge hobby {
                abandonment-date: (some stacks-block-height),
                regret-intensity: regret-level
            }))
        )
        (asserts! (is-eq (get owner hobby) tx-sender) ERR_UNAUTHORIZED)
        (asserts! (is-none (get abandonment-date hobby)) ERR_ALREADY_ABANDONED)
        (asserts! (> time-since-start u10) ERR_TOO_EARLY_TO_ABANDON) ;; Must wait at least 10 blocks
        (map-set hobby-registry { hobby-id: hobby-id } abandoned-hobby)
        (var-set total-abandoned (+ (var-get total-abandoned) u1))
        (var-set global-sunk-cost (+ (var-get global-sunk-cost) (get total-investment hobby)))
        (unwrap-panic (update-user-stats tx-sender u0 u1 (get total-investment hobby)))
        (ok regret-level)
    )
)

;; Calculate sunk cost for a hobby
(define-read-only (get-sunk-cost-analysis (hobby-id uint))
    (let
        (
            (hobby (unwrap! (map-get? hobby-registry { hobby-id: hobby-id }) ERR_NOT_FOUND))
            (cost-per-session (calculate-cost-per-session hobby))
            (abandonment-probability (predict-abandonment-probability hobby))
            (recommended-action (get-abandonment-recommendation hobby))
        )
        (ok {
            total-investment: (get total-investment hobby),
            usage-sessions: (get usage-sessions hobby),
            cost-per-session: cost-per-session,
            abandonment-probability: abandonment-probability,
            current-stage: (get abandonment-stage hobby),
            regret-intensity: (get regret-intensity hobby),
            recommendation: recommended-action
        })
    )
)

;; Get user's abandonment history and statistics
(define-read-only (get-user-abandonment-profile (user principal))
    (let
        (
            (user-stats (default-to 
                { total-hobbies: u0, abandoned-hobbies: u0, total-sunk-cost: u0, average-abandonment-time: u0, serial-abandoner-score: u0, current-active-hobbies: u0, denial-level: u0 }
                (map-get? user-abandonment-stats { user: user })
            ))
            (user-abandonment-rate (calculate-user-abandonment-rate user-stats))
            (serial-score (get serial-abandoner-score user-stats))
        )
        (ok {
            stats: user-stats,
            abandonment-rate: user-abandonment-rate,
            profile-type: (classify-abandoner-type serial-score),
            financial-damage: (get total-sunk-cost user-stats),
            intervention-needed: (> serial-score u75)
        })
    )
)

;; Get global abandonment statistics (for peer comparison/validation)
(define-read-only (get-global-stats)
    (let
        (
            (total-tracked (var-get total-hobbies))
            (total-abandoned-count (var-get total-abandoned))
            (global-abandonment-rate (if (> total-tracked u0) (* (/ total-abandoned-count total-tracked) u100) u0))
        )
        (ok {
            total-hobbies-tracked: total-tracked,
            total-abandoned: total-abandoned-count,
            global-abandonment-rate: global-abandonment-rate,
            total-sunk-cost: (var-get global-sunk-cost),
            average-investment: (if (> total-tracked u0) (/ (var-get global-sunk-cost) total-tracked) u0)
        })
    )
)

;; Private Helper Functions

(define-private (generate-purchase-id (hobby-id uint))
    (+ (* hobby-id u1000) stacks-block-height)
)

(define-private (calculate-depreciation (original-cost uint) (usage-count uint))
    (let
        (
            (usage-factor (if (> usage-count u0) (/ u100 usage-count) u0))
            (time-factor u80) ;; 20% immediate depreciation
            (depreciation (/ (* original-cost (+ usage-factor time-factor)) u100))
        )
        (if (> original-cost depreciation) (- original-cost depreciation) u1)
    )
)

(define-private (calculate-excitement-decay (current-excitement uint) (session-duration uint))
    (let
        (
            (decay-factor (if (> session-duration u60) u2 u5)) ;; Less decay for longer sessions
            (new-excitement (if (> current-excitement decay-factor) (- current-excitement decay-factor) u1))
        )
        new-excitement
    )
)

(define-private (determine-abandonment-stage (sessions uint) (excitement uint))
    (if (< sessions u3)
        "honeymoon"
        (if (< excitement u30)
            "disillusionment"
            (if (< sessions u10)
                "reality-check"
                (if (< excitement u60)
                    "abandonment-imminent"
                    "still-delusional"
                )
            )
        )
    )
)

(define-private (calculate-regret-intensity (hobby { name: (string-ascii 100), category: (string-ascii 50), owner: principal, start-date: uint, abandonment-date: (optional uint), total-investment: uint, usage-sessions: uint, last-activity: uint, excitement-level: uint, abandonment-stage: (string-ascii 20), regret-intensity: uint }))
    (let
        (
            (investment-factor (/ (get total-investment hobby) u100))
            (usage-penalty (if (< (get usage-sessions hobby) u5) u30 u0))
            (time-factor (/ (- stacks-block-height (get start-date hobby)) u10))
        )
        (+ investment-factor usage-penalty time-factor)
    )
)

(define-private (calculate-cost-per-session (hobby { name: (string-ascii 100), category: (string-ascii 50), owner: principal, start-date: uint, abandonment-date: (optional uint), total-investment: uint, usage-sessions: uint, last-activity: uint, excitement-level: uint, abandonment-stage: (string-ascii 20), regret-intensity: uint }))
    (let
        (
            (sessions (get usage-sessions hobby))
            (investment (get total-investment hobby))
        )
        (if (> sessions u0) (/ investment sessions) investment)
    )
)

(define-private (predict-abandonment-probability (hobby { name: (string-ascii 100), category: (string-ascii 50), owner: principal, start-date: uint, abandonment-date: (optional uint), total-investment: uint, usage-sessions: uint, last-activity: uint, excitement-level: uint, abandonment-stage: (string-ascii 20), regret-intensity: uint }))
    (let
        (
            (inactivity-factor (- stacks-block-height (get last-activity hobby)))
            (excitement-factor (- u100 (get excitement-level hobby)))
            (stage-multiplier (get-stage-abandonment-multiplier (get abandonment-stage hobby)))
        )
        (let ((calculated-prob (/ (* (+ inactivity-factor excitement-factor) stage-multiplier) u100)))
            (if (> calculated-prob u100) u100 calculated-prob))
    )
)

(define-private (get-stage-abandonment-multiplier (stage (string-ascii 20)))
    (if (is-eq stage "honeymoon")
        u10
        (if (is-eq stage "reality-check")
            u50
            (if (is-eq stage "disillusionment")
                u85
                (if (is-eq stage "abandonment-imminent")
                    u95
                    u30
                )
            )
        )
    )
)

(define-private (get-abandonment-recommendation (hobby { name: (string-ascii 100), category: (string-ascii 50), owner: principal, start-date: uint, abandonment-date: (optional uint), total-investment: uint, usage-sessions: uint, last-activity: uint, excitement-level: uint, abandonment-stage: (string-ascii 20), regret-intensity: uint }))
    (let
        (
            (probability (predict-abandonment-probability hobby))
        )
        (if (< probability u30)
            "Keep going, you might actually use this stuff"
            (if (< probability u70)
                "Warning: Abandonment sensors detecting high risk"
                "Cut your losses now before you buy more equipment"
            )
        )
    )
)

(define-private (update-user-stats (user principal) (new-hobbies uint) (abandoned-count uint) (sunk-cost uint))
    (let
        (
            (current-stats (default-to 
                { total-hobbies: u0, abandoned-hobbies: u0, total-sunk-cost: u0, average-abandonment-time: u0, serial-abandoner-score: u0, current-active-hobbies: u0, denial-level: u0 }
                (map-get? user-abandonment-stats { user: user })
            ))
            (new-total-hobbies (+ (get total-hobbies current-stats) new-hobbies))
            (new-abandoned-total (+ (get abandoned-hobbies current-stats) abandoned-count))
            (new-sunk-total (+ (get total-sunk-cost current-stats) sunk-cost))
            (serial-score (calculate-serial-abandoner-score new-total-hobbies new-abandoned-total))
        )
        (map-set user-abandonment-stats
            { user: user }
            (merge current-stats {
                total-hobbies: new-total-hobbies,
                abandoned-hobbies: new-abandoned-total,
                total-sunk-cost: new-sunk-total,
                serial-abandoner-score: serial-score
            })
        )
        (ok true)
    )
)

(define-private (calculate-serial-abandoner-score (total-hobby-count uint) (abandoned-hobby-count uint))
    (if (> total-hobby-count u0)
        (* (/ abandoned-hobby-count total-hobby-count) u100)
        u0
    )
)

(define-private (calculate-user-abandonment-rate (stats { total-hobbies: uint, abandoned-hobbies: uint, total-sunk-cost: uint, average-abandonment-time: uint, serial-abandoner-score: uint, current-active-hobbies: uint, denial-level: uint }))
    (let
        (
            (total (get total-hobbies stats))
            (abandoned (get abandoned-hobbies stats))
        )
        (if (> total u0) (* (/ abandoned total) u100) u0)
    )
)

(define-private (classify-abandoner-type (serial-score uint))
    (if (< serial-score u25)
        "Optimistic Beginner"
        (if (< serial-score u50)
            "Recreational Abandoner"
            (if (< serial-score u75)
                "Serial Equipment Collector"
                "Professional Hobby Destroyer"
            )
        )
    )
)

;; Initialize the contract
(initialize-patterns)
(initialize-testimonials)

;; title: hobby-abandonment-sunk-cost-tracker
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

