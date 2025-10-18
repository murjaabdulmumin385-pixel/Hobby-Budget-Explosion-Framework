;; Beginner Gear Professional Requirement Inflator
;; Convinces you that casual photography requires a $5000 camera and 17 specialized lenses

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_NOT_FOUND (err u101))
(define-constant ERR_INVALID_AMOUNT (err u102))
(define-constant ERR_EQUIPMENT_EXISTS (err u103))
(define-constant ERR_INSUFFICIENT_JUSTIFICATION (err u104))

;; Data Variables
(define-data-var total-equipment-count uint u0)
(define-data-var total-spending uint u0)
(define-data-var inflation-multiplier uint u200) ;; 200% inflation by default

;; Data Maps
(define-map equipment-registry 
    { equipment-id: uint }
    { 
        name: (string-ascii 100),
        category: (string-ascii 50),
        base-price: uint,
        inflated-price: uint,
        justification-level: uint,
        necessity-score: uint,
        owner: principal,
        purchase-date: uint,
        usage-frequency: uint,
        regret-factor: uint
    }
)

(define-map user-profiles
    { user: principal }
    {
        hobby-level: (string-ascii 20),
        total-spent: uint,
        equipment-count: uint,
        justification-credits: uint,
        professional-aspirations: bool,
        financial-discipline: uint
    }
)

(define-map equipment-categories
    { category: (string-ascii 50) }
    {
        base-inflation: uint,
        professional-multiplier: uint,
        beginner-trap-factor: uint
    }
)

(define-map justification-database
    { justification-id: uint }
    {
        reason: (string-ascii 200),
        credibility-score: uint,
        effectiveness-rating: uint,
        category: (string-ascii 50)
    }
)

;; Initialize default categories
(define-private (initialize-categories)
    (begin
        (map-set equipment-categories 
            { category: "camera" }
            { base-inflation: u300, professional-multiplier: u500, beginner-trap-factor: u150 }
        )
        (map-set equipment-categories 
            { category: "lens" }
            { base-inflation: u250, professional-multiplier: u400, beginner-trap-factor: u200 }
        )
        (map-set equipment-categories 
            { category: "tripod" }
            { base-inflation: u180, professional-multiplier: u300, beginner-trap-factor: u120 }
        )
        (map-set equipment-categories 
            { category: "lighting" }
            { base-inflation: u220, professional-multiplier: u350, beginner-trap-factor: u160 }
        )
        (ok true)
    )
)

;; Initialize justifications
(define-private (initialize-justifications)
    (begin
        (map-set justification-database
            { justification-id: u1 }
            { 
                reason: "I need professional-grade equipment to take my hobby seriously",
                credibility-score: u85,
                effectiveness-rating: u95,
                category: "general"
            }
        )
        (map-set justification-database
            { justification-id: u2 }
            { 
                reason: "This investment will pay for itself once I start selling photos",
                credibility-score: u70,
                effectiveness-rating: u90,
                category: "financial"
            }
        )
        (map-set justification-database
            { justification-id: u3 }
            { 
                reason: "Better gear will automatically make me a better photographer",
                credibility-score: u45,
                effectiveness-rating: u88,
                category: "skill"
            }
        )
        (ok true)
    )
)

;; Public Functions

;; Register new user profile
(define-public (register-user (hobby-level (string-ascii 20)))
    (let
        (
            (user-data {
                hobby-level: hobby-level,
                total-spent: u0,
                equipment-count: u0,
                justification-credits: u100,
                professional-aspirations: false,
                financial-discipline: u50
            })
        )
        (ok (map-set user-profiles { user: tx-sender } user-data))
    )
)

;; Add equipment to registry with automatic price inflation
(define-public (add-equipment 
    (name (string-ascii 100))
    (category (string-ascii 50))
    (base-price uint)
    (necessity-level uint))
    (let
        (
            (equipment-id (+ (var-get total-equipment-count) u1))
            (category-data (default-to 
                { base-inflation: u200, professional-multiplier: u300, beginner-trap-factor: u100 }
                (map-get? equipment-categories { category: category })
            ))
            (inflated-price (calculate-inflated-price base-price category-data necessity-level))
            (equipment-data {
                name: name,
                category: category,
                base-price: base-price,
                inflated-price: inflated-price,
                justification-level: necessity-level,
                necessity-score: (calculate-necessity-score category necessity-level),
                owner: tx-sender,
                purchase-date: stacks-block-height,
                usage-frequency: u0,
                regret-factor: u0
            })
        )
        (asserts! (> base-price u0) ERR_INVALID_AMOUNT)
        (asserts! (<= necessity-level u100) ERR_INVALID_AMOUNT)
        (unwrap-panic (update-user-spending inflated-price))
        (map-set equipment-registry { equipment-id: equipment-id } equipment-data)
        (var-set total-equipment-count equipment-id)
        (var-set total-spending (+ (var-get total-spending) inflated-price))
        (ok equipment-id)
    )
)

;; Generate justification for expensive purchase
(define-public (generate-justification (equipment-id uint) (justification-type (string-ascii 50)))
    (let
        (
            (equipment (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_NOT_FOUND))
            (user (unwrap! (map-get? user-profiles { user: tx-sender }) ERR_UNAUTHORIZED))
            (justification-power (calculate-justification-power equipment user justification-type))
        )
        (asserts! (is-eq (get owner equipment) tx-sender) ERR_UNAUTHORIZED)
        (ok {
            justification-strength: justification-power,
            recommended-phrase: (get-justification-phrase justification-type),
            confidence-boost: (+ u50 (/ justification-power u2))
        })
    )
)

;; Update equipment usage (decreases over time, increases regret)
(define-public (update-usage (equipment-id uint) (usage-count uint))
    (let
        (
            (equipment (unwrap! (map-get? equipment-registry { equipment-id: equipment-id }) ERR_NOT_FOUND))
            (new-regret (calculate-regret-factor (get usage-frequency equipment) usage-count (get inflated-price equipment)))
        )
        (asserts! (is-eq (get owner equipment) tx-sender) ERR_UNAUTHORIZED)
        (map-set equipment-registry 
            { equipment-id: equipment-id }
            (merge equipment {
                usage-frequency: usage-count,
                regret-factor: new-regret
            })
        )
        (ok true)
    )
)

;; Get user's financial destruction analytics
(define-read-only (get-destruction-analytics (user principal))
    (let
        (
            (user-data (unwrap! (map-get? user-profiles { user: user }) ERR_NOT_FOUND))
            (destruction-level (calculate-destruction-level user-data))
        )
        (ok {
            total-spent: (get total-spent user-data),
            equipment-count: (get equipment-count user-data),
            destruction-level: destruction-level,
            financial-discipline: (get financial-discipline user-data),
            recommendation: (get-spending-recommendation destruction-level)
        })
    )
)

;; Private Helper Functions

(define-private (calculate-inflated-price (base-price uint) (category-data { base-inflation: uint, professional-multiplier: uint, beginner-trap-factor: uint }) (necessity uint))
    (let
        (
            (base-inflation (* base-price (get base-inflation category-data)))
            (necessity-multiplier (+ u100 (* necessity u3)))
            (final-inflation (/ (* base-inflation necessity-multiplier) u10000))
        )
        (+ base-price final-inflation)
    )
)

(define-private (calculate-necessity-score (category (string-ascii 50)) (user-necessity uint))
    (let
        (
            (category-data (default-to 
                { base-inflation: u200, professional-multiplier: u300, beginner-trap-factor: u100 }
                (map-get? equipment-categories { category: category })
            ))
            (trap-factor (get beginner-trap-factor category-data))
        )
        (+ user-necessity (/ (* trap-factor u50) u100))
    )
)

(define-private (update-user-spending (amount uint))
    (let
        (
            (current-user (default-to 
                { hobby-level: "beginner", total-spent: u0, equipment-count: u0, justification-credits: u100, professional-aspirations: false, financial-discipline: u50 }
                (map-get? user-profiles { user: tx-sender })
            ))
            (new-total (+ (get total-spent current-user) amount))
            (new-count (+ (get equipment-count current-user) u1))
            (new-discipline (if (> (get financial-discipline current-user) u5) (- (get financial-discipline current-user) u5) u0))
        )
        (map-set user-profiles 
            { user: tx-sender }
            (merge current-user {
                total-spent: new-total,
                equipment-count: new-count,
                financial-discipline: new-discipline
            })
        )
        (ok true)
    )
)

(define-private (calculate-justification-power (equipment { name: (string-ascii 100), category: (string-ascii 50), base-price: uint, inflated-price: uint, justification-level: uint, necessity-score: uint, owner: principal, purchase-date: uint, usage-frequency: uint, regret-factor: uint }) (user { hobby-level: (string-ascii 20), total-spent: uint, equipment-count: uint, justification-credits: uint, professional-aspirations: bool, financial-discipline: uint }) (justification-type (string-ascii 50)))
    (let
        (
            (base-power (get justification-level equipment))
            (price-factor (/ (get inflated-price equipment) u100))
            (desperation-multiplier (- u100 (get financial-discipline user)))
        )
        (+ base-power price-factor desperation-multiplier)
    )
)

(define-private (calculate-regret-factor (previous-usage uint) (current-usage uint) (price uint))
    (let
        (
            (usage-decline (if (> previous-usage current-usage) (- previous-usage current-usage) u0))
            (price-regret (/ price u1000))
        )
        (+ usage-decline price-regret)
    )
)

(define-private (calculate-destruction-level (user { hobby-level: (string-ascii 20), total-spent: uint, equipment-count: uint, justification-credits: uint, professional-aspirations: bool, financial-discipline: uint }))
    (let
        (
            (spending-factor (/ (get total-spent user) u1000))
            (equipment-factor (* (get equipment-count user) u10))
            (discipline-penalty (- u100 (get financial-discipline user)))
        )
        (+ spending-factor equipment-factor discipline-penalty)
    )
)

(define-private (get-justification-phrase (justification-type (string-ascii 50)))
    (if (is-eq justification-type "professional")
        "This equipment is essential for professional-quality results"
        (if (is-eq justification-type "investment")
            "This purchase will pay for itself in the long run"
            "I deserve quality tools for my passion"
        )
    )
)

(define-private (get-spending-recommendation (destruction-level uint))
    (if (< destruction-level u50)
        "You're still in control, but watch out for the next upgrade"
        (if (< destruction-level u100)
            "Danger zone: Your hobby is becoming expensive"
            "Financial devastation achieved: Welcome to the club"
        )
    )
)

;; Initialize the contract
(initialize-categories)
(initialize-justifications)

;; title: beginner-gear-professional-requirement-inflator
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

