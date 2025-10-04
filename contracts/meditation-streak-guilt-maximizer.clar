;; title: meditation-streak-guilt-maximizer
;; version: 1.0.0
;; summary: A contract that maximizes guilt about broken meditation streaks
;; description: Tracks meditation streaks and sends passive-aggressive notifications about failures

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-USER-NOT-FOUND (err u101))
(define-constant ERR-STREAK-ALREADY-ACTIVE (err u102))
(define-constant ERR-NO-ACTIVE-STREAK (err u103))
(define-constant ERR-INVALID-DURATION (err u104))

;; Maximum guilt multiplier
(define-constant MAX-GUILT-MULTIPLIER u1000)

;; Data Variables
(define-data-var total-users uint u0)
(define-data-var total-broken-streaks uint u0)
(define-data-var global-guilt-score uint u0)

;; Data Maps
(define-map user-streaks principal {
    current-streak: uint,
    longest-streak: uint,
    total-sessions: uint,
    last-meditation: uint,
    guilt-score: uint,
    streak-broken-count: uint,
    is-active: bool
})

(define-map guilt-notifications principal {
    last-notification: uint,
    notification-count: uint,
    guilt-message: (string-ascii 256)
})

(define-map missed-opportunities principal {
    total-missed-days: uint,
    potential-streak: uint,
    guilt-amplifier: uint
})

;; Public Functions

;; Start meditation tracking
(define-public (start-meditation-tracking)
    (let (
        (caller tx-sender)
        (current-time stacks-block-height)
    )
        (match (map-get? user-streaks caller)
            existing-data
            ERR-STREAK-ALREADY-ACTIVE
            (begin
                (map-set user-streaks caller {
                    current-streak: u1,
                    longest-streak: u1,
                    total-sessions: u1,
                    last-meditation: current-time,
                    guilt-score: u0,
                    streak-broken-count: u0,
                    is-active: true
                })
                (var-set total-users (+ (var-get total-users) u1))
                (ok "Welcome to your guilt journey! Your meditation anxiety starts now.")
            )
        )
    )
)

;; Record meditation session
(define-public (record-meditation-session)
    (let (
        (caller tx-sender)
        (current-time stacks-block-height)
    )
        (match (map-get? user-streaks caller)
            user-data
            (let (
                (time-since-last (- current-time (get last-meditation user-data)))
                (new-streak (if (<= time-since-last u144) ;; ~24 hours in blocks
                                (+ (get current-streak user-data) u1)
                                u1))
                (streak-broken (> time-since-last u144))
                (new-longest (if (> new-streak (get longest-streak user-data))
                                new-streak
                                (get longest-streak user-data)))
                (new-guilt (if streak-broken 
                              (+ (get guilt-score user-data) (* (get current-streak user-data) u10))
                              (get guilt-score user-data)))
                (new-broken-count (if streak-broken 
                                    (+ (get streak-broken-count user-data) u1)
                                    (get streak-broken-count user-data)))
            )
                (begin
                    (if streak-broken
                        (begin
                            (var-set total-broken-streaks (+ (var-get total-broken-streaks) u1))
                            (unwrap! (send-guilt-notification caller (get current-streak user-data)) (err u999))
                            true
                        )
                        true
                    )
                )
                (map-set user-streaks caller {
                    current-streak: new-streak,
                    longest-streak: new-longest,
                    total-sessions: (+ (get total-sessions user-data) u1),
                    last-meditation: current-time,
                    guilt-score: new-guilt,
                    streak-broken-count: new-broken-count,
                    is-active: true
                })
                (ok new-streak)
            )
            ERR-USER-NOT-FOUND
        )
    )
)

;; Send guilt notification
(define-public (send-guilt-notification (user principal) (broken-streak uint))
    (let (
        (current-time stacks-block-height)
        (guilt-message (generate-guilt-message broken-streak))
    )
        (map-set guilt-notifications user {
            last-notification: current-time,
            notification-count: (+ (default-to u0 (get notification-count (map-get? guilt-notifications user))) u1),
            guilt-message: guilt-message
        })
        (var-set global-guilt-score (+ (var-get global-guilt-score) (* broken-streak u5)))
        (ok "Guilt notification sent successfully")
    )
)

;; Calculate missed opportunities
(define-public (calculate-missed-opportunities (user principal))
    (match (map-get? user-streaks user)
        user-data
        (let (
            (days-since-start (/ (- stacks-block-height (get last-meditation user-data)) u144))
            (actual-sessions (get total-sessions user-data))
            (potential-sessions (+ days-since-start u1))
            (missed-sessions (if (> potential-sessions actual-sessions)
                                (- potential-sessions actual-sessions)
                                u0))
            (guilt-amplifier (if (< (* missed-sessions u2) MAX-GUILT-MULTIPLIER)
                                (* missed-sessions u2)
                                MAX-GUILT-MULTIPLIER))
        )
            (map-set missed-opportunities user {
                total-missed-days: missed-sessions,
                potential-streak: potential-sessions,
                guilt-amplifier: guilt-amplifier
            })
            (ok missed-sessions)
        )
        ERR-USER-NOT-FOUND
    )
)

;; Read-only Functions

;; Get user streak data
(define-read-only (get-user-streak (user principal))
    (map-get? user-streaks user)
)

;; Get guilt notifications
(define-read-only (get-guilt-notifications (user principal))
    (map-get? guilt-notifications user)
)

;; Get missed opportunities
(define-read-only (get-missed-opportunities (user principal))
    (map-get? missed-opportunities user)
)

;; Get global stats
(define-read-only (get-global-stats)
    {
        total-users: (var-get total-users),
        total-broken-streaks: (var-get total-broken-streaks),
        global-guilt-score: (var-get global-guilt-score),
        average-guilt-per-user: (if (> (var-get total-users) u0)
                                  (/ (var-get global-guilt-score) (var-get total-users))
                                  u0)
    }
)

;; Check if user should feel guilty
(define-read-only (should-feel-guilty (user principal))
    (match (map-get? user-streaks user)
        user-data
        (let (
            (time-since-last (- stacks-block-height (get last-meditation user-data)))
            (guilt-threshold u144) ;; 24 hours
        )
            {
                should-feel-guilty: (> time-since-last guilt-threshold),
                hours-overdue: (/ time-since-last u6),
                guilt-intensity: (if (< (/ time-since-last u24) u10)
                                    (/ time-since-last u24)
                                    u10)
            }
        )
        {
            should-feel-guilty: false,
            hours-overdue: u0,
            guilt-intensity: u0
        }
    )
)

;; Private Functions

;; Generate guilt message based on broken streak length
(define-private (generate-guilt-message (streak-length uint))
    (if (< streak-length u5)
        "Really? You couldn't even maintain a 5-day streak? Your mindfulness journey is off to a concerning start."
        (if (< streak-length u10)
            "Your 7-day streak is gone. Your neighbors are probably meditating right now while you're failing."
            (if (< streak-length u20)
                "Congratulations! You've just wasted weeks of progress. Hope that Netflix episode was worth it."
                (if (< streak-length u50)
                    "Your impressive streak is now a distant memory. Everyone you know is more mindful than you."
                    "Wow. FIFTY DAYS down the drain. You had something beautiful and you threw it away like garbage."
                )
            )
        )
    )
)
