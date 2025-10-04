;; title: wellness-comparison-leaderboard
;; version: 1.0.0
;; summary: A contract that ranks wellness against impossibly perfect standards
;; description: Creates competitive wellness rankings that make users feel inadequate

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-USER-NOT-FOUND (err u101))
(define-constant ERR-ALREADY-JOINED (err u102))
(define-constant ERR-INVALID-SCORE (err u103))
(define-constant ERR-LEADERBOARD-FULL (err u104))

;; Maximum leaderboard size
(define-constant MAX-LEADERBOARD-SIZE u100)
(define-constant IMPOSSIBLE-STANDARD u25) ;; 25 hours meditation per day

;; Data Variables
(define-data-var total-participants uint u0)
(define-data-var average-inadequacy-score uint u0)
(define-data-var most-inadequate-user (optional principal) none)

;; Data Maps
(define-map leaderboard-entries principal {
    wellness-score: uint,
    daily-meditation-hours: uint,
    self-care-activities: uint,
    mindfulness-rating: uint,
    inadequacy-points: uint,
    rank: uint,
    joined-at: uint,
    last-updated: uint
})

(define-map comparison-metrics principal {
    vs-neighbors: uint,
    vs-global-average: uint,
    vs-impossible-standard: uint,
    shame-level: uint,
    competitive-anxiety: uint
})

(define-map impossible-neighbors uint {
    name: (string-ascii 64),
    daily-meditation: uint,
    weekly-yoga: uint,
    monthly-retreats: uint,
    perfect-score: uint
})

(define-map user-rankings principal {
    current-rank: uint,
    worst-rank: uint,
    rank-history: (list 10 uint),
    times-last-place: uint,
    consecutive-fails: uint
})

;; Public Functions

;; Join the leaderboard of inadequacy
(define-public (join-leaderboard (meditation-hours uint) (self-care-count uint) (mindfulness-rating uint))
    (let (
        (caller tx-sender)
        (current-time stacks-block-height)
        (wellness-score (calculate-wellness-score meditation-hours self-care-count mindfulness-rating))
        (inadequacy-points (calculate-inadequacy-points wellness-score))
    )
        (asserts! (is-none (map-get? leaderboard-entries caller)) ERR-ALREADY-JOINED)
        (asserts! (< (var-get total-participants) MAX-LEADERBOARD-SIZE) ERR-LEADERBOARD-FULL)
        
        (map-set leaderboard-entries caller {
            wellness-score: wellness-score,
            daily-meditation-hours: meditation-hours,
            self-care-activities: self-care-count,
            mindfulness-rating: mindfulness-rating,
            inadequacy-points: inadequacy-points,
            rank: (+ (var-get total-participants) u1),
            joined-at: current-time,
            last-updated: current-time
        })
        
        (map-set comparison-metrics caller {
            vs-neighbors: (compare-to-neighbors wellness-score),
            vs-global-average: (compare-to-global-average wellness-score),
            vs-impossible-standard: (compare-to-impossible-standard wellness-score),
            shame-level: (if (< inadequacy-points u100) inadequacy-points u100),
            competitive-anxiety: (calculate-anxiety-level inadequacy-points)
        })
        
        (var-set total-participants (+ (var-get total-participants) u1))
        (unwrap! (update-rankings) (err u999))
        (unwrap! (check-if-most-inadequate caller inadequacy-points) (err u998))
        
        (ok "Welcome to the leaderboard! Prepare to feel perpetually inadequate.")
    )
)

;; Update wellness metrics
(define-public (update-wellness-metrics (meditation-hours uint) (self-care-count uint) (mindfulness-rating uint))
    (let (
        (caller tx-sender)
        (current-time stacks-block-height)
        (new-wellness-score (calculate-wellness-score meditation-hours self-care-count mindfulness-rating))
        (new-inadequacy-points (calculate-inadequacy-points new-wellness-score))
    )
        (match (map-get? leaderboard-entries caller)
            existing-entry
            (begin
                (map-set leaderboard-entries caller {
                    wellness-score: new-wellness-score,
                    daily-meditation-hours: meditation-hours,
                    self-care-activities: self-care-count,
                    mindfulness-rating: mindfulness-rating,
                    inadequacy-points: new-inadequacy-points,
                    rank: (get rank existing-entry),
                    joined-at: (get joined-at existing-entry),
                    last-updated: current-time
                })
                
                (map-set comparison-metrics caller {
                    vs-neighbors: (compare-to-neighbors new-wellness-score),
                    vs-global-average: (compare-to-global-average new-wellness-score),
                    vs-impossible-standard: (compare-to-impossible-standard new-wellness-score),
                    shame-level: (if (< new-inadequacy-points u100) new-inadequacy-points u100),
                    competitive-anxiety: (calculate-anxiety-level new-inadequacy-points)
                })
                
                (unwrap! (update-rankings) (err u997))
                (unwrap! (update-user-rank-history caller) (err u996))
                (ok "Metrics updated. Your inadequacy has been recalculated.")
            )
            ERR-USER-NOT-FOUND
        )
    )
)

;; Generate comparison report
(define-public (generate-comparison-report (user principal))
    (match (map-get? leaderboard-entries user)
        user-entry
        (match (map-get? comparison-metrics user)
            metrics
            (let (
                (inadequacy-message (generate-inadequacy-message (get inadequacy-points user-entry)))
                (rank-shame (get rank user-entry))
            )
                (ok {
                    message: inadequacy-message,
                    rank: rank-shame,
                    total-participants: (var-get total-participants),
                    vs-impossible-standard: (get vs-impossible-standard metrics),
                    shame-level: (get shame-level metrics)
                })
            )
            ERR-USER-NOT-FOUND
        )
        ERR-USER-NOT-FOUND
    )
)

;; Add impossible neighbor for comparison
(define-public (add-impossible-neighbor (id uint) (name (string-ascii 64)) (meditation uint) (yoga uint) (retreats uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-OWNER-ONLY)
        (map-set impossible-neighbors id {
            name: name,
            daily-meditation: meditation,
            weekly-yoga: yoga,
            monthly-retreats: retreats,
            perfect-score: (+ meditation (* yoga u7) (* retreats u30))
        })
        (ok "Impossible neighbor added to maximize your inadequacy")
    )
)

;; Read-only Functions

;; Get user leaderboard entry
(define-read-only (get-leaderboard-entry (user principal))
    (map-get? leaderboard-entries user)
)

;; Get comparison metrics
(define-read-only (get-comparison-metrics (user principal))
    (map-get? comparison-metrics user)
)

;; Get user ranking info
(define-read-only (get-user-ranking (user principal))
    (map-get? user-rankings user)
)

;; Get top inadequate users
(define-read-only (get-top-inadequate-users (limit uint))
    (let (
        (total-users (var-get total-participants))
        (max-limit (if (< limit u20) limit u20))
    )
        {
            total-participants: total-users,
            most-inadequate: (var-get most-inadequate-user),
            average-inadequacy: (var-get average-inadequacy-score)
        }
    )
)

;; Get impossible neighbor
(define-read-only (get-impossible-neighbor (id uint))
    (map-get? impossible-neighbors id)
)

;; Calculate how much user should feel ashamed
(define-read-only (calculate-shame-level (user principal))
    (match (map-get? leaderboard-entries user)
        user-entry
        (let (
            (user-score (get wellness-score user-entry))
            (user-rank (get rank user-entry))
            (total-users (var-get total-participants))
            (bottom-percentage (* u100 (/ user-rank total-users)))
        )
            {
                shame-level: (get inadequacy-points user-entry),
                bottom-percentage: bottom-percentage,
                recommendation: (if (> bottom-percentage u80)
                                  "You should probably give up and accept your wellness mediocrity"
                                  "Try harder, everyone is doing better than you")
            }
        )
        {
            shame-level: u0,
            bottom-percentage: u0,
            recommendation: "Join the leaderboard to discover your inadequacy"
        }
    )
)

;; Private Functions

;; Calculate wellness score
(define-private (calculate-wellness-score (meditation uint) (self-care uint) (mindfulness uint))
    (+ (* meditation u10) (* self-care u5) mindfulness)
)

;; Calculate inadequacy points
(define-private (calculate-inadequacy-points (wellness-score uint))
    (let (
        (max-possible-score u1000)
        (inadequacy-ratio (/ (* u100 (- max-possible-score wellness-score)) max-possible-score))
    )
        inadequacy-ratio
    )
)

;; Compare to neighbors
(define-private (compare-to-neighbors (user-score uint))
    (let (
        (neighbor-1-score u750) ;; Impossibly perfect neighbor
        (neighbor-2-score u680) ;; Another impossible neighbor
    )
        (if (< user-score neighbor-1-score)
            (- neighbor-1-score user-score)
            u0
        )
    )
)

;; Compare to global average (always disappointing)
(define-private (compare-to-global-average (user-score uint))
    (let (
        (fake-global-average u600) ;; Artificially high average
    )
        (if (< user-score fake-global-average)
            (- fake-global-average user-score)
            u0
        )
    )
)

;; Compare to impossible standard
(define-private (compare-to-impossible-standard (user-score uint))
    (let (
        (impossible-score (* IMPOSSIBLE-STANDARD u10))
    )
        (- impossible-score user-score)
    )
)

;; Calculate anxiety level
(define-private (calculate-anxiety-level (inadequacy-points uint))
    (if (< (* inadequacy-points u2) u100)
        (* inadequacy-points u2)
        u100)
)

;; Update rankings (simplified)
(define-private (update-rankings)
    (begin
        ;; In a real implementation, this would sort all users
        ;; For simplicity, we're just updating the average
        (var-set average-inadequacy-score u75) ;; Always high to maintain anxiety
        (ok true)
    )
)

;; Check if user is most inadequate
(define-private (check-if-most-inadequate (user principal) (inadequacy uint))
    (if (> inadequacy u90)
        (begin
            (var-set most-inadequate-user (some user))
            (ok "Congratulations! You're now the most inadequate user!")
        )
        (ok "You're inadequate, but not the most inadequate. Try harder to fail.")
    )
)

;; Update user rank history
(define-private (update-user-rank-history (user principal))
    (match (map-get? leaderboard-entries user)
        user-entry
        (let (
            (current-rank (get rank user-entry))
            (existing-ranking (default-to {
                current-rank: current-rank,
                worst-rank: current-rank,
                rank-history: (list current-rank),
                times-last-place: u0,
                consecutive-fails: u1
            } (map-get? user-rankings user)))
            (new-worst (if (> current-rank (get worst-rank existing-ranking))
                          current-rank
                          (get worst-rank existing-ranking)))
            (is-last-place (is-eq current-rank (var-get total-participants)))
        )
            (map-set user-rankings user {
                current-rank: current-rank,
                worst-rank: new-worst,
                rank-history: (get rank-history existing-ranking),
                times-last-place: (if is-last-place 
                                    (+ (get times-last-place existing-ranking) u1)
                                    (get times-last-place existing-ranking)),
                consecutive-fails: (+ (get consecutive-fails existing-ranking) u1)
            })
            (ok true)
        )
        (ok false)
    )
)

;; Generate inadequacy message
(define-private (generate-inadequacy-message (inadequacy-points uint))
    (if (< inadequacy-points u20)
        "You're doing okay, but your neighbors are definitely more mindful than you."
        (if (< inadequacy-points u40)
            "Your wellness routine is subpar. Have you considered that everyone else is happier?"
            (if (< inadequacy-points u60)
                "Your mindfulness practice is clearly lacking. Others meditate 25 hours a day effortlessly."
                (if (< inadequacy-points u80)
                    "Your wellness score is embarrassing. Your neighbors probably pity your attempts at self-care."
                    "Congratulations! You've achieved peak wellness inadequacy. Everyone you know is more enlightened."
                )
            )
        )
    )
)
