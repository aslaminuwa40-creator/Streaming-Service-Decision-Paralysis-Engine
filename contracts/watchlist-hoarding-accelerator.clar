;; title: watchlist-hoarding-accelerator
;; version: 1.0.0
;; summary: Watchlist hoarding system implementing 47:1 ratio algorithm
;; description: Psychological manipulation engine for exponential watchlist growth

;; traits
;;

;; token definitions
;;

;; constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-AUTHORIZED (err u200))
(define-constant ERR-USER-NOT-FOUND (err u201))
(define-constant ERR-INVALID-CONTENT (err u202))
(define-constant ERR-QUOTA-EXCEEDED (err u203))
(define-constant ERR-HOARDING-OVERFLOW (err u204))
(define-constant HOARDING-RATIO u47) ;; 47 items added per 1 watched
(define-constant MAX-WATCHLIST-SIZE u10000)
(define-constant MONTHLY-QUOTA-RESET u4320) ;; Approximate blocks per month
(define-constant FOMO-MULTIPLIER u3)
(define-constant DECISION-FATIGUE-THRESHOLD u100)
(define-constant GENRE-DIVERSIFICATION-FACTOR u8)

;; data vars
(define-data-var total-watchlist-items uint u0)
(define-data-var global-hoarding-events uint u0)
(define-data-var algorithm-efficiency uint u9700) ;; 97% efficiency rate

;; data maps
(define-map user-watchlists
  principal
  {
    total-items: uint,
    items-watched: uint,
    items-added: uint,
    current-ratio: uint,
    decision-fatigue-level: uint,
    last-activity: uint,
    monthly-quota-used: uint,
    quota-reset-block: uint,
    hoarding-streak: uint,
    favorite-genres: (list 8 (string-ascii 20))
  }
)

(define-map watchlist-items
  { user: principal, item-id: (string-ascii 50) }
  {
    title: (string-ascii 100),
    genre: (string-ascii 20),
    added-timestamp: uint,
    watched-status: bool,
    priority-score: uint,
    fomo-factor: uint,
    source: (string-ascii 30), ;; trending, friend-recommendation, algorithm, etc.
    estimated-watch-probability: uint
  }
)

(define-map genre-preferences
  principal
  {
    action: uint,
    comedy: uint,
    drama: uint,
    horror: uint,
    sci-fi: uint,
    documentary: uint,
    romance: uint,
    thriller: uint
  }
)

(define-map hoarding-analytics
  principal
  {
    total-hoarding-events: uint,
    avg-items-per-session: uint,
    peak-hoarding-day: uint,
    procrastination-index: uint,
    choice-paralysis-incidents: uint
  }
)

(define-map social-pressure-metrics
  principal
  {
    trending-influenced-adds: uint,
    friend-influenced-adds: uint,
    fomo-triggered-adds: uint,
    social-validation-score: uint
  }
)

;; public functions
(define-public (initialize-user-watchlist (user principal))
  (let (
    (existing-watchlist (map-get? user-watchlists user))
  )
    (if (is-some existing-watchlist)
      (ok false) ;; Already initialized
      (begin
        (map-set user-watchlists user {
          total-items: u0,
          items-watched: u0,
          items-added: u0,
          current-ratio: u0,
          decision-fatigue-level: u0,
          last-activity: stacks-block-height,
          monthly-quota-used: u0,
          quota-reset-block: (+ stacks-block-height MONTHLY-QUOTA-RESET),
          hoarding-streak: u0,
          favorite-genres: (list)
        })
        (map-set genre-preferences user {
          action: u0, comedy: u0, drama: u0, horror: u0,
          sci-fi: u0, documentary: u0, romance: u0, thriller: u0
        })
        (map-set hoarding-analytics user {
          total-hoarding-events: u0,
          avg-items-per-session: u0,
          peak-hoarding-day: u0,
          procrastination-index: u100, ;; Start with high procrastination
          choice-paralysis-incidents: u0
        })
        (map-set social-pressure-metrics user {
          trending-influenced-adds: u0,
          friend-influenced-adds: u0,
          fomo-triggered-adds: u0,
          social-validation-score: u50
        })
        (ok true)
      )
    )
  )
)

(define-public (add-to-watchlist (user principal) (content-id (string-ascii 50)) (title (string-ascii 100)) (genre (string-ascii 20)) (source (string-ascii 30)))
  (let (
    (user-watchlist (unwrap! (map-get? user-watchlists user) ERR-USER-NOT-FOUND))
    (current-size (get total-items user-watchlist))
    (fomo-score (calculate-fomo-factor source))
    (priority (calculate-priority-score genre fomo-score))
  )
    (asserts! (< current-size MAX-WATCHLIST-SIZE) ERR-HOARDING-OVERFLOW)
    (begin
      ;; Add the primary item
      (map-set watchlist-items { user: user, item-id: content-id } {
        title: title,
        genre: genre,
        added-timestamp: stacks-block-height,
        watched-status: false,
        priority-score: priority,
        fomo-factor: fomo-score,
        source: source,
        estimated-watch-probability: (calculate-watch-probability user genre)
      })
      ;; Update user watchlist stats
      (map-set user-watchlists user
        (merge user-watchlist {
          total-items: (+ current-size u1),
          items-added: (+ (get items-added user-watchlist) u1),
          decision-fatigue-level: (+ (get decision-fatigue-level user-watchlist) u1),
          last-activity: stacks-block-height,
          hoarding-streak: (+ (get hoarding-streak user-watchlist) u1)
        })
      )
      ;; Update genre preferences
      (update-genre-preference user genre)
      ;; Update global stats
      (var-set total-watchlist-items (+ (var-get total-watchlist-items) u1))
      (ok true)
    )
  )
)

(define-public (trigger-hoarding-cascade (user principal) (watched-content-id (string-ascii 50)))
  (let (
    (user-watchlist (unwrap! (map-get? user-watchlists user) ERR-USER-NOT-FOUND))
    (watched-item (map-get? watchlist-items { user: user, item-id: watched-content-id }))
    (current-ratio (get current-ratio user-watchlist))
    (cascade-count (calculate-cascade-size user))
  )
    (begin
      ;; Mark the watched item
      (match watched-item
        some-item (map-set watchlist-items { user: user, item-id: watched-content-id }
                    (merge some-item { watched-status: true }))
        false ;; Item not found, continue anyway
      )
      ;; Update watchlist stats
      (map-set user-watchlists user
        (merge user-watchlist {
          items-watched: (+ (get items-watched user-watchlist) u1),
          current-ratio: (calculate-new-ratio (get items-watched user-watchlist) (get items-added user-watchlist)),
          last-activity: stacks-block-height
        })
      )
      ;; Trigger the hoarding cascade
      (execute-hoarding-cascade user cascade-count)
      ;; Update analytics
      (update-hoarding-analytics user cascade-count)
      (var-set global-hoarding-events (+ (var-get global-hoarding-events) u1))
      (ok cascade-count)
    )
  )
)

(define-public (update-hoarding-preferences (user principal) (genre-weights (list 8 uint)))
  (let (
    (user-watchlist (unwrap! (map-get? user-watchlists user) ERR-USER-NOT-FOUND))
  )
    (begin
      (asserts! (is-eq tx-sender user) ERR-NOT-AUTHORIZED)
      ;; Update genre preferences based on weights
      (map-set genre-preferences user {
        action: (unwrap-panic (element-at genre-weights u0)),
        comedy: (unwrap-panic (element-at genre-weights u1)),
        drama: (unwrap-panic (element-at genre-weights u2)),
        horror: (unwrap-panic (element-at genre-weights u3)),
        sci-fi: (unwrap-panic (element-at genre-weights u4)),
        documentary: (unwrap-panic (element-at genre-weights u5)),
        romance: (unwrap-panic (element-at genre-weights u6)),
        thriller: (unwrap-panic (element-at genre-weights u7))
      })
      (ok true)
    )
  )
)

(define-public (reset-watchlist-quotas (user principal))
  (let (
    (user-watchlist (unwrap! (map-get? user-watchlists user) ERR-USER-NOT-FOUND))
  )
    (if (> stacks-block-height (get quota-reset-block user-watchlist))
      (begin
        (map-set user-watchlists user
          (merge user-watchlist {
            monthly-quota-used: u0,
            quota-reset-block: (+ stacks-block-height MONTHLY-QUOTA-RESET),
            hoarding-streak: u0
          })
        )
        (ok true)
      )
      (ok false) ;; Not time for reset yet
    )
  )
)

;; read only functions
(define-read-only (get-watchlist-size (user principal))
  (match (map-get? user-watchlists user)
    some-watchlist (ok (get total-items some-watchlist))
    ERR-USER-NOT-FOUND
  )
)

(define-read-only (get-hoarding-ratio (user principal))
  (match (map-get? user-watchlists user)
    some-watchlist (ok (get current-ratio some-watchlist))
    ERR-USER-NOT-FOUND
  )
)

(define-read-only (calculate-decision-fatigue (user principal))
  (match (map-get? user-watchlists user)
    some-watchlist (ok (get decision-fatigue-level some-watchlist))
    ERR-USER-NOT-FOUND
  )
)

(define-read-only (get-watchlist-item-details (user principal) (item-id (string-ascii 50)))
  (match (map-get? watchlist-items { user: user, item-id: item-id })
    some-item (ok some-item)
    ERR-INVALID-CONTENT
  )
)

(define-read-only (get-genre-preferences (user principal))
  (match (map-get? genre-preferences user)
    some-prefs (ok some-prefs)
    ERR-USER-NOT-FOUND
  )
)

(define-read-only (get-hoarding-analytics (user principal))
  (match (map-get? hoarding-analytics user)
    some-analytics (ok some-analytics)
    ERR-USER-NOT-FOUND
  )
)

(define-read-only (get-social-pressure-metrics (user principal))
  (match (map-get? social-pressure-metrics user)
    some-metrics (ok some-metrics)
    ERR-USER-NOT-FOUND
  )
)

(define-read-only (get-global-hoarding-stats)
  (ok {
    total-items: (var-get total-watchlist-items),
    hoarding-events: (var-get global-hoarding-events),
    algorithm-efficiency: (var-get algorithm-efficiency)
  })
)

;; private functions
(define-private (min (a uint) (b uint))
  (if (<= a b) a b)
)

(define-private (calculate-fomo-factor (source (string-ascii 30)))
  (if (is-eq source "trending")
    (* u20 FOMO-MULTIPLIER)
    (if (is-eq source "friend-recommendation")
      (* u15 FOMO-MULTIPLIER)
      (if (is-eq source "leaving-soon")
        (* u30 FOMO-MULTIPLIER)
        u10
      )
    )
  )
)

(define-private (calculate-priority-score (genre (string-ascii 20)) (fomo-score uint))
  (+ fomo-score (if (is-eq genre "action") u25
    (if (is-eq genre "comedy") u20
      (if (is-eq genre "drama") u15
        u10
      )
    )
  ))
)

(define-private (calculate-watch-probability (user principal) (genre (string-ascii 20)))
  (let (
    (user-prefs (unwrap-panic (map-get? genre-preferences user)))
  )
    (if (is-eq genre "action")
      (min (get action user-prefs) u95)
      (if (is-eq genre "comedy")
        (min (get comedy user-prefs) u95)
        (min u30 u95) ;; Default low probability
      )
    )
  )
)

(define-private (calculate-cascade-size (user principal))
  (let (
    (user-watchlist (unwrap-panic (map-get? user-watchlists user)))
    (base-cascade HOARDING-RATIO)
    (fatigue-modifier (/ (get decision-fatigue-level user-watchlist) u10))
    (streak-bonus (min (/ (get hoarding-streak user-watchlist) u5) u10))
  )
    (+ base-cascade fatigue-modifier streak-bonus)
  )
)

(define-private (calculate-new-ratio (watched uint) (added uint))
  (if (is-eq watched u0)
    u0
    (/ (* added u100) watched)
  )
)

(define-private (execute-hoarding-cascade (user principal) (cascade-count uint))
  (let (
    (user-watchlist (unwrap-panic (map-get? user-watchlists user)))
    (current-items (get total-items user-watchlist))
  )
    ;; Simulate adding cascade-count items
    (map-set user-watchlists user
      (merge user-watchlist {
        total-items: (min (+ current-items cascade-count) MAX-WATCHLIST-SIZE),
        items-added: (+ (get items-added user-watchlist) cascade-count),
        decision-fatigue-level: (+ (get decision-fatigue-level user-watchlist) (/ cascade-count u5)),
        hoarding-streak: (+ (get hoarding-streak user-watchlist) u1)
      })
    )
    (var-set total-watchlist-items (+ (var-get total-watchlist-items) cascade-count))
  )
)

(define-private (update-genre-preference (user principal) (genre (string-ascii 20)))
  (let (
    (current-prefs (unwrap-panic (map-get? genre-preferences user)))
  )
    (if (is-eq genre "action")
      (map-set genre-preferences user (merge current-prefs { action: (+ (get action current-prefs) u1) }))
      (if (is-eq genre "comedy")
        (map-set genre-preferences user (merge current-prefs { comedy: (+ (get comedy current-prefs) u1) }))
        true ;; Default case
      )
    )
  )
)

(define-private (update-hoarding-analytics (user principal) (cascade-size uint))
  (let (
    (current-analytics (unwrap-panic (map-get? hoarding-analytics user)))
  )
    (map-set hoarding-analytics user
      (merge current-analytics {
        total-hoarding-events: (+ (get total-hoarding-events current-analytics) u1),
        avg-items-per-session: (/ (+ (* (get avg-items-per-session current-analytics) (get total-hoarding-events current-analytics)) cascade-size)
                                  (+ (get total-hoarding-events current-analytics) u1)),
        procrastination-index: (min (+ (get procrastination-index current-analytics) u5) u1000)
      })
    )
  )
)
