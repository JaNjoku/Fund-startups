
;; FundFlow - Transparent Startup Fundraising Platform

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-authorized (err u101))
(define-constant err-campaign-not-found (err u102))
(define-constant err-campaign-ended (err u103))
(define-constant err-insufficient-funds (err u104))
(define-constant err-invalid-parameter (err u105))

;; Data variables
(define-data-var total-campaigns uint u0)
(define-data-var platform-fee-percentage uint u250) ;; 2.5%
(define-data-var total-platform-fees uint u0)
(define-data-var paused bool false)

;; Campaign data structure
(define-map campaigns
    uint
    {
        founder: principal,
        title: (string-utf8 64),
        description: (string-utf8 256),
        funding-goal: uint,
        total-raised: uint,
        deadline: uint,
        active: bool,
        completed: bool,
        milestone-count: uint,
    }
)

;; Read-only functions
(define-read-only (get-campaign-details (campaign-id uint))
    (map-get? campaigns campaign-id)
)

(define-read-only (get-total-campaigns)
    (var-get total-campaigns)
)

(define-read-only (get-platform-fee-percentage)
    (var-get platform-fee-percentage)
)

(define-read-only (is-contract-paused)
    (var-get paused)
)

;; Private functions
(define-private (calculate-platform-fee (amount uint))
    (/ (* amount (var-get platform-fee-percentage)) u10000)
)

;; Campaign creation and management
(define-public (create-campaign
        (title (string-utf8 64))
        (description (string-utf8 256))
        (funding-goal uint)
        (duration uint)
        (milestone-count uint)
    )
    (let ((campaign-id (+ (var-get total-campaigns) u1)))
        (begin
            (asserts! (not (var-get paused)) err-invalid-parameter)
            (asserts! (> funding-goal u0) err-invalid-parameter)
            (asserts! (> duration u0) err-invalid-parameter)
            (asserts! (and (>= milestone-count u1) (<= milestone-count u10))
                err-invalid-parameter
            )
            (map-set campaigns campaign-id {
                founder: tx-sender,
                title: title,
                description: description,
                funding-goal: funding-goal,
                total-raised: u0,
                deadline: (+ stacks-block-height duration),
                active: true,
                completed: false,
                milestone-count: milestone-count,
            })
            (var-set total-campaigns campaign-id)
            (ok campaign-id)
        )
    )
)

(define-public (close-campaign (campaign-id uint))
    (let ((campaign (unwrap! (map-get? campaigns campaign-id) err-campaign-not-found)))
        (begin
            (asserts! (is-eq tx-sender (get founder campaign)) err-not-authorized)
            (asserts! (get active campaign) err-campaign-ended)
            (asserts!
                (or
                    (> stacks-block-height (get deadline campaign))
                    (>= (get total-raised campaign) (get funding-goal campaign))
                )
                err-invalid-parameter
            )
            (map-set campaigns campaign-id
                (merge campaign {
                    active: false,
                    completed: true,
                })
            )
            (ok true)
        )
    )
)
