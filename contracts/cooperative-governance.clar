;; Cooperative Governance Smart Contract
;; Manages democratic governance, shared vehicle ownership, driver benefits, and member support

;; Error codes
(define-constant ERR-UNAUTHORIZED (err u100))
(define-constant ERR-ALREADY-MEMBER (err u101))
(define-constant ERR-NOT-MEMBER (err u102))
(define-constant ERR-INVALID-PROPOSAL (err u103))
(define-constant ERR-PROPOSAL-EXPIRED (err u104))
(define-constant ERR-ALREADY-VOTED (err u105))
(define-constant ERR-INSUFFICIENT-FUNDS (err u106))
(define-constant ERR-VEHICLE-NOT-FOUND (err u107))
(define-constant ERR-VEHICLE-ALREADY-EXISTS (err u108))

;; Data Variables
(define-data-var contract-owner principal tx-sender)
(define-data-var member-count uint u0)
(define-data-var proposal-count uint u0)
(define-data-var vehicle-count uint u0)
(define-data-var total-benefits-pool uint u0)

;; Data Maps
(define-map members principal {
    joined-at: uint,
    is-active: bool,
    votes-cast: uint,
    benefit-contributions: uint,
    vehicles-owned: (list 10 uint)
})

(define-map proposals uint {
    proposer: principal,
    title: (string-ascii 100),
    description: (string-ascii 500),
    proposal-type: (string-ascii 50),
    voting-ends: uint,
    votes-for: uint,
    votes-against: uint,
    executed: bool,
    minimum-participation: uint
})

(define-map proposal-votes {proposal-id: uint, voter: principal} {vote: bool, voted-at: uint})

(define-map shared-vehicles uint {
    model: (string-ascii 50),
    year: uint,
    license-plate: (string-ascii 20),
    purchase-price: uint,
    current-value: uint,
    owners: (list 20 principal),
    maintenance-fund: uint,
    is-active: bool,
    usage-hours: uint
})

(define-map member-benefits principal {
    healthcare-contributions: uint,
    retirement-contributions: uint,
    education-fund: uint,
    last-benefit-claim: uint,
    total-benefits-received: uint
})

(define-map vehicle-maintenance uint {
    vehicle-id: uint,
    maintenance-type: (string-ascii 100),
    cost: uint,
    scheduled-date: uint,
    completed: bool,
    assigned-to: principal
})

;; Member Management Functions

(define-public (register-member)
    (let (
        (sender tx-sender)
        (current-block stacks-block-height)
    )
        (asserts! (is-none (map-get? members sender)) ERR-ALREADY-MEMBER)
        (map-set members sender {
            joined-at: current-block,
            is-active: true,
            votes-cast: u0,
            benefit-contributions: u0,
            vehicles-owned: (list)
        })
        (var-set member-count (+ (var-get member-count) u1))
        (ok true)
    )
)

(define-read-only (get-member-info (member principal))
    (map-get? members member)
)

(define-read-only (is-member (address principal))
    (is-some (map-get? members address))
)

;; Proposal and Voting Functions

(define-public (create-proposal (title (string-ascii 100)) (description (string-ascii 500)) 
                               (proposal-type (string-ascii 50)) (voting-duration uint))
    (let (
        (proposal-id (+ (var-get proposal-count) u1))
        (voting-ends (+ stacks-block-height voting-duration))
        (min-participation (/ (var-get member-count) u2))
    )
        (asserts! (is-member tx-sender) ERR-NOT-MEMBER)
        (asserts! (> (len title) u0) ERR-INVALID-PROPOSAL)
        (map-set proposals proposal-id {
            proposer: tx-sender,
            title: title,
            description: description,
            proposal-type: proposal-type,
            voting-ends: voting-ends,
            votes-for: u0,
            votes-against: u0,
            executed: false,
            minimum-participation: min-participation
        })
        (var-set proposal-count proposal-id)
        (ok proposal-id)
    )
)

(define-public (vote-on-proposal (proposal-id uint) (vote-for bool))
    (let (
        (proposal (unwrap! (map-get? proposals proposal-id) ERR-INVALID-PROPOSAL))
        (voter tx-sender)
        (vote-key {proposal-id: proposal-id, voter: voter})
    )
        (asserts! (is-member voter) ERR-NOT-MEMBER)
        (asserts! (< stacks-block-height (get voting-ends proposal)) ERR-PROPOSAL-EXPIRED)
        (asserts! (is-none (map-get? proposal-votes vote-key)) ERR-ALREADY-VOTED)
        
        ;; Record the vote
        (map-set proposal-votes vote-key {
            vote: vote-for,
            voted-at: stacks-block-height
        })
        
        ;; Update proposal vote counts
        (if vote-for
            (map-set proposals proposal-id (merge proposal {votes-for: (+ (get votes-for proposal) u1)}))
            (map-set proposals proposal-id (merge proposal {votes-against: (+ (get votes-against proposal) u1)}))
        )
        
        ;; Update member vote count
        (let ((member-data (unwrap! (map-get? members voter) ERR-NOT-MEMBER)))
            (map-set members voter (merge member-data {votes-cast: (+ (get votes-cast member-data) u1)}))
        )
        
        (ok true)
    )
)

(define-read-only (get-proposal (proposal-id uint))
    (map-get? proposals proposal-id)
)

;; Shared Vehicle Management

(define-public (add-shared-vehicle (model (string-ascii 50)) (year uint) (license-plate (string-ascii 20)) 
                                  (purchase-price uint) (owners (list 20 principal)))
    (let (
        (vehicle-id (+ (var-get vehicle-count) u1))
    )
        (asserts! (is-member tx-sender) ERR-NOT-MEMBER)
        (asserts! (> purchase-price u0) ERR-INVALID-PROPOSAL)
        (map-set shared-vehicles vehicle-id {
            model: model,
            year: year,
            license-plate: license-plate,
            purchase-price: purchase-price,
            current-value: purchase-price,
            owners: owners,
            maintenance-fund: u0,
            is-active: true,
            usage-hours: u0
        })
        (var-set vehicle-count vehicle-id)
        (ok vehicle-id)
    )
)

(define-public (contribute-to-maintenance (vehicle-id uint) (amount uint))
    (let (
        (vehicle (unwrap! (map-get? shared-vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND))
        (contributor tx-sender)
    )
        (asserts! (is-member contributor) ERR-NOT-MEMBER)
        (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
        (map-set shared-vehicles vehicle-id 
            (merge vehicle {maintenance-fund: (+ (get maintenance-fund vehicle) amount)})
        )
        (ok true)
    )
)

(define-read-only (get-vehicle-info (vehicle-id uint))
    (map-get? shared-vehicles vehicle-id)
)

;; Benefits Management

(define-public (contribute-to-benefits (healthcare-amount uint) (retirement-amount uint) (education-amount uint))
    (let (
        (contributor tx-sender)
        (total-contribution (+ healthcare-amount (+ retirement-amount education-amount)))
        (current-benefits (default-to {healthcare-contributions: u0, retirement-contributions: u0, 
                                      education-fund: u0, last-benefit-claim: u0, total-benefits-received: u0}
                                      (map-get? member-benefits contributor)))
    )
        (asserts! (is-member contributor) ERR-NOT-MEMBER)
        (asserts! (> total-contribution u0) ERR-INSUFFICIENT-FUNDS)
        
        (map-set member-benefits contributor {
            healthcare-contributions: (+ (get healthcare-contributions current-benefits) healthcare-amount),
            retirement-contributions: (+ (get retirement-contributions current-benefits) retirement-amount),
            education-fund: (+ (get education-fund current-benefits) education-amount),
            last-benefit-claim: (get last-benefit-claim current-benefits),
            total-benefits-received: (get total-benefits-received current-benefits)
        })
        
        (var-set total-benefits-pool (+ (var-get total-benefits-pool) total-contribution))
        (ok true)
    )
)

(define-public (claim-benefits (benefit-type (string-ascii 20)) (amount uint))
    (let (
        (claimant tx-sender)
        (member-benefits-data (unwrap! (map-get? member-benefits claimant) ERR-NOT-MEMBER))
        (current-block stacks-block-height)
    )
        (asserts! (is-member claimant) ERR-NOT-MEMBER)
        (asserts! (> amount u0) ERR-INSUFFICIENT-FUNDS)
        (asserts! (>= (var-get total-benefits-pool) amount) ERR-INSUFFICIENT-FUNDS)
        
        ;; Update member benefits
        (map-set member-benefits claimant (merge member-benefits-data {
            last-benefit-claim: current-block,
            total-benefits-received: (+ (get total-benefits-received member-benefits-data) amount)
        }))
        
        ;; Reduce total benefits pool
        (var-set total-benefits-pool (- (var-get total-benefits-pool) amount))
        (ok true)
    )
)

(define-read-only (get-member-benefits (member principal))
    (map-get? member-benefits member)
)

;; Maintenance Scheduling

(define-public (schedule-maintenance (vehicle-id uint) (maintenance-type (string-ascii 100)) 
                                   (estimated-cost uint) (scheduled-date uint))
    (let (
        (vehicle (unwrap! (map-get? shared-vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND))
        (scheduler tx-sender)
    )
        (asserts! (is-member scheduler) ERR-NOT-MEMBER)
        (asserts! (> estimated-cost u0) ERR-INSUFFICIENT-FUNDS)
        (asserts! (>= (get maintenance-fund vehicle) estimated-cost) ERR-INSUFFICIENT-FUNDS)
        
        (map-set vehicle-maintenance vehicle-id {
            vehicle-id: vehicle-id,
            maintenance-type: maintenance-type,
            cost: estimated-cost,
            scheduled-date: scheduled-date,
            completed: false,
            assigned-to: scheduler
        })
        (ok true)
    )
)

;; Read-only functions for stats

(define-read-only (get-cooperative-stats)
    (ok {
        total-members: (var-get member-count),
        active-proposals: (var-get proposal-count),
        shared-vehicles: (var-get vehicle-count),
        benefits-pool: (var-get total-benefits-pool)
    })
)

(define-read-only (get-member-count)
    (var-get member-count)
)

(define-read-only (get-total-benefits-pool)
    (var-get total-benefits-pool)
)

;; Administrative functions

(define-public (update-vehicle-value (vehicle-id uint) (new-value uint))
    (let (
        (vehicle (unwrap! (map-get? shared-vehicles vehicle-id) ERR-VEHICLE-NOT-FOUND))
    )
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        (map-set shared-vehicles vehicle-id (merge vehicle {current-value: new-value}))
        (ok true)
    )
)

;; title: cooperative-governance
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

