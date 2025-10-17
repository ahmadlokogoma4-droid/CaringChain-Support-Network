;; title: care-community-rewards
;; version: 1.0.0
;; summary: Token incentives for care provision, support network participation, accessibility advocacy
;; description: Community care coordination rewards system with reputation scoring

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u400))
(define-constant err-not-found (err u401))
(define-constant err-insufficient-balance (err u402))
(define-constant err-invalid-data (err u403))
(define-constant care-token-name "CareToken")
(define-constant care-token-symbol "CARE")
(define-constant care-token-decimals u6)
(define-constant initial-supply u1000000000000)

;; Data variables
(define-data-var token-uri (string-utf8 256) u"")
(define-data-var total-supply uint initial-supply)
(define-data-var next-participant-id uint u1)

;; Data structures
(define-map token-balances principal uint)
(define-map token-allowances {owner: principal, spender: principal} uint)

(define-map participants
    { participant-id: uint }
    {
        address: principal,
        name: (string-ascii 50),
        participant-type: (string-ascii 20),
        reputation-score: uint,
        total-care-hours: uint,
        tokens-earned: uint,
        tokens-spent: uint,
        community-impact: uint,
        joined-at: uint,
        last-activity: uint
    }
)

(define-map participant-addresses
    { address: principal }
    { participant-id: uint }
)

(define-map care-activities
    { activity-id: uint }
    {
        participant-id: uint,
        activity-type: (string-ascii 30),
        description: (string-ascii 200),
        hours-contributed: uint,
        tokens-rewarded: uint,
        verified: bool,
        verifier: (optional principal),
        created-at: uint
    }
)

(define-data-var next-activity-id uint u1)

;; Initialize contract owner balance
(map-set token-balances contract-owner initial-supply)

;; Public functions - Token functionality
(define-public (transfer (amount uint) (to principal) (memo (optional (buff 34))))
    (let
        (
            (sender-balance (default-to u0 (map-get? token-balances tx-sender)))
        )
        (asserts! (>= sender-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-data)
        
        (map-set token-balances tx-sender (- sender-balance amount))
        (map-set token-balances to (+ (default-to u0 (map-get? token-balances to)) amount))
        
        (print {a: "transfer", sender: tx-sender, recipient: to, amount: amount, memo: memo})
        (ok true)
    )
)

(define-public (mint (amount uint) (recipient principal))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> amount u0) err-invalid-data)
        
        (map-set token-balances recipient (+ (default-to u0 (map-get? token-balances recipient)) amount))
        (var-set total-supply (+ (var-get total-supply) amount))
        
        (print {a: "mint", recipient: recipient, amount: amount})
        (ok true)
    )
)

;; Public functions - Participant management
(define-public (register-participant (name (string-ascii 50)) (participant-type (string-ascii 20)))
    (let
        (
            (participant-id (var-get next-participant-id))
            (existing-participant (map-get? participant-addresses {address: tx-sender}))
        )
        (asserts! (is-none existing-participant) err-invalid-data)
        (asserts! (> (len name) u0) err-invalid-data)
        
        (map-set participants
            {participant-id: participant-id}
            {
                address: tx-sender,
                name: name,
                participant-type: participant-type,
                reputation-score: u50,
                total-care-hours: u0,
                tokens-earned: u0,
                tokens-spent: u0,
                community-impact: u0,
                joined-at: stacks-block-height,
                last-activity: stacks-block-height
            }
        )
        
        (map-set participant-addresses
            {address: tx-sender}
            {participant-id: participant-id}
        )
        
        ;; Welcome bonus
        (unwrap-panic (mint u1000000 tx-sender))
        
        (var-set next-participant-id (+ participant-id u1))
        (ok participant-id)
    )
)

(define-public (log-care-activity (activity-type (string-ascii 30)) (description (string-ascii 200))
                                 (hours-contributed uint))
    (let
        (
            (activity-id (var-get next-activity-id))
            (participant-lookup (unwrap! (map-get? participant-addresses {address: tx-sender}) err-not-found))
            (participant-id (get participant-id participant-lookup))
            (participant (unwrap! (map-get? participants {participant-id: participant-id}) err-not-found))
            (reward-amount (* hours-contributed u100000))
        )
        (asserts! (> hours-contributed u0) err-invalid-data)
        (asserts! (> (len description) u0) err-invalid-data)
        
        (map-set care-activities
            {activity-id: activity-id}
            {
                participant-id: participant-id,
                activity-type: activity-type,
                description: description,
                hours-contributed: hours-contributed,
                tokens-rewarded: reward-amount,
                verified: false,
                verifier: none,
                created-at: stacks-block-height
            }
        )
        
        ;; Update participant stats
        (map-set participants
            {participant-id: participant-id}
            (merge participant {
                total-care-hours: (+ (get total-care-hours participant) hours-contributed),
                tokens-earned: (+ (get tokens-earned participant) reward-amount),
                last-activity: stacks-block-height,
                reputation-score: (if (< (get reputation-score participant) u100) (+ (get reputation-score participant) u1) u100)
            })
        )
        
        ;; Mint reward tokens
        (unwrap-panic (mint reward-amount tx-sender))
        
        (var-set next-activity-id (+ activity-id u1))
        (ok activity-id)
    )
)

(define-public (verify-activity (activity-id uint))
    (let
        (
            (activity (unwrap! (map-get? care-activities {activity-id: activity-id}) err-not-found))
            (verifier-lookup (map-get? participant-addresses {address: tx-sender}))
        )
        (asserts! (is-some verifier-lookup) err-not-found)
        (asserts! (not (get verified activity)) err-invalid-data)
        
        (map-set care-activities
            {activity-id: activity-id}
            (merge activity {
                verified: true,
                verifier: (some tx-sender)
            })
        )
        
        ;; Bonus tokens for verifier
        (unwrap-panic (mint u50000 tx-sender))
        
        (ok true)
    )
)

(define-public (spend-tokens-for-service (amount uint) (service-provider principal))
    (let
        (
            (spender-balance (default-to u0 (map-get? token-balances tx-sender)))
            (participant-lookup (unwrap! (map-get? participant-addresses {address: tx-sender}) err-not-found))
            (participant-id (get participant-id participant-lookup))
            (participant (unwrap! (map-get? participants {participant-id: participant-id}) err-not-found))
        )
        (asserts! (>= spender-balance amount) err-insufficient-balance)
        (asserts! (> amount u0) err-invalid-data)
        
        ;; Transfer tokens
        (unwrap-panic (transfer amount service-provider none))
        
        ;; Update participant stats
        (map-set participants
            {participant-id: participant-id}
            (merge participant {
                tokens-spent: (+ (get tokens-spent participant) amount),
                last-activity: stacks-block-height
            })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-name)
    (ok care-token-name)
)

(define-read-only (get-symbol)
    (ok care-token-symbol)
)

(define-read-only (get-decimals)
    (ok care-token-decimals)
)

(define-read-only (get-balance (owner principal))
    (default-to u0 (map-get? token-balances owner))
)

(define-read-only (get-total-supply)
    (var-get total-supply)
)

(define-read-only (get-token-uri)
    (ok (some (var-get token-uri)))
)

(define-read-only (get-participant (participant-id uint))
    (map-get? participants {participant-id: participant-id})
)

(define-read-only (get-participant-by-address (address principal))
    (match (map-get? participant-addresses {address: address})
        participant-lookup (map-get? participants {participant-id: (get participant-id participant-lookup)})
        none
    )
)

(define-read-only (get-activity (activity-id uint))
    (map-get? care-activities {activity-id: activity-id})
)
