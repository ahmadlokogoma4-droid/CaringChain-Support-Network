;; title: childcare-cooperative-registry
;; version: 1.0.0
;; summary: Track parent networks, babysitting circles, play groups, and shared childcare arrangements
;; description: A comprehensive childcare cooperative registry with safety protocols and scheduling

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-data (err u104))

;; Data variables
(define-data-var next-parent-id uint u1)
(define-data-var next-group-id uint u1)
(define-data-var next-arrangement-id uint u1)

;; Data structures
(define-map parents
    { parent-id: uint }
    {
        address: principal,
        name: (string-ascii 50),
        contact: (string-ascii 100),
        verified: bool,
        reputation-score: uint,
        emergency-contact: (string-ascii 100),
        children-count: uint,
        availability-hours: (string-ascii 50),
        created-at: uint
    }
)

(define-map parent-groups
    { group-id: uint }
    {
        name: (string-ascii 50),
        description: (string-ascii 200),
        organizer: principal,
        member-count: uint,
        max-members: uint,
        location: (string-ascii 100),
        safety-protocols: (string-ascii 300),
        created-at: uint,
        active: bool
    }
)

(define-map group-members
    { group-id: uint, parent-id: uint }
    {
        joined-at: uint,
        role: (string-ascii 20),
        contribution-hours: uint
    }
)

(define-map childcare-arrangements
    { arrangement-id: uint }
    {
        organizer: principal,
        caregiver: principal,
        children-count: uint,
        start-time: uint,
        end-time: uint,
        location: (string-ascii 100),
        safety-checklist: (string-ascii 300),
        emergency-contacts: (string-ascii 200),
        status: (string-ascii 20),
        created-at: uint
    }
)

(define-map parent-addresses
    { address: principal }
    { parent-id: uint }
)

;; Public functions
(define-public (register-parent (name (string-ascii 50)) (contact (string-ascii 100)) 
                               (emergency-contact (string-ascii 100)) (children-count uint)
                               (availability-hours (string-ascii 50)))
    (let 
        (
            (parent-id (var-get next-parent-id))
            (existing-parent (map-get? parent-addresses {address: tx-sender}))
        )
        (asserts! (is-none existing-parent) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (> (len contact) u0) err-invalid-data)
        
        (map-set parents
            {parent-id: parent-id}
            {
                address: tx-sender,
                name: name,
                contact: contact,
                verified: false,
                reputation-score: u50,
                emergency-contact: emergency-contact,
                children-count: children-count,
                availability-hours: availability-hours,
                created-at: stacks-block-height
            }
        )
        
        (map-set parent-addresses
            {address: tx-sender}
            {parent-id: parent-id}
        )
        
        (var-set next-parent-id (+ parent-id u1))
        (ok parent-id)
    )
)

(define-public (create-parent-group (name (string-ascii 50)) (description (string-ascii 200))
                                   (max-members uint) (location (string-ascii 100))
                                   (safety-protocols (string-ascii 300)))
    (let
        (
            (group-id (var-get next-group-id))
            (parent-data (get-parent-by-address tx-sender))
        )
        (asserts! (is-some parent-data) err-not-found)
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (> max-members u0) err-invalid-data)
        
        (map-set parent-groups
            {group-id: group-id}
            {
                name: name,
                description: description,
                organizer: tx-sender,
                member-count: u1,
                max-members: max-members,
                location: location,
                safety-protocols: safety-protocols,
                created-at: stacks-block-height,
                active: true
            }
        )
        
        (unwrap-panic (join-group group-id))
        (var-set next-group-id (+ group-id u1))
        (ok group-id)
    )
)

(define-public (join-group (group-id uint))
    (let
        (
            (group-data (unwrap! (map-get? parent-groups {group-id: group-id}) err-not-found))
            (parent-lookup (unwrap! (map-get? parent-addresses {address: tx-sender}) err-not-found))
            (parent-id (get parent-id parent-lookup))
            (existing-member (map-get? group-members {group-id: group-id, parent-id: parent-id}))
        )
        (asserts! (get active group-data) err-invalid-data)
        (asserts! (is-none existing-member) err-already-exists)
        (asserts! (< (get member-count group-data) (get max-members group-data)) err-invalid-data)
        
        (map-set group-members
            {group-id: group-id, parent-id: parent-id}
            {
                joined-at: stacks-block-height,
                role: "member",
                contribution-hours: u0
            }
        )
        
        (map-set parent-groups
            {group-id: group-id}
            (merge group-data {member-count: (+ (get member-count group-data) u1)})
        )
        
        (ok true)
    )
)

(define-public (create-arrangement (caregiver principal) (children-count uint)
                                 (start-time uint) (end-time uint) (location (string-ascii 100))
                                 (safety-checklist (string-ascii 300)) (emergency-contacts (string-ascii 200)))
    (let
        (
            (arrangement-id (var-get next-arrangement-id))
            (organizer-data (get-parent-by-address tx-sender))
            (caregiver-data (get-parent-by-address caregiver))
        )
        (asserts! (is-some organizer-data) err-not-found)
        (asserts! (is-some caregiver-data) err-not-found)
        (asserts! (> children-count u0) err-invalid-data)
        (asserts! (> end-time start-time) err-invalid-data)
        
        (map-set childcare-arrangements
            {arrangement-id: arrangement-id}
            {
                organizer: tx-sender,
                caregiver: caregiver,
                children-count: children-count,
                start-time: start-time,
                end-time: end-time,
                location: location,
                safety-checklist: safety-checklist,
                emergency-contacts: emergency-contacts,
                status: "pending",
                created-at: stacks-block-height
            }
        )
        
        (var-set next-arrangement-id (+ arrangement-id u1))
        (ok arrangement-id)
    )
)

(define-public (accept-arrangement (arrangement-id uint))
    (let
        (
            (arrangement (unwrap! (map-get? childcare-arrangements {arrangement-id: arrangement-id}) err-not-found))
        )
        (asserts! (is-eq tx-sender (get caregiver arrangement)) err-unauthorized)
        (asserts! (is-eq (get status arrangement) "pending") err-invalid-data)
        
        (map-set childcare-arrangements
            {arrangement-id: arrangement-id}
            (merge arrangement {status: "confirmed"})
        )
        
        (ok true)
    )
)

(define-public (verify-parent (parent-id uint))
    (let
        (
            (parent (unwrap! (map-get? parents {parent-id: parent-id}) err-not-found))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        
        (map-set parents
            {parent-id: parent-id}
            (merge parent {verified: true})
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-parent (parent-id uint))
    (map-get? parents {parent-id: parent-id})
)

(define-read-only (get-parent-by-address (address principal))
    (match (map-get? parent-addresses {address: address})
        parent-lookup (map-get? parents {parent-id: (get parent-id parent-lookup)})
        none
    )
)

(define-read-only (get-group (group-id uint))
    (map-get? parent-groups {group-id: group-id})
)

(define-read-only (get-arrangement (arrangement-id uint))
    (map-get? childcare-arrangements {arrangement-id: arrangement-id})
)

(define-read-only (is-group-member (group-id uint) (parent-id uint))
    (is-some (map-get? group-members {group-id: group-id, parent-id: parent-id}))
)
