;; title: disability-mutual-aid-tracker
;; version: 1.0.0
;; summary: Monitor accessibility assistance, equipment sharing, advocacy support, and peer mentoring
;; description: Comprehensive disability mutual aid tracking system for community support

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u300))
(define-constant err-not-found (err u301))
(define-constant err-already-exists (err u302))
(define-constant err-unauthorized (err u303))
(define-constant err-invalid-data (err u304))

;; Data variables
(define-data-var next-member-id uint u1)
(define-data-var next-resource-id uint u1)
(define-data-var next-request-id uint u1)

;; Data structures
(define-map community-members
    { member-id: uint }
    {
        address: principal,
        name: (string-ascii 50),
        contact: (string-ascii 100),
        disability-type: (string-ascii 50),
        accessibility-needs: (string-ascii 200),
        support-offered: (string-ascii 200),
        location: (string-ascii 100),
        verified: bool,
        reputation-score: uint,
        created-at: uint
    }
)

(define-map accessibility-resources
    { resource-id: uint }
    {
        owner-id: uint,
        name: (string-ascii 50),
        description: (string-ascii 200),
        category: (string-ascii 30),
        condition: (string-ascii 20),
        availability-status: (string-ascii 20),
        location: (string-ascii 100),
        sharing-terms: (string-ascii 200),
        created-at: uint
    }
)

(define-map support-requests
    { request-id: uint }
    {
        requester-id: uint,
        support-type: (string-ascii 30),
        description: (string-ascii 300),
        urgency-level: (string-ascii 20),
        location: (string-ascii 100),
        helper-id: (optional uint),
        status: (string-ascii 20),
        created-at: uint,
        completed-at: (optional uint),
        rating: (optional uint)
    }
)

(define-map member-addresses
    { address: principal }
    { member-id: uint }
)

;; Public functions
(define-public (register-member (name (string-ascii 50)) (contact (string-ascii 100))
                               (disability-type (string-ascii 50)) (accessibility-needs (string-ascii 200))
                               (support-offered (string-ascii 200)) (location (string-ascii 100)))
    (let
        (
            (member-id (var-get next-member-id))
            (existing-member (map-get? member-addresses {address: tx-sender}))
        )
        (asserts! (is-none existing-member) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-data)
        
        (map-set community-members
            {member-id: member-id}
            {
                address: tx-sender,
                name: name,
                contact: contact,
                disability-type: disability-type,
                accessibility-needs: accessibility-needs,
                support-offered: support-offered,
                location: location,
                verified: false,
                reputation-score: u50,
                created-at: stacks-block-height
            }
        )
        
        (map-set member-addresses
            {address: tx-sender}
            {member-id: member-id}
        )
        
        (var-set next-member-id (+ member-id u1))
        (ok member-id)
    )
)

(define-public (add-accessibility-resource (name (string-ascii 50)) (description (string-ascii 200))
                                          (category (string-ascii 30)) (condition (string-ascii 20))
                                          (location (string-ascii 100)) (sharing-terms (string-ascii 200)))
    (let
        (
            (resource-id (var-get next-resource-id))
            (member-lookup (unwrap! (map-get? member-addresses {address: tx-sender}) err-not-found))
            (member-id (get member-id member-lookup))
        )
        (asserts! (> (len name) u0) err-invalid-data)
        
        (map-set accessibility-resources
            {resource-id: resource-id}
            {
                owner-id: member-id,
                name: name,
                description: description,
                category: category,
                condition: condition,
                availability-status: "available",
                location: location,
                sharing-terms: sharing-terms,
                created-at: stacks-block-height
            }
        )
        
        (var-set next-resource-id (+ resource-id u1))
        (ok resource-id)
    )
)

(define-public (request-support (support-type (string-ascii 30)) (description (string-ascii 300))
                               (urgency-level (string-ascii 20)) (location (string-ascii 100)))
    (let
        (
            (request-id (var-get next-request-id))
            (member-lookup (unwrap! (map-get? member-addresses {address: tx-sender}) err-not-found))
            (member-id (get member-id member-lookup))
        )
        (asserts! (> (len description) u0) err-invalid-data)
        
        (map-set support-requests
            {request-id: request-id}
            {
                requester-id: member-id,
                support-type: support-type,
                description: description,
                urgency-level: urgency-level,
                location: location,
                helper-id: none,
                status: "open",
                created-at: stacks-block-height,
                completed-at: none,
                rating: none
            }
        )
        
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
    )
)

(define-public (offer-help (request-id uint))
    (let
        (
            (request (unwrap! (map-get? support-requests {request-id: request-id}) err-not-found))
            (member-lookup (unwrap! (map-get? member-addresses {address: tx-sender}) err-not-found))
            (member-id (get member-id member-lookup))
        )
        (asserts! (is-eq (get status request) "open") err-invalid-data)
        (asserts! (is-none (get helper-id request)) err-invalid-data)
        
        (map-set support-requests
            {request-id: request-id}
            (merge request {
                helper-id: (some member-id),
                status: "in-progress"
            })
        )
        
        (ok true)
    )
)

(define-public (complete-support (request-id uint))
    (let
        (
            (request (unwrap! (map-get? support-requests {request-id: request-id}) err-not-found))
            (member-lookup (unwrap! (map-get? member-addresses {address: tx-sender}) err-not-found))
            (member-id (get member-id member-lookup))
        )
        (asserts! (is-eq (get status request) "in-progress") err-invalid-data)
        (asserts! (is-eq (some member-id) (get helper-id request)) err-unauthorized)
        
        (map-set support-requests
            {request-id: request-id}
            (merge request {
                status: "completed",
                completed-at: (some stacks-block-height)
            })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-member (member-id uint))
    (map-get? community-members {member-id: member-id})
)

(define-read-only (get-resource (resource-id uint))
    (map-get? accessibility-resources {resource-id: resource-id})
)

(define-read-only (get-support-request (request-id uint))
    (map-get? support-requests {request-id: request-id})
)

(define-read-only (get-member-by-address (address principal))
    (match (map-get? member-addresses {address: address})
        member-lookup (map-get? community-members {member-id: (get member-id member-lookup)})
        none
    )
)
