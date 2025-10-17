;; title: elder-support-coordinator
;; version: 1.0.0
;; summary: Coordinate shopping assistance, transportation help, home maintenance, and social companionship
;; description: Comprehensive elder support coordination system for aging community members

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u200))
(define-constant err-not-found (err u201))
(define-constant err-already-exists (err u202))
(define-constant err-unauthorized (err u203))
(define-constant err-invalid-data (err u204))
(define-constant err-service-unavailable (err u205))

;; Data variables
(define-data-var next-elder-id uint u1)
(define-data-var next-volunteer-id uint u1)
(define-data-var next-service-id uint u1)
(define-data-var next-request-id uint u1)

;; Data structures
(define-map elders
    { elder-id: uint }
    {
        address: principal,
        name: (string-ascii 50),
        age: uint,
        contact: (string-ascii 100),
        emergency-contact: (string-ascii 100),
        location: (string-ascii 100),
        mobility-level: (string-ascii 20),
        health-notes: (string-ascii 200),
        preferred-services: (string-ascii 200),
        created-at: uint,
        verified: bool
    }
)

(define-map volunteers
    { volunteer-id: uint }
    {
        address: principal,
        name: (string-ascii 50),
        contact: (string-ascii 100),
        location: (string-ascii 100),
        services-offered: (string-ascii 200),
        availability-hours: (string-ascii 100),
        background-verified: bool,
        reputation-score: uint,
        total-hours: uint,
        created-at: uint
    }
)

(define-map support-services
    { service-id: uint }
    {
        name: (string-ascii 50),
        description: (string-ascii 200),
        category: (string-ascii 30),
        duration-estimate: uint,
        requirements: (string-ascii 200),
        safety-protocols: (string-ascii 300),
        active: bool,
        created-at: uint
    }
)

(define-map service-requests
    { request-id: uint }
    {
        elder-id: uint,
        service-id: uint,
        volunteer-id: (optional uint),
        description: (string-ascii 300),
        urgency-level: (string-ascii 20),
        requested-date: uint,
        scheduled-time: (optional uint),
        location: (string-ascii 100),
        status: (string-ascii 20),
        completion-notes: (optional (string-ascii 300)),
        rating: (optional uint),
        created-at: uint
    }
)

(define-map elder-addresses
    { address: principal }
    { elder-id: uint }
)

(define-map volunteer-addresses
    { address: principal }
    { volunteer-id: uint }
)

;; Public functions
(define-public (register-elder (name (string-ascii 50)) (age uint) (contact (string-ascii 100))
                              (emergency-contact (string-ascii 100)) (location (string-ascii 100))
                              (mobility-level (string-ascii 20)) (health-notes (string-ascii 200))
                              (preferred-services (string-ascii 200)))
    (let
        (
            (elder-id (var-get next-elder-id))
            (existing-elder (map-get? elder-addresses {address: tx-sender}))
        )
        (asserts! (is-none existing-elder) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (> age u0) err-invalid-data)
        
        (map-set elders
            {elder-id: elder-id}
            {
                address: tx-sender,
                name: name,
                age: age,
                contact: contact,
                emergency-contact: emergency-contact,
                location: location,
                mobility-level: mobility-level,
                health-notes: health-notes,
                preferred-services: preferred-services,
                created-at: stacks-block-height,
                verified: false
            }
        )
        
        (map-set elder-addresses
            {address: tx-sender}
            {elder-id: elder-id}
        )
        
        (var-set next-elder-id (+ elder-id u1))
        (ok elder-id)
    )
)

(define-public (register-volunteer (name (string-ascii 50)) (contact (string-ascii 100))
                                  (location (string-ascii 100)) (services-offered (string-ascii 200))
                                  (availability-hours (string-ascii 100)))
    (let
        (
            (volunteer-id (var-get next-volunteer-id))
            (existing-volunteer (map-get? volunteer-addresses {address: tx-sender}))
        )
        (asserts! (is-none existing-volunteer) err-already-exists)
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (> (len services-offered) u0) err-invalid-data)
        
        (map-set volunteers
            {volunteer-id: volunteer-id}
            {
                address: tx-sender,
                name: name,
                contact: contact,
                location: location,
                services-offered: services-offered,
                availability-hours: availability-hours,
                background-verified: false,
                reputation-score: u50,
                total-hours: u0,
                created-at: stacks-block-height
            }
        )
        
        (map-set volunteer-addresses
            {address: tx-sender}
            {volunteer-id: volunteer-id}
        )
        
        (var-set next-volunteer-id (+ volunteer-id u1))
        (ok volunteer-id)
    )
)

(define-public (create-support-service (name (string-ascii 50)) (description (string-ascii 200))
                                      (category (string-ascii 30)) (duration-estimate uint)
                                      (requirements (string-ascii 200)) (safety-protocols (string-ascii 300)))
    (let
        (
            (service-id (var-get next-service-id))
        )
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (asserts! (> (len name) u0) err-invalid-data)
        (asserts! (> duration-estimate u0) err-invalid-data)
        
        (map-set support-services
            {service-id: service-id}
            {
                name: name,
                description: description,
                category: category,
                duration-estimate: duration-estimate,
                requirements: requirements,
                safety-protocols: safety-protocols,
                active: true,
                created-at: stacks-block-height
            }
        )
        
        (var-set next-service-id (+ service-id u1))
        (ok service-id)
    )
)

(define-public (request-service (service-id uint) (description (string-ascii 300))
                               (urgency-level (string-ascii 20)) (requested-date uint)
                               (location (string-ascii 100)))
    (let
        (
            (request-id (var-get next-request-id))
            (elder-lookup (unwrap! (map-get? elder-addresses {address: tx-sender}) err-not-found))
            (elder-id (get elder-id elder-lookup))
            (service (unwrap! (map-get? support-services {service-id: service-id}) err-not-found))
        )
        (asserts! (get active service) err-service-unavailable)
        (asserts! (> (len description) u0) err-invalid-data)
        (asserts! (> requested-date stacks-block-height) err-invalid-data)
        
        (map-set service-requests
            {request-id: request-id}
            {
                elder-id: elder-id,
                service-id: service-id,
                volunteer-id: none,
                description: description,
                urgency-level: urgency-level,
                requested-date: requested-date,
                scheduled-time: none,
                location: location,
                status: "pending",
                completion-notes: none,
                rating: none,
                created-at: stacks-block-height
            }
        )
        
        (var-set next-request-id (+ request-id u1))
        (ok request-id)
    )
)

(define-public (accept-service-request (request-id uint) (scheduled-time uint))
    (let
        (
            (request (unwrap! (map-get? service-requests {request-id: request-id}) err-not-found))
            (volunteer-lookup (unwrap! (map-get? volunteer-addresses {address: tx-sender}) err-not-found))
            (volunteer-id (get volunteer-id volunteer-lookup))
        )
        (asserts! (is-eq (get status request) "pending") err-invalid-data)
        (asserts! (is-none (get volunteer-id request)) err-invalid-data)
        (asserts! (> scheduled-time stacks-block-height) err-invalid-data)
        
        (map-set service-requests
            {request-id: request-id}
            (merge request {
                volunteer-id: (some volunteer-id),
                scheduled-time: (some scheduled-time),
                status: "scheduled"
            })
        )
        
        (ok true)
    )
)

(define-public (complete-service-request (request-id uint) (completion-notes (string-ascii 300)))
    (let
        (
            (request (unwrap! (map-get? service-requests {request-id: request-id}) err-not-found))
            (volunteer-lookup (map-get? volunteer-addresses {address: tx-sender}))
        )
        (asserts! (is-eq (get status request) "scheduled") err-invalid-data)
        (asserts! (is-some volunteer-lookup) err-unauthorized)
        (asserts! (is-eq (some (get volunteer-id (unwrap-panic volunteer-lookup))) (get volunteer-id request)) err-unauthorized)
        
        (map-set service-requests
            {request-id: request-id}
            (merge request {
                status: "completed",
                completion-notes: (some completion-notes)
            })
        )
        
        (ok true)
    )
)

(define-public (rate-service (request-id uint) (rating uint))
    (let
        (
            (request (unwrap! (map-get? service-requests {request-id: request-id}) err-not-found))
            (elder-lookup (unwrap! (map-get? elder-addresses {address: tx-sender}) err-not-found))
            (elder-id (get elder-id elder-lookup))
        )
        (asserts! (is-eq (get elder-id request) elder-id) err-unauthorized)
        (asserts! (is-eq (get status request) "completed") err-invalid-data)
        (asserts! (<= rating u5) err-invalid-data)
        
        (map-set service-requests
            {request-id: request-id}
            (merge request {rating: (some rating)})
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-elder (elder-id uint))
    (map-get? elders {elder-id: elder-id})
)

(define-read-only (get-volunteer (volunteer-id uint))
    (map-get? volunteers {volunteer-id: volunteer-id})
)

(define-read-only (get-service (service-id uint))
    (map-get? support-services {service-id: service-id})
)

(define-read-only (get-service-request (request-id uint))
    (map-get? service-requests {request-id: request-id})
)

(define-read-only (get-elder-by-address (address principal))
    (match (map-get? elder-addresses {address: address})
        elder-lookup (map-get? elders {elder-id: (get elder-id elder-lookup)})
        none
    )
)

(define-read-only (get-volunteer-by-address (address principal))
    (match (map-get? volunteer-addresses {address: address})
        volunteer-lookup (map-get? volunteers {volunteer-id: (get volunteer-id volunteer-lookup)})
        none
    )
)
