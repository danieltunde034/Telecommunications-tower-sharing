;; Tower Sharing Coordinator
;; Manages tower access, equipment installation, maintenance, and space optimization

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-invalid-status (err u103))
(define-constant err-insufficient-space (err u104))
(define-constant err-invalid-params (err u105))
(define-constant err-agreement-exists (err u106))

;; Data Variables
(define-data-var tower-nonce uint u0)
(define-data-var agreement-nonce uint u0)
(define-data-var installation-nonce uint u0)
(define-data-var maintenance-nonce uint u0)

;; Data Maps
(define-map towers
    uint
    {
        owner: principal,
        location: (string-ascii 200),
        height: uint,
        capacity: uint,
        available-space: uint,
        tower-type: (string-ascii 50),
        coordinates: (string-ascii 50),
        status: (string-ascii 20),
        structural-rating: (string-ascii 20),
        registered-at: uint
    }
)

(define-map agreements
    uint
    {
        tower-id: uint,
        carrier: principal,
        owner: principal,
        space-allocated: uint,
        monthly-fee: uint,
        start-date: uint,
        end-date: uint,
        status: (string-ascii 20),
        auto-renew: bool,
        created-at: uint
    }
)

(define-map installations
    uint
    {
        agreement-id: uint,
        tower-id: uint,
        carrier: principal,
        equipment-type: (string-ascii 50),
        equipment-weight: uint,
        power-requirement: uint,
        installation-date: uint,
        status: (string-ascii 20),
        height-position: uint
    }
)

(define-map maintenance-records
    uint
    {
        tower-id: uint,
        maintenance-type: (string-ascii 50),
        description: (string-ascii 200),
        performed-by: principal,
        service-date: uint,
        cost: uint,
        next-service-date: uint,
        status: (string-ascii 20)
    }
)

(define-map tower-owners principal (list 50 uint))
(define-map carrier-agreements principal (list 100 uint))
(define-map tower-agreements uint (list 50 uint))
(define-map agreement-installations uint (list 20 uint))
(define-map tower-maintenance uint (list 100 uint))

;; Read-only functions
(define-read-only (get-tower (tower-id uint))
    (ok (map-get? towers tower-id))
)

(define-read-only (get-agreement (agreement-id uint))
    (ok (map-get? agreements agreement-id))
)

(define-read-only (get-installation (installation-id uint))
    (ok (map-get? installations installation-id))
)

(define-read-only (get-maintenance-record (maintenance-id uint))
    (ok (map-get? maintenance-records maintenance-id))
)

(define-read-only (get-owner-towers (owner principal))
    (ok (default-to (list) (map-get? tower-owners owner)))
)

(define-read-only (get-carrier-agreements (carrier principal))
    (ok (default-to (list) (map-get? carrier-agreements carrier)))
)

(define-read-only (get-tower-agreements-list (tower-id uint))
    (ok (default-to (list) (map-get? tower-agreements tower-id)))
)

(define-read-only (get-tower-maintenance-list (tower-id uint))
    (ok (default-to (list) (map-get? tower-maintenance tower-id)))
)

(define-read-only (get-tower-nonce)
    (ok (var-get tower-nonce))
)

;; Public functions

;; Register tower
(define-public (register-tower
    (location (string-ascii 200))
    (height uint)
    (capacity uint)
    (tower-type (string-ascii 50))
    (coordinates (string-ascii 50))
    (structural-rating (string-ascii 20)))
    (let
        (
            (tower-id (+ (var-get tower-nonce) u1))
        )
        (asserts! (> height u0) err-invalid-params)
        (asserts! (> capacity u0) err-invalid-params)
        
        (map-set towers tower-id {
            owner: tx-sender,
            location: location,
            height: height,
            capacity: capacity,
            available-space: capacity,
            tower-type: tower-type,
            coordinates: coordinates,
            status: "active",
            structural-rating: structural-rating,
            registered-at: block-height
        })
        
        (map-set tower-owners tx-sender
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? tower-owners tx-sender)) tower-id)
                u50)))
        
        (var-set tower-nonce tower-id)
        (ok tower-id)
    )
)

;; Create sharing agreement
(define-public (create-agreement
    (tower-id uint)
    (carrier principal)
    (space-allocated uint)
    (monthly-fee uint)
    (duration uint)
    (auto-renew bool))
    (let
        (
            (tower-data (unwrap! (map-get? towers tower-id) err-not-found))
            (agreement-id (+ (var-get agreement-nonce) u1))
            (end-date (+ block-height duration))
        )
        (asserts! (is-eq tx-sender (get owner tower-data)) err-unauthorized)
        (asserts! (>= (get available-space tower-data) space-allocated) err-insufficient-space)
        (asserts! (> space-allocated u0) err-invalid-params)
        (asserts! (> monthly-fee u0) err-invalid-params)
        
        (map-set agreements agreement-id {
            tower-id: tower-id,
            carrier: carrier,
            owner: tx-sender,
            space-allocated: space-allocated,
            monthly-fee: monthly-fee,
            start-date: block-height,
            end-date: end-date,
            status: "active",
            auto-renew: auto-renew,
            created-at: block-height
        })
        
        (map-set towers tower-id (merge tower-data {
            available-space: (- (get available-space tower-data) space-allocated)
        }))
        
        (map-set carrier-agreements carrier
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? carrier-agreements carrier)) agreement-id)
                u100)))
        
        (map-set tower-agreements tower-id
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? tower-agreements tower-id)) agreement-id)
                u50)))
        
        (var-set agreement-nonce agreement-id)
        (ok agreement-id)
    )
)

;; Schedule installation
(define-public (schedule-installation
    (agreement-id uint)
    (equipment-type (string-ascii 50))
    (equipment-weight uint)
    (power-requirement uint)
    (height-position uint))
    (let
        (
            (agreement-data (unwrap! (map-get? agreements agreement-id) err-not-found))
            (installation-id (+ (var-get installation-nonce) u1))
        )
        (asserts! (is-eq tx-sender (get carrier agreement-data)) err-unauthorized)
        (asserts! (is-eq (get status agreement-data) "active") err-invalid-status)
        
        (map-set installations installation-id {
            agreement-id: agreement-id,
            tower-id: (get tower-id agreement-data),
            carrier: tx-sender,
            equipment-type: equipment-type,
            equipment-weight: equipment-weight,
            power-requirement: power-requirement,
            installation-date: block-height,
            status: "scheduled",
            height-position: height-position
        })
        
        (map-set agreement-installations agreement-id
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? agreement-installations agreement-id)) installation-id)
                u20)))
        
        (var-set installation-nonce installation-id)
        (ok installation-id)
    )
)

;; Complete installation
(define-public (complete-installation (installation-id uint))
    (let
        (
            (installation-data (unwrap! (map-get? installations installation-id) err-not-found))
            (agreement-data (unwrap! (map-get? agreements (get agreement-id installation-data)) err-not-found))
            (tower-data (unwrap! (map-get? towers (get tower-id installation-data)) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get owner tower-data))
                     (is-eq tx-sender (get carrier installation-data))) err-unauthorized)
        (asserts! (is-eq (get status installation-data) "scheduled") err-invalid-status)
        
        (map-set installations installation-id (merge installation-data {
            status: "completed"
        }))
        
        (ok true)
    )
)

;; Schedule maintenance
(define-public (schedule-maintenance
    (tower-id uint)
    (maintenance-type (string-ascii 50))
    (description (string-ascii 200))
    (cost uint)
    (next-service-date uint))
    (let
        (
            (tower-data (unwrap! (map-get? towers tower-id) err-not-found))
            (maintenance-id (+ (var-get maintenance-nonce) u1))
        )
        (asserts! (is-eq tx-sender (get owner tower-data)) err-unauthorized)
        
        (map-set maintenance-records maintenance-id {
            tower-id: tower-id,
            maintenance-type: maintenance-type,
            description: description,
            performed-by: tx-sender,
            service-date: block-height,
            cost: cost,
            next-service-date: next-service-date,
            status: "completed"
        })
        
        (map-set tower-maintenance tower-id
            (unwrap-panic (as-max-len?
                (append (default-to (list) (map-get? tower-maintenance tower-id)) maintenance-id)
                u100)))
        
        (var-set maintenance-nonce maintenance-id)
        (ok maintenance-id)
    )
)

;; Terminate agreement
(define-public (terminate-agreement (agreement-id uint))
    (let
        (
            (agreement-data (unwrap! (map-get? agreements agreement-id) err-not-found))
            (tower-data (unwrap! (map-get? towers (get tower-id agreement-data)) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get owner agreement-data))
                     (is-eq tx-sender (get carrier agreement-data))) err-unauthorized)
        (asserts! (is-eq (get status agreement-data) "active") err-invalid-status)
        
        (map-set agreements agreement-id (merge agreement-data {
            status: "terminated"
        }))
        
        (map-set towers (get tower-id agreement-data) (merge tower-data {
            available-space: (+ (get available-space tower-data) (get space-allocated agreement-data))
        }))
        
        (ok true)
    )
)

;; Update tower status
(define-public (update-tower-status (tower-id uint) (status (string-ascii 20)))
    (let
        (
            (tower-data (unwrap! (map-get? towers tower-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner tower-data)) err-unauthorized)
        
        (map-set towers tower-id (merge tower-data {
            status: status
        }))
        
        (ok true)
    )
)

;; Renew agreement
(define-public (renew-agreement (agreement-id uint) (duration uint))
    (let
        (
            (agreement-data (unwrap! (map-get? agreements agreement-id) err-not-found))
        )
        (asserts! (or (is-eq tx-sender (get owner agreement-data))
                     (is-eq tx-sender (get carrier agreement-data))) err-unauthorized)
        (asserts! (> duration u0) err-invalid-params)
        
        (map-set agreements agreement-id (merge agreement-data {
            end-date: (+ (get end-date agreement-data) duration),
            status: "active"
        }))
        
        (ok true)
    )
)

;; Update structural rating
(define-public (update-structural-rating (tower-id uint) (rating (string-ascii 20)))
    (let
        (
            (tower-data (unwrap! (map-get? towers tower-id) err-not-found))
        )
        (asserts! (is-eq tx-sender (get owner tower-data)) err-unauthorized)
        
        (map-set towers tower-id (merge tower-data {
            structural-rating: rating
        }))
        
        (ok true)
    )
)

