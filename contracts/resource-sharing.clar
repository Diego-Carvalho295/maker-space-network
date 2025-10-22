;; Resource Sharing Contract
;; Manages tool and equipment sharing among maker spaces with booking, maintenance coordination,
;; project collaboration, knowledge sharing, skill development workshops, and quality assurance

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-unauthorized (err u102))
(define-constant err-already-exists (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-booking-conflict (err u105))
(define-constant err-invalid-input (err u106))

;; Data Variables
(define-data-var tool-nonce uint u0)
(define-data-var booking-nonce uint u0)
(define-data-var project-nonce uint u0)
(define-data-var workshop-nonce uint u0)

;; Data Maps

;; Tool registry: tracks all tools and equipment in the network
(define-map tools
  { tool-id: uint }
  {
    owner: principal,
    name: (string-ascii 50),
    description: (string-ascii 200),
    location: (string-ascii 100),
    status: (string-ascii 20),
    hourly-rate: uint,
    last-maintenance: uint,
    active: bool
  }
)

;; Booking system: manages tool reservations
(define-map bookings
  { booking-id: uint }
  {
    tool-id: uint,
    borrower: principal,
    start-time: uint,
    end-time: uint,
    status: (string-ascii 20),
    total-cost: uint
  }
)

;; Project collaboration: tracks cross-location projects
(define-map projects
  { project-id: uint }
  {
    creator: principal,
    title: (string-ascii 100),
    description: (string-ascii 300),
    collaborators: (list 10 principal),
    status: (string-ascii 20),
    created-at: uint
  }
)

;; Skill development workshops
(define-map workshops
  { workshop-id: uint }
  {
    organizer: principal,
    title: (string-ascii 100),
    description: (string-ascii 200),
    location: (string-ascii 100),
    max-participants: uint,
    participant-count: uint,
    scheduled-time: uint,
    status: (string-ascii 20)
  }
)

;; Workshop participants
(define-map workshop-participants
  { workshop-id: uint, participant: principal }
  { registered-at: uint }
)

;; Quality and safety records
(define-map safety-records
  { tool-id: uint }
  {
    last-inspection: uint,
    inspector: principal,
    passed: bool,
    notes: (string-ascii 200)
  }
)

;; Read-only functions

(define-read-only (get-tool (tool-id uint))
  (map-get? tools { tool-id: tool-id })
)

(define-read-only (get-booking (booking-id uint))
  (map-get? bookings { booking-id: booking-id })
)

(define-read-only (get-project (project-id uint))
  (map-get? projects { project-id: project-id })
)

(define-read-only (get-workshop (workshop-id uint))
  (map-get? workshops { workshop-id: workshop-id })
)

(define-read-only (get-safety-record (tool-id uint))
  (map-get? safety-records { tool-id: tool-id })
)

(define-read-only (get-tool-count)
  (ok (var-get tool-nonce))
)

(define-read-only (get-booking-count)
  (ok (var-get booking-nonce))
)

(define-read-only (get-project-count)
  (ok (var-get project-nonce))
)

(define-read-only (get-workshop-count)
  (ok (var-get workshop-nonce))
)

;; Public functions

;; Register a new tool or equipment
(define-public (register-tool (name (string-ascii 50)) (description (string-ascii 200)) 
                              (location (string-ascii 100)) (hourly-rate uint))
  (let
    (
      (tool-id (+ (var-get tool-nonce) u1))
    )
    (asserts! (> (len name) u0) err-invalid-input)
    (asserts! (> (len location) u0) err-invalid-input)
    (map-set tools
      { tool-id: tool-id }
      {
        owner: tx-sender,
        name: name,
        description: description,
        location: location,
        status: "available",
        hourly-rate: hourly-rate,
        last-maintenance: stacks-block-height,
        active: true
      }
    )
    (var-set tool-nonce tool-id)
    (ok tool-id)
  )
)

;; Update tool status
(define-public (update-tool-status (tool-id uint) (new-status (string-ascii 20)))
  (let
    (
      (tool (unwrap! (map-get? tools { tool-id: tool-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner tool)) err-unauthorized)
    (map-set tools
      { tool-id: tool-id }
      (merge tool { status: new-status })
    )
    (ok true)
  )
)

;; Create a booking for a tool
(define-public (create-booking (tool-id uint) (start-time uint) (end-time uint))
  (let
    (
      (tool (unwrap! (map-get? tools { tool-id: tool-id }) err-not-found))
      (booking-id (+ (var-get booking-nonce) u1))
      (duration (- end-time start-time))
      (total-cost (* duration (get hourly-rate tool)))
    )
    (asserts! (get active tool) err-invalid-status)
    (asserts! (is-eq (get status tool) "available") err-booking-conflict)
    (asserts! (> end-time start-time) err-invalid-input)
    (map-set bookings
      { booking-id: booking-id }
      {
        tool-id: tool-id,
        borrower: tx-sender,
        start-time: start-time,
        end-time: end-time,
        status: "pending",
        total-cost: total-cost
      }
    )
    (var-set booking-nonce booking-id)
    (ok booking-id)
  )
)

;; Confirm a booking
(define-public (confirm-booking (booking-id uint))
  (let
    (
      (booking (unwrap! (map-get? bookings { booking-id: booking-id }) err-not-found))
      (tool (unwrap! (map-get? tools { tool-id: (get tool-id booking) }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner tool)) err-unauthorized)
    (map-set bookings
      { booking-id: booking-id }
      (merge booking { status: "confirmed" })
    )
    (ok true)
  )
)

;; Create a collaborative project
(define-public (create-project (title (string-ascii 100)) (description (string-ascii 300)))
  (let
    (
      (project-id (+ (var-get project-nonce) u1))
    )
    (asserts! (> (len title) u0) err-invalid-input)
    (map-set projects
      { project-id: project-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        collaborators: (list tx-sender),
        status: "active",
        created-at: stacks-block-height
      }
    )
    (var-set project-nonce project-id)
    (ok project-id)
  )
)

;; Update project status
(define-public (update-project-status (project-id uint) (new-status (string-ascii 20)))
  (let
    (
      (project (unwrap! (map-get? projects { project-id: project-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get creator project)) err-unauthorized)
    (map-set projects
      { project-id: project-id }
      (merge project { status: new-status })
    )
    (ok true)
  )
)

;; Create a skill development workshop
(define-public (create-workshop (title (string-ascii 100)) (description (string-ascii 200))
                                (location (string-ascii 100)) (max-participants uint) 
                                (scheduled-time uint))
  (let
    (
      (workshop-id (+ (var-get workshop-nonce) u1))
    )
    (asserts! (> (len title) u0) err-invalid-input)
    (asserts! (> max-participants u0) err-invalid-input)
    (map-set workshops
      { workshop-id: workshop-id }
      {
        organizer: tx-sender,
        title: title,
        description: description,
        location: location,
        max-participants: max-participants,
        participant-count: u0,
        scheduled-time: scheduled-time,
        status: "open"
      }
    )
    (var-set workshop-nonce workshop-id)
    (ok workshop-id)
  )
)

;; Register for a workshop
(define-public (register-for-workshop (workshop-id uint))
  (let
    (
      (workshop (unwrap! (map-get? workshops { workshop-id: workshop-id }) err-not-found))
    )
    (asserts! (is-eq (get status workshop) "open") err-invalid-status)
    (asserts! (< (get participant-count workshop) (get max-participants workshop)) err-invalid-status)
    (asserts! (is-none (map-get? workshop-participants { workshop-id: workshop-id, participant: tx-sender })) 
              err-already-exists)
    (map-set workshop-participants
      { workshop-id: workshop-id, participant: tx-sender }
      { registered-at: stacks-block-height }
    )
    (map-set workshops
      { workshop-id: workshop-id }
      (merge workshop { participant-count: (+ (get participant-count workshop) u1) })
    )
    (ok true)
  )
)

;; Record safety inspection
(define-public (record-safety-inspection (tool-id uint) (passed bool) (notes (string-ascii 200)))
  (let
    (
      (tool (unwrap! (map-get? tools { tool-id: tool-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner tool)) err-unauthorized)
    (map-set safety-records
      { tool-id: tool-id }
      {
        last-inspection: stacks-block-height,
        inspector: tx-sender,
        passed: passed,
        notes: notes
      }
    )
    (map-set tools
      { tool-id: tool-id }
      (merge tool { last-maintenance: stacks-block-height })
    )
    (ok true)
  )
)

;; Update tool maintenance record
(define-public (update-maintenance (tool-id uint))
  (let
    (
      (tool (unwrap! (map-get? tools { tool-id: tool-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender (get owner tool)) err-unauthorized)
    (map-set tools
      { tool-id: tool-id }
      (merge tool { last-maintenance: stacks-block-height })
    )
    (ok true)
  )
)

;; title: resource-sharing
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

