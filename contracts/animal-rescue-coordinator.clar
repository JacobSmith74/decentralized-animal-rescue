;; Animal Rescue Coordinator Contract
;; Manages animal intake, health tracking, adopter screening, foster care, and volunteer coordination

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-unauthorized (err u103))
(define-constant err-invalid-status (err u104))
(define-constant err-not-available (err u105))

;; Animal status
(define-constant status-intake u1)
(define-constant status-foster u2)
(define-constant status-available u3)
(define-constant status-pending-adoption u4)
(define-constant status-adopted u5)

;; Data Variables
(define-data-var animal-counter uint u0)
(define-data-var adopter-counter uint u0)
(define-data-var foster-counter uint u0)
(define-data-var volunteer-counter uint u0)
(define-data-var application-counter uint u0)

;; Data Maps

;; Animal registry
(define-map animals
  { animal-id: uint }
  {
    name: (string-ascii 50),
    species: (string-ascii 30),
    breed: (string-ascii 50),
    age: uint,
    health-status: (string-ascii 100),
    status: uint,
    intake-date: uint,
    vet-records: (string-ascii 200),
    current-caretaker: principal,
    is-active: bool
  }
)

;; Adopter profiles
(define-map adopters
  { adopter-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    experience: (string-ascii 200),
    home-type: (string-ascii 50),
    registered-at: uint,
    is-approved: bool,
    adoptions-count: uint
  }
)

;; Foster profiles
(define-map fosters
  { foster-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    capacity: uint,
    current-animals: uint,
    experience: (string-ascii 200),
    registered-at: uint,
    is-verified: bool,
    animals-fostered: uint
  }
)

;; Volunteers
(define-map volunteers
  { volunteer-id: uint }
  {
    owner: principal,
    name: (string-ascii 100),
    skills: (string-ascii 200),
    registered-at: uint,
    is-verified: bool,
    hours-contributed: uint
  }
)

;; Adoption applications
(define-map applications
  { application-id: uint }
  {
    animal-id: uint,
    adopter-id: uint,
    applied-at: uint,
    status: (string-ascii 30),
    notes: (string-ascii 200)
  }
)

;; Veterinary records
(define-map vet-visits
  { visit-id: uint }
  {
    animal-id: uint,
    visit-date: uint,
    diagnosis: (string-ascii 200),
    treatment: (string-ascii 200),
    recorded-by: principal
  }
)

;; Education resources
(define-map resources
  { resource-id: uint }
  {
    title: (string-ascii 100),
    category: (string-ascii 50),
    description: (string-ascii 200),
    access-count: uint
  }
)

;; Principal mappings
(define-map principal-to-adopter
  { owner: principal }
  { adopter-id: uint }
)

(define-map principal-to-foster
  { owner: principal }
  { foster-id: uint }
)

;; Read-only functions

(define-read-only (get-animal (animal-id uint))
  (map-get? animals { animal-id: animal-id })
)

(define-read-only (get-adopter (adopter-id uint))
  (map-get? adopters { adopter-id: adopter-id })
)

(define-read-only (get-foster (foster-id uint))
  (map-get? fosters { foster-id: foster-id })
)

(define-read-only (get-volunteer (volunteer-id uint))
  (map-get? volunteers { volunteer-id: volunteer-id })
)

(define-read-only (get-application (application-id uint))
  (map-get? applications { application-id: application-id })
)

(define-read-only (is-animal-available (animal-id uint))
  (match (map-get? animals { animal-id: animal-id })
    animal (ok (is-eq (get status animal) status-available))
    (ok false)
  )
)

;; Public functions

;; Register animal
(define-public (register-animal (name (string-ascii 50)) (species (string-ascii 30)) 
                                (breed (string-ascii 50)) (age uint) (health-status (string-ascii 100)))
  (let
    (
      (new-animal-id (+ (var-get animal-counter) u1))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set animals
      { animal-id: new-animal-id }
      {
        name: name,
        species: species,
        breed: breed,
        age: age,
        health-status: health-status,
        status: status-intake,
        intake-date: stacks-block-height,
        vet-records: "",
        current-caretaker: tx-sender,
        is-active: true
      }
    )
    
    (var-set animal-counter new-animal-id)
    (ok new-animal-id)
  )
)

;; Register as adopter
(define-public (register-adopter (name (string-ascii 100)) (experience (string-ascii 200)) (home-type (string-ascii 50)))
  (let
    (
      (new-adopter-id (+ (var-get adopter-counter) u1))
    )
    (asserts! (is-none (map-get? principal-to-adopter { owner: tx-sender })) err-already-exists)
    
    (map-set adopters
      { adopter-id: new-adopter-id }
      {
        owner: tx-sender,
        name: name,
        experience: experience,
        home-type: home-type,
        registered-at: stacks-block-height,
        is-approved: false,
        adoptions-count: u0
      }
    )
    
    (map-set principal-to-adopter
      { owner: tx-sender }
      { adopter-id: new-adopter-id }
    )
    
    (var-set adopter-counter new-adopter-id)
    (ok new-adopter-id)
  )
)

;; Register as foster
(define-public (register-foster (name (string-ascii 100)) (capacity uint) (experience (string-ascii 200)))
  (let
    (
      (new-foster-id (+ (var-get foster-counter) u1))
    )
    (asserts! (is-none (map-get? principal-to-foster { owner: tx-sender })) err-already-exists)
    
    (map-set fosters
      { foster-id: new-foster-id }
      {
        owner: tx-sender,
        name: name,
        capacity: capacity,
        current-animals: u0,
        experience: experience,
        registered-at: stacks-block-height,
        is-verified: false,
        animals-fostered: u0
      }
    )
    
    (map-set principal-to-foster
      { owner: tx-sender }
      { foster-id: new-foster-id }
    )
    
    (var-set foster-counter new-foster-id)
    (ok new-foster-id)
  )
)

;; Register as volunteer
(define-public (register-volunteer (name (string-ascii 100)) (skills (string-ascii 200)))
  (let
    (
      (new-volunteer-id (+ (var-get volunteer-counter) u1))
    )
    (map-set volunteers
      { volunteer-id: new-volunteer-id }
      {
        owner: tx-sender,
        name: name,
        skills: skills,
        registered-at: stacks-block-height,
        is-verified: false,
        hours-contributed: u0
      }
    )
    
    (var-set volunteer-counter new-volunteer-id)
    (ok new-volunteer-id)
  )
)

;; Submit adoption application
(define-public (apply-for-adoption (animal-id uint))
  (let
    (
      (animal (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
      (adopter-mapping (unwrap! (map-get? principal-to-adopter { owner: tx-sender }) err-unauthorized))
      (adopter (unwrap! (map-get? adopters { adopter-id: (get adopter-id adopter-mapping) }) err-not-found))
      (new-application-id (+ (var-get application-counter) u1))
    )
    (asserts! (get is-approved adopter) err-unauthorized)
    (asserts! (is-eq (get status animal) status-available) err-not-available)
    
    (map-set applications
      { application-id: new-application-id }
      {
        animal-id: animal-id,
        adopter-id: (get adopter-id adopter-mapping),
        applied-at: stacks-block-height,
        status: "pending",
        notes: ""
      }
    )
    
    (map-set animals
      { animal-id: animal-id }
      (merge animal { status: status-pending-adoption })
    )
    
    (var-set application-counter new-application-id)
    (ok new-application-id)
  )
)

;; Approve adoption (owner only)
(define-public (approve-adoption (application-id uint))
  (let
    (
      (application (unwrap! (map-get? applications { application-id: application-id }) err-not-found))
      (animal (unwrap! (map-get? animals { animal-id: (get animal-id application) }) err-not-found))
      (adopter (unwrap! (map-get? adopters { adopter-id: (get adopter-id application) }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set applications
      { application-id: application-id }
      (merge application { status: "approved" })
    )
    
    (map-set animals
      { animal-id: (get animal-id application) }
      (merge animal { status: status-adopted, current-caretaker: (get owner adopter) })
    )
    
    (map-set adopters
      { adopter-id: (get adopter-id application) }
      (merge adopter { adoptions-count: (+ (get adoptions-count adopter) u1) })
    )
    
    (ok true)
  )
)

;; Assign to foster
(define-public (assign-to-foster (animal-id uint) (foster-id uint))
  (let
    (
      (animal (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
      (foster (unwrap! (map-get? fosters { foster-id: foster-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (get is-verified foster) err-unauthorized)
    (asserts! (< (get current-animals foster) (get capacity foster)) err-invalid-status)
    
    (map-set animals
      { animal-id: animal-id }
      (merge animal { status: status-foster, current-caretaker: (get owner foster) })
    )
    
    (map-set fosters
      { foster-id: foster-id }
      (merge foster { 
        current-animals: (+ (get current-animals foster) u1),
        animals-fostered: (+ (get animals-fostered foster) u1)
      })
    )
    
    (ok true)
  )
)

;; Update health status
(define-public (update-health-status (animal-id uint) (health-status (string-ascii 100)))
  (let
    (
      (animal (unwrap! (map-get? animals { animal-id: animal-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set animals
      { animal-id: animal-id }
      (merge animal { health-status: health-status })
    )
    (ok true)
  )
)

;; Approve adopter (owner only)
(define-public (approve-adopter (adopter-id uint))
  (let
    (
      (adopter (unwrap! (map-get? adopters { adopter-id: adopter-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set adopters
      { adopter-id: adopter-id }
      (merge adopter { is-approved: true })
    )
    (ok true)
  )
)

;; Verify foster (owner only)
(define-public (verify-foster (foster-id uint))
  (let
    (
      (foster (unwrap! (map-get? fosters { foster-id: foster-id }) err-not-found))
    )
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    
    (map-set fosters
      { foster-id: foster-id }
      (merge foster { is-verified: true })
    )
    (ok true)
  )
)
