;; Field Trip Coordination Smart Contract
;; Manages educational outing platform with permission slips, payment collection, emergency contacts, and liability tracking

;; Constants
(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-OWNER-ONLY (err u100))
(define-constant ERR-NOT-FOUND (err u101))
(define-constant ERR-UNAUTHORIZED (err u102))
(define-constant ERR-ALREADY-EXISTS (err u103))
(define-constant ERR-INVALID-AMOUNT (err u104))
(define-constant ERR-PAYMENT-NOT-FOUND (err u105))
(define-constant ERR-TRIP-NOT-ACTIVE (err u106))

;; Data Variables
(define-data-var next-trip-id uint u1)
(define-data-var next-student-id uint u1)

;; Data Maps
(define-map field-trips uint {
  organizer: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  destination: (string-ascii 100),
  trip-date: uint,
  cost-per-student: uint,
  max-students: uint,
  current-students: uint,
  is-active: bool
})

(define-map students uint {
  guardian: principal,
  student-name: (string-ascii 50),
  grade: uint,
  emergency-contact: (string-ascii 100),
  emergency-phone: (string-ascii 20),
  medical-info: (string-ascii 200),
  created-at: uint
})

(define-map permission-slips {
  trip-id: uint,
  student-id: uint
} {
  guardian-signature: (string-ascii 100),
  liability-acknowledged: bool,
  special-instructions: (string-ascii 200),
  signed-at: uint
})

(define-map trip-registrations {
  trip-id: uint,
  student-id: uint
} {
  payment-amount: uint,
  payment-status: (string-ascii 20),
  registered-at: uint
})

(define-map emergency-contacts uint {
  student-id: uint,
  contact-name: (string-ascii 50),
  relationship: (string-ascii 30),
  phone: (string-ascii 20),
  alternate-phone: (string-ascii 20),
  address: (string-ascii 200)
})

;; Private Functions
(define-private (is-contract-owner)
  (is-eq tx-sender CONTRACT-OWNER)
)

(define-private (is-guardian-of-student (student-id uint) (guardian principal))
  (match (map-get? students student-id)
    student-data (is-eq (get guardian student-data) guardian)
    false
  )
)

(define-private (is-trip-organizer (trip-id uint) (organizer principal))
  (match (map-get? field-trips trip-id)
    trip-data (is-eq (get organizer trip-data) organizer)
    false
  )
)

;; Public Functions

;; Create a new field trip
(define-public (create-field-trip 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (destination (string-ascii 100))
    (trip-date uint)
    (cost-per-student uint)
    (max-students uint)
  )
  (let (
    (trip-id (var-get next-trip-id))
  )
    (map-set field-trips trip-id {
      organizer: tx-sender,
      title: title,
      description: description,
      destination: destination,
      trip-date: trip-date,
      cost-per-student: cost-per-student,
      max-students: max-students,
      current-students: u0,
      is-active: true
    })
    (var-set next-trip-id (+ trip-id u1))
    (ok trip-id)
  )
)

;; Register a student
(define-public (register-student
    (student-name (string-ascii 50))
    (grade uint)
    (emergency-contact (string-ascii 100))
    (emergency-phone (string-ascii 20))
    (medical-info (string-ascii 200))
  )
  (let (
    (student-id (var-get next-student-id))
  )
    (map-set students student-id {
      guardian: tx-sender,
      student-name: student-name,
      grade: grade,
      emergency-contact: emergency-contact,
      emergency-phone: emergency-phone,
      medical-info: medical-info,
      created-at: stacks-block-height
    })
    (var-set next-student-id (+ student-id u1))
    (ok student-id)
  )
)

;; Submit permission slip
(define-public (submit-permission-slip
    (trip-id uint)
    (student-id uint)
    (guardian-signature (string-ascii 100))
    (special-instructions (string-ascii 200))
  )
  (begin
    (asserts! (is-some (map-get? field-trips trip-id)) ERR-NOT-FOUND)
    (asserts! (is-some (map-get? students student-id)) ERR-NOT-FOUND)
    (asserts! (is-guardian-of-student student-id tx-sender) ERR-UNAUTHORIZED)
    
    (map-set permission-slips { trip-id: trip-id, student-id: student-id } {
      guardian-signature: guardian-signature,
      liability-acknowledged: true,
      special-instructions: special-instructions,
      signed-at: stacks-block-height
    })
    (ok true)
  )
)

;; Register student for trip and collect payment
(define-public (register-for-trip (trip-id uint) (student-id uint) (payment-amount uint))
  (let (
    (trip-data (unwrap! (map-get? field-trips trip-id) ERR-NOT-FOUND))
  )
    (asserts! (is-guardian-of-student student-id tx-sender) ERR-UNAUTHORIZED)
    (asserts! (get is-active trip-data) ERR-TRIP-NOT-ACTIVE)
    (asserts! (< (get current-students trip-data) (get max-students trip-data)) ERR-NOT-FOUND)
    (asserts! (>= payment-amount (get cost-per-student trip-data)) ERR-INVALID-AMOUNT)
    (asserts! (is-some (map-get? permission-slips { trip-id: trip-id, student-id: student-id })) ERR-NOT-FOUND)
    
    ;; Transfer payment to trip organizer
    (try! (stx-transfer? payment-amount tx-sender (get organizer trip-data)))
    
    ;; Record registration
    (map-set trip-registrations { trip-id: trip-id, student-id: student-id } {
      payment-amount: payment-amount,
      payment-status: "paid",
      registered-at: stacks-block-height
    })
    
    ;; Update trip student count
    (map-set field-trips trip-id (merge trip-data {
      current-students: (+ (get current-students trip-data) u1)
    }))
    
    (ok true)
  )
)

;; Add emergency contact for student
(define-public (add-emergency-contact
    (student-id uint)
    (contact-name (string-ascii 50))
    (relationship (string-ascii 30))
    (phone (string-ascii 20))
    (alternate-phone (string-ascii 20))
    (address (string-ascii 200))
  )
  (begin
    (asserts! (is-guardian-of-student student-id tx-sender) ERR-UNAUTHORIZED)
    
    (map-set emergency-contacts student-id {
      student-id: student-id,
      contact-name: contact-name,
      relationship: relationship,
      phone: phone,
      alternate-phone: alternate-phone,
      address: address
    })
    (ok true)
  )
)

;; Update trip status (organizer only)
(define-public (update-trip-status (trip-id uint) (is-active bool))
  (let (
    (trip-data (unwrap! (map-get? field-trips trip-id) ERR-NOT-FOUND))
  )
    (asserts! (is-trip-organizer trip-id tx-sender) ERR-UNAUTHORIZED)
    
    (map-set field-trips trip-id (merge trip-data { is-active: is-active }))
    (ok true)
  )
)

;; Read-only functions
(define-read-only (get-trip (trip-id uint))
  (map-get? field-trips trip-id)
)

(define-read-only (get-student (student-id uint))
  (map-get? students student-id)
)

(define-read-only (get-permission-slip (trip-id uint) (student-id uint))
  (map-get? permission-slips { trip-id: trip-id, student-id: student-id })
)

(define-read-only (get-trip-registration (trip-id uint) (student-id uint))
  (map-get? trip-registrations { trip-id: trip-id, student-id: student-id })
)

(define-read-only (get-emergency-contact (student-id uint))
  (map-get? emergency-contacts student-id)
)

(define-read-only (get-next-trip-id)
  (var-get next-trip-id)
)

(define-read-only (get-next-student-id)
  (var-get next-student-id)
)
