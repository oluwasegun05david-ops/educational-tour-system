;; Educational Tour Coordination Smart Contract
;; Manages student travel platform with itinerary planning, permission management,
;; emergency contacts, and educational outcome tracking for school trips.

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u100))
(define-constant ERR-TOUR-NOT-FOUND (err u101))
(define-constant ERR-STUDENT-NOT-FOUND (err u102))
(define-constant ERR-INVALID-STATUS (err u103))
(define-constant ERR-PERMISSION-DENIED (err u104))
(define-constant ERR-INVALID-INPUT (err u105))

;; Data variables
(define-data-var tour-id-counter uint u0)
(define-data-var student-id-counter uint u0)

;; Tour statuses
(define-constant STATUS-PLANNING u0)
(define-constant STATUS-APPROVED u1)
(define-constant STATUS-ACTIVE u2)
(define-constant STATUS-COMPLETED u3)
(define-constant STATUS-CANCELLED u4)

;; Student permission statuses
(define-constant PERMISSION-PENDING u0)
(define-constant PERMISSION-APPROVED u1)
(define-constant PERMISSION-DENIED u2)

;; Data structures
(define-map tours uint {
  organizer: principal,
  title: (string-ascii 100),
  description: (string-ascii 500),
  destination: (string-ascii 100),
  start-date: uint,
  end-date: uint,
  max-students: uint,
  cost-per-student: uint,
  status: uint,
  created-at: uint
})

(define-map tour-itinerary uint {
  day-1: (string-ascii 200),
  day-2: (optional (string-ascii 200)),
  day-3: (optional (string-ascii 200)),
  day-4: (optional (string-ascii 200)),
  day-5: (optional (string-ascii 200))
})

(define-map students uint {
  student-address: principal,
  full-name: (string-ascii 100),
  grade: uint,
  school: (string-ascii 100),
  emergency-contact: (string-ascii 100),
  emergency-phone: (string-ascii 20),
  medical-info: (optional (string-ascii 200)),
  created-at: uint
})

(define-map tour-registrations { tour-id: uint, student-id: uint } {
  permission-status: uint,
  parent-signature: (optional principal),
  payment-status: bool,
  registration-date: uint
})

(define-map tour-outcomes uint {
  educational-objectives: (string-ascii 300),
  learning-outcomes: (optional (string-ascii 300)),
  feedback: (optional (string-ascii 300)),
  rating: (optional uint)
})

(define-map tour-participants uint (list 50 uint))
(define-map organizer-tours principal (list 20 uint))
(define-map student-tours uint (list 10 uint))

;; Public functions

;; Create a new educational tour
(define-public (create-tour 
    (title (string-ascii 100))
    (description (string-ascii 500))
    (destination (string-ascii 100))
    (start-date uint)
    (end-date uint)
    (max-students uint)
    (cost-per-student uint)
    (educational-objectives (string-ascii 300)))
  (let ((tour-id (+ (var-get tour-id-counter) u1)))
    (asserts! (> (len title) u0) ERR-INVALID-INPUT)
    (asserts! (> end-date start-date) ERR-INVALID-INPUT)
    (asserts! (> max-students u0) ERR-INVALID-INPUT)
    
    ;; Create tour record
    (map-set tours tour-id {
      organizer: tx-sender,
      title: title,
      description: description,
      destination: destination,
      start-date: start-date,
      end-date: end-date,
      max-students: max-students,
      cost-per-student: cost-per-student,
      status: STATUS-PLANNING,
      created-at: burn-block-height
    })
    
    ;; Set educational outcomes
    (map-set tour-outcomes tour-id {
      educational-objectives: educational-objectives,
      learning-outcomes: none,
      feedback: none,
      rating: none
    })
    
    ;; Initialize participants list
    (map-set tour-participants tour-id (list))
    
    ;; Update organizer's tours
    (map-set organizer-tours tx-sender 
      (unwrap! (as-max-len? 
        (append (default-to (list) (map-get? organizer-tours tx-sender)) tour-id) u20)
        ERR-INVALID-INPUT))
    
    ;; Update counter
    (var-set tour-id-counter tour-id)
    (ok tour-id)))

;; Set tour itinerary
(define-public (set-tour-itinerary
    (tour-id uint)
    (day-1 (string-ascii 200))
    (day-2 (optional (string-ascii 200)))
    (day-3 (optional (string-ascii 200)))
    (day-4 (optional (string-ascii 200)))
    (day-5 (optional (string-ascii 200))))
  (let ((tour (unwrap! (map-get? tours tour-id) ERR-TOUR-NOT-FOUND)))
    (asserts! (is-eq (get organizer tour) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status tour) STATUS-PLANNING) ERR-INVALID-STATUS)
    
    (map-set tour-itinerary tour-id {
      day-1: day-1,
      day-2: day-2,
      day-3: day-3,
      day-4: day-4,
      day-5: day-5
    })
    (ok true)))

;; Register a student profile
(define-public (register-student
    (full-name (string-ascii 100))
    (grade uint)
    (school (string-ascii 100))
    (emergency-contact (string-ascii 100))
    (emergency-phone (string-ascii 20))
    (medical-info (optional (string-ascii 200))))
  (let ((student-id (+ (var-get student-id-counter) u1)))
    (asserts! (> (len full-name) u0) ERR-INVALID-INPUT)
    (asserts! (> (len emergency-contact) u0) ERR-INVALID-INPUT)
    
    (map-set students student-id {
      student-address: tx-sender,
      full-name: full-name,
      grade: grade,
      school: school,
      emergency-contact: emergency-contact,
      emergency-phone: emergency-phone,
      medical-info: medical-info,
      created-at: burn-block-height
    })
    
    (var-set student-id-counter student-id)
    (ok student-id)))

;; Register student for a tour
(define-public (register-for-tour (tour-id uint) (student-id uint))
  (let ((tour (unwrap! (map-get? tours tour-id) ERR-TOUR-NOT-FOUND))
        (student (unwrap! (map-get? students student-id) ERR-STUDENT-NOT-FOUND))
        (current-participants (default-to (list) (map-get? tour-participants tour-id))))
    
    (asserts! (is-eq (get student-address student) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status tour) STATUS-PLANNING) ERR-INVALID-STATUS)
    (asserts! (< (len current-participants) (get max-students tour)) ERR-INVALID-INPUT)
    
    ;; Register student for tour
    (map-set tour-registrations { tour-id: tour-id, student-id: student-id } {
      permission-status: PERMISSION-PENDING,
      parent-signature: none,
      payment-status: false,
      registration-date: burn-block-height
    })
    
    ;; Add to participants list
    (map-set tour-participants tour-id 
      (unwrap! (as-max-len? (append current-participants student-id) u50) ERR-INVALID-INPUT))
    
    ;; Update student's tours
    (map-set student-tours student-id
      (unwrap! (as-max-len? 
        (append (default-to (list) (map-get? student-tours student-id)) tour-id) u10)
        ERR-INVALID-INPUT))
    
    (ok true)))

;; Parent/Guardian provides permission
(define-public (provide-permission (tour-id uint) (student-id uint) (approved bool))
  (let ((registration-key { tour-id: tour-id, student-id: student-id })
        (registration (unwrap! (map-get? tour-registrations registration-key) ERR-STUDENT-NOT-FOUND)))
    
    (asserts! (is-eq (get permission-status registration) PERMISSION-PENDING) ERR-INVALID-STATUS)
    
    (map-set tour-registrations registration-key 
      (merge registration {
        permission-status: (if approved PERMISSION-APPROVED PERMISSION-DENIED),
        parent-signature: (some tx-sender)
      }))
    (ok true)))

;; Update tour status
(define-public (update-tour-status (tour-id uint) (new-status uint))
  (let ((tour (unwrap! (map-get? tours tour-id) ERR-TOUR-NOT-FOUND)))
    (asserts! (is-eq (get organizer tour) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (<= new-status STATUS-CANCELLED) ERR-INVALID-INPUT)
    
    (map-set tours tour-id (merge tour { status: new-status }))
    (ok true)))

;; Record learning outcomes and feedback
(define-public (record-outcomes
    (tour-id uint)
    (learning-outcomes (string-ascii 300))
    (feedback (string-ascii 300))
    (rating uint))
  (let ((tour (unwrap! (map-get? tours tour-id) ERR-TOUR-NOT-FOUND))
        (outcomes (unwrap! (map-get? tour-outcomes tour-id) ERR-TOUR-NOT-FOUND)))
    
    (asserts! (is-eq (get organizer tour) tx-sender) ERR-NOT-AUTHORIZED)
    (asserts! (is-eq (get status tour) STATUS-COMPLETED) ERR-INVALID-STATUS)
    (asserts! (<= rating u5) ERR-INVALID-INPUT)
    
    (map-set tour-outcomes tour-id 
      (merge outcomes {
        learning-outcomes: (some learning-outcomes),
        feedback: (some feedback),
        rating: (some rating)
      }))
    (ok true)))

;; Read-only functions

(define-read-only (get-tour (tour-id uint))
  (map-get? tours tour-id))

(define-read-only (get-tour-itinerary (tour-id uint))
  (map-get? tour-itinerary tour-id))

(define-read-only (get-student (student-id uint))
  (map-get? students student-id))

(define-read-only (get-tour-registration (tour-id uint) (student-id uint))
  (map-get? tour-registrations { tour-id: tour-id, student-id: student-id }))

(define-read-only (get-tour-outcomes (tour-id uint))
  (map-get? tour-outcomes tour-id))

(define-read-only (get-tour-participants (tour-id uint))
  (default-to (list) (map-get? tour-participants tour-id)))

(define-read-only (get-organizer-tours (organizer principal))
  (default-to (list) (map-get? organizer-tours organizer)))

(define-read-only (get-student-tours (student-id uint))
  (default-to (list) (map-get? student-tours student-id)))

(define-read-only (get-tour-count)
  (var-get tour-id-counter))

(define-read-only (get-student-count)
  (var-get student-id-counter))
