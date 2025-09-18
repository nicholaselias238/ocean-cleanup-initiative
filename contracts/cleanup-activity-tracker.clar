;; Cleanup Activity Tracker Contract
;; Manages ocean cleanup activities, GPS verification, waste tracking, and volunteer coordination

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u300))
(define-constant ERR_VOLUNTEER_NOT_FOUND (err u301))
(define-constant ERR_EVENT_NOT_FOUND (err u302))
(define-constant ERR_INVALID_COORDINATES (err u303))
(define-constant ERR_ALREADY_REGISTERED (err u304))
(define-constant ERR_EVENT_COMPLETED (err u305))
(define-constant ERR_INVALID_WASTE_DATA (err u306))
(define-constant ERR_INSUFFICIENT_VERIFICATION (err u307))

;; Waste type constants
(define-constant PLASTIC_BOTTLES u1)
(define-constant PLASTIC_BAGS u2)
(define-constant FISHING_GEAR u3)
(define-constant MICROPLASTICS u4)
(define-constant OTHER_DEBRIS u5)

;; Data Variables
(define-data-var next-volunteer-id uint u1)
(define-data-var next-event-id uint u1)
(define-data-var next-activity-id uint u1)
(define-data-var next-assessment-id uint u1)
(define-data-var total-waste-collected uint u0)
(define-data-var total-events-completed uint u0)

;; Data Maps
(define-map volunteer-registry
  { volunteer-id: uint }
  {
    volunteer-address: principal,
    name: (string-ascii 100),
    location: (string-ascii 100),
    experience-level: (string-ascii 20),
    total-cleanups: uint,
    total-waste-collected: uint,
    registration-block: uint,
    is-active: bool,
    achievements: (list 10 (string-ascii 50))
  }
)

(define-map volunteer-by-address
  { volunteer-address: principal }
  { volunteer-id: uint }
)

(define-map cleanup-events
  { event-id: uint }
  {
    organizer: principal,
    event-name: (string-ascii 150),
    description: (string-ascii 400),
    location-name: (string-ascii 100),
    gps-latitude: int,
    gps-longitude: int,
    start-time: uint,
    end-time: uint,
    max-participants: uint,
    current-participants: uint,
    event-status: (string-ascii 20),
    total-waste-target: uint,
    actual-waste-collected: uint
  }
)

(define-map cleanup-activities
  { activity-id: uint }
  {
    event-id: uint,
    volunteer-id: uint,
    start-time: uint,
    end-time: uint,
    gps-latitude: int,
    gps-longitude: int,
    waste-collected: uint,
    waste-breakdown: (list 10 { waste-type: uint, quantity: uint }),
    photos-submitted: uint,
    verification-status: (string-ascii 20),
    verified-by: (optional principal),
    activity-notes: (string-ascii 300)
  }
)

(define-map event-participants
  { event-id: uint, volunteer-id: uint }
  {
    registration-time: uint,
    participation-confirmed: bool,
    role: (string-ascii 30),
    attendance-verified: bool
  }
)

(define-map waste-documentation
  { activity-id: uint, waste-type: uint }
  {
    quantity-kg: uint,
    photo-hash: (string-ascii 64),
    disposal-method: (string-ascii 50),
    recycling-potential: bool,
    documentation-time: uint
  }
)

(define-map environmental-assessments
  { assessment-id: uint }
  {
    event-id: uint,
    assessor: principal,
    before-photos: (list 5 (string-ascii 64)),
    after-photos: (list 5 (string-ascii 64)),
    water-quality-score: uint,
    marine-life-impact: (string-ascii 20),
    habitat-condition: (string-ascii 20),
    assessment-notes: (string-ascii 400),
    assessment-time: uint
  }
)

(define-map volunteer-achievements
  { volunteer-id: uint, achievement-type: (string-ascii 50) }
  {
    earned-date: uint,
    criteria-met: (string-ascii 200),
    verified-by: principal
  }
)

(define-map gps-verifications
  { activity-id: uint }
  {
    submitted-location: { latitude: int, longitude: int },
    verified-location: { latitude: int, longitude: int },
    accuracy-meters: uint,
    verification-time: uint,
    verification-method: (string-ascii 30)
  }
)

;; Helper Functions
(define-private (get-volunteer-id-by-address (volunteer-address principal))
  (match (map-get? volunteer-by-address { volunteer-address: volunteer-address })
    volunteer-data (some (get volunteer-id volunteer-data))
    none
  )
)

(define-private (is-valid-coordinates (latitude int) (longitude int))
  (and 
    (and (>= latitude -90000000) (<= latitude 90000000))
    (and (>= longitude -180000000) (<= longitude 180000000))
  )
)

(define-private (calculate-distance (lat1 int) (lon1 int) (lat2 int) (lon2 int))
  ;; Simplified distance calculation for GPS verification
  ;; Returns distance in meters (approximated)
  (let 
    (
      (lat-diff (if (> lat1 lat2) (- lat1 lat2) (- lat2 lat1)))
      (lon-diff (if (> lon1 lon2) (- lon1 lon2) (- lon2 lon1)))
    )
    (+ (* lat-diff 111) (* lon-diff 111)) ;; Rough meters conversion
  )
)

;; Public Functions

;; Register volunteer
(define-public (register-volunteer
  (name (string-ascii 100))
  (location (string-ascii 100))
  (experience-level (string-ascii 20))
)
  (let 
    (
      (volunteer-id (var-get next-volunteer-id))
      (volunteer-address tx-sender)
    )
    (asserts! (is-none (get-volunteer-id-by-address volunteer-address)) ERR_ALREADY_REGISTERED)
    
    (map-set volunteer-registry
      { volunteer-id: volunteer-id }
      {
        volunteer-address: volunteer-address,
        name: name,
        location: location,
        experience-level: experience-level,
        total-cleanups: u0,
        total-waste-collected: u0,
        registration-block: burn-block-height,
        is-active: true,
        achievements: (list)
      }
    )
    
    (map-set volunteer-by-address
      { volunteer-address: volunteer-address }
      { volunteer-id: volunteer-id }
    )
    
    (var-set next-volunteer-id (+ volunteer-id u1))
    (ok volunteer-id)
  )
)

;; Create cleanup event
(define-public (create-cleanup-event
  (event-name (string-ascii 150))
  (description (string-ascii 400))
  (location-name (string-ascii 100))
  (gps-latitude int)
  (gps-longitude int)
  (start-time uint)
  (end-time uint)
  (max-participants uint)
  (waste-target uint)
)
  (let 
    (
      (event-id (var-get next-event-id))
      (organizer tx-sender)
    )
    (asserts! (is-valid-coordinates gps-latitude gps-longitude) ERR_INVALID_COORDINATES)
    (asserts! (< start-time end-time) ERR_INVALID_WASTE_DATA)
    (asserts! (> max-participants u0) ERR_INVALID_WASTE_DATA)
    
    (map-set cleanup-events
      { event-id: event-id }
      {
        organizer: organizer,
        event-name: event-name,
        description: description,
        location-name: location-name,
        gps-latitude: gps-latitude,
        gps-longitude: gps-longitude,
        start-time: start-time,
        end-time: end-time,
        max-participants: max-participants,
        current-participants: u0,
        event-status: "PLANNED",
        total-waste-target: waste-target,
        actual-waste-collected: u0
      }
    )
    
    (var-set next-event-id (+ event-id u1))
    (ok event-id)
  )
)

;; Register for event
(define-public (register-for-event
  (event-id uint)
  (role (string-ascii 30))
)
  (let 
    (
      (volunteer-address tx-sender)
    )
    (match (get-volunteer-id-by-address volunteer-address)
      volunteer-id
      (begin
        (asserts! (is-some (map-get? cleanup-events { event-id: event-id })) ERR_EVENT_NOT_FOUND)
        
        ;; Check if event has space
        (match (map-get? cleanup-events { event-id: event-id })
          event-data
          (begin
            (asserts! (< (get current-participants event-data) (get max-participants event-data)) ERR_EVENT_COMPLETED)
            
            (map-set event-participants
              { event-id: event-id, volunteer-id: volunteer-id }
              {
                registration-time: burn-block-height,
                participation-confirmed: false,
                role: role,
                attendance-verified: false
              }
            )
            
            ;; Update participant count
            (map-set cleanup-events
              { event-id: event-id }
              (merge event-data { current-participants: (+ (get current-participants event-data) u1) })
            )
            
            (ok true)
          )
          ERR_EVENT_NOT_FOUND
        )
      )
      ERR_VOLUNTEER_NOT_FOUND
    )
  )
)

;; Submit cleanup activity
(define-public (submit-cleanup-activity
  (event-id uint)
  (start-time uint)
  (end-time uint)
  (gps-latitude int)
  (gps-longitude int)
  (waste-collected uint)
  (waste-breakdown (list 10 { waste-type: uint, quantity: uint }))
  (photos-submitted uint)
  (activity-notes (string-ascii 300))
)
  (let 
    (
      (activity-id (var-get next-activity-id))
      (volunteer-address tx-sender)
    )
    (match (get-volunteer-id-by-address volunteer-address)
      volunteer-id
      (begin
        (asserts! (is-some (map-get? cleanup-events { event-id: event-id })) ERR_EVENT_NOT_FOUND)
        (asserts! (is-valid-coordinates gps-latitude gps-longitude) ERR_INVALID_COORDINATES)
        (asserts! (< start-time end-time) ERR_INVALID_WASTE_DATA)
        (asserts! (> waste-collected u0) ERR_INVALID_WASTE_DATA)
        
        ;; Verify participant is registered for event
        (asserts! (is-some (map-get? event-participants { event-id: event-id, volunteer-id: volunteer-id })) ERR_NOT_AUTHORIZED)
        
        (map-set cleanup-activities
          { activity-id: activity-id }
          {
            event-id: event-id,
            volunteer-id: volunteer-id,
            start-time: start-time,
            end-time: end-time,
            gps-latitude: gps-latitude,
            gps-longitude: gps-longitude,
            waste-collected: waste-collected,
            waste-breakdown: waste-breakdown,
            photos-submitted: photos-submitted,
            verification-status: "PENDING",
            verified-by: none,
            activity-notes: activity-notes
          }
        )
        
        ;; Update volunteer stats
        (match (map-get? volunteer-registry { volunteer-id: volunteer-id })
          volunteer-data
          (map-set volunteer-registry
            { volunteer-id: volunteer-id }
            (merge volunteer-data 
              {
                total-cleanups: (+ (get total-cleanups volunteer-data) u1),
                total-waste-collected: (+ (get total-waste-collected volunteer-data) waste-collected)
              }
            )
          )
          false
        )
        
        ;; Update global stats
        (var-set total-waste-collected (+ (var-get total-waste-collected) waste-collected))
        (var-set next-activity-id (+ activity-id u1))
        
        (ok activity-id)
      )
      ERR_VOLUNTEER_NOT_FOUND
    )
  )
)

;; Verify cleanup activity (by authorized verifiers)
(define-public (verify-cleanup-activity
  (activity-id uint)
  (verification-status (string-ascii 20))
  (verified-coordinates { latitude: int, longitude: int })
)
  (begin
    ;; Only contract owner or designated verifiers can verify
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? cleanup-activities { activity-id: activity-id })) ERR_EVENT_NOT_FOUND)
    
    (match (map-get? cleanup-activities { activity-id: activity-id })
      activity-data
      (begin
        (map-set cleanup-activities
          { activity-id: activity-id }
          (merge activity-data 
            {
              verification-status: verification-status,
              verified-by: (some tx-sender)
            }
          )
        )
        
        ;; Record GPS verification
        (map-set gps-verifications
          { activity-id: activity-id }
          {
            submitted-location: { latitude: (get gps-latitude activity-data), longitude: (get gps-longitude activity-data) },
            verified-location: verified-coordinates,
            accuracy-meters: (to-uint (calculate-distance 
              (get gps-latitude activity-data) 
              (get gps-longitude activity-data)
              (get latitude verified-coordinates)
              (get longitude verified-coordinates)
            )),
            verification-time: burn-block-height,
            verification-method: "MANUAL"
          }
        )
        
        (ok true)
      )
      ERR_EVENT_NOT_FOUND
    )
  )
)

;; Submit environmental assessment
(define-public (submit-environmental-assessment
  (event-id uint)
  (before-photos (list 5 (string-ascii 64)))
  (after-photos (list 5 (string-ascii 64)))
  (water-quality-score uint)
  (marine-life-impact (string-ascii 20))
  (habitat-condition (string-ascii 20))
  (assessment-notes (string-ascii 400))
)
  (let 
    (
      (assessment-id (var-get next-assessment-id))
      (assessor tx-sender)
    )
    (asserts! (is-some (map-get? cleanup-events { event-id: event-id })) ERR_EVENT_NOT_FOUND)
    (asserts! (and (>= water-quality-score u1) (<= water-quality-score u10)) ERR_INVALID_WASTE_DATA)
    
    (map-set environmental-assessments
      { assessment-id: assessment-id }
      {
        event-id: event-id,
        assessor: assessor,
        before-photos: before-photos,
        after-photos: after-photos,
        water-quality-score: water-quality-score,
        marine-life-impact: marine-life-impact,
        habitat-condition: habitat-condition,
        assessment-notes: assessment-notes,
        assessment-time: burn-block-height
      }
    )
    
    (var-set next-assessment-id (+ assessment-id u1))
    (ok assessment-id)
  )
)

;; Complete cleanup event
(define-public (complete-cleanup-event (event-id uint))
  (match (map-get? cleanup-events { event-id: event-id })
    event-data
    (begin
      (asserts! (is-eq (get organizer event-data) tx-sender) ERR_NOT_AUTHORIZED)
      
      (map-set cleanup-events
        { event-id: event-id }
        (merge event-data { event-status: "COMPLETED" })
      )
      
      (var-set total-events-completed (+ (var-get total-events-completed) u1))
      (ok true)
    )
    ERR_EVENT_NOT_FOUND
  )
)

;; Award achievement to volunteer
(define-public (award-achievement
  (volunteer-id uint)
  (achievement-type (string-ascii 50))
  (criteria-met (string-ascii 200))
)
  (begin
    (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_NOT_AUTHORIZED)
    (asserts! (is-some (map-get? volunteer-registry { volunteer-id: volunteer-id })) ERR_VOLUNTEER_NOT_FOUND)
    
    (map-set volunteer-achievements
      { volunteer-id: volunteer-id, achievement-type: achievement-type }
      {
        earned-date: burn-block-height,
        criteria-met: criteria-met,
        verified-by: tx-sender
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get volunteer profile
(define-read-only (get-volunteer-profile (volunteer-id uint))
  (map-get? volunteer-registry { volunteer-id: volunteer-id })
)

;; Get volunteer by address
(define-read-only (get-volunteer-by-address (volunteer-address principal))
  (match (get-volunteer-id-by-address volunteer-address)
    volunteer-id (get-volunteer-profile volunteer-id)
    none
  )
)

;; Get cleanup event
(define-read-only (get-cleanup-event (event-id uint))
  (map-get? cleanup-events { event-id: event-id })
)

;; Get cleanup activity
(define-read-only (get-cleanup-activity (activity-id uint))
  (map-get? cleanup-activities { activity-id: activity-id })
)

;; Get event participation
(define-read-only (get-event-participation (event-id uint) (volunteer-id uint))
  (map-get? event-participants { event-id: event-id, volunteer-id: volunteer-id })
)

;; Get waste documentation
(define-read-only (get-waste-documentation (activity-id uint) (waste-type uint))
  (map-get? waste-documentation { activity-id: activity-id, waste-type: waste-type })
)

;; Get environmental assessment
(define-read-only (get-environmental-assessment (assessment-id uint))
  (map-get? environmental-assessments { assessment-id: assessment-id })
)

;; Get volunteer achievement
(define-read-only (get-volunteer-achievement (volunteer-id uint) (achievement-type (string-ascii 50)))
  (map-get? volunteer-achievements { volunteer-id: volunteer-id, achievement-type: achievement-type })
)

;; Get GPS verification
(define-read-only (get-gps-verification (activity-id uint))
  (map-get? gps-verifications { activity-id: activity-id })
)

;; Get global statistics
(define-read-only (get-global-stats)
  {
    total-waste-collected: (var-get total-waste-collected),
    total-events-completed: (var-get total-events-completed),
    total-volunteers: (var-get next-volunteer-id),
    total-events: (var-get next-event-id),
    total-activities: (var-get next-activity-id)
  }
)

;; Get next IDs
(define-read-only (get-next-volunteer-id)
  (var-get next-volunteer-id)
)

(define-read-only (get-next-event-id)
  (var-get next-event-id)
)

(define-read-only (get-next-activity-id)
  (var-get next-activity-id)
)

;; title: cleanup-activity-tracker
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

