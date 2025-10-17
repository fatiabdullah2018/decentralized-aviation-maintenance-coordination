;; Maintenance Compliance Tracker Contract
;; Track aircraft maintenance compliance and regulatory requirements, manage inspection schedules,
;; coordinate certification processes, ensure safety standards, and maintain airworthiness

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u500))
(define-constant err-not-found (err u501))
(define-constant err-unauthorized (err u502))
(define-constant err-invalid-data (err u503))
(define-constant err-overdue-maintenance (err u504))
(define-constant err-certification-expired (err u505))

;; Data Variables
(define-data-var aircraft-id-nonce uint u0)
(define-data-var inspection-id-nonce uint u0)
(define-data-var certification-id-nonce uint u0)
(define-data-var maintenance-event-id-nonce uint u0)

;; Maintenance Check Type Constants
(define-constant check-line u1)        ;; Daily/Transit checks
(define-constant check-a u2)           ;; A-Check (400-600 flight hours)
(define-constant check-b u3)           ;; B-Check (6-8 months)
(define-constant check-c u4)           ;; C-Check (18-24 months)
(define-constant check-d u5)           ;; D-Check/Heavy (5-10 years)
(define-constant check-special u6)     ;; Special inspections

;; Regulatory Authority Constants
(define-constant authority-faa u1)     ;; Federal Aviation Administration
(define-constant authority-easa u2)    ;; European Aviation Safety Agency
(define-constant authority-icao u3)    ;; International Civil Aviation Organization
(define-constant authority-caac u4)    ;; Civil Aviation Administration of China

;; Compliance Status Constants
(define-constant status-compliant u1)
(define-constant status-due-soon u2)
(define-constant status-overdue u3)
(define-constant status-grounded u4)

;; Data Maps
(define-map aircraft-registry
  { aircraft-id: uint }
  {
    tail-number: (string-ascii 20),
    aircraft-type: (string-ascii 50),
    manufacturer: (string-ascii 50),
    model: (string-ascii 50),
    serial-number: (string-ascii 30),
    owner-operator: (string-ascii 100),
    registration-authority: uint,
    airworthiness-certificate: (string-ascii 30),
    certificate-expiry: uint,
    total-flight-hours: uint,
    total-cycles: uint,
    last-major-inspection: uint,
    compliance-status: uint
  }
)

(define-map maintenance-schedules
  { aircraft-id: uint, check-type: uint }
  {
    interval-hours: uint,
    interval-cycles: uint,
    interval-days: uint,
    last-performed-date: uint,
    last-performed-hours: uint,
    last-performed-cycles: uint,
    next-due-date: uint,
    next-due-hours: uint,
    next-due-cycles: uint,
    tolerance-hours: uint,
    mandatory: bool
  }
)

(define-map inspection-records
  { inspection-id: uint }
  {
    aircraft-id: uint,
    check-type: uint,
    inspection-date: uint,
    flight-hours-at-inspection: uint,
    cycles-at-inspection: uint,
    inspector-license: (string-ascii 30),
    inspection-station: (string-ascii 100),
    findings-count: uint,
    defects-found: uint,
    corrective-actions: (string-ascii 500),
    next-inspection-due: uint,
    signed-off: bool,
    regulatory-approval: bool
  }
)

(define-map airworthiness-directives
  { aircraft-id: uint, ad-number: (string-ascii 30) }
  {
    ad-title: (string-ascii 200),
    effective-date: uint,
    compliance-deadline: uint,
    compliance-method: (string-ascii 300),
    recurring: bool,
    recurring-interval: uint,
    completed: bool,
    completion-date: uint,
    completion-method: (string-ascii 200),
    next-action-required: uint
  }
)

(define-map service-bulletins
  { aircraft-id: uint, sb-number: (string-ascii 30) }
  {
    sb-title: (string-ascii 200),
    issue-date: uint,
    priority: uint,
    mandatory: bool,
    affected-components: (string-ascii 300),
    estimated-manhours: uint,
    implemented: bool,
    implementation-date: uint,
    implementation-cost: uint
  }
)

(define-map regulatory-certifications
  { certification-id: uint }
  {
    aircraft-id: uint,
    authority: uint,
    certificate-type: (string-ascii 50),
    certificate-number: (string-ascii 30),
    issue-date: uint,
    expiry-date: uint,
    renewal-required: bool,
    renewal-application-date: uint,
    valid: bool,
    conditions: (string-ascii 300)
  }
)

(define-map maintenance-events
  { event-id: uint }
  {
    aircraft-id: uint,
    event-type: (string-ascii 50),
    event-date: uint,
    maintenance-provider: (string-ascii 100),
    work-description: (string-ascii 400),
    manhours-required: uint,
    parts-replaced: (string-ascii 300),
    cost: uint,
    downtime-hours: uint,
    approved-by: (string-ascii 50),
    return-to-service: bool
  }
)

(define-map authorized-inspectors
  { inspector: principal }
  {
    license-number: (string-ascii 30),
    authorization-type: (string-ascii 50),
    certified-aircraft-types: (string-ascii 200),
    authority: uint,
    license-expiry: uint,
    active: bool
  }
)

(define-map maintenance-providers
  { provider-id: uint }
  {
    name: (string-ascii 100),
    certification-number: (string-ascii 30),
    services-offered: (string-ascii 300),
    authorized-aircraft-types: (string-ascii 200),
    location: (string-ascii 100),
    contact-info: (string-ascii 200),
    rating: uint,
    active: bool
  }
)

(define-map compliance-alerts
  { aircraft-id: uint, alert-type: uint }
  {
    alert-message: (string-ascii 300),
    severity: uint,
    due-date: uint,
    generated-date: uint,
    acknowledged: bool,
    resolved: bool
  }
)

;; Public Functions

;; Register aircraft in the system
(define-public (register-aircraft
  (tail-number (string-ascii 20))
  (aircraft-type (string-ascii 50))
  (manufacturer (string-ascii 50))
  (model (string-ascii 50))
  (serial-number (string-ascii 30))
  (owner-operator (string-ascii 100))
  (registration-authority uint)
  (airworthiness-certificate (string-ascii 30))
  (certificate-expiry uint))
  (let
    ((new-aircraft-id (+ (var-get aircraft-id-nonce) u1)))
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (asserts! (and (>= registration-authority authority-faa) (<= registration-authority authority-caac)) err-invalid-data)
    (map-set aircraft-registry
      { aircraft-id: new-aircraft-id }
      {
        tail-number: tail-number,
        aircraft-type: aircraft-type,
        manufacturer: manufacturer,
        model: model,
        serial-number: serial-number,
        owner-operator: owner-operator,
        registration-authority: registration-authority,
        airworthiness-certificate: airworthiness-certificate,
        certificate-expiry: certificate-expiry,
        total-flight-hours: u0,
        total-cycles: u0,
        last-major-inspection: stacks-block-height,
        compliance-status: status-compliant
      }
    )
    (var-set aircraft-id-nonce new-aircraft-id)
    (ok new-aircraft-id)
  )
)

;; Set maintenance schedule for aircraft
(define-public (set-maintenance-schedule
  (aircraft-id uint)
  (check-type uint)
  (interval-hours uint)
  (interval-cycles uint)
  (interval-days uint)
  (tolerance-hours uint)
  (mandatory bool))
  (let
    ((aircraft-data (unwrap! (map-get? aircraft-registry { aircraft-id: aircraft-id }) err-not-found)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (asserts! (and (>= check-type check-line) (<= check-type check-special)) err-invalid-data)
    (map-set maintenance-schedules
      { aircraft-id: aircraft-id, check-type: check-type }
      {
        interval-hours: interval-hours,
        interval-cycles: interval-cycles,
        interval-days: interval-days,
        last-performed-date: stacks-block-height,
        last-performed-hours: (get total-flight-hours aircraft-data),
        last-performed-cycles: (get total-cycles aircraft-data),
        next-due-date: (+ stacks-block-height interval-days),
        next-due-hours: (+ (get total-flight-hours aircraft-data) interval-hours),
        next-due-cycles: (+ (get total-cycles aircraft-data) interval-cycles),
        tolerance-hours: tolerance-hours,
        mandatory: mandatory
      }
    )
    (ok true)
  )
)

;; Record maintenance inspection
(define-public (record-inspection
  (aircraft-id uint)
  (check-type uint)
  (flight-hours-at-inspection uint)
  (cycles-at-inspection uint)
  (inspector-license (string-ascii 30))
  (inspection-station (string-ascii 100))
  (findings-count uint)
  (defects-found uint)
  (corrective-actions (string-ascii 500))
  (next-inspection-due uint))
  (let
    ((new-inspection-id (+ (var-get inspection-id-nonce) u1)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (map-set inspection-records
      { inspection-id: new-inspection-id }
      {
        aircraft-id: aircraft-id,
        check-type: check-type,
        inspection-date: stacks-block-height,
        flight-hours-at-inspection: flight-hours-at-inspection,
        cycles-at-inspection: cycles-at-inspection,
        inspector-license: inspector-license,
        inspection-station: inspection-station,
        findings-count: findings-count,
        defects-found: defects-found,
        corrective-actions: corrective-actions,
        next-inspection-due: next-inspection-due,
        signed-off: (is-eq defects-found u0),
        regulatory-approval: false
      }
    )
    (update-aircraft-maintenance-status aircraft-id flight-hours-at-inspection cycles-at-inspection)
    (var-set inspection-id-nonce new-inspection-id)
    (ok new-inspection-id)
  )
)

;; Record airworthiness directive compliance
(define-public (record-ad-compliance
  (aircraft-id uint)
  (ad-number (string-ascii 30))
  (ad-title (string-ascii 200))
  (effective-date uint)
  (compliance-deadline uint)
  (compliance-method (string-ascii 300))
  (recurring bool)
  (recurring-interval uint))
  (let
    ((aircraft-data (unwrap! (map-get? aircraft-registry { aircraft-id: aircraft-id }) err-not-found)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (map-set airworthiness-directives
      { aircraft-id: aircraft-id, ad-number: ad-number }
      {
        ad-title: ad-title,
        effective-date: effective-date,
        compliance-deadline: compliance-deadline,
        compliance-method: compliance-method,
        recurring: recurring,
        recurring-interval: recurring-interval,
        completed: false,
        completion-date: u0,
        completion-method: "",
        next-action-required: compliance-deadline
      }
    )
    (ok true)
  )
)

;; Complete AD compliance
(define-public (complete-ad-compliance
  (aircraft-id uint)
  (ad-number (string-ascii 30))
  (completion-method (string-ascii 200)))
  (let
    ((ad-data (unwrap! (map-get? airworthiness-directives { aircraft-id: aircraft-id, ad-number: ad-number }) err-not-found)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (map-set airworthiness-directives
      { aircraft-id: aircraft-id, ad-number: ad-number }
      (merge ad-data {
        completed: true,
        completion-date: stacks-block-height,
        completion-method: completion-method,
        next-action-required: (if (get recurring ad-data)
                                  (+ stacks-block-height (get recurring-interval ad-data))
                                  u0)
      })
    )
    (ok true)
  )
)

;; Issue regulatory certification
(define-public (issue-certification
  (aircraft-id uint)
  (authority uint)
  (certificate-type (string-ascii 50))
  (certificate-number (string-ascii 30))
  (expiry-date uint)
  (conditions (string-ascii 300)))
  (let
    ((new-certification-id (+ (var-get certification-id-nonce) u1)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (map-set regulatory-certifications
      { certification-id: new-certification-id }
      {
        aircraft-id: aircraft-id,
        authority: authority,
        certificate-type: certificate-type,
        certificate-number: certificate-number,
        issue-date: stacks-block-height,
        expiry-date: expiry-date,
        renewal-required: true,
        renewal-application-date: u0,
        valid: true,
        conditions: conditions
      }
    )
    (var-set certification-id-nonce new-certification-id)
    (ok new-certification-id)
  )
)

;; Record maintenance event
(define-public (record-maintenance-event
  (aircraft-id uint)
  (event-type (string-ascii 50))
  (maintenance-provider (string-ascii 100))
  (work-description (string-ascii 400))
  (manhours-required uint)
  (parts-replaced (string-ascii 300))
  (cost uint)
  (downtime-hours uint)
  (approved-by (string-ascii 50)))
  (let
    ((new-event-id (+ (var-get maintenance-event-id-nonce) u1)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (map-set maintenance-events
      { event-id: new-event-id }
      {
        aircraft-id: aircraft-id,
        event-type: event-type,
        event-date: stacks-block-height,
        maintenance-provider: maintenance-provider,
        work-description: work-description,
        manhours-required: manhours-required,
        parts-replaced: parts-replaced,
        cost: cost,
        downtime-hours: downtime-hours,
        approved-by: approved-by,
        return-to-service: false
      }
    )
    (var-set maintenance-event-id-nonce new-event-id)
    (ok new-event-id)
  )
)

;; Authorize inspector
(define-public (authorize-inspector
  (inspector principal)
  (license-number (string-ascii 30))
  (authorization-type (string-ascii 50))
  (certified-aircraft-types (string-ascii 200))
  (authority uint)
  (license-expiry uint))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-owner-only)
    (map-set authorized-inspectors
      { inspector: inspector }
      {
        license-number: license-number,
        authorization-type: authorization-type,
        certified-aircraft-types: certified-aircraft-types,
        authority: authority,
        license-expiry: license-expiry,
        active: true
      }
    )
    (ok true)
  )
)

;; Generate compliance alert
(define-public (generate-compliance-alert
  (aircraft-id uint)
  (alert-type uint)
  (alert-message (string-ascii 300))
  (severity uint)
  (due-date uint))
  (let
    ((aircraft-data (unwrap! (map-get? aircraft-registry { aircraft-id: aircraft-id }) err-not-found)))
    (asserts! (is-authorized-inspector tx-sender) err-unauthorized)
    (map-set compliance-alerts
      { aircraft-id: aircraft-id, alert-type: alert-type }
      {
        alert-message: alert-message,
        severity: severity,
        due-date: due-date,
        generated-date: stacks-block-height,
        acknowledged: false,
        resolved: false
      }
    )
    (ok true)
  )
)

;; Read-only Functions

;; Get aircraft details
(define-read-only (get-aircraft-details (aircraft-id uint))
  (map-get? aircraft-registry { aircraft-id: aircraft-id })
)

;; Get maintenance schedule
(define-read-only (get-maintenance-schedule (aircraft-id uint) (check-type uint))
  (map-get? maintenance-schedules { aircraft-id: aircraft-id, check-type: check-type })
)

;; Get inspection record
(define-read-only (get-inspection-record (inspection-id uint))
  (map-get? inspection-records { inspection-id: inspection-id })
)

;; Get AD compliance status
(define-read-only (get-ad-compliance (aircraft-id uint) (ad-number (string-ascii 30)))
  (map-get? airworthiness-directives { aircraft-id: aircraft-id, ad-number: ad-number })
)

;; Get regulatory certification
(define-read-only (get-certification (certification-id uint))
  (map-get? regulatory-certifications { certification-id: certification-id })
)

;; Get maintenance event
(define-read-only (get-maintenance-event (event-id uint))
  (map-get? maintenance-events { event-id: event-id })
)

;; Check if inspector is authorized
(define-read-only (is-authorized-inspector (inspector principal))
  (default-to false (get active (map-get? authorized-inspectors { inspector: inspector })))
)

;; Get compliance alerts
(define-read-only (get-compliance-alerts (aircraft-id uint) (alert-type uint))
  (map-get? compliance-alerts { aircraft-id: aircraft-id, alert-type: alert-type })
)

;; Check maintenance due status
(define-read-only (check-maintenance-due (aircraft-id uint) (check-type uint))
  (match (map-get? maintenance-schedules { aircraft-id: aircraft-id, check-type: check-type })
    schedule-data
    (let
      ((next-due-date (get next-due-date schedule-data))
       (current-block stacks-block-height))
      (if (<= next-due-date current-block)
          status-overdue
          (if (<= next-due-date (+ current-block u720)) ;; 30 days warning
              status-due-soon
              status-compliant
          )
      )
    )
    status-compliant
  )
)

;; Get aircraft compliance status
(define-read-only (get-aircraft-compliance-status (aircraft-id uint))
  (match (map-get? aircraft-registry { aircraft-id: aircraft-id })
    aircraft-data
    {
      compliance-status: (get compliance-status aircraft-data),
      certificate-valid: (> (get certificate-expiry aircraft-data) stacks-block-height),
      last-inspection: (get last-major-inspection aircraft-data),
      total-hours: (get total-flight-hours aircraft-data),
      total-cycles: (get total-cycles aircraft-data)
    }
    { compliance-status: u0, certificate-valid: false, last-inspection: u0, total-hours: u0, total-cycles: u0 }
  )
)

;; Private Functions

;; Update aircraft maintenance status
(define-private (update-aircraft-maintenance-status (aircraft-id uint) (flight-hours uint) (cycles uint))
  (match (map-get? aircraft-registry { aircraft-id: aircraft-id })
    aircraft-data
    (begin
      (map-set aircraft-registry
        { aircraft-id: aircraft-id }
        (merge aircraft-data {
          total-flight-hours: flight-hours,
          total-cycles: cycles,
          last-major-inspection: stacks-block-height
        })
      )
      true
    )
    false
  )
)

