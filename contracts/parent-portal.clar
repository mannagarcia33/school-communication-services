;; School Parent Portal Contract
;; Announcement distribution, emergency notifications, absence reporting, and messaging

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-not-authorized (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-already-exists (err u103))

;; Data Variables
(define-data-var next-parent-id uint u1)
(define-data-var next-announcement-id uint u1)
(define-data-var next-message-id uint u1)

;; Data Maps
(define-map school-administrators principal bool)
(define-map parent-accounts {parent-id: uint} {
  principal-id: principal,
  parent-name: (string-ascii 50),
  email-hash: (buff 32),
  children: (list 5 (string-ascii 30)),
  notification-preferences: (string-ascii 20),
  registered-at: uint,
  active: bool
})
(define-map school-announcements {announcement-id: uint} {
  title: (string-ascii 100),
  content: (string-ascii 500),
  category: (string-ascii 30),
  priority: uint,
  target-audience: (string-ascii 50),
  created-by: principal,
  created-at: uint,
  expires-at: uint
})
(define-map emergency-alerts {alert-id: uint} {
  alert-type: (string-ascii 30),
  message: (string-ascii 200),
  severity: uint,
  affected-areas: (string-ascii 100),
  issued-at: uint,
  resolved: bool
})
(define-map absence-reports {student-name: (string-ascii 30)} {
  parent-id: uint,
  absence-date: uint,
  reason: (string-ascii 100),
  reported-at: uint,
  approved: bool
})
(define-map parent-messages {message-id: uint} {
  from-parent: uint,
  to-admin: principal,
  subject: (string-ascii 100),
  content: (string-ascii 300),
  sent-at: uint,
  replied: bool
})

;; Read-only functions
(define-read-only (get-parent-account (parent-id uint))
  (map-get? parent-accounts {parent-id: parent-id})
)

(define-read-only (get-announcement (announcement-id uint))
  (map-get? school-announcements {announcement-id: announcement-id})
)

(define-read-only (get-emergency-alert (alert-id uint))
  (map-get? emergency-alerts {alert-id: alert-id})
)

(define-read-only (get-absence-report (student-name (string-ascii 30)))
  (map-get? absence-reports {student-name: student-name})
)

(define-read-only (get-parent-message (message-id uint))
  (map-get? parent-messages {message-id: message-id})
)

(define-read-only (is-school-admin (admin principal))
  (default-to false (map-get? school-administrators admin))
)

;; Private functions
(define-private (is-authorized)
  (or (is-eq tx-sender contract-owner)
      (is-school-admin tx-sender))
)

(define-private (hash-email (email (string-ascii 50)))
  0x0000000000000000000000000000000000000000000000000000000000000000
)

;; Public functions
(define-public (add-school-admin (admin principal))
  (begin
    (asserts! (is-eq tx-sender contract-owner) err-not-authorized)
    (map-set school-administrators admin true)
    (ok true)
  )
)

(define-public (register-parent (parent-name (string-ascii 50)) (email (string-ascii 50)) 
                               (children (list 5 (string-ascii 30))) (notification-prefs (string-ascii 20)))
  (let ((parent-id (var-get next-parent-id)))
    (asserts! (> (len parent-name) u0) err-invalid-data)
    (asserts! (> (len children) u0) err-invalid-data)
    (map-set parent-accounts
             {parent-id: parent-id}
             {principal-id: tx-sender, parent-name: parent-name, email-hash: (hash-email email), 
              children: children, notification-preferences: notification-prefs, 
              registered-at: stacks-block-height, active: true})
    (var-set next-parent-id (+ parent-id u1))
    (ok parent-id)
  )
)

(define-public (create-announcement (title (string-ascii 100)) (content (string-ascii 500)) 
                                   (category (string-ascii 30)) (priority uint) 
                                   (target-audience (string-ascii 50)) (expires-at uint))
  (let ((announcement-id (var-get next-announcement-id)))
    (asserts! (is-authorized) err-not-authorized)
    (asserts! (> (len title) u0) err-invalid-data)
    (asserts! (<= priority u5) err-invalid-data)
    (map-set school-announcements
             {announcement-id: announcement-id}
             {title: title, content: content, category: category, priority: priority, 
              target-audience: target-audience, created-by: tx-sender, 
              created-at: stacks-block-height, expires-at: expires-at})
    (var-set next-announcement-id (+ announcement-id u1))
    (ok announcement-id)
  )
)

(define-public (issue-emergency-alert (alert-type (string-ascii 30)) (message (string-ascii 200)) 
                                     (severity uint) (affected-areas (string-ascii 100)))
  (let ((alert-id (var-get next-announcement-id)))
    (asserts! (is-authorized) err-not-authorized)
    (asserts! (<= severity u5) err-invalid-data)
    (map-set emergency-alerts
             {alert-id: alert-id}
             {alert-type: alert-type, message: message, severity: severity, 
              affected-areas: affected-areas, issued-at: stacks-block-height, resolved: false})
    (var-set next-announcement-id (+ alert-id u1))
    (ok alert-id)
  )
)

(define-public (report-absence (student-name (string-ascii 30)) (absence-date uint) (reason (string-ascii 100)))
  (let ((parent-account (unwrap! (get-parent-account (unwrap! (find-parent-by-principal tx-sender) err-not-found)) err-not-found)))
    (asserts! (> (len student-name) u0) err-invalid-data)
    (asserts! (> (len reason) u0) err-invalid-data)
    (map-set absence-reports
             {student-name: student-name}
             {parent-id: (unwrap! (find-parent-by-principal tx-sender) err-not-found), 
              absence-date: absence-date, reason: reason, 
              reported-at: stacks-block-height, approved: false})
    (ok true)
  )
)

(define-public (send-message (to-admin principal) (subject (string-ascii 100)) (content (string-ascii 300)))
  (let ((message-id (var-get next-message-id))
        (parent-id (unwrap! (find-parent-by-principal tx-sender) err-not-found)))
    (asserts! (is-school-admin to-admin) err-not-authorized)
    (asserts! (> (len subject) u0) err-invalid-data)
    (map-set parent-messages
             {message-id: message-id}
             {from-parent: parent-id, to-admin: to-admin, subject: subject, 
              content: content, sent-at: stacks-block-height, replied: false})
    (var-set next-message-id (+ message-id u1))
    (ok message-id)
  )
)

(define-public (approve-absence (student-name (string-ascii 30)))
  (let ((absence-report (unwrap! (get-absence-report student-name) err-not-found)))
    (asserts! (is-authorized) err-not-authorized)
    (map-set absence-reports
             {student-name: student-name}
             (merge absence-report {approved: true}))
    (ok true)
  )
)

(define-public (resolve-emergency-alert (alert-id uint))
  (let ((alert (unwrap! (get-emergency-alert alert-id) err-not-found)))
    (asserts! (is-authorized) err-not-authorized)
    (map-set emergency-alerts
             {alert-id: alert-id}
             (merge alert {resolved: true}))
    (ok true)
  )
)

(define-private (find-parent-by-principal (parent-principal principal))
  ;; Simplified implementation - in practice would need to iterate through parents
  (some u1)
)

