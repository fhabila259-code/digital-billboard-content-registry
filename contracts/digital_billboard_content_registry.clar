;; title: digital_billboard_content_registry
;; version: 1.0.0
;; summary: Smart contract for Digital Billboard Content Registry

(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u403))
(define-constant ERR-INVALID-INPUT (err u400))
(define-constant ERR-ALREADY-EXISTS (err u409))

(define-data-var next-content-id uint u1)
(define-data-var next-billboard-id uint u1)
(define-data-var contract-owner principal tx-sender)

(define-map billboards
  { billboard-id: uint }
  { owner: principal, location: (string-ascii 100), active: bool, created-at: uint }
)

(define-map content-registry
  { content-id: uint }
  { billboard-id: uint, creator: principal, title: (string-ascii 50), uri: (string-ascii 256), duration: uint, created-at: uint, active: bool }
)

(define-map billboard-content-list
  { billboard-id: uint, content-id: uint }
  { scheduled: bool }
)

(define-read-only (get-billboard (billboard-id uint))
  (map-get? billboards { billboard-id: billboard-id })
)

(define-read-only (get-content (content-id uint))
  (map-get? content-registry { content-id: content-id })
)

(define-read-only (is-content-on-billboard (billboard-id uint) (content-id uint))
  (map-get? billboard-content-list { billboard-id: billboard-id, content-id: content-id })
)

(define-public (register-billboard (location (string-ascii 100)))
  (let ((billboard-id (var-get next-billboard-id)))
    (if (is-eq (len location) u0)
      ERR-INVALID-INPUT
      (begin
        (map-set billboards
          { billboard-id: billboard-id }
          { owner: tx-sender, location: location, active: true, created-at: burn-block-height }
        )
        (var-set next-billboard-id (+ billboard-id u1))
        (ok billboard-id)
      )
    )
  )
)

(define-public (submit-content (billboard-id uint) (title (string-ascii 50)) (uri (string-ascii 256)) (duration uint))
  (let ((content-id (var-get next-content-id)))
    (match (map-get? billboards { billboard-id: billboard-id })
      billboard (if (and (> (len title) u0) (> (len uri) u0) (> duration u0))
        (begin
          (map-set content-registry
            { content-id: content-id }
            { billboard-id: billboard-id, creator: tx-sender, title: title, uri: uri, duration: duration, created-at: burn-block-height, active: true }
          )
          (map-set billboard-content-list
            { billboard-id: billboard-id, content-id: content-id }
            { scheduled: false }
          )
          (var-set next-content-id (+ content-id u1))
          (ok content-id)
        )
        ERR-INVALID-INPUT
      )
      ERR-NOT-FOUND
    )
  )
)

(define-public (schedule-content (content-id uint) (billboard-id uint))
  (match (map-get? content-registry { content-id: content-id })
    content (if (is-eq (get billboard-id content) billboard-id)
      (begin
        (map-set billboard-content-list
          { billboard-id: billboard-id, content-id: content-id }
          { scheduled: true }
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (deactivate-content (content-id uint))
  (match (map-get? content-registry { content-id: content-id })
    content (if (is-eq (get creator content) tx-sender)
      (let ((billboard-id (get billboard-id content)))
        (map-set content-registry
          { content-id: content-id }
          (merge content { active: false })
        )
        (map-set billboard-content-list
          { billboard-id: billboard-id, content-id: content-id }
          { scheduled: false }
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)

(define-public (deactivate-billboard (billboard-id uint))
  (match (map-get? billboards { billboard-id: billboard-id })
    billboard (if (is-eq (get owner billboard) tx-sender)
      (begin
        (map-set billboards
          { billboard-id: billboard-id }
          (merge billboard { active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
    ERR-NOT-FOUND
  )
)
