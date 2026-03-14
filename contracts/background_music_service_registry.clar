;; title: background_music_service_registry
;; version: 1.0.0
;; summary: Smart contract for Background Music Service Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u401)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)
(define-constant CONTRACT-OWNER tx-sender)

(define-map services { id: uint } { 
  name: (string-ascii 100),
  owner: principal,
  price-per-hour: uint,
  genre: (string-ascii 50),
  active: bool,
  created-at: uint
})

(define-map service-subscriptions { subscriber: principal, service-id: uint } {
  status: (string-ascii 20),
  subscribed-at: uint,
  last-payment: uint
})

(define-map service-ratings { service-id: uint, rater: principal } {
  rating: uint,
  review: (string-ascii 200),
  rated-at: uint
})

(define-data-var next-service-id uint u1)
(define-data-var total-revenue uint u0)

(define-public (register-service (name (string-ascii 100)) (genre (string-ascii 50)) (price-per-hour uint))
  (let ((service-id (var-get next-service-id)))
    (map-set services { id: service-id } {
      name: name,
      owner: tx-sender,
      price-per-hour: price-per-hour,
      genre: genre,
      active: true,
      created-at: burn-block-height
    })
    (var-set next-service-id (+ service-id u1))
    (ok service-id)
  )
)

(define-public (subscribe-to-service (service-id uint))
  (let ((service (map-get? services { id: service-id })))
    (match service
      service-data (begin
        (map-set service-subscriptions { subscriber: tx-sender, service-id: service-id } {
          status: "active",
          subscribed-at: burn-block-height,
          last-payment: burn-block-height
        })
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (unsubscribe-from-service (service-id uint))
  (let ((subscription (map-get? service-subscriptions { subscriber: tx-sender, service-id: service-id })))
    (match subscription
      sub-data (begin
        (map-set service-subscriptions { subscriber: tx-sender, service-id: service-id } {
          status: "inactive",
          subscribed-at: (get subscribed-at sub-data),
          last-payment: (get last-payment sub-data)
        })
        (ok true)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-public (rate-service (service-id uint) (rating uint) (review (string-ascii 200)))
  (if (or (< rating u1) (> rating u5))
    (err ERR-INVALID-INPUT)
    (begin
      (map-set service-ratings { service-id: service-id, rater: tx-sender } {
        rating: rating,
        review: review,
        rated-at: burn-block-height
      })
      (ok true)
    )
  )
)

(define-public (deactivate-service (service-id uint))
  (let ((service (map-get? services { id: service-id })))
    (match service
      service-data (if (is-eq (get owner service-data) tx-sender)
        (begin
          (map-set services { id: service-id } {
            name: (get name service-data),
            owner: (get owner service-data),
            price-per-hour: (get price-per-hour service-data),
            genre: (get genre service-data),
            active: false,
            created-at: (get created-at service-data)
          })
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
      (err ERR-NOT-FOUND)
    )
  )
)

(define-read-only (get-service (service-id uint))
  (map-get? services { id: service-id })
)

(define-read-only (get-subscription-status (subscriber principal) (service-id uint))
  (map-get? service-subscriptions { subscriber: subscriber, service-id: service-id })
)

(define-read-only (get-service-rating (service-id uint) (rater principal))
  (map-get? service-ratings { service-id: service-id, rater: rater })
)
