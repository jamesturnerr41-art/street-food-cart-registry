;; title: street_food_cart_registry
;; version: 1.0.0
;; summary: Smart contract for Street Food Cart Registry

(define-constant ERR-NOT-FOUND u404)
(define-constant ERR-UNAUTHORIZED u403)
(define-constant ERR-ALREADY-EXISTS u409)
(define-constant ERR-INVALID-INPUT u400)

(define-data-var registry-owner principal tx-sender)
(define-data-var total-carts uint u0)

(define-map carts { cart-id: uint } { owner: principal, location: (string-ascii 100), food-type: (string-ascii 50), status: (string-ascii 20), created-at: uint, license-expires: uint })

(define-map cart-owners { owner: principal } { cart-ids: (list 10 uint) })

(define-map licenses { cart-id: uint } { valid: bool, expiry-block: uint })

(define-read-only (get-cart (cart-id uint))
  (map-get? carts { cart-id: cart-id })
)

(define-read-only (get-owner-carts (owner principal))
  (map-get? cart-owners { owner: owner })
)

(define-read-only (is-license-valid (cart-id uint))
  (match (map-get? licenses { cart-id: cart-id })
    license (>= (get expiry-block license) burn-block-height)
    false
  )
)

(define-public (register-cart (location (string-ascii 100)) (food-type (string-ascii 50)))
  (let
    (
      (cart-id (+ (var-get total-carts) u1))
      (current-owner tx-sender)
    )
    (if (> (len location) u0)
      (begin
        (map-set carts { cart-id: cart-id } { owner: current-owner, location: location, food-type: food-type, status: "active", created-at: burn-block-height, license-expires: (+ burn-block-height u52560) })
        (map-set licenses { cart-id: cart-id } { valid: true, expiry-block: (+ burn-block-height u52560) })
        (var-set total-carts cart-id)
        (ok cart-id)
      )
      (err ERR-INVALID-INPUT)
    )
  )
)

(define-public (update-cart-location (cart-id uint) (new-location (string-ascii 100)))
  (match (map-get? carts { cart-id: cart-id })
    cart
      (if (is-eq (get owner cart) tx-sender)
        (begin
          (map-set carts { cart-id: cart-id } (merge cart { location: new-location }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (renew-license (cart-id uint))
  (match (map-get? carts { cart-id: cart-id })
    cart
      (if (is-eq (get owner cart) tx-sender)
        (begin
          (map-set licenses { cart-id: cart-id } { valid: true, expiry-block: (+ burn-block-height u52560) })
          (map-set carts { cart-id: cart-id } (merge cart { license-expires: (+ burn-block-height u52560) }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)

(define-public (deactivate-cart (cart-id uint))
  (match (map-get? carts { cart-id: cart-id })
    cart
      (if (is-eq (get owner cart) tx-sender)
        (begin
          (map-set carts { cart-id: cart-id } (merge cart { status: "inactive" }))
          (ok true)
        )
        (err ERR-UNAUTHORIZED)
      )
    (err ERR-NOT-FOUND)
  )
)
