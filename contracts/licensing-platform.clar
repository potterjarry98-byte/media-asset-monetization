(define-constant ERR-UNAUTHORIZED (err u1))
(define-constant ERR-INVALID-LICENSE (err u2))
(define-constant ERR-INSUFFICIENT-FUNDS (err u3))
(define-constant ERR-ASSET-NOT-FOUND (err u4))

(define-data-var contract-owner principal tx-sender)

(define-map assets
  { asset-id: uint }
  {
    creator: principal,
    title: (string-ascii 64),
    description: (string-ascii 256),
    price: uint,
    active: bool,
    total-revenue: uint
  }
)

(define-map licenses
  { license-id: uint }
  {
    asset-id: uint,
    licensee: principal,
    duration-blocks: uint,
    issued-block: uint,
    revenue-share: uint,
    active: bool
  }
)

(define-map asset-counter { dummy: bool } { count: uint })
(define-map license-counter { dummy: bool } { count: uint })

(define-private (get-next-asset-id)
  (let ((current (default-to { count: u0 } (map-get? asset-counter { dummy: true }))))
    (+ (get count current) u1)
  )
)

(define-private (get-next-license-id)
  (let ((current (default-to { count: u0 } (map-get? license-counter { dummy: true }))))
    (+ (get count current) u1)
  )
)

(define-public (register-asset (title (string-ascii 64)) (description (string-ascii 256)) (price uint))
  (let ((asset-id (get-next-asset-id)))
    (map-set asset-counter { dummy: true } { count: asset-id })
    (map-set assets
      { asset-id: asset-id }
      {
        creator: tx-sender,
        title: title,
        description: description,
        price: price,
        active: true,
        total-revenue: u0
      }
    )
    (ok asset-id)
  )
)

(define-public (issue-license (asset-id uint) (duration-blocks uint) (revenue-share uint))
  (let ((asset (unwrap! (map-get? assets { asset-id: asset-id }) ERR-ASSET-NOT-FOUND)))
    (if (and (get active asset) (is-eq (get creator asset) tx-sender))
      (let ((license-id (get-next-license-id)))
        (map-set license-counter { dummy: true } { count: license-id })
        (map-set licenses
          { license-id: license-id }
          {
            asset-id: asset-id,
            licensee: tx-sender,
            duration-blocks: duration-blocks,
            issued-block: burn-block-height,
            revenue-share: revenue-share,
            active: true
          }
        )
        (ok license-id)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-public (process-payment (license-id uint) (amount uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) ERR-INVALID-LICENSE))
        (asset (unwrap! (map-get? assets { asset-id: (get asset-id license) }) ERR-ASSET-NOT-FOUND)))
    (if (and (get active license) (<= amount (get price asset)))
      (let ((creator (get creator asset)))
        (map-set assets
          { asset-id: (get asset-id license) }
          (merge asset { total-revenue: (+ (get total-revenue asset) amount) })
        )
        (ok amount)
      )
      ERR-INSUFFICIENT-FUNDS
    )
  )
)

(define-public (deactivate-license (license-id uint))
  (let ((license (unwrap! (map-get? licenses { license-id: license-id }) ERR-INVALID-LICENSE)))
    (if (is-eq (get licensee license) tx-sender)
      (let ((asset-id (get asset-id license)))
        (map-set licenses
          { license-id: license-id }
          (merge license { active: false })
        )
        (ok true)
      )
      ERR-UNAUTHORIZED
    )
  )
)

(define-read-only (get-asset (asset-id uint))
  (map-get? assets { asset-id: asset-id })
)

(define-read-only (get-license (license-id uint))
  (map-get? licenses { license-id: license-id })
)

(define-read-only (get-total-revenue (asset-id uint))
  (let ((asset (map-get? assets { asset-id: asset-id })))
    (match asset
      asset-data (ok (get total-revenue asset-data))
      (err ERR-ASSET-NOT-FOUND)
    )
  )
)

