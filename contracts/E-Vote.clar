;; Vote Delegation System

(define-map delegations principal principal)

(define-map delegator-count {delegate: principal} uint)

(define-public (delegate-vote (delegate principal))
  (let
    (
      (sender tx-sender)
      (current-delegate (map-get? delegations sender))
    )
    (asserts! (not (is-eq sender delegate)) (err u1))
    (asserts! (is-none current-delegate) (err u2))
    (map-set delegations sender delegate)
    (map-set delegator-count {delegate: delegate} (+ (default-to u0 (map-get? delegator-count {delegate: delegate})) u1))
    (ok true)
  )
)

(define-public (revoke-delegation)
  (let
    (
      (sender tx-sender)
      (delegate (map-get? delegations sender))
    )
    (asserts! (is-some delegate) (err u3))
    (let
      (
        (delegate-address (unwrap! delegate (err u4)))
        (current-count (default-to u0 (map-get? delegator-count {delegate: delegate-address})))
        (new-count (if (> current-count u0) (- current-count u1) u0))
      )
      (map-delete delegations sender)
      (map-set delegator-count {delegate: delegate-address} new-count)
      (ok true)
    )
  )
)

(define-public (change-delegate (new-delegate principal))
  (let
    (
      (sender tx-sender)
      (current-delegate (map-get? delegations sender))
    )
    (asserts! (is-some current-delegate) (err u5))
    (asserts! (not (is-eq sender new-delegate)) (err u1))
    (let
      (
        (old-delegate (unwrap! current-delegate (err u6)))
        (old-count (default-to u0 (map-get? delegator-count {delegate: old-delegate})))
        (old-new-count (if (> old-count u0) (- old-count u1) u0))
        (new-count (default-to u0 (map-get? delegator-count {delegate: new-delegate})))
      )
      (map-set delegations sender new-delegate)
      (map-set delegator-count {delegate: old-delegate} old-new-count)
      (map-set delegator-count {delegate: new-delegate} (+ new-count u1))
      (ok true)
    )
  )
)

(define-read-only (get-delegate (delegator principal))
  (map-get? delegations delegator)
)

(define-read-only (has-delegation (delegator principal))
  (is-some (map-get? delegations delegator))
)

(define-read-only (get-delegator-count (delegate principal))
  (default-to u0 (map-get? delegator-count {delegate: delegate}))
)

