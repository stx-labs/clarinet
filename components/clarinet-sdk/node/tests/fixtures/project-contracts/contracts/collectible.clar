(impl-trait 'SP2PABAF9FTAJYNFZH93XENAJ8FVY99RRM50D2JG9.nft-trait.nft-trait)

(define-non-fungible-token collectible uint)
(define-data-var last-token-id uint u0)

(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

(define-read-only (get-token-uri (token-id uint))
  (ok none)
)

(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? collectible token-id))
)

(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) (err u403))
    (nft-transfer? collectible token-id sender recipient)
  )
)

(define-private (mint-next (recipient principal))
  (let ((token-id (+ (var-get last-token-id) u1)))
    (try! (nft-mint? collectible token-id recipient))
    (var-set last-token-id token-id)
    (ok token-id)
  )
)

(define-public (mint)
  (mint-next tx-sender)
)

;; #[env(simnet)]
(define-public (mint-for (recipient principal))
  (mint-next recipient)
)
