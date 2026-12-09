(define-map names principal (string-ascii 32))

(define-read-only (get-name (owner principal))
  (map-get? names owner)
)

(define-public (set-name (name (string-ascii 32)))
  (ok (map-set names tx-sender name))
)
