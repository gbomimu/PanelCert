;; title: PanelCert
;; version: 1.0.0
;; summary: Solar Panel Batch Certification System
;; description: Mints SIP-009 NFT tokens for solar panel batches, tracking manufacturing
;;              efficiency and securing on-chain verification of origin.

;; traits
;; SIP-009 NFT trait implementation

;; token definitions
(define-non-fungible-token panel-cert uint)

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-token-owner (err u101))
(define-constant err-token-exists (err u102))
(define-constant err-token-not-found (err u103))
(define-constant err-invalid-efficiency (err u104))
(define-constant err-invalid-quantity (err u105))

;; data vars
(define-data-var last-token-id uint u0)

;; data maps
(define-map panel-batch-metadata
  uint  ;; token-id
  {
    batch-id: (string-ascii 50),
    manufacturer: principal,
    manufacturing-date: uint,
    panel-quantity: uint,
    efficiency-rating: uint,  ;; Stored as basis points (e.g., 2250 = 22.50%)
    origin-location: (string-ascii 100),
    certification-hash: (string-ascii 64)  ;; SHA256 hash for external verification
  }
)

(define-map token-supply
  uint  ;; token-id
  uint  ;; current supply
)

;; public functions

;; Mint a new panel batch certification token
(define-public (mint-panel-cert
    (batch-id (string-ascii 50))
    (panel-quantity uint)
    (efficiency-rating uint)
    (origin-location (string-ascii 100))
    (certification-hash (string-ascii 64))
  )
  (let
    (
      (token-id (+ (var-get last-token-id) u1))
      (manufacturing-date stacks-block-height)
    )
    ;; Validations
    (asserts! (> panel-quantity u0) err-invalid-quantity)
    (asserts! (and (>= efficiency-rating u0) (<= efficiency-rating u10000)) err-invalid-efficiency)

    ;; Mint the NFT
    (try! (nft-mint? panel-cert token-id tx-sender))

    ;; Store metadata
    (map-set panel-batch-metadata token-id {
      batch-id: batch-id,
      manufacturer: tx-sender,
      manufacturing-date: manufacturing-date,
      panel-quantity: panel-quantity,
      efficiency-rating: efficiency-rating,
      origin-location: origin-location,
      certification-hash: certification-hash
    })

    ;; Initialize supply
    (map-set token-supply token-id panel-quantity)

    ;; Update last token ID
    (var-set last-token-id token-id)

    (ok token-id)
  )
)

;; Transfer panel certification
(define-public (transfer (token-id uint) (sender principal) (recipient principal))
  (begin
    (asserts! (is-eq tx-sender sender) err-not-token-owner)
    (nft-transfer? panel-cert token-id sender recipient)
  )
)

;; Burn panel certification (e.g., when batch is fully deployed/consumed)
(define-public (burn (token-id uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? panel-cert token-id) err-token-not-found))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (nft-burn? panel-cert token-id owner)
  )
)

;; Update remaining panel supply for a batch
(define-public (update-supply (token-id uint) (new-supply uint))
  (let
    (
      (owner (unwrap! (nft-get-owner? panel-cert token-id) err-token-not-found))
      (metadata (unwrap! (map-get? panel-batch-metadata token-id) err-token-not-found))
    )
    (asserts! (is-eq tx-sender owner) err-not-token-owner)
    (asserts! (<= new-supply (get panel-quantity metadata)) err-invalid-quantity)
    (ok (map-set token-supply token-id new-supply))
  )
)

;; read only functions

;; Get batch metadata
(define-read-only (get-batch-metadata (token-id uint))
  (ok (map-get? panel-batch-metadata token-id))
)

;; Get current supply for a batch
(define-read-only (get-current-supply (token-id uint))
  (ok (map-get? token-supply token-id))
)

;; Get the last token ID
(define-read-only (get-last-token-id)
  (ok (var-get last-token-id))
)

;; Get owner of a token
(define-read-only (get-owner (token-id uint))
  (ok (nft-get-owner? panel-cert token-id))
)

;; Get token URI (required by SIP-009)
(define-read-only (get-token-uri (token-id uint))
  (ok (some "https://panelcert.example/metadata/{id}"))
)

;; SIP-009 required function: get-last-token-id
(define-read-only (get-last-token-id-sip009)
  (ok (var-get last-token-id))
)

;; Verify certification by checking if token exists and matches hash
(define-read-only (verify-certification (token-id uint) (cert-hash (string-ascii 64)))
  (match (map-get? panel-batch-metadata token-id)
    metadata (ok (is-eq (get certification-hash metadata) cert-hash))
    (ok false)
  )
)

;; Get efficiency rating for a batch
(define-read-only (get-efficiency (token-id uint))
  (match (map-get? panel-batch-metadata token-id)
    metadata (ok (some (get efficiency-rating metadata)))
    (ok none)
  )
)

;; Get manufacturer of a batch
(define-read-only (get-manufacturer (token-id uint))
  (match (map-get? panel-batch-metadata token-id)
    metadata (ok (some (get manufacturer metadata)))
    (ok none)
  )
)

;; private functions

;; Helper to check if caller is contract owner
(define-private (is-contract-owner)
  (is-eq tx-sender contract-owner)
)
