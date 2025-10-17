;; LayerPeak Node Smart Contract
;; A decentralized blockchain infrastructure platform with staking and node management

;; Constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-exists (err u102))
(define-constant err-insufficient-stake (err u103))
(define-constant err-invalid-amount (err u104))
(define-constant err-node-inactive (err u105))

;; Minimum stake required to become a validator node (in microSTX)
(define-constant min-stake-amount u1000000000) ;; 1000 STX

;; Data Variables
(define-data-var total-nodes uint u0)
(define-data-var total-staked uint u0)

;; Data Maps
(define-map nodes
    principal
    {
        stake-amount: uint,
        reputation-score: uint,
        total-requests: uint,
        successful-requests: uint,
        registered-at: uint,
        is-active: bool
    }
)

(define-map node-metadata
    principal
    {
        endpoint-url: (string-ascii 256),
        location: (string-ascii 64),
        supported-chains: (list 10 (string-ascii 32))
    }
)

;; Read-only functions

(define-read-only (get-node-info (node principal))
    (map-get? nodes node)
)

(define-read-only (get-node-metadata (node principal))
    (map-get? node-metadata node)
)

(define-read-only (get-total-nodes)
    (var-get total-nodes)
)

(define-read-only (get-total-staked)
    (var-get total-staked)
)

(define-read-only (is-node-active (node principal))
    (match (map-get? nodes node)
        node-data (get is-active node-data)
        false
    )
)

(define-read-only (get-reputation-score (node principal))
    (match (map-get? nodes node)
        node-data (get reputation-score node-data)
        u0
    )
)

(define-read-only (calculate-success-rate (node principal))
    (match (map-get? nodes node)
        node-data 
        (let
            (
                (total (get total-requests node-data))
                (successful (get successful-requests node-data))
            )
            (if (> total u0)
                (/ (* successful u100) total)
                u0
            )
        )
        u0
    )
)

;; Public functions

(define-public (register-node 
    (endpoint (string-ascii 256))
    (location (string-ascii 64))
    (chains (list 10 (string-ascii 32)))
)
    (let
        (
            (stake-amount (stx-get-balance tx-sender))
        )
        (asserts! (>= stake-amount min-stake-amount) err-insufficient-stake)
        (asserts! (is-none (map-get? nodes tx-sender)) err-already-exists)
        
        ;; Transfer stake to contract
        (try! (stx-transfer? min-stake-amount tx-sender (as-contract tx-sender)))
        
        ;; Register node
        (map-set nodes tx-sender {
            stake-amount: min-stake-amount,
            reputation-score: u100,
            total-requests: u0,
            successful-requests: u0,
            registered-at: block-height,
            is-active: true
        })
        
        ;; Set metadata
        (map-set node-metadata tx-sender {
            endpoint-url: endpoint,
            location: location,
            supported-chains: chains
        })
        
        ;; Update totals
        (var-set total-nodes (+ (var-get total-nodes) u1))
        (var-set total-staked (+ (var-get total-staked) min-stake-amount))
        
        (ok true)
    )
)

(define-public (add-stake (amount uint))
    (let
        (
            (node-data (unwrap! (map-get? nodes tx-sender) err-not-found))
            (current-stake (get stake-amount node-data))
        )
        (asserts! (> amount u0) err-invalid-amount)
        
        ;; Transfer additional stake
        (try! (stx-transfer? amount tx-sender (as-contract tx-sender)))
        
        ;; Update stake amount
        (map-set nodes tx-sender (merge node-data {
            stake-amount: (+ current-stake amount)
        }))
        
        (var-set total-staked (+ (var-get total-staked) amount))
        
        (ok true)
    )
)

(define-public (deactivate-node)
    (let
        (
            (node-data (unwrap! (map-get? nodes tx-sender) err-not-found))
        )
        (asserts! (get is-active node-data) err-node-inactive)
        
        ;; Deactivate node
        (map-set nodes tx-sender (merge node-data {
            is-active: false
        }))
        
        (ok true)
    )
)

(define-public (reactivate-node)
    (let
        (
            (node-data (unwrap! (map-get? nodes tx-sender) err-not-found))
        )
        (asserts! (not (get is-active node-data)) err-node-inactive)
        
        ;; Reactivate node
        (map-set nodes tx-sender (merge node-data {
            is-active: true
        }))
        
        (ok true)
    )
)

(define-public (withdraw-stake)
    (let
        (
            (node-data (unwrap! (map-get? nodes tx-sender) err-not-found))
            (stake-amount (get stake-amount node-data))
        )
        ;; Node must be inactive to withdraw
        (asserts! (not (get is-active node-data)) err-node-inactive)
        
        ;; Return stake
        (try! (as-contract (stx-transfer? stake-amount tx-sender tx-sender)))
        
        ;; Remove node
        (map-delete nodes tx-sender)
        (map-delete node-metadata tx-sender)
        
        ;; Update totals
        (var-set total-nodes (- (var-get total-nodes) u1))
        (var-set total-staked (- (var-get total-staked) stake-amount))
        
        (ok true)
    )
)

(define-public (record-request (node principal) (success bool))
    (let
        (
            (node-data (unwrap! (map-get? nodes node) err-not-found))
            (total (get total-requests node-data))
            (successful (get successful-requests node-data))
            (new-successful (if success (+ successful u1) successful))
            (new-total (+ total u1))
            (success-rate (if (> new-total u0) (/ (* new-successful u100) new-total) u0))
            (new-reputation (+ u50 (/ success-rate u2)))
        )
        (asserts! (get is-active node-data) err-node-inactive)
        
        ;; Update node statistics and reputation
        (map-set nodes node (merge node-data {
            total-requests: new-total,
            successful-requests: new-successful,
            reputation-score: new-reputation
        }))
        
        (ok true)
    )
)

(define-public (update-metadata 
    (endpoint (string-ascii 256))
    (location (string-ascii 64))
    (chains (list 10 (string-ascii 32)))
)
    (begin
        (asserts! (is-some (map-get? nodes tx-sender)) err-not-found)
        
        (map-set node-metadata tx-sender {
            endpoint-url: endpoint,
            location: location,
            supported-chains: chains
        })
        
        (ok true)
    )
)