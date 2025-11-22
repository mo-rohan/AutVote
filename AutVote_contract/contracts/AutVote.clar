;; title: AutVote
;; version: 1.0.0
;; summary: Transparent decision-making contract for decentralized organization governance
;; description: Features stake-weighted voting, delegation, and on-chain proposal settlement

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-already-voted (err u102))
(define-constant err-proposal-expired (err u103))
(define-constant err-proposal-active (err u104))
(define-constant err-unauthorized (err u105))
(define-constant err-invalid-parameters (err u106))
(define-constant err-proposal-not-passed (err u107))
(define-constant err-already-executed (err u108))
(define-constant err-insufficient-stake (err u109))

;; data vars
(define-data-var proposal-nonce uint u0)
(define-data-var min-proposal-stake uint u1000) ;; Minimum stake required to create proposal

;; data maps
;; Proposal structure
(define-map proposals
    uint
    {
        proposer: principal,
        title: (string-ascii 100),
        description: (string-utf8 500),
        start-block: uint,
        end-block: uint,
        yes-votes: uint,
        no-votes: uint,
        executed: bool,
        canceled: bool
    }
)

;; Track user votes for each proposal
(define-map votes
    {proposal-id: uint, voter: principal}
    {
        vote-amount: uint,
        vote-choice: bool ;; true = yes, false = no
    }
)

;; User stakes for voting power
(define-map user-stakes
    principal
    {
        amount: uint,
        locked-until: uint
    }
)

;; Delegation mapping
(define-map delegations
    principal ;; delegator
    principal ;; delegate
)

;; Delegate voting power tracking
(define-map delegate-power
    {delegate: principal, proposal-id: uint}
    uint
)

;; private functions

;; Get the effective voting power for a user (own stake + delegated power)
(define-private (get-voting-power (voter principal) (proposal-id uint))
    (let
        (
            (user-stake (default-to {amount: u0, locked-until: u0} (map-get? user-stakes voter)))
            (delegated-power (default-to u0 (map-get? delegate-power {delegate: voter, proposal-id: proposal-id})))
        )
        (+ (get amount user-stake) delegated-power)
    )
)

;; Check if proposal voting period is active
(define-private (is-proposal-active (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data
            (and
                (>= stacks-block-height (get start-block proposal-data))
                (<= stacks-block-height (get end-block proposal-data))
                (not (get canceled proposal-data))
            )
        false
    )
)

;; Check if proposal has passed
(define-private (has-proposal-passed (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data
            (> (get yes-votes proposal-data) (get no-votes proposal-data))
        false
    )
)

;; read only functions

;; Get proposal details
(define-read-only (get-proposal (proposal-id uint))
    (ok (map-get? proposals proposal-id))
)

;; Get user's vote on a proposal
(define-read-only (get-vote (proposal-id uint) (voter principal))
    (ok (map-get? votes {proposal-id: proposal-id, voter: voter}))
)

;; Get user's stake
(define-read-only (get-user-stake (user principal))
    (ok (map-get? user-stakes user))
)

;; Get delegation info
(define-read-only (get-delegation (delegator principal))
    (ok (map-get? delegations delegator))
)

;; Get current proposal nonce
(define-read-only (get-proposal-nonce)
    (ok (var-get proposal-nonce))
)

;; Get minimum proposal stake requirement
(define-read-only (get-min-proposal-stake)
    (ok (var-get min-proposal-stake))
)

;; Check if a proposal is currently active
(define-read-only (check-proposal-active (proposal-id uint))
    (ok (is-proposal-active proposal-id))
)

;; Get proposal results
(define-read-only (get-proposal-results (proposal-id uint))
    (match (map-get? proposals proposal-id)
        proposal-data
            (ok {
                yes-votes: (get yes-votes proposal-data),
                no-votes: (get no-votes proposal-data),
                passed: (has-proposal-passed proposal-id),
                executed: (get executed proposal-data)
            })
        err-not-found
    )
)

;; public functions

;; Stake tokens to gain voting power
(define-public (stake (amount uint) (lock-blocks uint))
    (let
        (
            (current-stake (default-to {amount: u0, locked-until: u0} (map-get? user-stakes tx-sender)))
            (new-amount (+ (get amount current-stake) amount))
            (lock-until (+ stacks-block-height lock-blocks))
        )
        (asserts! (> amount u0) err-invalid-parameters)
        (map-set user-stakes
            tx-sender
            {
                amount: new-amount,
                locked-until: lock-until
            }
        )
        (ok new-amount)
    )
)

;; Unstake tokens after lock period
(define-public (unstake (amount uint))
    (let
        (
            (current-stake (unwrap! (map-get? user-stakes tx-sender) err-not-found))
        )
        (asserts! (>= (get amount current-stake) amount) err-insufficient-stake)
        (asserts! (>= stacks-block-height (get locked-until current-stake)) err-invalid-parameters)
        (map-set user-stakes
            tx-sender
            {
                amount: (- (get amount current-stake) amount),
                locked-until: (get locked-until current-stake)
            }
        )
        (ok amount)
    )
)

;; Delegate voting power to another address
(define-public (delegate-vote (delegate principal))
    (begin
        (asserts! (not (is-eq tx-sender delegate)) err-invalid-parameters)
        (map-set delegations tx-sender delegate)
        (ok true)
    )
)

;; Remove delegation
(define-public (undelegate)
    (begin
        (map-delete delegations tx-sender)
        (ok true)
    )
)

;; Create a new proposal
(define-public (create-proposal
    (title (string-ascii 100))
    (description (string-utf8 500))
    (voting-period uint))
    (let
        (
            (proposal-id (var-get proposal-nonce))
            (user-stake (default-to {amount: u0, locked-until: u0} (map-get? user-stakes tx-sender)))
        )
        (asserts! (>= (get amount user-stake) (var-get min-proposal-stake)) err-insufficient-stake)
        (asserts! (> voting-period u0) err-invalid-parameters)
        (map-set proposals
            proposal-id
            {
                proposer: tx-sender,
                title: title,
                description: description,
                start-block: stacks-block-height,
                end-block: (+ stacks-block-height voting-period),
                yes-votes: u0,
                no-votes: u0,
                executed: false,
                canceled: false
            }
        )
        (var-set proposal-nonce (+ proposal-id u1))
        (ok proposal-id)
    )
)

;; Cast a vote on a proposal
(define-public (vote (proposal-id uint) (vote-choice bool))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
            (voter-delegate (map-get? delegations tx-sender))
            (effective-voter (default-to tx-sender voter-delegate))
            (voting-power (get-voting-power effective-voter proposal-id))
            (existing-vote (map-get? votes {proposal-id: proposal-id, voter: effective-voter}))
        )
        (asserts! (is-none existing-vote) err-already-voted)
        (asserts! (is-proposal-active proposal-id) err-proposal-expired)
        (asserts! (> voting-power u0) err-insufficient-stake)

        ;; Record the vote
        (map-set votes
            {proposal-id: proposal-id, voter: effective-voter}
            {
                vote-amount: voting-power,
                vote-choice: vote-choice
            }
        )

        ;; Update proposal vote counts
        (map-set proposals
            proposal-id
            (merge proposal {
                yes-votes: (if vote-choice
                    (+ (get yes-votes proposal) voting-power)
                    (get yes-votes proposal)),
                no-votes: (if vote-choice
                    (get no-votes proposal)
                    (+ (get no-votes proposal) voting-power))
            })
        )
        (ok true)
    )
)

;; Execute a passed proposal (placeholder - can be extended for actual execution logic)
(define-public (execute-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        )
        (asserts! (not (is-proposal-active proposal-id)) err-proposal-active)
        (asserts! (has-proposal-passed proposal-id) err-proposal-not-passed)
        (asserts! (not (get executed proposal)) err-already-executed)

        ;; Mark proposal as executed
        (map-set proposals
            proposal-id
            (merge proposal {executed: true})
        )

        ;; Execution logic can be added here
        (ok true)
    )
)

;; Cancel a proposal (only by proposer or contract owner)
(define-public (cancel-proposal (proposal-id uint))
    (let
        (
            (proposal (unwrap! (map-get? proposals proposal-id) err-not-found))
        )
        (asserts!
            (or
                (is-eq tx-sender (get proposer proposal))
                (is-eq tx-sender contract-owner)
            )
            err-unauthorized
        )
        (asserts! (is-proposal-active proposal-id) err-proposal-expired)

        (map-set proposals
            proposal-id
            (merge proposal {canceled: true})
        )
        (ok true)
    )
)

;; Update minimum proposal stake (only contract owner)
(define-public (set-min-proposal-stake (new-min uint))
    (begin
        (asserts! (is-eq tx-sender contract-owner) err-owner-only)
        (var-set min-proposal-stake new-min)
        (ok true)
    )
)
