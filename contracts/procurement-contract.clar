(define-map solicitations
    { id: uint }
    {
        title: (string-ascii 200),
        description: (string-ascii 1000),
        agency: principal,
        budget: uint,
        status: (string-ascii 20),
        winner: (optional principal)
    }
)

(define-map bids
    { solicitation-id: uint, bidder: principal }
    {
        amount: uint,
        proposal: (string-ascii 1000),
        status: (string-ascii 20)
    }
)

(define-map contracts
    { id: uint }
    {
        solicitation-id: uint,
        contractor: principal,
        amount: uint,
        status: (string-ascii 20)
    }
)

(define-data-var next-solicitation-id uint u1)
(define-data-var next-contract-id uint u1)

(define-constant ERR_NOT_AUTHORIZED (err u100))
(define-constant ERR_SOLICITATION_NOT_FOUND (err u101))
(define-constant ERR_BID_EXISTS (err u102))
(define-constant ERR_INVALID_STATUS (err u103))

(define-public (create-solicitation (title (string-ascii 200)) (description (string-ascii 1000)) (budget uint))
    (let ((solicitation-id (var-get next-solicitation-id)))
        (map-set solicitations
            { id: solicitation-id }
            {
                title: title,
                description: description,
                agency: tx-sender,
                budget: budget,
                status: "open",
                winner: none
            }
        )
        (var-set next-solicitation-id (+ solicitation-id u1))
        (ok solicitation-id)
    )
)

(define-public (submit-bid (solicitation-id uint) (amount uint) (proposal (string-ascii 1000)))
    (match (map-get? solicitations { id: solicitation-id })
        solicitation
            (if (is-eq (get status solicitation) "open")
                (if (is-none (map-get? bids { solicitation-id: solicitation-id, bidder: tx-sender }))
                    (begin
                        (map-set bids
                            { solicitation-id: solicitation-id, bidder: tx-sender }
                            {
                                amount: amount,
                                proposal: proposal,
                                status: "submitted"
                            }
                        )
                        (ok true)
                    )
                    ERR_BID_EXISTS
                )
                ERR_INVALID_STATUS
            )
        ERR_SOLICITATION_NOT_FOUND
    )
)

(define-public (award-contract (solicitation-id uint) (winner principal))
    (match (map-get? solicitations { id: solicitation-id })
        solicitation
            (if (is-eq (get agency solicitation) tx-sender)
                (match (map-get? bids { solicitation-id: solicitation-id, bidder: winner })
                    bid
                        (let ((contract-id (var-get next-contract-id)))
                            (map-set solicitations
                                { id: solicitation-id }
                                (merge solicitation { status: "awarded", winner: (some winner) })
                            )
                            (map-set contracts
                                { id: contract-id }
                                {
                                    solicitation-id: solicitation-id,
                                    contractor: winner,
                                    amount: (get amount bid),
                                    status: "active"
                                }
                            )
                            (var-set next-contract-id (+ contract-id u1))
                            (ok contract-id)
                        )
                    ERR_SOLICITATION_NOT_FOUND
                )
                ERR_NOT_AUTHORIZED
            )
        ERR_SOLICITATION_NOT_FOUND
    )
)

(define-read-only (get-solicitation (id uint))
    (map-get? solicitations { id: id })
)

(define-read-only (get-bid (solicitation-id uint) (bidder principal))
    (map-get? bids { solicitation-id: solicitation-id, bidder: bidder })
)

(define-read-only (get-contract (id uint))
    (map-get? contracts { id: id })
)

