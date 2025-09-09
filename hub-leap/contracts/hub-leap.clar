;; HubLeap Decentralized Identity and Reputation Protocol

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_DOMAIN (err u101))
(define-constant ERR_INVALID_REPUTATION_SCORE (err u102))
(define-constant ERR_INSUFFICIENT_STAKE (err u103))
(define-constant ERR_ATTESTATION_NOT_FOUND (err u104))
(define-constant ERR_VALIDATOR_NOT_REGISTERED (err u105))
(define-constant ERR_CREDENTIAL_EXPIRED (err u106))
(define-constant ERR_INVALID_PROOF (err u107))
(define-constant ERR_REPUTATION_LOCKED (err u108))
(define-constant ERR_INVALID_DECAY_RATE (err u109))
(define-constant ERR_INSUFFICIENT_REPUTATION (err u110))
(define-constant ERR_DOMAIN_NOT_ACTIVE (err u111))

;; Domain constants
(define-constant DOMAIN_PROFESSIONAL u1)
(define-constant DOMAIN_ACADEMIC u2)
(define-constant DOMAIN_FINANCIAL u3)
(define-constant DOMAIN_SOCIAL u4)

;; Configuration constants
(define-constant MAX_REPUTATION_SCORE u10000)
(define-constant MIN_VALIDATOR_STAKE u1000)
(define-constant DECAY_PERIOD u2016) ;; ~2 weeks in blocks
(define-constant MAX_ATTESTATION_LIFETIME u52560) ;; ~1 year in blocks

;; Data Variables
(define-data-var total-validators uint u0)
(define-data-var total-attestations uint u0)
(define-data-var reputation-decay-rate uint u100) ;; 1% per decay period
(define-data-var contract-paused bool false)
(define-data-var minimum-consensus-threshold uint u3)

;; Data Maps
(define-map user-reputation-matrix
    {user: principal, domain: uint}
    {
        reputation-score: uint,
        last-updated: uint,
        total-attestations: uint,
        positive-votes: uint,
        negative-votes: uint,
        stake-weight: uint
    }
)

(define-map credential-attestations
    uint
    {
        issuer: principal,
        subject: principal,
        domain: uint,
        reputation-delta: uint,
        proof-hash: (buff 32),
        stake-amount: uint,
        timestamp: uint,
        expiry: uint,
        verified: bool,
        validator-count: uint
    }
)

(define-map reputation-validators
    principal
    {
        stake-amount: uint,
        total-attestations: uint,
        accuracy-score: uint,
        registration-block: uint,
        active: bool
    }
)

(define-map domain-configurations
    uint
    {
        active: bool,
        minimum-stake: uint,
        decay-multiplier: uint,
        max-score-cap: uint
    }
)

(define-map user-privacy-settings
    principal
    {
        selective-disclosure: bool,
        ring-signature-size: uint,
        privacy-level: uint,
        authorized-verifiers: (list 10 principal)
    }
)

(define-map validator-attestation-history
    {validator: principal, attestation-id: uint}
    {
        vote: bool,
        confidence: uint,
        stake-locked: uint,
        timestamp: uint
    }
)

(define-map cross-chain-reputation-bridges
    {target-chain-id: uint, user: principal}
    {
        external-address: (buff 32),
        reputation-snapshot: uint,
        bridge-timestamp: uint,
        verified: bool
    }
)

(define-map organization-reputation-inheritance
    {organization: principal, member: principal}
    {
        inherited-weight: uint,
        role-multiplier: uint,
        delegation-timestamp: uint,
        active: bool
    }
)

;; Private Functions
(define-private (calculate-reputation-decay (current-score uint) (last-updated uint))
    (let (
        (blocks-passed (- block-height last-updated))
        (decay-cycles (/ blocks-passed DECAY_PERIOD))
    )
    (if (> decay-cycles u0)
        (let (
            (decay-amount (/ (* current-score (var-get reputation-decay-rate) decay-cycles) u10000))
        )
        (if (> decay-amount current-score)
            u0
            (- current-score decay-amount)
        ))
        current-score
    ))
)

(define-private (validate-domain (domain uint))
    (or 
        (is-eq domain DOMAIN_PROFESSIONAL)
        (or (is-eq domain DOMAIN_ACADEMIC)
        (or (is-eq domain DOMAIN_FINANCIAL)
            (is-eq domain DOMAIN_SOCIAL)
        ))
    )
)

(define-private (is-domain-active (domain uint))
    (match (map-get? domain-configurations domain)
        domain-config (get active domain-config)
        false
    )
)

(define-private (calculate-stake-weighted-consensus (attestation-id uint))
    (let (
        (attestation (unwrap! (map-get? credential-attestations attestation-id) u0))
        (total-positive-stake (fold calculate-positive-stake-weight (list u1 u2 u3 u4 u5) u0))
        (total-negative-stake (fold calculate-negative-stake-weight (list u1 u2 u3 u4 u5) u0))
    )
    (if (> total-positive-stake total-negative-stake)
        u1
        u0
    ))
)

(define-private (calculate-positive-stake-weight (validator-index uint) (accumulator uint))
    accumulator ;; Simplified implementation
)

(define-private (calculate-negative-stake-weight (validator-index uint) (accumulator uint))
    accumulator ;; Simplified implementation
)

(define-private (update-validator-accuracy (validator principal) (correct-vote bool))
    (match (map-get? reputation-validators validator)
        validator-data
        (let (
            (current-accuracy (get accuracy-score validator-data))
            (new-accuracy (if correct-vote
                (let ((increased-accuracy (+ current-accuracy u50)))
                    (if (> increased-accuracy u10000) u10000 increased-accuracy))
                (let ((decreased-accuracy (- current-accuracy u100)))
                    (if (< current-accuracy u100) u0 decreased-accuracy))
            ))
        )
        (map-set reputation-validators validator
            (merge validator-data {
                accuracy-score: new-accuracy,
                total-attestations: (+ (get total-attestations validator-data) u1)
            })
        ))
        false
    )
)

;; Public Functions
(define-public (initialize-domains)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (map-set domain-configurations DOMAIN_PROFESSIONAL {
            active: true,
            minimum-stake: u500,
            decay-multiplier: u100,
            max-score-cap: u8000
        })
        (map-set domain-configurations DOMAIN_ACADEMIC {
            active: true,
            minimum-stake: u750,
            decay-multiplier: u80,
            max-score-cap: u9000
        })
        (map-set domain-configurations DOMAIN_FINANCIAL {
            active: true,
            minimum-stake: u1000,
            decay-multiplier: u120,
            max-score-cap: u10000
        })
        (map-set domain-configurations DOMAIN_SOCIAL {
            active: true,
            minimum-stake: u300,
            decay-multiplier: u150,
            max-score-cap: u6000
        })
        (ok true)
    )
)

(define-public (register-as-validator (stake-amount uint))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (>= stake-amount MIN_VALIDATOR_STAKE) ERR_INSUFFICIENT_STAKE)
        (map-set reputation-validators tx-sender {
            stake-amount: stake-amount,
            total-attestations: u0,
            accuracy-score: u5000, ;; Starting neutral score
            registration-block: block-height,
            active: true
        })
        (var-set total-validators (+ (var-get total-validators) u1))
        (ok true)
    )
)

(define-public (issue-credential-attestation 
    (subject principal) 
    (domain uint) 
    (reputation-delta uint) 
    (proof-hash (buff 32)) 
    (stake-amount uint)
    (expiry-blocks uint))
    (let (
        (attestation-id (+ (var-get total-attestations) u1))
        (domain-config (unwrap! (map-get? domain-configurations domain) ERR_INVALID_DOMAIN))
    )
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (validate-domain domain) ERR_INVALID_DOMAIN)
        (asserts! (is-domain-active domain) ERR_DOMAIN_NOT_ACTIVE)
        (asserts! (>= stake-amount (get minimum-stake domain-config)) ERR_INSUFFICIENT_STAKE)
        (asserts! (<= reputation-delta u1000) ERR_INVALID_REPUTATION_SCORE)
        (asserts! (<= expiry-blocks MAX_ATTESTATION_LIFETIME) ERR_CREDENTIAL_EXPIRED)
        
        (map-set credential-attestations attestation-id {
            issuer: tx-sender,
            subject: subject,
            domain: domain,
            reputation-delta: reputation-delta,
            proof-hash: proof-hash,
            stake-amount: stake-amount,
            timestamp: block-height,
            expiry: (+ block-height expiry-blocks),
            verified: false,
            validator-count: u0
        })
        
        (var-set total-attestations attestation-id)
        (ok attestation-id)
    ))
)

(define-public (validate-attestation (attestation-id uint) (vote bool) (confidence uint))
    (let (
        (attestation (unwrap! (map-get? credential-attestations attestation-id) ERR_ATTESTATION_NOT_FOUND))
        (validator (unwrap! (map-get? reputation-validators tx-sender) ERR_VALIDATOR_NOT_REGISTERED))
        (stake-to-lock (/ (* (get stake-amount validator) confidence) u100))
    )
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (get active validator) ERR_VALIDATOR_NOT_REGISTERED)
        (asserts! (<= confidence u100) ERR_INVALID_REPUTATION_SCORE)
        (asserts! (< block-height (get expiry attestation)) ERR_CREDENTIAL_EXPIRED)
        (asserts! (>= (get stake-amount validator) stake-to-lock) ERR_INSUFFICIENT_STAKE)
        
        (map-set validator-attestation-history 
            {validator: tx-sender, attestation-id: attestation-id}
            {
                vote: vote,
                confidence: confidence,
                stake-locked: stake-to-lock,
                timestamp: block-height
            }
        )
        
        (map-set credential-attestations attestation-id
            (merge attestation {
                validator-count: (+ (get validator-count attestation) u1)
            })
        )
        
        (ok true)
    ))
)

(define-public (finalize-attestation (attestation-id uint))
    (let (
        (attestation (unwrap! (map-get? credential-attestations attestation-id) ERR_ATTESTATION_NOT_FOUND))
        (consensus-result (calculate-stake-weighted-consensus attestation-id))
        (subject (get subject attestation))
        (domain (get domain attestation))
        (reputation-delta (get reputation-delta attestation))
    )
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (>= (get validator-count attestation) (var-get minimum-consensus-threshold)) ERR_INSUFFICIENT_REPUTATION)
        (asserts! (< block-height (get expiry attestation)) ERR_CREDENTIAL_EXPIRED)
        
        (if (is-eq consensus-result u1)
            (begin
                (map-set credential-attestations attestation-id
                    (merge attestation {verified: true})
                )
                (try! (update-user-reputation subject domain reputation-delta))
                (ok true)
            )
            (begin
                (map-set credential-attestations attestation-id
                    (merge attestation {verified: false})
                )
                (ok false)
            )
        )
    ))
)

(define-public (update-user-reputation (user principal) (domain uint) (reputation-delta uint))
    (let (
        (current-reputation (default-to 
            {
                reputation-score: u0,
                last-updated: block-height,
                total-attestations: u0,
                positive-votes: u0,
                negative-votes: u0,
                stake-weight: u0
            }
            (map-get? user-reputation-matrix {user: user, domain: domain})
        ))
        (decayed-score (calculate-reputation-decay 
            (get reputation-score current-reputation) 
            (get last-updated current-reputation)
        ))
        (new-score (let ((calculated-score (+ decayed-score reputation-delta)))
                       (if (> calculated-score MAX_REPUTATION_SCORE) MAX_REPUTATION_SCORE calculated-score)))
        (domain-config (unwrap! (map-get? domain-configurations domain) ERR_INVALID_DOMAIN))
    )
    (begin
        (asserts! (validate-domain domain) ERR_INVALID_DOMAIN)
        (asserts! (is-domain-active domain) ERR_DOMAIN_NOT_ACTIVE)
        (asserts! (<= new-score (get max-score-cap domain-config)) ERR_INVALID_REPUTATION_SCORE)
        
        (map-set user-reputation-matrix {user: user, domain: domain}
            (merge current-reputation {
                reputation-score: new-score,
                last-updated: block-height,
                total-attestations: (+ (get total-attestations current-reputation) u1),
                positive-votes: (if (> reputation-delta u0) 
                    (+ (get positive-votes current-reputation) u1) 
                    (get positive-votes current-reputation)
                ),
                negative-votes: (if (is-eq reputation-delta u0) 
                    (+ (get negative-votes current-reputation) u1) 
                    (get negative-votes current-reputation)
                )
            })
        )
        (ok true)
    ))
)

(define-public (set-privacy-settings 
    (selective-disclosure bool) 
    (ring-signature-size uint) 
    (privacy-level uint) 
    (authorized-verifiers (list 10 principal)))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (<= privacy-level u3) ERR_INVALID_REPUTATION_SCORE)
        (asserts! (and (>= ring-signature-size u3) (<= ring-signature-size u100)) ERR_INVALID_REPUTATION_SCORE)
        
        (map-set user-privacy-settings tx-sender {
            selective-disclosure: selective-disclosure,
            ring-signature-size: ring-signature-size,
            privacy-level: privacy-level,
            authorized-verifiers: authorized-verifiers
        })
        (ok true)
    )
)

(define-public (bridge-cross-chain-reputation 
    (target-chain-id uint) 
    (external-address (buff 32)) 
    (reputation-snapshot uint))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (<= reputation-snapshot MAX_REPUTATION_SCORE) ERR_INVALID_REPUTATION_SCORE)
        
        (map-set cross-chain-reputation-bridges {target-chain-id: target-chain-id, user: tx-sender} {
            external-address: external-address,
            reputation-snapshot: reputation-snapshot,
            bridge-timestamp: block-height,
            verified: false
        })
        (ok true)
    )
)

(define-public (delegate-organization-reputation 
    (member principal) 
    (inherited-weight uint) 
    (role-multiplier uint))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (<= inherited-weight u100) ERR_INVALID_REPUTATION_SCORE)
        (asserts! (<= role-multiplier u500) ERR_INVALID_REPUTATION_SCORE)
        
        (map-set organization-reputation-inheritance {organization: tx-sender, member: member} {
            inherited-weight: inherited-weight,
            role-multiplier: role-multiplier,
            delegation-timestamp: block-height,
            active: true
        })
        (ok true)
    )
)

(define-public (revoke-organization-delegation (member principal))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        
        (match (map-get? organization-reputation-inheritance {organization: tx-sender, member: member})
            delegation-data
            (begin
                (map-set organization-reputation-inheritance {organization: tx-sender, member: member}
                    (merge delegation-data {active: false})
                )
                (ok true)
            )
            ERR_ATTESTATION_NOT_FOUND
        )
    )
)

(define-public (update-validator-stake (new-stake-amount uint))
    (begin
        (asserts! (not (var-get contract-paused)) ERR_UNAUTHORIZED)
        (asserts! (>= new-stake-amount MIN_VALIDATOR_STAKE) ERR_INSUFFICIENT_STAKE)
        
        (match (map-get? reputation-validators tx-sender)
            validator-data
            (begin
                (map-set reputation-validators tx-sender
                    (merge validator-data {stake-amount: new-stake-amount})
                )
                (ok true)
            )
            ERR_VALIDATOR_NOT_REGISTERED
        )
    )
)

(define-public (pause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set contract-paused true)
        (ok true)
    )
)

(define-public (unpause-contract)
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (var-set contract-paused false)
        (ok true)
    )
)

(define-public (update-decay-rate (new-decay-rate uint))
    (begin
        (asserts! (is-eq tx-sender CONTRACT_OWNER) ERR_UNAUTHORIZED)
        (asserts! (<= new-decay-rate u1000) ERR_INVALID_DECAY_RATE)
        (var-set reputation-decay-rate new-decay-rate)
        (ok true)
    )
)

;; Read-only Functions
(define-read-only (get-user-reputation (user principal) (domain uint))
    (match (map-get? user-reputation-matrix {user: user, domain: domain})
        reputation-data
        (let (
            (decayed-score (calculate-reputation-decay 
                (get reputation-score reputation-data) 
                (get last-updated reputation-data)
            ))
        )
        (ok (merge reputation-data {reputation-score: decayed-score}))
        )
        (ok {
            reputation-score: u0,
            last-updated: block-height,
            total-attestations: u0,
            positive-votes: u0,
            negative-votes: u0,
            stake-weight: u0
        })
    )
)

(define-read-only (get-attestation-details (attestation-id uint))
    (ok (map-get? credential-attestations attestation-id))
)

(define-read-only (get-validator-info (validator principal))
    (ok (map-get? reputation-validators validator))
)

(define-read-only (get-domain-config (domain uint))
    (ok (map-get? domain-configurations domain))
)

(define-read-only (get-contract-stats)
    (ok {
        total-validators: (var-get total-validators),
        total-attestations: (var-get total-attestations),
        contract-paused: (var-get contract-paused),
        reputation-decay-rate: (var-get reputation-decay-rate),
        minimum-consensus-threshold: (var-get minimum-consensus-threshold)
    })
)

(define-read-only (get-privacy-settings (user principal))
    (ok (map-get? user-privacy-settings user))
)

(define-read-only (is-attestation-expired (attestation-id uint))
    (match (map-get? credential-attestations attestation-id)
        attestation
        (ok (>= block-height (get expiry attestation)))
        (ok true)
    )
)