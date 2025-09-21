;; Neural Data Sovereignty Vault Contract
;; A secure storage system for neural data with user-controlled access permissions

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-DATA-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-PARAMETERS (err u400))
(define-constant ERR-CONSENT-REQUIRED (err u403))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))

;; Data structures

;; Neural data record with encryption metadata and access controls
(define-map neural-data-records
  { owner: principal, data-id: (buff 32) }
  {
    data-hash: (buff 32),
    encryption-metadata: (string-utf8 256),
    timestamp: uint,
    data-type: (string-ascii 64),
    storage-location: (string-utf8 256),
    data-size: uint,
    access-counter: uint,
    is-active: bool
  }
)

;; Access permissions for neural data
(define-map access-permissions
  { data-id: (buff 32), accessor: principal }
  {
    granted-by: principal,
    granted-at: uint,
    expiration: uint,
    access-type: (string-ascii 16),
    purpose: (string-utf8 256),
    payment-required: uint,
    revocable: bool
  }
)

;; Research consent records
(define-map research-consents
  { subject: principal, research-id: (buff 32) }
  {
    study-name: (string-utf8 256),
    institution: principal,
    consent-given-at: uint,
    expiration-time: uint,
    data-use-limitations: (string-utf8 256),
    compensation-amount: uint,
    withdrawal-mechanism: (string-ascii 64),
    is-active: bool
  }
)

;; User data statistics and preferences
(define-map user-profiles
  { user: principal }
  {
    total-data-stored: uint,
    default-anonymization-level: uint,
    auto-consent: bool,
    earnings-total: uint,
    reputation-score: uint,
    notification-preferences: (string-utf8 256)
  }
)

;; State variables
(define-data-var total-data-records uint u0)
(define-data-var total-research-consents uint u0)
(define-data-var vault-fee-percentage uint u5)
(define-data-var min-storage-fee uint u1000000)

;; Get the contract owner
(define-private (contract-owner) 
  (as-contract tx-sender))

;; Store a new neural data record
(define-public (store-neural-data 
  (data-id (buff 32)) 
  (data-hash (buff 32)) 
  (encryption-metadata (string-utf8 256)) 
  (data-type (string-ascii 64))
  (storage-location (string-utf8 256))
  (data-size uint))
  (let 
    ((existing-data (map-get? neural-data-records {owner: tx-sender, data-id: data-id})))
    
    (asserts! (is-none existing-data) ERR-ALREADY-EXISTS)
    (asserts! (>= (stx-get-balance tx-sender) (var-get min-storage-fee)) ERR-INSUFFICIENT-FUNDS)
    
    (map-set neural-data-records 
      {owner: tx-sender, data-id: data-id}
      {
        data-hash: data-hash,
        encryption-metadata: encryption-metadata,
        timestamp: burn-block-height,
        data-type: data-type,
        storage-location: storage-location,
        data-size: data-size,
        access-counter: u0,
        is-active: true
      })
    
    (match (map-get? user-profiles {user: tx-sender})
      existing-profile (map-set user-profiles 
                         {user: tx-sender}
                         (merge existing-profile 
                           {total-data-stored: (+ (get total-data-stored existing-profile) u1)}))
      (map-set user-profiles
        {user: tx-sender}
        {
          total-data-stored: u1,
          default-anonymization-level: u5,
          auto-consent: false,
          earnings-total: u0,
          reputation-score: u70,
          notification-preferences: u"{\"email\":true,\"app\":true}"
        })
    )
    
    (var-set total-data-records (+ (var-get total-data-records) u1))
    (ok data-id)))

;; Grant access to neural data
(define-public (grant-access 
  (data-id (buff 32)) 
  (accessor principal) 
  (access-type (string-ascii 16)) 
  (purpose (string-utf8 256))
  (expiration uint)
  (payment-required uint)
  (revocable bool))
  (let 
    ((existing-data (map-get? neural-data-records {owner: tx-sender, data-id: data-id})))
    
    (asserts! (is-some existing-data) ERR-DATA-NOT-FOUND)
    (asserts! (is-eq (get is-active (unwrap-panic existing-data)) true) ERR-DATA-NOT-FOUND)
    (asserts! (or (is-eq access-type "read") 
                 (is-eq access-type "analyze") 
                 (is-eq access-type "modify")) ERR-INVALID-PARAMETERS)
    
    (map-set access-permissions
      {data-id: data-id, accessor: accessor}
      {
        granted-by: tx-sender,
        granted-at: burn-block-height,
        expiration: expiration,
        access-type: access-type,
        purpose: purpose,
        payment-required: payment-required,
        revocable: revocable
      })
    
    (ok true)))

;; Access data with permission
(define-public (access-data (data-id (buff 32)) (owner principal))
  (let 
    ((existing-data (map-get? neural-data-records {owner: owner, data-id: data-id}))
     (permission (map-get? access-permissions {data-id: data-id, accessor: tx-sender})))
    
    (asserts! (is-some existing-data) ERR-DATA-NOT-FOUND)
    (asserts! (get is-active (unwrap-panic existing-data)) ERR-DATA-NOT-FOUND)
    (asserts! (is-some permission) ERR-NOT-AUTHORIZED)
    
    (if (> (get expiration (unwrap-panic permission)) u0)
        (asserts! (< burn-block-height (get expiration (unwrap-panic permission))) ERR-NOT-AUTHORIZED)
        true)
    
    (map-set neural-data-records 
      {owner: owner, data-id: data-id}
      (merge (unwrap-panic existing-data)
        {access-counter: (+ (get access-counter (unwrap-panic existing-data)) u1)}))
    
    (ok {
      data-hash: (get data-hash (unwrap-panic existing-data)),
      encryption-metadata: (get encryption-metadata (unwrap-panic existing-data)),
      storage-location: (get storage-location (unwrap-panic existing-data)),
      access-type: (get access-type (unwrap-panic permission))
    })))

;; Provide consent for research
(define-public (provide-research-consent 
  (research-id (buff 32)) 
  (institution principal) 
  (study-name (string-utf8 256))
  (data-use-limitations (string-utf8 256))
  (expiration-time uint)
  (compensation-amount uint))
  (begin
    (map-set research-consents
      {subject: tx-sender, research-id: research-id}
      {
        study-name: study-name,
        institution: institution,
        consent-given-at: burn-block-height,
        expiration-time: expiration-time,
        data-use-limitations: data-use-limitations,
        compensation-amount: compensation-amount,
        withdrawal-mechanism: "opt-out",
        is-active: true
      })
    
    (var-set total-research-consents (+ (var-get total-research-consents) u1))
    
    (if (> compensation-amount u0)
        (try! (stx-transfer? compensation-amount institution tx-sender))
        true)
    
    (match (map-get? user-profiles {user: tx-sender})
      existing-profile (map-set user-profiles 
                         {user: tx-sender}
                         (merge existing-profile 
                           {earnings-total: (+ (get earnings-total existing-profile) compensation-amount)}))
      false)
    
    (ok research-id)))

;; Revoke access permission
(define-public (revoke-access (data-id (buff 32)) (accessor principal))
  (let 
    ((permission (map-get? access-permissions {data-id: data-id, accessor: accessor})))
    
    (asserts! (is-some permission) ERR-DATA-NOT-FOUND)
    (asserts! (or 
               (is-eq tx-sender (get granted-by (unwrap-panic permission)))
               (is-eq tx-sender accessor))
             ERR-NOT-AUTHORIZED)
    (asserts! (get revocable (unwrap-panic permission)) ERR-NOT-AUTHORIZED)
    
    (map-delete access-permissions {data-id: data-id, accessor: accessor})
    (ok true)))

;; Withdraw research consent
(define-public (withdraw-research-consent (research-id (buff 32)))
  (let 
    ((consent (map-get? research-consents {subject: tx-sender, research-id: research-id})))
    
    (asserts! (is-some consent) ERR-DATA-NOT-FOUND)
    
    (map-set research-consents
      {subject: tx-sender, research-id: research-id}
      (merge (unwrap-panic consent)
        {is-active: false}))
    
    (ok research-id)))

;; Update user profile
(define-public (update-user-profile 
  (default-anonymization-level uint) 
  (auto-consent bool) 
  (notification-preferences (string-utf8 256)))
  (let 
    ((existing-profile (map-get? user-profiles {user: tx-sender})))
    
    (asserts! (is-some existing-profile) ERR-DATA-NOT-FOUND)
    (asserts! (<= default-anonymization-level u10) ERR-INVALID-PARAMETERS)
    
    (map-set user-profiles 
      {user: tx-sender}
      (merge (unwrap-panic existing-profile)
        {
          default-anonymization-level: default-anonymization-level,
          auto-consent: auto-consent,
          notification-preferences: notification-preferences
        }))
    
    (ok true)))

;; Read-only functions

(define-read-only (get-neural-data-record (owner principal) (data-id (buff 32)))
  (map-get? neural-data-records {owner: owner, data-id: data-id}))

(define-read-only (get-access-permission (data-id (buff 32)) (accessor principal))
  (map-get? access-permissions {data-id: data-id, accessor: accessor}))

(define-read-only (get-research-consent (subject principal) (research-id (buff 32)))
  (map-get? research-consents {subject: subject, research-id: research-id}))

(define-read-only (get-user-profile (user principal))
  (map-get? user-profiles {user: user}))

(define-read-only (get-vault-statistics)
  {
    total-data-records: (var-get total-data-records),
    total-research-consents: (var-get total-research-consents),
    vault-fee-percentage: (var-get vault-fee-percentage),
    min-storage-fee: (var-get min-storage-fee)
  })

(define-read-only (verify-research-consent (subject principal) (research-id (buff 32)))
  (let 
    ((consent (map-get? research-consents {subject: subject, research-id: research-id})))
    
    (if (and (is-some consent) (get is-active (unwrap-panic consent)))
        (if (> (get expiration-time (unwrap-panic consent)) u0)
            (if (< burn-block-height (get expiration-time (unwrap-panic consent)))
                (ok true)
                (ok false))
            (ok true))
        (ok false))))
