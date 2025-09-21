;; Cognitive Enhancement Marketplace Contract
;; Facilitates sharing of neural training protocols and cognitive enhancement techniques

;; Error codes
(define-constant ERR-NOT-AUTHORIZED (err u401))
(define-constant ERR-PROTOCOL-NOT-FOUND (err u404))
(define-constant ERR-ALREADY-EXISTS (err u409))
(define-constant ERR-INVALID-PARAMETERS (err u400))
(define-constant ERR-INSUFFICIENT-FUNDS (err u402))
(define-constant ERR-PURCHASE-FAILED (err u403))
(define-constant ERR-PROTOCOL-INACTIVE (err u405))

;; Enhancement protocols available in the marketplace
(define-map enhancement-protocols
  { protocol-id: (buff 32) }
  {
    creator: principal,
    title: (string-utf8 256),
    description: (string-utf8 1024),
    category: (string-ascii 64),
    protocol-data-hash: (buff 32),
    price: uint,
    created-at: uint,
    updated-at: uint,
    total-purchases: uint,
    average-rating: uint,
    rating-count: uint,
    effectiveness-score: uint,
    difficulty-level: uint,
    duration-weeks: uint,
    is-active: bool,
    is-verified: bool
  }
)

;; User purchases and access records
(define-map protocol-purchases
  { buyer: principal, protocol-id: (buff 32) }
  {
    purchased-at: uint,
    price-paid: uint,
    seller: principal,
    access-granted: bool,
    completion-status: (string-ascii 16),
    progress-percentage: uint,
    started-at: uint,
    completed-at: uint
  }
)

;; Protocol ratings and reviews
(define-map protocol-ratings
  { protocol-id: (buff 32), reviewer: principal }
  {
    rating: uint,
    review-text: (string-utf8 512),
    effectiveness-rating: uint,
    difficulty-rating: uint,
    time-investment: uint,
    results-achieved: (string-utf8 256),
    would-recommend: bool,
    rated-at: uint
  }
)

;; Research contributions and data sharing
(define-map research-contributions
  { contributor: principal, contribution-id: (buff 32) }
  {
    data-type: (string-ascii 64),
    study-title: (string-utf8 256),
    contribution-description: (string-utf8 512),
    data-hash: (buff 32),
    compensation-amount: uint,
    contribution-date: uint,
    verification-status: (string-ascii 16),
    research-institution: principal,
    anonymization-level: uint,
    is-published: bool
  }
)

;; Verified cognitive improvement programs
(define-map improvement-programs
  { program-id: (buff 32) }
  {
    program-name: (string-utf8 256),
    creator-institution: principal,
    scientific-backing: (string-utf8 512),
    target-improvement: (string-ascii 64),
    success-rate: uint,
    participant-count: uint,
    program-duration: uint,
    enrollment-fee: uint,
    prerequisites: (string-utf8 256),
    outcome-metrics: (string-utf8 512),
    certification-provided: bool,
    is-active: bool
  }
)

;; Creator profiles and statistics
(define-map creator-profiles
  { creator: principal }
  {
    total-protocols-created: uint,
    total-earnings: uint,
    average-protocol-rating: uint,
    total-ratings-received: uint,
    reputation-score: uint,
    is-verified-creator: bool,
    specialization: (string-utf8 256),
    credentials: (string-utf8 512),
    joined-at: uint
  }
)

;; Marketplace statistics
(define-data-var total-protocols uint u0)
(define-data-var total-purchases uint u0)
(define-data-var total-earnings uint u0)
(define-data-var marketplace-fee-percentage uint u5)
(define-data-var min-protocol-price uint u100000)

;; Get contract owner
(define-private (contract-owner)
  (as-contract tx-sender))

;; Create a new enhancement protocol
(define-public (create-enhancement-protocol
  (protocol-id (buff 32))
  (title (string-utf8 256))
  (description (string-utf8 1024))
  (category (string-ascii 64))
  (protocol-data-hash (buff 32))
  (price uint)
  (difficulty-level uint)
  (duration-weeks uint))
  (let 
    ((existing-protocol (map-get? enhancement-protocols {protocol-id: protocol-id})))
    
    (asserts! (is-none existing-protocol) ERR-ALREADY-EXISTS)
    (asserts! (>= price (var-get min-protocol-price)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= difficulty-level u1) (<= difficulty-level u10)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= duration-weeks u1) (<= duration-weeks u52)) ERR-INVALID-PARAMETERS)
    
    (map-set enhancement-protocols
      {protocol-id: protocol-id}
      {
        creator: tx-sender,
        title: title,
        description: description,
        category: category,
        protocol-data-hash: protocol-data-hash,
        price: price,
        created-at: burn-block-height,
        updated-at: burn-block-height,
        total-purchases: u0,
        average-rating: u0,
        rating-count: u0,
        effectiveness-score: u0,
        difficulty-level: difficulty-level,
        duration-weeks: duration-weeks,
        is-active: true,
        is-verified: false
      })
    
    (match (map-get? creator-profiles {creator: tx-sender})
      existing-profile (map-set creator-profiles
                         {creator: tx-sender}
                         (merge existing-profile
                           {total-protocols-created: (+ (get total-protocols-created existing-profile) u1)}))
      (map-set creator-profiles
        {creator: tx-sender}
        {
          total-protocols-created: u1,
          total-earnings: u0,
          average-protocol-rating: u0,
          total-ratings-received: u0,
          reputation-score: u50,
          is-verified-creator: false,
          specialization: u"General Cognitive Enhancement",
          credentials: u"None provided",
          joined-at: burn-block-height
        }))
    
    (var-set total-protocols (+ (var-get total-protocols) u1))
    (ok protocol-id)))

;; Purchase access to an enhancement protocol
(define-public (purchase-protocol (protocol-id (buff 32)))
  (let 
    ((protocol (unwrap! (map-get? enhancement-protocols {protocol-id: protocol-id}) ERR-PROTOCOL-NOT-FOUND))
     (existing-purchase (map-get? protocol-purchases {buyer: tx-sender, protocol-id: protocol-id})))
    
    (asserts! (is-none existing-purchase) ERR-ALREADY-EXISTS)
    (asserts! (get is-active protocol) ERR-PROTOCOL-INACTIVE)
    (asserts! (>= (stx-get-balance tx-sender) (get price protocol)) ERR-INSUFFICIENT-FUNDS)
    
    ;; Calculate fees
    (let ((marketplace-fee (/ (* (get price protocol) (var-get marketplace-fee-percentage)) u100))
          (creator-payment (- (get price protocol) marketplace-fee)))
      
      ;; Transfer payment to creator
      (try! (stx-transfer? creator-payment tx-sender (get creator protocol)))
      
      ;; Record purchase
      (map-set protocol-purchases
        {buyer: tx-sender, protocol-id: protocol-id}
        {
          purchased-at: burn-block-height,
          price-paid: (get price protocol),
          seller: (get creator protocol),
          access-granted: true,
          completion-status: "not-started",
          progress-percentage: u0,
          started-at: u0,
          completed-at: u0
        })
      
      ;; Update protocol statistics
      (map-set enhancement-protocols
        {protocol-id: protocol-id}
        (merge protocol
          {
            total-purchases: (+ (get total-purchases protocol) u1),
            updated-at: burn-block-height
          }))
      
      ;; Update creator earnings
      (match (map-get? creator-profiles {creator: (get creator protocol)})
        creator-profile (map-set creator-profiles
                          {creator: (get creator protocol)}
                          (merge creator-profile
                            {total-earnings: (+ (get total-earnings creator-profile) creator-payment)}))
        false)
      
      ;; Update marketplace totals
      (var-set total-purchases (+ (var-get total-purchases) u1))
      (var-set total-earnings (+ (var-get total-earnings) (get price protocol)))
      
      (ok protocol-id))))

;; Rate and review a protocol
(define-public (rate-protocol
  (protocol-id (buff 32))
  (rating uint)
  (review-text (string-utf8 512))
  (effectiveness-rating uint)
  (difficulty-rating uint)
  (time-investment uint)
  (results-achieved (string-utf8 256))
  (would-recommend bool))
  (let 
    ((protocol (unwrap! (map-get? enhancement-protocols {protocol-id: protocol-id}) ERR-PROTOCOL-NOT-FOUND))
     (purchase (unwrap! (map-get? protocol-purchases {buyer: tx-sender, protocol-id: protocol-id}) ERR-NOT-AUTHORIZED))
     (existing-rating (map-get? protocol-ratings {protocol-id: protocol-id, reviewer: tx-sender})))
    
    (asserts! (and (>= rating u1) (<= rating u10)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= effectiveness-rating u1) (<= effectiveness-rating u10)) ERR-INVALID-PARAMETERS)
    (asserts! (and (>= difficulty-rating u1) (<= difficulty-rating u10)) ERR-INVALID-PARAMETERS)
    (asserts! (get access-granted purchase) ERR-NOT-AUTHORIZED)
    
    ;; Store the rating
    (map-set protocol-ratings
      {protocol-id: protocol-id, reviewer: tx-sender}
      {
        rating: rating,
        review-text: review-text,
        effectiveness-rating: effectiveness-rating,
        difficulty-rating: difficulty-rating,
        time-investment: time-investment,
        results-achieved: results-achieved,
        would-recommend: would-recommend,
        rated-at: burn-block-height
      })
    
    ;; Update protocol average rating
    (let ((current-total-rating (* (get average-rating protocol) (get rating-count protocol)))
          (new-rating-count (if (is-some existing-rating) 
                              (get rating-count protocol) 
                              (+ (get rating-count protocol) u1)))
          (new-total-rating (if (is-some existing-rating)
                              (+ (- current-total-rating (get rating (unwrap-panic existing-rating))) rating)
                              (+ current-total-rating rating)))
          (new-average-rating (if (> new-rating-count u0) (/ new-total-rating new-rating-count) u0)))
      
      (map-set enhancement-protocols
        {protocol-id: protocol-id}
        (merge protocol
          {
            average-rating: new-average-rating,
            rating-count: new-rating-count,
            effectiveness-score: effectiveness-rating,
            updated-at: burn-block-height
          }))
      
      ;; Update creator profile ratings
      (match (map-get? creator-profiles {creator: (get creator protocol)})
        creator-profile (let ((total-creator-ratings (* (get average-protocol-rating creator-profile) 
                                                          (get total-ratings-received creator-profile)))
                              (new-creator-total-ratings (if (is-some existing-rating)
                                                          total-creator-ratings
                                                          (+ total-creator-ratings rating)))
                              (new-creator-rating-count (if (is-some existing-rating)
                                                         (get total-ratings-received creator-profile)
                                                         (+ (get total-ratings-received creator-profile) u1)))
                              (new-creator-average (if (> new-creator-rating-count u0)
                                                    (/ new-creator-total-ratings new-creator-rating-count) u0)))
                          (map-set creator-profiles
                            {creator: (get creator protocol)}
                            (merge creator-profile
                              {
                                average-protocol-rating: new-creator-average,
                                total-ratings-received: new-creator-rating-count
                              })))
        false)
      
      (ok true))))

;; Submit data for research contribution
(define-public (contribute-research-data
  (contribution-id (buff 32))
  (data-type (string-ascii 64))
  (study-title (string-utf8 256))
  (contribution-description (string-utf8 512))
  (data-hash (buff 32))
  (research-institution principal)
  (anonymization-level uint))
  (let 
    ((existing-contribution (map-get? research-contributions 
                              {contributor: tx-sender, contribution-id: contribution-id})))
    
    (asserts! (is-none existing-contribution) ERR-ALREADY-EXISTS)
    (asserts! (and (>= anonymization-level u1) (<= anonymization-level u10)) ERR-INVALID-PARAMETERS)
    
    (map-set research-contributions
      {contributor: tx-sender, contribution-id: contribution-id}
      {
        data-type: data-type,
        study-title: study-title,
        contribution-description: contribution-description,
        data-hash: data-hash,
        compensation-amount: u0,
        contribution-date: burn-block-height,
        verification-status: "pending",
        research-institution: research-institution,
        anonymization-level: anonymization-level,
        is-published: false
      })
    
    (ok contribution-id)))

;; Update purchase progress
(define-public (update-progress
  (protocol-id (buff 32))
  (completion-status (string-ascii 16))
  (progress-percentage uint))
  (let 
    ((purchase (unwrap! (map-get? protocol-purchases {buyer: tx-sender, protocol-id: protocol-id}) ERR-NOT-AUTHORIZED)))
    
    (asserts! (get access-granted purchase) ERR-NOT-AUTHORIZED)
    (asserts! (<= progress-percentage u100) ERR-INVALID-PARAMETERS)
    
    (map-set protocol-purchases
      {buyer: tx-sender, protocol-id: protocol-id}
      (merge purchase
        {
          completion-status: completion-status,
          progress-percentage: progress-percentage,
          started-at: (if (is-eq (get started-at purchase) u0) burn-block-height (get started-at purchase)),
          completed-at: (if (is-eq completion-status "completed") burn-block-height u0)
        }))
    
    (ok true)))

;; Create improvement program
(define-public (create-improvement-program
  (program-id (buff 32))
  (program-name (string-utf8 256))
  (scientific-backing (string-utf8 512))
  (target-improvement (string-ascii 64))
  (program-duration uint)
  (enrollment-fee uint)
  (prerequisites (string-utf8 256))
  (outcome-metrics (string-utf8 512)))
  (let 
    ((existing-program (map-get? improvement-programs {program-id: program-id})))
    
    (asserts! (is-none existing-program) ERR-ALREADY-EXISTS)
    (asserts! (> program-duration u0) ERR-INVALID-PARAMETERS)
    
    (map-set improvement-programs
      {program-id: program-id}
      {
        program-name: program-name,
        creator-institution: tx-sender,
        scientific-backing: scientific-backing,
        target-improvement: target-improvement,
        success-rate: u0,
        participant-count: u0,
        program-duration: program-duration,
        enrollment-fee: enrollment-fee,
        prerequisites: prerequisites,
        outcome-metrics: outcome-metrics,
        certification-provided: false,
        is-active: true
      })
    
    (ok program-id)))

;; Deactivate protocol
(define-public (deactivate-protocol (protocol-id (buff 32)))
  (let 
    ((protocol (unwrap! (map-get? enhancement-protocols {protocol-id: protocol-id}) ERR-PROTOCOL-NOT-FOUND)))
    
    (asserts! (is-eq tx-sender (get creator protocol)) ERR-NOT-AUTHORIZED)
    
    (map-set enhancement-protocols
      {protocol-id: protocol-id}
      (merge protocol {is-active: false, updated-at: burn-block-height}))
    
    (ok true)))

;; Read-only functions

(define-read-only (get-enhancement-protocol (protocol-id (buff 32)))
  (map-get? enhancement-protocols {protocol-id: protocol-id}))

(define-read-only (get-protocol-purchase (buyer principal) (protocol-id (buff 32)))
  (map-get? protocol-purchases {buyer: buyer, protocol-id: protocol-id}))

(define-read-only (get-protocol-rating (protocol-id (buff 32)) (reviewer principal))
  (map-get? protocol-ratings {protocol-id: protocol-id, reviewer: reviewer}))

(define-read-only (get-research-contribution (contributor principal) (contribution-id (buff 32)))
  (map-get? research-contributions {contributor: contributor, contribution-id: contribution-id}))

(define-read-only (get-improvement-program (program-id (buff 32)))
  (map-get? improvement-programs {program-id: program-id}))

(define-read-only (get-creator-profile (creator principal))
  (map-get? creator-profiles {creator: creator}))

(define-read-only (get-marketplace-statistics)
  {
    total-protocols: (var-get total-protocols),
    total-purchases: (var-get total-purchases),
    total-earnings: (var-get total-earnings),
    marketplace-fee-percentage: (var-get marketplace-fee-percentage),
    min-protocol-price: (var-get min-protocol-price)
  })

(define-read-only (has-purchased-protocol (buyer principal) (protocol-id (buff 32)))
  (is-some (map-get? protocol-purchases {buyer: buyer, protocol-id: protocol-id})))
