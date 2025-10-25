;; MusicVault - Decentralized Music Rights & Royalty Distribution

;; Error Definitions
(define-constant ERR_FORBIDDEN (err u600))
(define-constant ERR_MANAGER_REQUIRED (err u601))
(define-constant ERR_DUPLICATE_REGISTRATION (err u602))
(define-constant ERR_NOT_FOUND (err u603))
(define-constant ERR_INVALID_DATA (err u604))
(define-constant ERR_SERVICE_OFFLINE (err u605))
(define-constant ERR_TRACK_LIMIT_REACHED (err u606))

(define-constant MANAGER tx-sender)
(define-constant REGISTRATION_FEE u150)
(define-constant MAX_TRACKS_PER_ARTIST u400)

;; Platform State
(define-data-var royalty-pool uint u0)
(define-data-var track-id-counter uint u0)
(define-data-var stream-id-counter uint u0)
(define-data-var service-active bool true)

;; Participant Maps
(define-map music-artists principal
    {
        verified: bool,
        tracks-registered: uint,
        popularity-score: uint,
        profile-active: bool,
        onboarded-at: uint,
        last-release: uint,
        total-royalties: uint
    }
)

(define-map rights-auditors principal
    {
        auditing: bool,
        audit-task: uint,
        focus-genre: (string-ascii 64),
        audit-charge: uint,
        audits-complete: uint,
        auditor-reputation: uint
    }
)

(define-map music-tracks uint
    {
        artist-principal: principal,
        genre-category: (string-ascii 64),
        license-fee: uint,
        track-duration: uint,
        available-for-licensing: bool,
        verification-count: uint,
        release-block: uint,
        release-date: uint,
        copyright-expiry: uint,
        track-metadata: (string-ascii 256),
        recording-studio: (string-ascii 128),
        rights-cleared: bool
    }
)

(define-map streaming-records uint
    {
        listener-principal: principal,
        royalty-paid: uint,
        stream-status: (string-ascii 20),
        streamed-at: uint,
        platform-info: (string-ascii 256),
        distributor: (optional principal),
        play-count: uint,
        listener-location: (string-ascii 128)
    }
)

;; Validation Helpers
(define-private (is-manager)
    (is-eq tx-sender MANAGER)
)

(define-private (check-fee (fee uint))
    (>= fee REGISTRATION_FEE)
)

(define-private (check-duration (duration uint))
    (and (> duration u0) (<= duration u3600))
)

(define-private (check-genre (genre (string-ascii 64)))
    (let ((genre-len (len genre)))
        (and (> genre-len u0) (<= genre-len u64))
    )
)

(define-private (compute-royalty-share (amount uint))
    (/ (* amount u125) u10000)
)

;; Query Functions
(define-read-only (lookup-artist (addr principal))
    (map-get? music-artists addr)
)

(define-read-only (lookup-auditor (addr principal))
    (map-get? rights-auditors addr)
)

(define-read-only (lookup-track (id uint))
    (map-get? music-tracks id)
)

(define-read-only (lookup-stream (id uint))
    (map-get? streaming-records id)
)

(define-read-only (get-royalty-pool)
    (var-get royalty-pool)
)

(define-read-only (check-service-status)
    (var-get service-active)
)

;; Core Functions
(define-public (onboard-artist)
    (let ((existing-artist (map-get? music-artists tx-sender)))
    (asserts! (var-get service-active) ERR_SERVICE_OFFLINE)
    (asserts! (is-none existing-artist) ERR_DUPLICATE_REGISTRATION)
    (map-set music-artists tx-sender
        {
            verified: true,
            tracks-registered: u0,
            popularity-score: u100,
            profile-active: true,
            onboarded-at: block-height,
            last-release: block-height,
            total-royalties: u0
        }
    )
    (ok true))
)

(define-public (onboard-auditor (focus-genre (string-ascii 64)))
    (let ((existing-auditor (map-get? rights-auditors tx-sender)))
    (asserts! (var-get service-active) ERR_SERVICE_OFFLINE)
    (asserts! (is-none existing-auditor) ERR_DUPLICATE_REGISTRATION)
    (map-set rights-auditors tx-sender
        {
            auditing: false,
            audit-task: u0,
            focus-genre: focus-genre,
            audit-charge: u0,
            audits-complete: u0,
            auditor-reputation: u300
        }
    )
    (ok true))
)

(define-public (register-track
    (genre-category (string-ascii 64))
    (license-fee uint)
    (track-duration uint)
    (release-date uint)
    (copyright-expiry uint)
    (track-metadata (string-ascii 256))
    (recording-studio (string-ascii 128))
    (rights-cleared bool)
)
    (let (
        (artist-profile (unwrap! (map-get? music-artists tx-sender) ERR_NOT_FOUND))
        (track-id (var-get track-id-counter))
    )
    (asserts! (var-get service-active) ERR_SERVICE_OFFLINE)
    (asserts! (get verified artist-profile) ERR_FORBIDDEN)
    (asserts! (get profile-active artist-profile) ERR_FORBIDDEN)
    (asserts! (< (get tracks-registered artist-profile) MAX_TRACKS_PER_ARTIST) ERR_TRACK_LIMIT_REACHED)
    (asserts! (check-fee license-fee) ERR_INVALID_DATA)
    (asserts! (check-duration track-duration) ERR_INVALID_DATA)
    (asserts! (>= copyright-expiry release-date) ERR_INVALID_DATA)
    (asserts! (check-genre genre-category) ERR_INVALID_DATA)
    
    (map-set music-tracks track-id
        {
            artist-principal: tx-sender,
            genre-category: genre-category,
            license-fee: license-fee,
            track-duration: track-duration,
            available-for-licensing: true,
            verification-count: u0,
            release-block: block-height,
            release-date: release-date,
            copyright-expiry: copyright-expiry,
            track-metadata: track-metadata,
            recording-studio: recording-studio,
            rights-cleared: rights-cleared
        }
    )
    
    (map-set music-artists tx-sender
        (merge artist-profile { 
            tracks-registered: (+ (get tracks-registered artist-profile) u1),
            last-release: block-height
        })
    )
    
    (var-set track-id-counter (+ track-id u1))
    (ok track-id))
)

(define-public (pause-service (status bool))
    (begin
        (asserts! (is-manager) ERR_MANAGER_REQUIRED)
        (var-set service-active status)
        (ok true)
    )
)