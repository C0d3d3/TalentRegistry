;; TalentRegistry: Decentralized Professional Skills Registry
;; Version: 1.0.0

(define-constant ERR-UNAUTHORIZED-ACCESS (err u1))
(define-constant ERR-PROFILE-NOT-EXISTS (err u2))
(define-constant ERR-ALREADY-REGISTERED (err u3))
(define-constant ERR-INVALID-STATE (err u4))
(define-constant ERR-INVALID-RATE (err u5))
(define-constant ERR-INVALID-EXPERTISE (err u6))
(define-constant ERR-INVALID-EXPERIENCE-LEVEL (err u7))
(define-constant ERR-INVALID-PROFESSIONAL-NAME (err u8))
(define-constant ERR-INVALID-BIO (err u9))

(define-constant MIN-HOURLY-RATE u15)

(define-data-var next-profile-id uint u1)

(define-map professional-profiles
    uint
    {
        professional: principal,
        professional-name: (string-utf8 50),
        bio: (string-utf8 200),
        expertise: (string-utf8 15),
        experience-level: (string-utf8 10),
        profile-status: (string-utf8 15),
        hourly-rate-usd: uint
    }
)

(define-private (validate-expertise (expertise (string-utf8 15)))
    (or 
        (is-eq expertise u"Development")
        (is-eq expertise u"Design")
        (is-eq expertise u"Marketing")
        (is-eq expertise u"Writing")
        (is-eq expertise u"Consulting")
        (is-eq expertise u"Education")
    )
)

(define-private (validate-experience-level (experience-level (string-utf8 10)))
    (or 
        (is-eq experience-level u"Junior")
        (is-eq experience-level u"Mid")
        (is-eq experience-level u"Senior")
        (is-eq experience-level u"Lead")
        (is-eq experience-level u"Expert")
    )
)

(define-private (validate-text-content (text (string-utf8 200)) (min-length uint) (max-length uint))
    (let 
        (
            (text-length (len text))
        )
        (and 
            (>= text-length min-length)
            (<= text-length max-length)
        )
    )
)

(define-public (register-professional 
    (professional-name (string-utf8 50))
    (bio (string-utf8 200))
    (expertise (string-utf8 15))
    (experience-level (string-utf8 10))
    (hourly-rate-usd uint)
)
    (let
        (
            (profile-id (var-get next-profile-id))
        )
        (asserts! (validate-text-content professional-name u3 u50) ERR-INVALID-PROFESSIONAL-NAME)
        (asserts! (validate-text-content bio u10 u200) ERR-INVALID-BIO)
        (asserts! (>= hourly-rate-usd MIN-HOURLY-RATE) ERR-INVALID-RATE)
        (asserts! (validate-expertise expertise) ERR-INVALID-EXPERTISE)
        (asserts! (validate-experience-level experience-level) ERR-INVALID-EXPERIENCE-LEVEL)
        
        (map-set professional-profiles profile-id {
            professional: tx-sender,
            professional-name: professional-name,
            bio: bio,
            expertise: expertise,
            experience-level: experience-level,
            profile-status: u"active",
            hourly-rate-usd: hourly-rate-usd
        })
        (var-set next-profile-id (+ profile-id u1))
        (ok profile-id)
    )
)

(define-public (deactivate-profile (profile-id uint))
    (let
        (
            (profile (unwrap! (map-get? professional-profiles profile-id) ERR-PROFILE-NOT-EXISTS))
        )
        (asserts! (is-eq tx-sender (get professional profile)) ERR-UNAUTHORIZED-ACCESS)
        (asserts! (is-eq (get profile-status profile) u"active") ERR-INVALID-STATE)
        (ok (map-set professional-profiles profile-id (merge profile { profile-status: u"inactive" })))
    )
)

(define-read-only (get-profile (profile-id uint))
    (ok (map-get? professional-profiles profile-id))
)

(define-read-only (get-professional (profile-id uint))
    (ok (get professional (unwrap! (map-get? professional-profiles profile-id) ERR-PROFILE-NOT-EXISTS)))
)