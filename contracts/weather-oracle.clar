
;; title: weather-oracle
;; version: 1.0
;; summary: Weather data oracle for farm insurance claims
;; description: Manages weather data submissions and validation for crop insurance

;; constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_UNAUTHORIZED (err u100))
(define-constant ERR_INVALID_WEATHER_DATA (err u101))
(define-constant ERR_DATA_ALREADY_EXISTS (err u102))
(define-constant ERR_NO_DATA_FOUND (err u103))
(define-constant MIN_TEMPERATURE -50)
(define-constant MAX_TEMPERATURE 60)
(define-constant MIN_RAINFALL u0)
(define-constant MAX_RAINFALL u500)

;; data vars
(define-data-var oracle-admin principal CONTRACT_OWNER)
(define-data-var data-submission-fee uint u1000) ;; 0.001 STX

;; data maps
(define-map weather-data 
  { location: (string-ascii 50), date: uint }
  { 
    temperature: int, 
    rainfall: uint, 
    humidity: uint,
    wind-speed: uint,
    verified: bool,
    reporter: principal,
    timestamp: uint
  }
)

(define-map authorized-reporters principal bool)

;; public functions
(define-public (set-oracle-admin (new-admin principal))
  (begin
    (asserts! (is-eq tx-sender (var-get oracle-admin)) ERR_UNAUTHORIZED)
    (ok (var-set oracle-admin new-admin))
  )
)

(define-public (authorize-reporter (reporter principal))
  (begin
    (asserts! (is-eq tx-sender (var-get oracle-admin)) ERR_UNAUTHORIZED)
    (ok (map-set authorized-reporters reporter true))
  )
)

(define-public (revoke-reporter (reporter principal))
  (begin
    (asserts! (is-eq tx-sender (var-get oracle-admin)) ERR_UNAUTHORIZED)
    (ok (map-delete authorized-reporters reporter))
  )
)

(define-public (submit-weather-data 
    (location (string-ascii 50)) 
    (date uint) 
    (temperature int) 
    (rainfall uint) 
    (humidity uint)
    (wind-speed uint))
  (let ((data-key { location: location, date: date }))
    (begin
      ;; Check if reporter is authorized or admin
      (asserts! 
        (or 
          (is-eq tx-sender (var-get oracle-admin))
          (default-to false (map-get? authorized-reporters tx-sender))
        )
        ERR_UNAUTHORIZED
      )
      ;; Validate weather data ranges
      (asserts! (and (>= temperature MIN_TEMPERATURE) (<= temperature MAX_TEMPERATURE)) ERR_INVALID_WEATHER_DATA)
      (asserts! (and (>= rainfall MIN_RAINFALL) (<= rainfall MAX_RAINFALL)) ERR_INVALID_WEATHER_DATA)
      (asserts! (<= humidity u100) ERR_INVALID_WEATHER_DATA)
      ;; Check if data already exists for this location and date
      (asserts! (is-none (map-get? weather-data data-key)) ERR_DATA_ALREADY_EXISTS)
      ;; Store weather data
      (map-set weather-data data-key {
        temperature: temperature,
        rainfall: rainfall,
        humidity: humidity,
        wind-speed: wind-speed,
        verified: (is-eq tx-sender (var-get oracle-admin)),
        reporter: tx-sender,
        timestamp: stacks-block-height
      })
      (ok true)
    )
  )
)

(define-public (verify-weather-data (location (string-ascii 50)) (date uint))
  (let ((data-key { location: location, date: date }))
    (begin
      (asserts! (is-eq tx-sender (var-get oracle-admin)) ERR_UNAUTHORIZED)
      (match (map-get? weather-data data-key)
        weather-record (begin
          (map-set weather-data data-key (merge weather-record { verified: true }))
          (ok true)
        )
        ERR_NO_DATA_FOUND
      )
    )
  )
)

;; read only functions
(define-read-only (get-weather-data (location (string-ascii 50)) (date uint))
  (map-get? weather-data { location: location, date: date })
)

(define-read-only (is-data-verified (location (string-ascii 50)) (date uint))
  (match (map-get? weather-data { location: location, date: date })
    weather-record (get verified weather-record)
    false
  )
)

(define-read-only (get-oracle-admin)
  (var-get oracle-admin)
)

(define-read-only (is-authorized-reporter (reporter principal))
  (default-to false (map-get? authorized-reporters reporter))
)

(define-read-only (get-rainfall-data (location (string-ascii 50)) (date uint))
  (match (map-get? weather-data { location: location, date: date })
    weather-record (some (get rainfall weather-record))
    none
  )
)

(define-read-only (get-temperature-data (location (string-ascii 50)) (date uint))
  (match (map-get? weather-data { location: location, date: date })
    weather-record (some (get temperature weather-record))
    none
  )
)

