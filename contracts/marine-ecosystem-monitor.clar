
;; title: marine-ecosystem-monitor
;; version: 1.0
;; summary: Monitors marine ecosystem health using underwater IoT sensors
;; description: Advanced monitoring system tracking biodiversity and reef recovery

;; Error constants
(define-constant ERR-UNAUTHORIZED (err u800))
(define-constant ERR-NOT-FOUND (err u801))
(define-constant ERR-INVALID-DATA (err u802))
(define-constant ERR-SENSOR-OFFLINE (err u803))

;; Data variables
(define-data-var contract-owner principal tx-sender)
(define-data-var sensor-counter uint u0)
(define-data-var total-data-points uint u0)
(define-data-var monitoring-sites uint u0)
(define-data-var carbon-sequestered uint u0)

;; Sensor status constants
(define-constant SENSOR-ACTIVE u0)
(define-constant SENSOR-MAINTENANCE u1)
(define-constant SENSOR-OFFLINE u2)

;; Data maps
(define-map monitoring-sensors
    { sensor-id: uint }
    {
        operator: principal,
        location: { lat: uint, lon: uint, depth: uint },
        sensor-type: (string-ascii 50),
        installation-date: uint,
        last-maintenance: uint,
        status: uint,
        data-points-collected: uint,
        accuracy-rating: uint
    }
)

(define-map ecosystem-data
    { sensor-id: uint, timestamp: uint }
    {
        temperature: uint,
        ph-level: uint,
        dissolved-oxygen: uint,
        turbidity: uint,
        coral-coverage: uint,
        fish-population: uint,
        biodiversity-index: uint,
        pollution-level: uint
    }
)

(define-map species-tracking
    { site-id: uint, species: (string-ascii 30) }
    {
        population-count: uint,
        last-observed: uint,
        health-status: uint,
        breeding-activity: bool,
        migration-pattern: (string-ascii 100)
    }
)

(define-map carbon-sequestration
    { site-id: uint, measurement-date: uint }
    {
        blue-carbon-stored: uint,
        sequestration-rate: uint,
        coral-biomass: uint,
        algae-growth: uint,
        verified: bool,
        verifier: (optional principal)
    }
)

;; Public functions
(define-public (deploy-sensor
    (location { lat: uint, lon: uint, depth: uint })
    (sensor-type (string-ascii 50))
)
    (let (
        (sensor-id (+ (var-get sensor-counter) u1))
        (operator tx-sender)
    )
        (map-set monitoring-sensors
            { sensor-id: sensor-id }
            {
                operator: operator,
                location: location,
                sensor-type: sensor-type,
                installation-date: block-height,
                last-maintenance: block-height,
                status: SENSOR-ACTIVE,
                data-points-collected: u0,
                accuracy-rating: u100
            }
        )
        
        ;; Update counters
        (var-set sensor-counter sensor-id)
        (var-set monitoring-sites (+ (var-get monitoring-sites) u1))
        
        (ok sensor-id)
    )
)

(define-public (record-ecosystem-data
    (sensor-id uint)
    (temperature uint)
    (ph-level uint)
    (dissolved-oxygen uint)
    (turbidity uint)
    (coral-coverage uint)
    (fish-population uint)
    (biodiversity-index uint)
    (pollution-level uint)
)
    (let (
        (sensor (unwrap! (map-get? monitoring-sensors { sensor-id: sensor-id }) ERR-NOT-FOUND))
        (operator (get operator sensor))
        (timestamp block-height)
    )
        ;; Verify sensor operator
        (asserts! (is-eq tx-sender operator) ERR-UNAUTHORIZED)
        
        ;; Check sensor status
        (asserts! (is-eq (get status sensor) SENSOR-ACTIVE) ERR-SENSOR-OFFLINE)
        
        ;; Record ecosystem data
        (map-set ecosystem-data
            { sensor-id: sensor-id, timestamp: timestamp }
            {
                temperature: temperature,
                ph-level: ph-level,
                dissolved-oxygen: dissolved-oxygen,
                turbidity: turbidity,
                coral-coverage: coral-coverage,
                fish-population: fish-population,
                biodiversity-index: biodiversity-index,
                pollution-level: pollution-level
            }
        )
        
        ;; Update sensor data count
        (map-set monitoring-sensors
            { sensor-id: sensor-id }
            (merge sensor { data-points-collected: (+ (get data-points-collected sensor) u1) })
        )
        
        ;; Update global data counter
        (var-set total-data-points (+ (var-get total-data-points) u1))
        
        (ok timestamp)
    )
)

(define-public (track-species
    (site-id uint)
    (species (string-ascii 30))
    (population-count uint)
    (health-status uint)
    (breeding-activity bool)
    (migration-pattern (string-ascii 100))
)
    (let (
        (researcher tx-sender)
    )
        (map-set species-tracking
            { site-id: site-id, species: species }
            {
                population-count: population-count,
                last-observed: block-height,
                health-status: health-status,
                breeding-activity: breeding-activity,
                migration-pattern: migration-pattern
            }
        )
        
        (ok true)
    )
)

(define-public (record-carbon-sequestration
    (site-id uint)
    (blue-carbon-stored uint)
    (sequestration-rate uint)
    (coral-biomass uint)
    (algae-growth uint)
)
    (let (
        (measurement-date block-height)
        (recorder tx-sender)
    )
        (map-set carbon-sequestration
            { site-id: site-id, measurement-date: measurement-date }
            {
                blue-carbon-stored: blue-carbon-stored,
                sequestration-rate: sequestration-rate,
                coral-biomass: coral-biomass,
                algae-growth: algae-growth,
                verified: false,
                verifier: none
            }
        )
        
        ;; Update global carbon sequestration
        (var-set carbon-sequestered (+ (var-get carbon-sequestered) blue-carbon-stored))
        
        (ok measurement-date)
    )
)

(define-public (verify-carbon-measurement
    (site-id uint)
    (measurement-date uint)
)
    (let (
        (measurement (unwrap! (map-get? carbon-sequestration { site-id: site-id, measurement-date: measurement-date }) ERR-NOT-FOUND))
        (verifier tx-sender)
    )
        ;; Only contract owner can verify
        (asserts! (is-eq tx-sender (var-get contract-owner)) ERR-UNAUTHORIZED)
        
        ;; Update verification status
        (map-set carbon-sequestration
            { site-id: site-id, measurement-date: measurement-date }
            (merge measurement {
                verified: true,
                verifier: (some verifier)
            })
        )
        
        (ok true)
    )
)

(define-public (maintain-sensor (sensor-id uint))
    (let (
        (sensor (unwrap! (map-get? monitoring-sensors { sensor-id: sensor-id }) ERR-NOT-FOUND))
        (operator (get operator sensor))
    )
        ;; Verify operator authorization
        (asserts! (is-eq tx-sender operator) ERR-UNAUTHORIZED)
        
        ;; Update maintenance record
        (map-set monitoring-sensors
            { sensor-id: sensor-id }
            (merge sensor {
                last-maintenance: block-height,
                status: SENSOR-ACTIVE
            })
        )
        
        (ok true)
    )
)

;; Read-only functions
(define-read-only (get-sensor-info (sensor-id uint))
    (map-get? monitoring-sensors { sensor-id: sensor-id })
)

(define-read-only (get-ecosystem-data (sensor-id uint) (timestamp uint))
    (map-get? ecosystem-data { sensor-id: sensor-id, timestamp: timestamp })
)

(define-read-only (get-species-data (site-id uint) (species (string-ascii 30)))
    (map-get? species-tracking { site-id: site-id, species: species })
)

(define-read-only (get-carbon-data (site-id uint) (measurement-date uint))
    (map-get? carbon-sequestration { site-id: site-id, measurement-date: measurement-date })
)

(define-read-only (get-monitoring-stats)
    {
        total-sensors: (var-get sensor-counter),
        monitoring-sites: (var-get monitoring-sites),
        data-points: (var-get total-data-points),
        carbon-sequestered: (var-get carbon-sequestered)
    }
)

(define-read-only (calculate-ecosystem-health (site-id uint))
    ;; Simplified ecosystem health calculation
    (let (
        (base-health u75)
        (coral-bonus u20)
        (pollution-penalty u10)
    )
        (+ base-health coral-bonus)
    )
)

