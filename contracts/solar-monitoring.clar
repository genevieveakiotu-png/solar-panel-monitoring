
;; title: solar-monitoring
;; version: 1.0.0
;; summary: Solar Panel Performance Monitoring System
;; description: Tracks solar panel generation, performance metrics, and maintenance scheduling

;; constants
(define-constant contract-owner tx-sender)
(define-constant err-owner-only (err u100))
(define-constant err-not-found (err u101))
(define-constant err-invalid-data (err u102))
(define-constant err-already-exists (err u103))
(define-constant min-efficiency u70) ;; minimum acceptable efficiency percentage
(define-constant max-panels u1000) ;; maximum panels per installation

;; data vars
(define-data-var next-panel-id uint u1)
(define-data-var total-installations uint u0)

;; data maps
(define-map solar-panels
  uint ;; panel-id
  {
    owner: principal,
    installation-date: uint,
    capacity-watts: uint,
    location: (string-ascii 50),
    model: (string-ascii 30),
    efficiency-rating: uint,
    active: bool
  }
)

(define-map performance-data
  { panel-id: uint, date: uint } ;; composite key
  {
    energy-generated: uint, ;; in watt-hours
    peak-output: uint, ;; in watts
    efficiency: uint, ;; percentage
    uptime-minutes: uint,
    temperature: uint ;; in celsius * 10 (for decimal precision)
  }
)

(define-map maintenance-schedule
  uint ;; panel-id
  {
    last-maintenance: uint,
    next-maintenance: uint,
    maintenance-type: (string-ascii 20),
    status: (string-ascii 10) ;; "scheduled", "completed", "overdue"
  }
)

(define-map daily-totals
  { owner: principal, date: uint }
  {
    total-energy: uint,
    avg-efficiency: uint,
    active-panels: uint
  }
)

;; public functions

;; Register a new solar panel installation
(define-public (register-panel 
    (capacity-watts uint)
    (location (string-ascii 50))
    (model (string-ascii 30))
    (efficiency-rating uint))
  (let
    (
      (panel-id (var-get next-panel-id))
    )
    (asserts! (and (> capacity-watts u0) (<= capacity-watts u10000)) err-invalid-data)
    (asserts! (and (>= efficiency-rating u50) (<= efficiency-rating u100)) err-invalid-data)
    (asserts! (< (var-get total-installations) max-panels) err-invalid-data)
    
    (map-set solar-panels panel-id
      {
        owner: tx-sender,
        installation-date: panel-id,
        capacity-watts: capacity-watts,
        location: location,
        model: model,
        efficiency-rating: efficiency-rating,
        active: true
      }
    )
    
    (var-set next-panel-id (+ panel-id u1))
    (var-set total-installations (+ (var-get total-installations) u1))
    
    (ok panel-id)
  )
)

;; Record daily performance data
(define-public (record-performance
    (panel-id uint)
    (date uint)
    (energy-generated uint)
    (peak-output uint)
    (efficiency uint)
    (uptime-minutes uint)
    (temperature uint))
  (let
    (
      (panel (unwrap! (map-get? solar-panels panel-id) err-not-found))
    )
    (asserts! (is-eq (get owner panel) tx-sender) err-owner-only)
    (asserts! (get active panel) err-invalid-data)
    (asserts! (<= uptime-minutes u1440) err-invalid-data) ;; max 24 hours
    (asserts! (and (>= temperature u100) (<= temperature u800)) err-invalid-data) ;; -10C to 70C
    
    (map-set performance-data { panel-id: panel-id, date: date }
      {
        energy-generated: energy-generated,
        peak-output: peak-output,
        efficiency: efficiency,
        uptime-minutes: uptime-minutes,
        temperature: temperature
      }
    )
    
    ;; Update daily totals for owner
    (update-daily-totals tx-sender date)
    
    ;; Check if maintenance is needed
    (if (< efficiency min-efficiency)
      (schedule-maintenance panel-id "efficiency" u7) ;; schedule in 7 days
      (ok true)
    )
  )
)

;; Schedule maintenance
(define-public (schedule-maintenance 
    (panel-id uint)
    (maintenance-type (string-ascii 20))
    (days-ahead uint))
  (let
    (
      (panel (unwrap! (map-get? solar-panels panel-id) err-not-found))
    )
    (asserts! (is-eq (get owner panel) tx-sender) err-owner-only)
    (asserts! (get active panel) err-invalid-data)
    
    (map-set maintenance-schedule panel-id
      {
        last-maintenance: u0,
        next-maintenance: days-ahead,
        maintenance-type: maintenance-type,
        status: "scheduled"
      }
    )
    
    (ok true)
  )
)

;; Complete maintenance
(define-public (complete-maintenance (panel-id uint))
  (let
    (
      (panel (unwrap! (map-get? solar-panels panel-id) err-not-found))
      (maintenance (unwrap! (map-get? maintenance-schedule panel-id) err-not-found))
    )
    (asserts! (is-eq (get owner panel) tx-sender) err-owner-only)
    
    (map-set maintenance-schedule panel-id
      (merge maintenance { 
        last-maintenance: u1,
        status: "completed"
      })
    )
    
    (ok true)
  )
)

;; Deactivate panel
(define-public (deactivate-panel (panel-id uint))
  (let
    (
      (panel (unwrap! (map-get? solar-panels panel-id) err-not-found))
    )
    (asserts! (is-eq (get owner panel) tx-sender) err-owner-only)
    
    (map-set solar-panels panel-id
      (merge panel { active: false })
    )
    
    (ok true)
  )
)

;; read only functions

;; Get panel information
(define-read-only (get-panel (panel-id uint))
  (map-get? solar-panels panel-id)
)

;; Get performance data for a specific date
(define-read-only (get-performance (panel-id uint) (date uint))
  (map-get? performance-data { panel-id: panel-id, date: date })
)

;; Get maintenance schedule
(define-read-only (get-maintenance-schedule (panel-id uint))
  (map-get? maintenance-schedule panel-id)
)

;; Get daily totals for owner
(define-read-only (get-daily-totals (owner principal) (date uint))
  (map-get? daily-totals { owner: owner, date: date })
)

;; Calculate average efficiency for a panel over specific date range
(define-read-only (get-avg-efficiency (panel-id uint) (start-date uint) (end-date uint))
  (calculate-efficiency-range panel-id start-date end-date)
)

;; Get total energy generated by panel for specific date range
(define-read-only (get-total-energy (panel-id uint) (start-date uint) (end-date uint))
  (calculate-energy-range panel-id start-date end-date)
)

;; Get installation statistics
(define-read-only (get-stats)
  {
    total-installations: (var-get total-installations),
    next-panel-id: (var-get next-panel-id)
  }
)

;; private functions

;; Update daily totals for an owner
(define-private (update-daily-totals (owner principal) (date uint))
  (let
    (
      (existing-total (default-to 
        { total-energy: u0, avg-efficiency: u0, active-panels: u0 }
        (map-get? daily-totals { owner: owner, date: date })
      ))
    )
    (map-set daily-totals { owner: owner, date: date }
      {
        total-energy: (+ (get total-energy existing-total) u1),
        avg-efficiency: (get avg-efficiency existing-total),
        active-panels: (+ (get active-panels existing-total) u1)
      }
    )
    true
  )
)

;; Calculate average efficiency over date range (simplified version)
(define-private (calculate-efficiency-range (panel-id uint) (start-date uint) (end-date uint))
  (let
    (
      (mid-date (/ (+ start-date end-date) u2))
      (perf-data (map-get? performance-data { panel-id: panel-id, date: mid-date }))
    )
    (match perf-data
      data (get efficiency data)
      u0
    )
  )
)

;; Calculate total energy over date range (simplified version)
(define-private (calculate-energy-range (panel-id uint) (start-date uint) (end-date uint))
  (let
    (
      (mid-date (/ (+ start-date end-date) u2))
      (perf-data (map-get? performance-data { panel-id: panel-id, date: mid-date }))
    )
    (match perf-data
      data (get energy-generated data)
      u0
    )
  )
)

