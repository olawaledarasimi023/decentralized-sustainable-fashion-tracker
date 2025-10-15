;; Supply Chain Transparency Tracker Smart Contract
;; Tracks fashion supply chain transparency and production conditions
;; Verifies labor standards, monitors environmental impact, calculates sustainability scores

;; Constants
(define-constant CONTRACT_OWNER tx-sender)
(define-constant ERR_NOT_AUTHORIZED (err u500))
(define-constant ERR_PRODUCT_NOT_FOUND (err u501))
(define-constant ERR_MANUFACTURER_NOT_FOUND (err u502))
(define-constant ERR_INVALID_SUSTAINABILITY_SCORE (err u503))
(define-constant ERR_SUPPLY_CHAIN_NOT_VERIFIED (err u504))
(define-constant ERR_LABOR_STANDARDS_VIOLATION (err u505))
(define-constant ERR_ENVIRONMENTAL_IMPACT_HIGH (err u506))
(define-constant ERR_CERTIFICATION_EXPIRED (err u507))
(define-constant ERR_AUDIT_NOT_COMPLETE (err u508))
(define-constant ERR_INVALID_CARBON_FOOTPRINT (err u509))
(define-constant ERR_WATER_USAGE_EXCESSIVE (err u510))

;; Sustainability scoring constants
(define-constant SUSTAINABILITY_EXCELLENT u90)
(define-constant SUSTAINABILITY_GOOD u70)
(define-constant SUSTAINABILITY_FAIR u50)
(define-constant SUSTAINABILITY_POOR u30)

;; Data Variables
(define-data-var next-product-id uint u1)
(define-data-var next-manufacturer-id uint u1)
(define-data-var next-audit-id uint u1)
(define-data-var total-products-tracked uint u0)
(define-data-var total-co2-saved uint u0)
(define-data-var min-sustainability-score uint u50)

;; Data Maps
(define-map products
  { product-id: uint }
  {
    product-name: (string-ascii 100),
    manufacturer-id: uint,
    category: (string-ascii 50),
    raw-materials: (string-ascii 200),
    production-location: (string-ascii 100),
    sustainability-score: uint,
    carbon-footprint: uint,
    water-usage: uint,
    labor-certification: bool,
    organic-certified: bool,
    recycled-content: uint,
    created-at: uint,
    last-updated: uint
  }
)

(define-map manufacturers
  { manufacturer-id: uint }
  {
    company-name: (string-ascii 100),
    location: (string-ascii 100),
    contact-address: principal,
    certifications: (string-ascii 200),
    labor-rating: uint,
    environmental-rating: uint,
    fair-trade-certified: bool,
    renewable-energy: uint,
    worker-count: uint,
    average-wage: uint,
    safety-incidents: uint,
    last-audit-date: uint,
    is-verified: bool
  }
)

(define-map supply-chain-stages
  { product-id: uint, stage-id: uint }
  {
    stage-name: (string-ascii 50),
    location: (string-ascii 100),
    process-description: (string-ascii 200),
    environmental-impact: uint,
    duration-days: uint,
    carbon-emissions: uint,
    waste-generated: uint,
    energy-consumption: uint,
    verified: bool,
    timestamp: uint
  }
)

(define-map labor-conditions
  { manufacturer-id: uint }
  {
    fair-wages: bool,
    safe-working-conditions: bool,
    reasonable-hours: bool,
    child-labor-free: bool,
    union-rights: bool,
    health-benefits: bool,
    training-programs: bool,
    grievance-mechanism: bool,
    last-inspection: uint,
    violation-count: uint
  }
)

(define-map environmental-impact
  { product-id: uint }
  {
    total-carbon-footprint: uint,
    water-consumption: uint,
    chemical-usage: uint,
    waste-production: uint,
    recycling-rate: uint,
    biodegradable-materials: uint,
    renewable-energy-use: uint,
    transportation-emissions: uint,
    impact-score: uint,
    mitigation-measures: (string-ascii 300)
  }
)

(define-map sustainability-certifications
  { product-id: uint, cert-type: (string-ascii 50) }
  {
    certification-body: (string-ascii 100),
    issue-date: uint,
    expiry-date: uint,
    certificate-number: (string-ascii 50),
    scope: (string-ascii 200),
    is-valid: bool
  }
)

(define-map audit-reports
  { audit-id: uint }
  {
    manufacturer-id: uint,
    auditor-principal: principal,
    audit-date: uint,
    audit-type: (string-ascii 50),
    overall-rating: uint,
    labor-compliance: uint,
    environmental-compliance: uint,
    safety-compliance: uint,
    corrective-actions: (string-ascii 400),
    follow-up-required: bool,
    next-audit-due: uint
  }
)

(define-map sustainability-metrics
  { product-id: uint }
  {
    lifecycle-assessment: uint,
    social-impact-score: uint,
    economic-impact-score: uint,
    transparency-score: uint,
    traceability-score: uint,
    overall-sustainability: uint,
    improvement-recommendations: (string-ascii 300),
    last-calculated: uint
  }
)

;; Public Functions

;; Register a new manufacturer
(define-public (register-manufacturer
    (company-name (string-ascii 100))
    (location (string-ascii 100))
    (certifications (string-ascii 200))
    (worker-count uint)
    (average-wage uint)
  )
  (let
    (
      (manufacturer-id (var-get next-manufacturer-id))
    )
    (map-set manufacturers
      { manufacturer-id: manufacturer-id }
      {
        company-name: company-name,
        location: location,
        contact-address: tx-sender,
        certifications: certifications,
        labor-rating: u0,
        environmental-rating: u0,
        fair-trade-certified: false,
        renewable-energy: u0,
        worker-count: worker-count,
        average-wage: average-wage,
        safety-incidents: u0,
        last-audit-date: u0,
        is-verified: false
      }
    )
    
    (var-set next-manufacturer-id (+ manufacturer-id u1))
    (ok manufacturer-id)
  )
)

;; Add a new product to the supply chain tracking
(define-public (add-product
    (product-name (string-ascii 100))
    (manufacturer-id uint)
    (category (string-ascii 50))
    (raw-materials (string-ascii 200))
    (production-location (string-ascii 100))
    (recycled-content uint)
  )
  (let
    (
      (product-id (var-get next-product-id))
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: manufacturer-id }) ERR_MANUFACTURER_NOT_FOUND))
    )
    (asserts! (is-eq (get contact-address manufacturer) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (<= recycled-content u100) ERR_INVALID_SUSTAINABILITY_SCORE)
    
    (map-set products
      { product-id: product-id }
      {
        product-name: product-name,
        manufacturer-id: manufacturer-id,
        category: category,
        raw-materials: raw-materials,
        production-location: production-location,
        sustainability-score: u0,
        carbon-footprint: u0,
        water-usage: u0,
        labor-certification: false,
        organic-certified: false,
        recycled-content: recycled-content,
        created-at: block-height,
        last-updated: block-height
      }
    )
    
    (var-set next-product-id (+ product-id u1))
    (var-set total-products-tracked (+ (var-get total-products-tracked) u1))
    (ok product-id)
  )
)

;; Record supply chain stage information
(define-public (record-supply-chain-stage
    (product-id uint)
    (stage-id uint)
    (stage-name (string-ascii 50))
    (location (string-ascii 100))
    (process-description (string-ascii 200))
    (carbon-emissions uint)
    (duration-days uint)
  )
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) ERR_PRODUCT_NOT_FOUND))
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: (get manufacturer-id product) }) ERR_MANUFACTURER_NOT_FOUND))
    )
    (asserts! (is-eq (get contact-address manufacturer) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set supply-chain-stages
      { product-id: product-id, stage-id: stage-id }
      {
        stage-name: stage-name,
        location: location,
        process-description: process-description,
        environmental-impact: (calculate-environmental-impact carbon-emissions duration-days),
        duration-days: duration-days,
        carbon-emissions: carbon-emissions,
        waste-generated: (* carbon-emissions u2),
        energy-consumption: (* carbon-emissions u3),
        verified: false,
        timestamp: block-height
      }
    )
    (ok true)
  )
)

;; Update labor conditions for a manufacturer
(define-public (update-labor-conditions
    (manufacturer-id uint)
    (fair-wages bool)
    (safe-working-conditions bool)
    (reasonable-hours bool)
    (child-labor-free bool)
    (union-rights bool)
  )
  (let
    (
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: manufacturer-id }) ERR_MANUFACTURER_NOT_FOUND))
    )
    (asserts! (is-eq (get contact-address manufacturer) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set labor-conditions
      { manufacturer-id: manufacturer-id }
      {
        fair-wages: fair-wages,
        safe-working-conditions: safe-working-conditions,
        reasonable-hours: reasonable-hours,
        child-labor-free: child-labor-free,
        union-rights: union-rights,
        health-benefits: true,
        training-programs: true,
        grievance-mechanism: true,
        last-inspection: block-height,
        violation-count: (if (and fair-wages safe-working-conditions reasonable-hours child-labor-free union-rights) u0 u1)
      }
    )
    (ok true)
  )
)

;; Record environmental impact for a product
(define-public (record-environmental-impact
    (product-id uint)
    (carbon-footprint uint)
    (water-consumption uint)
    (chemical-usage uint)
    (recycling-rate uint)
    (renewable-energy-use uint)
  )
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) ERR_PRODUCT_NOT_FOUND))
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: (get manufacturer-id product) }) ERR_MANUFACTURER_NOT_FOUND))
      (impact-score (calculate-impact-score carbon-footprint water-consumption chemical-usage recycling-rate renewable-energy-use))
    )
    (asserts! (is-eq (get contact-address manufacturer) tx-sender) ERR_NOT_AUTHORIZED)
    
    (map-set environmental-impact
      { product-id: product-id }
      {
        total-carbon-footprint: carbon-footprint,
        water-consumption: water-consumption,
        chemical-usage: chemical-usage,
        waste-production: (* chemical-usage u2),
        recycling-rate: recycling-rate,
        biodegradable-materials: (get recycled-content product),
        renewable-energy-use: renewable-energy-use,
        transportation-emissions: (/ carbon-footprint u4),
        impact-score: impact-score,
        mitigation-measures: "Standard environmental protection measures applied"
      }
    )
    
    ;; Update product with environmental data
    (map-set products
      { product-id: product-id }
      (merge product {
        carbon-footprint: carbon-footprint,
        water-usage: water-consumption,
        last-updated: block-height
      })
    )
    (ok true)
  )
)

;; Calculate and update sustainability score
(define-public (calculate-sustainability-score (product-id uint))
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) ERR_PRODUCT_NOT_FOUND))
      (env-impact (map-get? environmental-impact { product-id: product-id }))
      (labor-cond (map-get? labor-conditions { manufacturer-id: (get manufacturer-id product) }))
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: (get manufacturer-id product) }) ERR_MANUFACTURER_NOT_FOUND))
    )
    (let
      (
        (env-score (if (is-some env-impact) (get impact-score (unwrap-panic env-impact)) u50))
        (labor-score (if (is-some labor-cond) 
                         (calculate-labor-score (unwrap-panic labor-cond))
                         u50))
        (material-score (* (get recycled-content product) u1))
        (overall-score (/ (+ env-score labor-score material-score) u3))
      )
      
      ;; Update product sustainability score
      (map-set products
        { product-id: product-id }
        (merge product {
          sustainability-score: overall-score,
          last-updated: block-height
        })
      )
      
      ;; Record detailed sustainability metrics
      (map-set sustainability-metrics
        { product-id: product-id }
        {
          lifecycle-assessment: env-score,
          social-impact-score: labor-score,
          economic-impact-score: u75,
          transparency-score: u80,
          traceability-score: u85,
          overall-sustainability: overall-score,
          improvement-recommendations: "Focus on renewable energy and waste reduction",
          last-calculated: block-height
        }
      )
      (ok overall-score)
    )
  )
)

;; Conduct manufacturer audit
(define-public (conduct-audit
    (manufacturer-id uint)
    (audit-type (string-ascii 50))
    (labor-compliance uint)
    (environmental-compliance uint)
    (safety-compliance uint)
  )
  (let
    (
      (audit-id (var-get next-audit-id))
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: manufacturer-id }) ERR_MANUFACTURER_NOT_FOUND))
      (overall-rating (/ (+ labor-compliance environmental-compliance safety-compliance) u3))
    )
    (asserts! (>= overall-rating u50) ERR_LABOR_STANDARDS_VIOLATION)
    
    (map-set audit-reports
      { audit-id: audit-id }
      {
        manufacturer-id: manufacturer-id,
        auditor-principal: tx-sender,
        audit-date: block-height,
        audit-type: audit-type,
        overall-rating: overall-rating,
        labor-compliance: labor-compliance,
        environmental-compliance: environmental-compliance,
        safety-compliance: safety-compliance,
        corrective-actions: "Continue monitoring and improvement",
        follow-up-required: (< overall-rating u80),
        next-audit-due: (+ block-height u5256)
      }
    )
    
    ;; Update manufacturer ratings
    (map-set manufacturers
      { manufacturer-id: manufacturer-id }
      (merge manufacturer {
        labor-rating: labor-compliance,
        environmental-rating: environmental-compliance,
        last-audit-date: block-height,
        is-verified: (>= overall-rating u70)
      })
    )
    
    (var-set next-audit-id (+ audit-id u1))
    (ok audit-id)
  )
)

;; Add sustainability certification
(define-public (add-certification
    (product-id uint)
    (cert-type (string-ascii 50))
    (certification-body (string-ascii 100))
    (certificate-number (string-ascii 50))
    (expiry-date uint)
  )
  (let
    (
      (product (unwrap! (map-get? products { product-id: product-id }) ERR_PRODUCT_NOT_FOUND))
      (manufacturer (unwrap! (map-get? manufacturers { manufacturer-id: (get manufacturer-id product) }) ERR_MANUFACTURER_NOT_FOUND))
    )
    (asserts! (is-eq (get contact-address manufacturer) tx-sender) ERR_NOT_AUTHORIZED)
    (asserts! (> expiry-date block-height) ERR_CERTIFICATION_EXPIRED)
    
    (map-set sustainability-certifications
      { product-id: product-id, cert-type: cert-type }
      {
        certification-body: certification-body,
        issue-date: block-height,
        expiry-date: expiry-date,
        certificate-number: certificate-number,
        scope: "Full product lifecycle sustainability",
        is-valid: true
      }
    )
    
    ;; Update product certification status
    (map-set products
      { product-id: product-id }
      (merge product {
        organic-certified: (is-eq cert-type "organic"),
        labor-certification: (is-eq cert-type "fair-trade"),
        last-updated: block-height
      })
    )
    (ok true)
  )
)

;; Private helper functions

(define-private (calculate-environmental-impact (carbon-emissions uint) (duration uint))
  (let
    (
      (base-impact (* carbon-emissions duration))
      (impact-factor (if (> carbon-emissions u1000) u3 u2))
    )
    (* base-impact impact-factor)
  )
)

(define-private (calculate-impact-score (carbon uint) (water uint) (chemicals uint) (recycling uint) (renewable uint))
  (let
    (
      (carbon-score (if (< carbon u500) u90 (if (< carbon u1000) u70 u30)))
      (water-score (if (< water u200) u90 (if (< water u400) u70 u30)))
      (chemical-score (if (< chemicals u50) u90 (if (< chemicals u100) u70 u30)))
      (recycling-score (* recycling u1))
      (renewable-score (* renewable u1))
    )
    (/ (+ carbon-score water-score chemical-score recycling-score renewable-score) u5)
  )
)

(define-private (calculate-labor-score (labor-data (tuple (fair-wages bool) (safe-working-conditions bool) (reasonable-hours bool) (child-labor-free bool) (union-rights bool) (health-benefits bool) (training-programs bool) (grievance-mechanism bool) (last-inspection uint) (violation-count uint))))
  (let
    (
      (fair-wage-score (if (get fair-wages labor-data) u20 u0))
      (safety-score (if (get safe-working-conditions labor-data) u20 u0))
      (hours-score (if (get reasonable-hours labor-data) u20 u0))
      (child-labor-score (if (get child-labor-free labor-data) u20 u0))
      (union-score (if (get union-rights labor-data) u20 u0))
    )
    (+ fair-wage-score safety-score hours-score child-labor-score union-score)
  )
)

;; Read-only functions

(define-read-only (get-product (product-id uint))
  (map-get? products { product-id: product-id })
)

(define-read-only (get-manufacturer (manufacturer-id uint))
  (map-get? manufacturers { manufacturer-id: manufacturer-id })
)

(define-read-only (get-supply-chain-stage (product-id uint) (stage-id uint))
  (map-get? supply-chain-stages { product-id: product-id, stage-id: stage-id })
)

(define-read-only (get-environmental-impact (product-id uint))
  (map-get? environmental-impact { product-id: product-id })
)

(define-read-only (get-labor-conditions (manufacturer-id uint))
  (map-get? labor-conditions { manufacturer-id: manufacturer-id })
)

(define-read-only (get-sustainability-metrics (product-id uint))
  (map-get? sustainability-metrics { product-id: product-id })
)

(define-read-only (get-certification (product-id uint) (cert-type (string-ascii 50)))
  (map-get? sustainability-certifications { product-id: product-id, cert-type: cert-type })
)

(define-read-only (get-audit-report (audit-id uint))
  (map-get? audit-reports { audit-id: audit-id })
)

(define-read-only (get-platform-stats)
  {
    total-products-tracked: (var-get total-products-tracked),
    total-co2-saved: (var-get total-co2-saved),
    min-sustainability-score: (var-get min-sustainability-score),
    next-product-id: (var-get next-product-id),
    next-manufacturer-id: (var-get next-manufacturer-id),
    next-audit-id: (var-get next-audit-id)
  }
)


;; title: supply-chain-transparency-tracker
;; version:
;; summary:
;; description:

;; traits
;;

;; token definitions
;;

;; constants
;;

;; data vars
;;

;; data maps
;;

;; public functions
;;

;; read only functions
;;

;; private functions
;;

