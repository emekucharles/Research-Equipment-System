;; LabGear Rental Protocol - Restructured
;; A decentralized marketplace for laboratory equipment rentals with tokenized payments
;; Enables researchers and institutions to rent/lease scientific equipment securely

;; CONTRACT GOVERNANCE & ACCESS CONTROL
(define-constant contract-deployment-principal tx-sender)

;; Enhanced Error Definitions - Standardized Error Handling System
(define-constant ERR-UNAUTHORIZED-ACCESS-ATTEMPT (err u100))
(define-constant ERR-INVALID-EQUIPMENT-OWNERSHIP-VERIFICATION (err u101))
(define-constant ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST (err u102))
(define-constant ERR-EQUIPMENT-CURRENTLY-UNAVAILABLE (err u103))
(define-constant ERR-RENTAL-TRANSACTION-RECORD-NOT-FOUND (err u104))
(define-constant ERR-RENTAL-STATUS-NOT-ACTIVE (err u105))
(define-constant ERR-PAYMENT-AMOUNT-INSUFFICIENT-FUNDS (err u106))
(define-constant ERR-RENTAL-PERIOD-HAS-EXPIRED (err u107))
(define-constant ERR-EQUIPMENT-ALREADY-REGISTERED-ERROR (err u108))
(define-constant ERR-INVALID-RENTAL-DURATION-SPECIFIED (err u109))
(define-constant ERR-TOKEN-TRANSFER-TRANSACTION-FAILED (err u110))
(define-constant ERR-SELF-RENTAL-NOT-PERMITTED (err u111))
(define-constant ERR-COLLECTION-STORAGE-CAPACITY-EXCEEDED (err u112))
(define-constant ERR-INVALID-INPUT-PARAMETERS-PROVIDED (err u113))

;; Equipment Operational Status Constants
(define-constant equipment-operational-status-available u1)
(define-constant equipment-operational-status-currently-rented u2)
(define-constant equipment-operational-status-under-maintenance u3)
(define-constant equipment-operational-status-decommissioned u4)

;; Rental Transaction Lifecycle Status Constants
(define-constant rental-transaction-state-active u1)
(define-constant rental-transaction-state-completed u2)
(define-constant rental-transaction-state-cancelled u3)
(define-constant rental-transaction-state-overdue u4)

;; Platform Configuration Constants
(define-constant platform-service-fee-percentage u5) ;; 5% platform service fee
(define-constant maximum-equipment-items-per-owner u50)
(define-constant maximum-rental-transactions-per-user u100)
(define-constant estimated-blockchain-blocks-per-day u144) ;; Approximate blocks per day

;; INPUT VALIDATION HELPER FUNCTIONS
;; Validate string inputs are not empty and within character limits
(define-private (validate-string-input-requirements (input-string (string-ascii 256)))
    (and 
        (> (len input-string) u0)
        (<= (len input-string) u256)
    )
)

;; Validate equipment category string format
(define-private (validate-equipment-category-input (category-input (string-ascii 32)))
    (and 
        (> (len category-input) u0)
        (<= (len category-input) u32)
    )
)

;; Validate equipment identifier exists in registry
(define-private (validate-equipment-identifier-exists (equipment-unique-identifier uint))
    (and 
        (> equipment-unique-identifier u0)
        (is-some (map-get? laboratory-equipment-registry-storage { equipment-unique-identifier: equipment-unique-identifier }))
    )
)

;; GLOBAL STATE MANAGEMENT VARIABLES
;; Global counters for unique identification system
(define-data-var total-equipment-items-registered uint u0)
(define-data-var total-rental-transactions-processed uint u0)
(define-data-var accumulated-platform-service-fees uint u0)

;; CORE DATA STRUCTURE DEFINITIONS
;; Primary Equipment Registry Storage System
(define-map laboratory-equipment-registry-storage
    { equipment-unique-identifier: uint }
    {
        equipment-display-name: (string-ascii 64),
        equipment-detailed-description: (string-ascii 256),
        equipment-owner-principal-address: principal,
        daily-rental-rate-in-micro-stx: uint,
        current-equipment-operational-status: uint,
        equipment-category-classification: (string-ascii 32),
        equipment-registration-block-height: uint,
        total-completed-rental-sessions: uint
    }
)

;; Rental Transaction Processing Ledger
(define-map rental-transaction-processing-ledger
    { rental-transaction-unique-identifier: uint }
    {
        rented-equipment-unique-identifier: uint,
        renter-principal-address: principal,
        rental-period-start-block: uint,
        rental-period-end-block: uint,
        total-rental-payment-amount: uint,
        current-rental-transaction-status: uint,
        security-deposit-amount-held: uint,
        accumulated-late-fee-charges: uint
    }
)

;; Equipment Availability Status Tracking System
(define-map equipment-availability-status-tracker
    { equipment-unique-identifier: uint }
    { 
        is-equipment-currently-available: bool,
        next-equipment-available-block: uint,
        maintenance-mode-scheduled: bool
    }
)

;; User Rental Activity History Logging System
(define-map user-rental-activity-history-log
    { user-principal-address: principal }
    { 
        user-historical-rental-transactions: (list 100 uint),
        total-successful-rentals-completed: uint,
        total-monetary-amount-spent: uint,
        user-platform-reputation-score: uint
    }
)

;; Equipment Owner Portfolio Management System
(define-map equipment-owner-portfolio-management
    { owner-principal-address: principal }
    { 
        owned-equipment-items-collection: (list 50 uint),
        total-rental-earnings-accumulated: uint,
        equipment-items-count: uint,
        owner-platform-reputation-score: uint
    }
)

;; Equipment Performance Analytics Tracking
(define-map equipment-performance-analytics-tracker
    { equipment-unique-identifier: uint }
    {
        total-revenue-amount-generated: uint,
        equipment-utilization-rate-percentage: uint,
        average-rental-duration-in-blocks: uint,
        last-maintenance-service-block: uint
    }
)

;; EQUIPMENT REGISTRATION & MANAGEMENT FUNCTIONS
;; Register new laboratory equipment on the platform marketplace
(define-public (register-new-laboratory-equipment 
    (equipment-display-name (string-ascii 64))
    (equipment-detailed-description (string-ascii 256))
    (daily-rental-rate-in-micro-stx uint)
    (equipment-category-classification (string-ascii 32))
)
    (let 
        (
            (new-equipment-unique-identifier (+ (var-get total-equipment-items-registered) u1))
            (current-owner-portfolio-data (default-to 
                { 
                    owned-equipment-items-collection: (list),
                    total-rental-earnings-accumulated: u0,
                    equipment-items-count: u0,
                    owner-platform-reputation-score: u100
                } 
                (map-get? equipment-owner-portfolio-management { owner-principal-address: tx-sender })
            ))
            (updated-equipment-items-list (unwrap! 
                (as-max-len? 
                    (append (get owned-equipment-items-collection current-owner-portfolio-data) new-equipment-unique-identifier) 
                    u50
                ) 
                ERR-COLLECTION-STORAGE-CAPACITY-EXCEEDED
            ))
        )
        
        ;; Validate all input parameters thoroughly
        (asserts! (> daily-rental-rate-in-micro-stx u0) ERR-INVALID-RENTAL-DURATION-SPECIFIED)
        (asserts! (> (len equipment-display-name) u0) ERR-INVALID-INPUT-PARAMETERS-PROVIDED)
        (asserts! (validate-string-input-requirements equipment-detailed-description) ERR-INVALID-INPUT-PARAMETERS-PROVIDED)
        (asserts! (validate-equipment-category-input equipment-category-classification) ERR-INVALID-INPUT-PARAMETERS-PROVIDED)
        
        ;; Increment global equipment registration counter
        (var-set total-equipment-items-registered new-equipment-unique-identifier)
        
        ;; Register equipment in primary registry storage
        (map-set laboratory-equipment-registry-storage
            { equipment-unique-identifier: new-equipment-unique-identifier }
            {
                equipment-display-name: equipment-display-name,
                equipment-detailed-description: equipment-detailed-description,
                equipment-owner-principal-address: tx-sender,
                daily-rental-rate-in-micro-stx: daily-rental-rate-in-micro-stx,
                current-equipment-operational-status: equipment-operational-status-available,
                equipment-category-classification: equipment-category-classification,
                equipment-registration-block-height: stacks-block-height,
                total-completed-rental-sessions: u0
            }
        )
        
        ;; Initialize equipment availability status tracking
        (map-set equipment-availability-status-tracker
            { equipment-unique-identifier: new-equipment-unique-identifier }
            { 
                is-equipment-currently-available: true,
                next-equipment-available-block: stacks-block-height,
                maintenance-mode-scheduled: false
            }
        )
        
        ;; Initialize equipment performance analytics metrics
        (map-set equipment-performance-analytics-tracker
            { equipment-unique-identifier: new-equipment-unique-identifier }
            {
                total-revenue-amount-generated: u0,
                equipment-utilization-rate-percentage: u0,
                average-rental-duration-in-blocks: u0,
                last-maintenance-service-block: stacks-block-height
            }
        )
        
        ;; Update equipment owner's portfolio management data
        (map-set equipment-owner-portfolio-management
            { owner-principal-address: tx-sender }
            (merge current-owner-portfolio-data {
                owned-equipment-items-collection: updated-equipment-items-list,
                equipment-items-count: (+ (get equipment-items-count current-owner-portfolio-data) u1)
            })
        )
        
        (ok new-equipment-unique-identifier)
    )
)

;; Update equipment rental pricing structure
(define-public (modify-equipment-daily-rental-rate 
    (equipment-unique-identifier uint) 
    (new-daily-rental-rate-micro-stx uint)
)
    (let 
        (
            (equipment-registry-details (unwrap! 
                (map-get? laboratory-equipment-registry-storage { equipment-unique-identifier: equipment-unique-identifier }) 
                ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST
            ))
        )
        
        ;; Validate all input parameters thoroughly
        (asserts! (validate-equipment-identifier-exists equipment-unique-identifier) ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST)
        (asserts! (> new-daily-rental-rate-micro-stx u0) ERR-INVALID-RENTAL-DURATION-SPECIFIED)
        
        ;; Verify equipment ownership authorization
        (asserts! (is-eq tx-sender (get equipment-owner-principal-address equipment-registry-details)) ERR-INVALID-EQUIPMENT-OWNERSHIP-VERIFICATION)
        
        ;; Update equipment rental rate in registry
        (map-set laboratory-equipment-registry-storage
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-registry-details { daily-rental-rate-in-micro-stx: new-daily-rental-rate-micro-stx })
        )
        
        (ok true)
    )
)

;; Toggle equipment maintenance operational mode
(define-public (toggle-equipment-maintenance-operational-mode 
    (equipment-unique-identifier uint) 
    (enable-maintenance-mode-status bool)
)
    (let 
        (
            (equipment-registry-details (unwrap! 
                (map-get? laboratory-equipment-registry-storage { equipment-unique-identifier: equipment-unique-identifier }) 
                ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST
            ))
            (equipment-availability-information (unwrap! 
                (map-get? equipment-availability-status-tracker { equipment-unique-identifier: equipment-unique-identifier }) 
                ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST
            ))
        )
        
        ;; Validate all input parameters thoroughly
        (asserts! (validate-equipment-identifier-exists equipment-unique-identifier) ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST)
        
        ;; Verify equipment ownership authorization
        (asserts! (is-eq tx-sender (get equipment-owner-principal-address equipment-registry-details)) ERR-INVALID-EQUIPMENT-OWNERSHIP-VERIFICATION)
        
        ;; Update equipment operational status in registry
        (map-set laboratory-equipment-registry-storage
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-registry-details { 
                current-equipment-operational-status: (if enable-maintenance-mode-status 
                    equipment-operational-status-under-maintenance 
                    equipment-operational-status-available
                ) 
            })
        )
        
        ;; Update equipment availability status tracking
        (map-set equipment-availability-status-tracker
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-availability-information { 
                is-equipment-currently-available: (not enable-maintenance-mode-status),
                maintenance-mode-scheduled: enable-maintenance-mode-status
            })
        )
        
        ;; Update maintenance timestamp in performance analytics
        (if enable-maintenance-mode-status
            (map-set equipment-performance-analytics-tracker
                { equipment-unique-identifier: equipment-unique-identifier }
                (merge 
                    (default-to 
                        {
                            total-revenue-amount-generated: u0,
                            equipment-utilization-rate-percentage: u0,
                            average-rental-duration-in-blocks: u0,
                            last-maintenance-service-block: stacks-block-height
                        }
                        (map-get? equipment-performance-analytics-tracker { equipment-unique-identifier: equipment-unique-identifier })
                    )
                    { last-maintenance-service-block: stacks-block-height }
                )
            )
            true
        )
        
        (ok true)
    )
)

;; RENTAL TRANSACTION PROCESSING FUNCTIONS
;; Process new equipment rental request transaction
(define-public (initiate-new-equipment-rental-transaction 
    (equipment-unique-identifier uint) 
    (rental-duration-in-days uint)
)
    (let 
        (
            (equipment-registry-details (unwrap! 
                (map-get? laboratory-equipment-registry-storage { equipment-unique-identifier: equipment-unique-identifier }) 
                ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST
            ))
            (equipment-availability-status-information (unwrap! 
                (map-get? equipment-availability-status-tracker { equipment-unique-identifier: equipment-unique-identifier }) 
                ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST
            ))
            (new-rental-transaction-identifier (+ (var-get total-rental-transactions-processed) u1))
            (daily-rental-rate-amount (get daily-rental-rate-in-micro-stx equipment-registry-details))
            (total-rental-cost-calculation (* daily-rental-rate-amount rental-duration-in-days))
            (security-deposit-amount (/ total-rental-cost-calculation u10)) ;; 10% security deposit requirement
            (total-payment-amount-required (+ total-rental-cost-calculation security-deposit-amount))
            (rental-period-end-block-calculation (+ stacks-block-height (* rental-duration-in-days estimated-blockchain-blocks-per-day)))
            (current-user-activity-data (default-to 
                { 
                    user-historical-rental-transactions: (list),
                    total-successful-rentals-completed: u0,
                    total-monetary-amount-spent: u0,
                    user-platform-reputation-score: u100
                } 
                (map-get? user-rental-activity-history-log { user-principal-address: tx-sender })
            ))
            (updated-rental-transaction-history (unwrap! 
                (as-max-len? 
                    (append (get user-historical-rental-transactions current-user-activity-data) new-rental-transaction-identifier) 
                    u100
                ) 
                ERR-COLLECTION-STORAGE-CAPACITY-EXCEEDED
            ))
        )
        
        ;; Validate all input parameters thoroughly
        (asserts! (validate-equipment-identifier-exists equipment-unique-identifier) ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST)
        (asserts! (> rental-duration-in-days u0) ERR-INVALID-RENTAL-DURATION-SPECIFIED)
        (asserts! (<= rental-duration-in-days u365) ERR-INVALID-RENTAL-DURATION-SPECIFIED) ;; Maximum 1 year rental period
        
        ;; Validate rental transaction prerequisites
        (asserts! (get is-equipment-currently-available equipment-availability-status-information) ERR-EQUIPMENT-CURRENTLY-UNAVAILABLE)
        (asserts! (not (is-eq tx-sender (get equipment-owner-principal-address equipment-registry-details))) ERR-SELF-RENTAL-NOT-PERMITTED)
        
        ;; Process payment transaction to contract
        (try! (stx-transfer? total-payment-amount-required tx-sender (as-contract tx-sender)))
        
        ;; Increment global rental transaction counter
        (var-set total-rental-transactions-processed new-rental-transaction-identifier)
        
        ;; Create new rental transaction record in ledger
        (map-set rental-transaction-processing-ledger
            { rental-transaction-unique-identifier: new-rental-transaction-identifier }
            {
                rented-equipment-unique-identifier: equipment-unique-identifier,
                renter-principal-address: tx-sender,
                rental-period-start-block: stacks-block-height,
                rental-period-end-block: rental-period-end-block-calculation,
                total-rental-payment-amount: total-payment-amount-required,
                current-rental-transaction-status: rental-transaction-state-active,
                security-deposit-amount-held: security-deposit-amount,
                accumulated-late-fee-charges: u0
            }
        )
        
        ;; Update equipment availability and operational status
        (map-set equipment-availability-status-tracker
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-availability-status-information { 
                is-equipment-currently-available: false,
                next-equipment-available-block: rental-period-end-block-calculation
            })
        )
        
        (map-set laboratory-equipment-registry-storage
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-registry-details { 
                current-equipment-operational-status: equipment-operational-status-currently-rented,
                total-completed-rental-sessions: (+ (get total-completed-rental-sessions equipment-registry-details) u1)
            })
        )
        
        ;; Update user rental activity history log
        (map-set user-rental-activity-history-log
            { user-principal-address: tx-sender }
            (merge current-user-activity-data {
                user-historical-rental-transactions: updated-rental-transaction-history,
                total-monetary-amount-spent: (+ (get total-monetary-amount-spent current-user-activity-data) total-payment-amount-required)
            })
        )
        
        ;; Update accumulated platform service fees
        (var-set accumulated-platform-service-fees 
            (+ (var-get accumulated-platform-service-fees) 
               (/ (* total-rental-cost-calculation platform-service-fee-percentage) u100)
            )
        )
        
        (ok new-rental-transaction-identifier)
    )
)

;; Process equipment return and payment distribution
(define-public (complete-equipment-return-transaction (rental-transaction-unique-identifier uint))
    (let 
        (
            (rental-transaction-details (unwrap! 
                (map-get? rental-transaction-processing-ledger { rental-transaction-unique-identifier: rental-transaction-unique-identifier }) 
                ERR-RENTAL-TRANSACTION-RECORD-NOT-FOUND
            ))
            (equipment-unique-identifier (get rented-equipment-unique-identifier rental-transaction-details))
            (equipment-registry-details (unwrap! 
                (map-get? laboratory-equipment-registry-storage { equipment-unique-identifier: equipment-unique-identifier }) 
                ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST
            ))
            (equipment-owner-principal (get equipment-owner-principal-address equipment-registry-details))
            (rental-cost-amount (- (get total-rental-payment-amount rental-transaction-details) (get security-deposit-amount-held rental-transaction-details)))
            (platform-service-fee-amount (/ (* rental-cost-amount platform-service-fee-percentage) u100))
            (owner-earnings-amount (- rental-cost-amount platform-service-fee-amount))
            (security-deposit-return-amount (get security-deposit-amount-held rental-transaction-details))
            (current-owner-portfolio-data (default-to 
                { 
                    owned-equipment-items-collection: (list),
                    total-rental-earnings-accumulated: u0,
                    equipment-items-count: u0,
                    owner-platform-reputation-score: u100
                } 
                (map-get? equipment-owner-portfolio-management { owner-principal-address: equipment-owner-principal })
            ))
            (equipment-performance-metrics-data (default-to 
                {
                    total-revenue-amount-generated: u0,
                    equipment-utilization-rate-percentage: u0,
                    average-rental-duration-in-blocks: u0,
                    last-maintenance-service-block: stacks-block-height
                }
                (map-get? equipment-performance-analytics-tracker { equipment-unique-identifier: equipment-unique-identifier })
            ))
        )
        
        ;; Validate all input parameters thoroughly
        (asserts! (> rental-transaction-unique-identifier u0) ERR-RENTAL-TRANSACTION-RECORD-NOT-FOUND)
        
        ;; Validate return transaction authorization
        (asserts! (is-eq tx-sender (get renter-principal-address rental-transaction-details)) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)
        (asserts! (is-eq (get current-rental-transaction-status rental-transaction-details) rental-transaction-state-active) ERR-RENTAL-STATUS-NOT-ACTIVE)
        
        ;; Process payment distributions to stakeholders
        (try! (as-contract (stx-transfer? owner-earnings-amount tx-sender equipment-owner-principal)))
        (try! (as-contract (stx-transfer? security-deposit-return-amount tx-sender (get renter-principal-address rental-transaction-details))))
        
        ;; Update rental transaction status to completed
        (map-set rental-transaction-processing-ledger
            { rental-transaction-unique-identifier: rental-transaction-unique-identifier }
            (merge rental-transaction-details { current-rental-transaction-status: rental-transaction-state-completed })
        )
        
        ;; Restore equipment availability status
        (map-set equipment-availability-status-tracker
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge 
                (unwrap! (map-get? equipment-availability-status-tracker { equipment-unique-identifier: equipment-unique-identifier }) ERR-EQUIPMENT-RECORD-DOES-NOT-EXIST)
                { 
                    is-equipment-currently-available: true,
                    next-equipment-available-block: stacks-block-height
                }
            )
        )
        
        (map-set laboratory-equipment-registry-storage
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-registry-details { current-equipment-operational-status: equipment-operational-status-available })
        )
        
        ;; Update owner portfolio earnings accumulation
        (map-set equipment-owner-portfolio-management
            { owner-principal-address: equipment-owner-principal }
            (merge current-owner-portfolio-data {
                total-rental-earnings-accumulated: (+ (get total-rental-earnings-accumulated current-owner-portfolio-data) owner-earnings-amount)
            })
        )
        
        ;; Update equipment performance analytics metrics
        (map-set equipment-performance-analytics-tracker
            { equipment-unique-identifier: equipment-unique-identifier }
            (merge equipment-performance-metrics-data {
                total-revenue-amount-generated: (+ (get total-revenue-amount-generated equipment-performance-metrics-data) rental-cost-amount)
            })
        )
        
        ;; Update user rental completion statistics
        (map-set user-rental-activity-history-log
            { user-principal-address: tx-sender }
            (merge 
                (default-to 
                    { 
                        user-historical-rental-transactions: (list),
                        total-successful-rentals-completed: u0,
                        total-monetary-amount-spent: u0,
                        user-platform-reputation-score: u100
                    } 
                    (map-get? user-rental-activity-history-log { user-principal-address: tx-sender })
                )
                { total-successful-rentals-completed: (+ 
                    (default-to u0 (get total-successful-rentals-completed (map-get? user-rental-activity-history-log { user-principal-address: tx-sender }))) 
                    u1
                )}
            )
        )
        
        (ok true)
    )
)

;; PLATFORM ADMINISTRATION FUNCTIONS
;; Platform service fee withdrawal functionality (deployer authorization only)
(define-public (withdraw-accumulated-platform-service-fees (withdrawal-amount-requested uint))
    (begin
        (asserts! (is-eq tx-sender contract-deployment-principal) ERR-UNAUTHORIZED-ACCESS-ATTEMPT)
        (asserts! (> withdrawal-amount-requested u0) ERR-INVALID-INPUT-PARAMETERS-PROVIDED)
        (asserts! (<= withdrawal-amount-requested (var-get accumulated-platform-service-fees)) ERR-PAYMENT-AMOUNT-INSUFFICIENT-FUNDS)
        
        (try! (as-contract (stx-transfer? withdrawal-amount-requested tx-sender contract-deployment-principal)))
        (var-set accumulated-platform-service-fees (- (var-get accumulated-platform-service-fees) withdrawal-amount-requested))
        
        (ok true)
    )
)

;; QUERY INTERFACE & READ-ONLY FUNCTIONS
;; Equipment information query functions
(define-read-only (get-equipment-complete-registry-details (equipment-unique-identifier uint))
    (if (validate-equipment-identifier-exists equipment-unique-identifier)
        (map-get? laboratory-equipment-registry-storage { equipment-unique-identifier: equipment-unique-identifier })
        none
    )
)

(define-read-only (get-equipment-availability-status-information (equipment-unique-identifier uint))
    (if (validate-equipment-identifier-exists equipment-unique-identifier)
        (map-get? equipment-availability-status-tracker { equipment-unique-identifier: equipment-unique-identifier })
        none
    )
)

(define-read-only (get-equipment-performance-analytics-data (equipment-unique-identifier uint))
    (if (validate-equipment-identifier-exists equipment-unique-identifier)
        (map-get? equipment-performance-analytics-tracker { equipment-unique-identifier: equipment-unique-identifier })
        none
    )
)

;; Rental transaction information query functions
(define-read-only (get-rental-transaction-complete-details (rental-transaction-unique-identifier uint))
    (if (> rental-transaction-unique-identifier u0)
        (map-get? rental-transaction-processing-ledger { rental-transaction-unique-identifier: rental-transaction-unique-identifier })
        none
    )
)

(define-read-only (check-rental-transaction-active-status (rental-transaction-unique-identifier uint))
    (if (> rental-transaction-unique-identifier u0)
        (match (map-get? rental-transaction-processing-ledger { rental-transaction-unique-identifier: rental-transaction-unique-identifier })
            rental-transaction-information (and 
                (is-eq (get current-rental-transaction-status rental-transaction-information) rental-transaction-state-active)
                (<= stacks-block-height (get rental-period-end-block rental-transaction-information))
            )
            false
        )
        false
    )
)

(define-read-only (check-rental-transaction-overdue-status (rental-transaction-unique-identifier uint))
    (if (> rental-transaction-unique-identifier u0)
        (match (map-get? rental-transaction-processing-ledger { rental-transaction-unique-identifier: rental-transaction-unique-identifier })
            rental-transaction-information (and 
                (is-eq (get current-rental-transaction-status rental-transaction-information) rental-transaction-state-active)
                (> stacks-block-height (get rental-period-end-block rental-transaction-information))
            )
            false
        )
        false
    )
)

;; User activity and portfolio information query functions
(define-read-only (get-user-rental-activity-complete-summary (user-principal-address principal))
    (map-get? user-rental-activity-history-log { user-principal-address: user-principal-address })
)

(define-read-only (get-equipment-owner-portfolio-complete-summary (owner-principal-address principal))
    (map-get? equipment-owner-portfolio-management { owner-principal-address: owner-principal-address })
)

;; Platform-wide statistics and information query functions
(define-read-only (get-comprehensive-platform-statistics)
    {
        total-equipment-items-registered: (var-get total-equipment-items-registered),
        total-rental-transactions-processed: (var-get total-rental-transactions-processed),
        accumulated-platform-service-fees: (var-get accumulated-platform-service-fees),
        contract-deployment-principal: contract-deployment-principal
    }
)

;; Equipment rental eligibility verification function
(define-read-only (verify-equipment-rental-eligibility-status (equipment-unique-identifier uint))
    (if (validate-equipment-identifier-exists equipment-unique-identifier)
        (match (map-get? equipment-availability-status-tracker { equipment-unique-identifier: equipment-unique-identifier })
            equipment-availability-information (get is-equipment-currently-available equipment-availability-information)
            false
        )
        false
    )
)

;; Contract governance and configuration information query function
(define-read-only (get-contract-governance-configuration-information)
    {
        contract-deployment-principal: contract-deployment-principal,
        platform-service-fee-percentage: platform-service-fee-percentage,
        maximum-equipment-items-per-owner: maximum-equipment-items-per-owner,
        maximum-rental-transactions-per-user: maximum-rental-transactions-per-user
    }
)