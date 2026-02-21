;; title: employee_stock_option_management
;; version: 1.0.0
;; summary: Smart contract for Employee Stock Option Management

(define-constant CONTRACT-OWNER tx-sender)
(define-constant ERR-NOT-FOUND (err u404))
(define-constant ERR-UNAUTHORIZED (err u401))
(define-constant ERR-INVALID-PARAMS (err u400))
(define-constant ERR-VESTING-NOT-COMPLETE (err u402))
(define-constant ERR-ALREADY-EXERCISED (err u403))
(define-constant ERR-INSUFFICIENT-BALANCE (err u405))

(define-data-var total-employees uint u0)
(define-data-var option-pool-size uint u1000000)
(define-data-var options-issued uint u0)

(define-map employees
  { employee-id: principal }
  {
    name: (string-ascii 64),
    grant-date: uint,
    total-options: uint,
    vesting-period: uint,
    cliff-period: uint,
    exercised-options: uint,
    strike-price: uint,
    is-active: bool
  }
)

(define-map vesting-schedule
  { employee-id: principal }
  {
    start-height: uint,
    end-height: uint,
    cliff-height: uint,
    vested-amount: uint,
    last-update-height: uint
  }
)

(define-map exercise-history
  { employee-id: principal, exercise-id: uint }
  {
    amount: uint,
    exercise-price: uint,
    exercise-height: uint,
    tx-hash: (buff 32)
  }
)

(define-data-var exercise-counter uint u0)

(define-public (grant-stock-options (employee-id principal) (name (string-ascii 64)) (total-options uint) (strike-price uint) (vesting-months uint) (cliff-months uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> total-options u0) ERR-INVALID-PARAMS)
    (asserts! (<= (+ (var-get options-issued) total-options) (var-get option-pool-size)) ERR-INSUFFICIENT-BALANCE)
    
    (let ((current-height burn-block-height)
          (vesting-height (+ burn-block-height (* vesting-months u4380)))
          (cliff-height (+ burn-block-height (* cliff-months u4380))))
      
      (map-set employees
        { employee-id: employee-id }
        {
          name: name,
          grant-date: current-height,
          total-options: total-options,
          vesting-period: vesting-height,
          cliff-period: cliff-height,
          exercised-options: u0,
          strike-price: strike-price,
          is-active: true
        }
      )
      
      (map-set vesting-schedule
        { employee-id: employee-id }
        {
          start-height: current-height,
          end-height: vesting-height,
          cliff-height: cliff-height,
          vested-amount: u0,
          last-update-height: current-height
        }
      )
      
      (var-set total-employees (+ (var-get total-employees) u1))
      (var-set options-issued (+ (var-get options-issued) total-options))
      (ok true)
    )
  )
)

(define-public (exercise-options (amount uint))
  (begin
    (asserts! (> amount u0) ERR-INVALID-PARAMS)
    
    (let ((employee-data (map-get? employees { employee-id: tx-sender }))
          (current-height burn-block-height)
          (exercise-id (var-get exercise-counter)))
      
      (asserts! (is-some employee-data) ERR-NOT-FOUND)
      
      (let ((emp-data (unwrap-panic employee-data))
            (vesting-data (unwrap-panic (map-get? vesting-schedule { employee-id: tx-sender }))))
        
        (asserts! (>= current-height (get cliff-height vesting-data)) ERR-VESTING-NOT-COMPLETE)
        (asserts! (<= (+ (get exercised-options emp-data) amount) (get total-options emp-data)) ERR-INSUFFICIENT-BALANCE)
        
        (let ((available-vested (calculate-vested-options tx-sender current-height)))
          (asserts! (>= available-vested amount) ERR-VESTING-NOT-COMPLETE)
          
          (map-set employees
            { employee-id: tx-sender }
            (merge emp-data { exercised-options: (+ (get exercised-options emp-data) amount) })
          )
          
          (map-set exercise-history
            { employee-id: tx-sender, exercise-id: exercise-id }
            {
              amount: amount,
              exercise-price: (get strike-price emp-data),
              exercise-height: current-height,
              tx-hash: (sha256 (unwrap-panic (as-max-len? (concat (uint-to-ascii exercise-id) (uint-to-ascii current-height)) u256)))
            }
          )
          
          (var-set exercise-counter (+ exercise-id u1))
          (ok exercise-id)
        )
      )
    )
  )
)

(define-private (uint-to-ascii (n uint))
  (if (is-eq n u0) 0x30
    (if (is-eq n u1) 0x31
      (if (is-eq n u2) 0x32
        (if (is-eq n u3) 0x33
          (if (is-eq n u4) 0x34
            (if (is-eq n u5) 0x35
              (if (is-eq n u6) 0x36
                (if (is-eq n u7) 0x37
                  (if (is-eq n u8) 0x38
                    0x39)))))))))
)

(define-public (cancel-employee-options (employee-id principal))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    
    (let ((emp-data (map-get? employees { employee-id: employee-id })))
      (asserts! (is-some emp-data) ERR-NOT-FOUND)
      
      (let ((data (unwrap-panic emp-data))
            (options-to-return (- (get total-options data) (get exercised-options data))))
        
        (map-set employees
          { employee-id: employee-id }
          (merge data { is-active: false })
        )
        
        (var-set options-issued (- (var-get options-issued) options-to-return))
        (ok true)
      )
    )
  )
)

(define-public (update-strike-price (employee-id principal) (new-strike-price uint))
  (begin
    (asserts! (is-eq tx-sender CONTRACT-OWNER) ERR-UNAUTHORIZED)
    (asserts! (> new-strike-price u0) ERR-INVALID-PARAMS)
    
    (let ((emp-data (map-get? employees { employee-id: employee-id })))
      (asserts! (is-some emp-data) ERR-NOT-FOUND)
      
      (map-set employees
        { employee-id: employee-id }
        (merge (unwrap-panic emp-data) { strike-price: new-strike-price })
      )
      (ok true)
    )
  )
)

(define-read-only (get-employee-options (employee-id principal))
  (map-get? employees { employee-id: employee-id })
)

(define-read-only (get-vesting-status (employee-id principal))
  (let ((current-height burn-block-height))
    (map-get? vesting-schedule { employee-id: employee-id })
  )
)

(define-read-only (calculate-vested-options (employee-id principal) (current-height uint))
  (let ((emp-data (map-get? employees { employee-id: employee-id }))
        (vesting-data (map-get? vesting-schedule { employee-id: employee-id })))
    
    (if (and (is-some emp-data) (is-some vesting-data))
      (let ((emp (unwrap-panic emp-data))
            (vesting (unwrap-panic vesting-data)))
        
        (if (< current-height (get cliff-height vesting))
          u0
          (let ((elapsed (- current-height (get start-height vesting)))
                (total-duration (- (get end-height vesting) (get start-height vesting))))
            (if (>= current-height (get end-height vesting))
              (- (get total-options emp) (get exercised-options emp))
              (/ (* (get total-options emp) elapsed) total-duration)
            )
          )
        )
      )
      u0
    )
  )
)
