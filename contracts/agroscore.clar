;; AgroScore - Blockchain Agro Credit Scoring (single-contract, no traits, no cross-contract calls)
;; Clarity version: 2

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant ERR-ALREADY-REGISTERED u100)
(define-constant ERR-NOT-FOUND u101)
(define-constant ERR-NOT-LENDER u102)
(define-constant ERR-INVALID-AMOUNT u103)
(define-constant ERR-INACTIVE-FARMER u104)
(define-constant ERR-NOT-ACTIVE-LENDER u105)
(define-constant ERR-EMPTY-NAME u106)
(define-constant ERR-EMPTY-REGION u107)

(define-constant START-SCORE 5000)
(define-constant SCORE-MIN 0)
(define-constant SCORE-MAX 10000)

(define-constant EVT-REGISTER u1)
(define-constant EVT-DISBURSE u2)
(define-constant EVT-REPAY u3)
(define-constant EVT-DEFAULT u4)

;; scoring weights (ints)
(define-constant DISB-NUDGE 5)          ;; small positive nudge on disbursement
(define-constant REP-PER1000 10)        ;; +10 per 1_000 units repaid
(define-constant DEF-PER1000 -50)       ;; -50 per 1_000 units defaulted
(define-constant DEF-PENALTY -250)      ;; fixed penalty per default event

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data storage
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Farmer profiles
(define-map farmers
  principal
  {
    name: (string-ascii 48),
    region: (string-ascii 32),
    created-at: uint,
    active: bool
  }
)

;; Lender registry (self-service)
(define-map lenders
  principal
  {
    active: bool,
    registered-at: uint
  }
)

;; Aggregate credit stats and score per farmer
(define-map scores
  principal
  {
    score: int,
    last-updated: uint,
    disbursed: uint,
    repaid: uint,
    defaulted: uint,
    events: uint,
    count-disb: uint,
    count-repay: uint,
    count-default: uint
  }
)

;; Event log (append-only)
(define-map events
  uint
  {
    ev-type: uint,
    farmer: principal,
    amount: uint,
    timestamp: uint,
    lender: principal,
    memo: (optional (string-utf8 64))
  }
)

;; auto-incrementing event id
(define-data-var next-event-id uint u0)

;; default score record
(define-constant SCORE-DEFAULT
  {
    score: START-SCORE,
    last-updated: u0,
    disbursed: u0,
    repaid: u0,
    defaulted: u0,
    events: u0,
    count-disb: u0,
    count-repay: u0,
    count-default: u0
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (clamp (x int))
  (if (< x SCORE-MIN)
      SCORE-MIN
      (if (> x SCORE-MAX)
          SCORE-MAX
          x)))

(define-private (is-registered-farmer (who principal))
  (is-some (map-get? farmers who)))

(define-private (is-active-farmer (who principal))
  (match (map-get? farmers who)
    farmer (get active farmer)
    false))

(define-private (is-active-lender (who principal))
  (match (map-get? lenders who)
    ldr (get active ldr)
    false))

(define-private (fetch-score (who principal))
  (default-to SCORE-DEFAULT (map-get? scores who)))

(define-private (set-score (who principal) (rec {score: int, last-updated: uint, disbursed: uint, repaid: uint, defaulted: uint, events: uint, count-disb: uint, count-repay: uint, count-default: uint}))
  (map-set scores who rec))

(define-private (next-id)
  (let ((id (var-get next-event-id)))
    (begin
      (var-set next-event-id (+ id u1))
      id)))

(define-private (append-event (ev-type uint) (farmer principal) (amount uint) (memo (optional (string-utf8 64))))
  (let ((id (next-id)))
(map-insert events id { ev-type: ev-type, farmer: farmer, amount: amount, timestamp: id, lender: tx-sender, memo: memo })
    id))

(define-private (update-after-disbursement (farmer principal) (amount uint))
  (let (
        (rec (fetch-score farmer))
        (n-disb (+ (get disbursed rec) amount))
        (n-ev (+ (get events rec) u1))
        (n-cd (+ (get count-disb rec) u1))
        (delta DISB-NUDGE)
        (n-score (clamp (+ (get score rec) delta)))
       )
    (set-score farmer {
      score: n-score,
last-updated: (var-get next-event-id),
      disbursed: n-disb,
      repaid: (get repaid rec),
      defaulted: (get defaulted rec),
      events: n-ev,
      count-disb: n-cd,
      count-repay: (get count-repay rec),
      count-default: (get count-default rec)
    })
    n-score))

(define-private (update-after-repayment (farmer principal) (amount uint))
  (let (
        (rec (fetch-score farmer))
        (n-repay (+ (get repaid rec) amount))
        (n-ev (+ (get events rec) u1))
        (n-cr (+ (get count-repay rec) u1))
        (blocks (/ amount u1000))
        (delta (* (to-int blocks) REP-PER1000))
        (n-score (clamp (+ (get score rec) delta)))
       )
    (set-score farmer {
      score: n-score,
last-updated: (var-get next-event-id),
      disbursed: (get disbursed rec),
      repaid: n-repay,
      defaulted: (get defaulted rec),
      events: n-ev,
      count-disb: (get count-disb rec),
      count-repay: n-cr,
      count-default: (get count-default rec)
    })
    n-score))

(define-private (update-after-default (farmer principal) (amount uint))
  (let (
        (rec (fetch-score farmer))
        (n-def (+ (get defaulted rec) amount))
        (n-ev (+ (get events rec) u1))
        (n-cd (+ (get count-default rec) u1))
        (blocks (/ amount u1000))
        (per (* (to-int blocks) DEF-PER1000))
        (delta (+ per DEF-PENALTY))
        (n-score (clamp (+ (get score rec) delta)))
       )
    (set-score farmer {
      score: n-score,
last-updated: (var-get next-event-id),
      disbursed: (get disbursed rec),
      repaid: (get repaid rec),
      defaulted: n-def,
      events: n-ev,
      count-disb: (get count-disb rec),
      count-repay: (get count-repay rec),
      count-default: n-cd
    })
    n-score))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public entrypoints
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-public (register-farmer (name (string-ascii 48)) (region (string-ascii 32)))
  (if (<= (len name) u0)
      (err ERR-EMPTY-NAME)
      (if (<= (len region) u0)
          (err ERR-EMPTY-REGION)
          (if (is-registered-farmer tx-sender)
              (err ERR-ALREADY-REGISTERED)
              (begin
                (map-insert farmers tx-sender { name: name, region: region, created-at: (var-get next-event-id), active: true })
                (let ((rec (fetch-score tx-sender)))
                  (set-score tx-sender rec))
                (append-event EVT-REGISTER tx-sender u0 none)
                (ok true))))))

(define-public (activate-farmer)
  (match (map-get? farmers tx-sender)
    pf (begin
         (map-set farmers tx-sender { name: (get name pf), region: (get region pf), created-at: (get created-at pf), active: true })
         (ok true))
    (err ERR-NOT-FOUND)))

(define-public (deactivate-farmer)
  (match (map-get? farmers tx-sender)
    pf (begin
         (map-set farmers tx-sender { name: (get name pf), region: (get region pf), created-at: (get created-at pf), active: false })
         (ok true))
    (err ERR-NOT-FOUND)))

(define-public (register-lender)
  (begin
    (map-set lenders tx-sender { active: true, registered-at: (var-get next-event-id) })
    (ok true)))

(define-public (unregister-lender)
  (if (is-active-lender tx-sender)
      (begin (map-set lenders tx-sender { active: false, registered-at: (var-get next-event-id) }) (ok true))
      (err ERR-NOT-LENDER)))

(define-public (record-disbursement (farmer principal) (amount uint) (memo (optional (string-utf8 64))))
  (if (not (is-active-lender tx-sender))
      (err ERR-NOT-ACTIVE-LENDER)
      (if (not (is-active-farmer farmer))
          (err ERR-INACTIVE-FARMER)
          (if (is-eq amount u0)
              (err ERR-INVALID-AMOUNT)
              (let ((eid (append-event EVT-DISBURSE farmer amount memo)))
                (ok (update-after-disbursement farmer amount)))))))

(define-public (record-repayment (farmer principal) (amount uint) (memo (optional (string-utf8 64))))
  (if (not (is-active-lender tx-sender))
      (err ERR-NOT-ACTIVE-LENDER)
      (if (not (is-active-farmer farmer))
          (err ERR-INACTIVE-FARMER)
          (if (is-eq amount u0)
              (err ERR-INVALID-AMOUNT)
              (let ((eid (append-event EVT-REPAY farmer amount memo)))
                (ok (update-after-repayment farmer amount)))))))

(define-public (record-default (farmer principal) (amount uint) (memo (optional (string-utf8 64))))
  (if (not (is-active-lender tx-sender))
      (err ERR-NOT-ACTIVE-LENDER)
      (if (not (is-active-farmer farmer))
          (err ERR-INACTIVE-FARMER)
          (if (is-eq amount u0)
              (err ERR-INVALID-AMOUNT)
              (let ((eid (append-event EVT-DEFAULT farmer amount memo)))
                (ok (update-after-default farmer amount)))))))

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only views
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-farmer (who principal))
  (map-get? farmers who))

(define-read-only (get-lender (who principal))
  (map-get? lenders who))

(define-read-only (get-score-record (who principal))
  (map-get? scores who))

(define-read-only (get-score (who principal))
  (match (map-get? scores who)
    rec (get score rec)
    START-SCORE))

(define-read-only (get-stats (who principal))
  (let ((rec (fetch-score who)))
    { disbursed: (get disbursed rec),
      repaid: (get repaid rec),
      defaulted: (get defaulted rec),
      events: (get events rec),
      count-disb: (get count-disb rec),
      count-repay: (get count-repay rec),
      count-default: (get count-default rec) }))

(define-read-only (get-event (id uint))
  (map-get? events id))

(define-read-only (get-next-event-id)
  (var-get next-event-id))

(define-read-only (has-active-farmer (who principal))
  (is-active-farmer who))

(define-read-only (repayment-ratio-bps (who principal))
  ;; returns basis points (0..10000). If no disbursement, returns u0.
  (let ((rec (fetch-score who))
        (d (get disbursed rec))
        (r (get repaid rec)))
    (if (is-eq d u0)
        u0
        (/ (* r u10000) d))))

(define-read-only (version)
  { name: "AgroScore",
    version: "1.0.0",
    contract: "agroscore" })
