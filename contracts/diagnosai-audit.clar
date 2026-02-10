;; DiagnosAI - AI-Assisted Diagnosis Audit
;; A simple, self-contained Clarity contract to register ML models,
;; record ground-truth clinical cases, submit model predictions, and
;; evaluate predictions to produce on-chain metrics (accuracy and
;; confusion counts). No cross-contract calls or traits are used.

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Constants and error codes
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-constant CONTRACT-VERSION u1)

;; Governance / access control
(define-constant ERR-NOT-OWNER u100)
(define-constant ERR-ALREADY-OWNED u101)

;; Roles
(define-constant ERR-NOT-VERIFIER u200)
(define-constant ERR-NOT-AUDITOR u201)

;; Models
(define-constant ERR-MODEL-EXISTS u300)
(define-constant ERR-MODEL-NOT-FOUND u301)
(define-constant ERR-MODEL-INACTIVE u302)
(define-constant ERR-NOT-MODEL-OWNER u303)

;; Cases
(define-constant ERR-CASE-EXISTS u400)
(define-constant ERR-CASE-NOT-FOUND u401)

;; Predictions
(define-constant ERR-PREDICTION-EXISTS u500)
(define-constant ERR-PREDICTION-NOT-FOUND u501)
(define-constant ERR-ALREADY-EVALUATED u502)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Data variables and maps
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Owner is set once via (initialize ...)
(define-data-var owner (optional principal) none)

;; Global roles
(define-map verifiers { who: principal } { enabled: bool })
(define-map auditors  { who: principal } { enabled: bool })

;; Registered models
(define-map models
  { id: uint }
  {
    owner: principal,
    name: (string-utf8 64),
    description: (string-utf8 200),
    active: bool,
    total: uint,
    correct: uint,
    tp: uint,
    tn: uint,
    fp: uint,
    fn: uint,
    created: uint,
    updated: uint
  }
)

;; Ground-truth cases (immutable)
(define-map cases
  { case-id: uint }
  {
    label: bool,                 ;; true = positive, false = negative
    evidence: (buff 32),         ;; e.g., IPFS hash
    created: uint
  }
)

;; Predictions keyed by (model, case, auditor)
(define-map predictions
  { model-id: uint, case-id: uint, auditor: principal }
  {
    predicted: bool,
    evidence: (buff 32),
    submitted: uint,
    evaluated: bool,
    correct: bool
  }
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Private helpers
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-private (assert-owner)
  (match (var-get owner)
    owner-p (if (is-eq owner-p tx-sender) (ok true) (err ERR-NOT-OWNER))
    (err ERR-NOT-OWNER)
  )
)

(define-private (is-verifier (p principal))
  (default-to false (get enabled (map-get? verifiers { who: p })))
)

(define-private (is-auditor (p principal))
  (default-to false (get enabled (map-get? auditors { who: p })))
)

(define-private (bool->uint (b bool)) (if b u1 u0))

;; placeholder timestamp source (no dependency on block info for simplicity)
(define-constant NOW u0)

(define-private (model-exists (id uint))
  (is-some (map-get? models { id: id }))
)

(define-private (case-exists (case-id uint))
  (is-some (map-get? cases { case-id: case-id }))
)

(define-private (prediction-key (model-id uint) (case-id uint) (auditor principal))
  { model-id: model-id, case-id: case-id, auditor: auditor }
)

;; One evaluation step used by both public single and batch functions.
(define-private (evaluate-once (model-id uint) (case-id uint) (auditor principal))
  (begin
    (match (map-get? predictions (prediction-key model-id case-id auditor))
      pred
      (if (get evaluated pred)
          (err ERR-ALREADY-EVALUATED)
          (match (map-get? cases { case-id: case-id })
            c
            (match (map-get? models { id: model-id })
              m
              (let
                (
                  (truth (get label c))
                  (guess (get predicted pred))
                  (was-correct (is-eq truth guess))
                  (new-total (+ (get total m) u1))
                  (new-correct (+ (get correct m) (bool->uint (is-eq truth guess))))
                  (tp (+ (get tp m) (bool->uint (and truth guess))))
                  (tn (+ (get tn m) (bool->uint (and (not truth) (not guess)))))
                  (fp (+ (get fp m) (bool->uint (and (not truth) guess))))
                  (fn (+ (get fn m) (bool->uint (and truth (not guess)))))
                  (now NOW)
                )
                (begin
                  ;; update prediction row
                  (map-set predictions (prediction-key model-id case-id auditor)
                    {
                      predicted: (get predicted pred),
                      evidence: (get evidence pred),
                      submitted: (get submitted pred),
                      evaluated: true,
                      correct: was-correct
                    }
                  )
                  ;; update model metrics
                  (map-set models { id: model-id }
                    {
                      owner: (get owner m),
                      name: (get name m),
                      description: (get description m),
                      active: (get active m),
                      total: new-total,
                      correct: new-correct,
                      tp: tp,
                      tn: tn,
                      fp: fp,
                      fn: fn,
                      created: (get created m),
                      updated: now
                    }
                  )
                  (ok was-correct)
                )
              )
              (err ERR-MODEL-NOT-FOUND)
            )
            (err ERR-CASE-NOT-FOUND)
          )
      )
      (err ERR-PREDICTION-NOT-FOUND)
    )
  )
)

;; fold accumulator: counts how many evaluations succeeded
(define-private (eval-acc
  (k (tuple (model-id uint) (case-id uint) (auditor principal)))
  (acc uint)
)
  (match (evaluate-once (get model-id k) (get case-id k) (get auditor k))
    okv (+ acc u1)
    e acc
  )
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Public functions (state-changing)
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

;; Set the contract owner once. Must be called before any owner-only actions.
(define-public (initialize (new-owner principal))
  (match (var-get owner)
    some-owner (err ERR-ALREADY-OWNED)
    (begin (var-set owner (some new-owner)) (ok true))
  )
)

;; Owner-managed roles
(define-public (add-verifier (p principal))
  (begin
    (try! (assert-owner))
    (map-set verifiers { who: p } { enabled: true })
    (ok true)
  )
)

(define-public (remove-verifier (p principal))
  (begin
    (try! (assert-owner))
    (map-set verifiers { who: p } { enabled: false })
    (ok true)
  )
)

(define-public (add-auditor (p principal))
  (begin
    (try! (assert-owner))
    (map-set auditors { who: p } { enabled: true })
    (ok true)
  )
)

(define-public (remove-auditor (p principal))
  (begin
    (try! (assert-owner))
    (map-set auditors { who: p } { enabled: false })
    (ok true)
  )
)

;; Models
(define-public (register-model (id uint) (name (string-utf8 64)) (description (string-utf8 200)))
  (begin
    (if (model-exists id) (err ERR-MODEL-EXISTS)
      (let ((now NOW))
        (begin
          (map-set models { id: id }
            {
              owner: tx-sender,
              name: name,
              description: description,
              active: true,
              total: u0,
              correct: u0,
              tp: u0,
              tn: u0,
              fp: u0,
              fn: u0,
              created: now,
              updated: now
            }
          )
          (ok true)
        )
      )
    )
  )
)

(define-public (set-model-active (id uint) (active bool))
  (match (map-get? models { id: id })
    m (if (is-eq (get owner m) tx-sender)
          (begin
            (map-set models { id: id }
              { owner: (get owner m), name: (get name m), description: (get description m), active: active,
                total: (get total m), correct: (get correct m), tp: (get tp m), tn: (get tn m),
                fp: (get fp m), fn: (get fn m), created: (get created m), updated: NOW })
            (ok true)
          )
          (err ERR-NOT-MODEL-OWNER)
      )
    (err ERR-MODEL-NOT-FOUND)
  )
)

;; Cases (verifiers only)
(define-public (submit-case (case-id uint) (label bool) (evidence (buff 32)))
  (begin
    (if (not (is-verifier tx-sender)) (err ERR-NOT-VERIFIER)
      (if (case-exists case-id) (err ERR-CASE-EXISTS)
        (begin
          (map-set cases { case-id: case-id } { label: label, evidence: evidence, created: NOW })
          (ok true)
        )
      )
    )
  )
)

;; Predictions (auditors only)
(define-public (submit-prediction (model-id uint) (case-id uint) (predicted bool) (evidence (buff 32)))
  (begin
    (if (not (is-auditor tx-sender)) (err ERR-NOT-AUDITOR)
      (match (map-get? models { id: model-id })
        m (if (not (get active m))
              (err ERR-MODEL-INACTIVE)
              (let ((key (prediction-key model-id case-id tx-sender)))
                (if (is-some (map-get? predictions key))
                    (err ERR-PREDICTION-EXISTS)
                    (begin
                      (map-set predictions key
                        { predicted: predicted, evidence: evidence, submitted: NOW,
                          evaluated: false, correct: false })
                      (ok true)
                    )
                )
              )
          )
        (err ERR-MODEL-NOT-FOUND)
      )
    )
  )
)

;; Evaluate a single prediction
(define-public (evaluate-prediction (model-id uint) (case-id uint) (auditor principal))
  (evaluate-once model-id case-id auditor)
)

;; Evaluate a small batch; returns the number of successful evaluations
(define-public (evaluate-batch
  (keys (list 20 (tuple (model-id uint) (case-id uint) (auditor principal))))
)
  (ok (fold eval-acc keys u0))
)

;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;
;; Read-only functions
;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;;

(define-read-only (get-owner)
  (var-get owner)
)

(define-read-only (is-owner (p principal))
  (match (var-get owner)
    some-owner (is-eq some-owner p)
    false
  )
)

(define-read-only (get-model (id uint))
  (map-get? models { id: id })
)

(define-read-only (get-case (case-id uint))
  (map-get? cases { case-id: case-id })
)

(define-read-only (get-prediction (model-id uint) (case-id uint) (auditor principal))
  (map-get? predictions (prediction-key model-id case-id auditor))
)

(define-read-only (get-model-confusion (id uint))
  (match (map-get? models { id: id })
    m (some { tp: (get tp m), tn: (get tn m), fp: (get fp m), fn: (get fn m) })
    none
  )
)

(define-read-only (get-model-accuracy (id uint))
  (match (map-get? models { id: id })
    m (let
        (
          (total (get total m))
          (correct (get correct m))
          (scaled (* u10000 (get correct m)))
          (acc (if (is-eq total u0) u0 (/ scaled total)))
        )
        (some { correct: correct, total: total, scaledAccuracy: acc })
      )
    none
  )
)
