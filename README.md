
Goals
- Register ML models on-chain with metadata.
- Register cases with ground-truth labels provided by authorized verifiers.
- Allow authorized auditors to submit model predictions for cases.
- Evaluate predictions against ground-truth and update per-model metrics.
- Provide read-only views for accuracy and confusion matrix.

Non-goals
- No cross-contract calls, traits, or token logic.
- No off-chain computation; all logic is simple and on-chain.

Core concepts
- Model: A model identified by a numeric id and owned by a principal. Holds status and aggregate metrics.
- Case: A case with an immutable binary ground-truth (positive/negative) and evidence hash.
- Prediction: A submitted prediction (positive/negative) for a model/case by an auditor, with optional evidence hash. Once ground-truth exists, predictions can be evaluated to update metrics.

Roles
- Contract owner (deployer): Can manage verifiers and auditors globally (add/remove).
- Verifier: Can register cases and set ground-truth labels.
- Auditor: Can submit predictions for any registered model.
- Model owner: Can register models and toggle model activity.

Workflow
1) Model owner calls register-model to create a model.
2) Verifier calls submit-case to register a case and its ground-truth.
3) Auditor calls submit-prediction to record a model’s prediction for a case.
4) Anyone can call evaluate-prediction for a specific (model, case, auditor) once ground-truth exists; this updates model metrics. A batch variant exists for small batches.

Data retained
- Model metadata, activity status, and metrics: total, correct, tp, tn, fp, fn.
- Case ground-truth and evidence hash.
- Prediction data (predicted label, timestamps, evidence hash) and evaluation status.

Read-only views
- get-model, get-case, get-prediction
- get-model-accuracy, get-model-confusion

Limits and assumptions
- Binary labels only (true/false).
- One prediction per (model, case, auditor) tuple.
- Cases are immutable once submitted.
- Metrics only change when evaluate functions are called.

Development
- Built with Clarinet.
- Contract file: contracts/diagnosai-audit.clar

Commands
- clarinet contract new diagnosai-audit
- clarinet check

License
- MIT
