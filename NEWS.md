# AITrace 0.4.1
 
Hardening release for the 0.4.0 observation / monitoring / drift / detection
layer, following an external review. The 0.2.x evidence and evaluation layers
and the 0.3.0 decision / change layer are unchanged.
 
## Breaking changes
 
* `assess_drift()` now honours `direction`. Previously the argument was
  validated and stored but had no effect, so `"UP"`, `"DOWN"` and `"MAINTAIN"`
  all behaved as two-sided checks. Now:
  - `"MAINTAIN"` (default): drift on either side of `tolerance` (unchanged).
  - `"UP"`: drift only on an increase beyond `tolerance`.
  - `"DOWN"`: drift only on a decrease beyond `tolerance`.
  The `INCONCLUSIVE` (no tolerance) and `NO_DRIFT` (equal values) cases do not
  depend on `direction`. Code that passed `"UP"` or `"DOWN"` and relied on
  two-sided detection should pass `"MAINTAIN"` instead.
* `monitoring_spec()` now defaults to `operator = NULL` (was `"GE"`). The old
  default looked executable but, with `criterion = NULL`, could only ever
  evaluate to `INCONCLUSIVE`. A spec with no criterion is now explicitly
  declarative. `evaluate_monitoring()` handles this case exactly as before.
* `validate_traceability()` now reports unresolved cross-references on
  detections and drift assessments as **issues** rather than warnings. This
  covers `incident_id`, `observation_id`, `monitoring_id`, `drift_id` and
  `evaluation_id` on `detection_signal()` objects, and `observation_id` and
  `monitoring_id` on `assess_drift()` objects. These fields remain optional;
  only references that are set but do not resolve within the same system are
  flagged. This matches the existing severity for incident / improvement
  links. Checks on 0.3.0 decision, change and evidence references are
  unchanged and remain warnings.
* `registry_import()` is stricter:
  - Every restored system is now checked with `validate_system()`, as
    `registry_add()` already required. Structurally invalid snapshots are
    rejected with `aitrace_error_validation` instead of being loaded. Audit
    hash-chain verification is unchanged.
  - The snapshot's `schema_version` must be in an explicit supported list
    (currently `"0.4.0"` only). Snapshots with any other or a missing
    `schema_version`, including those exported by AITrace 0.3.x or earlier,
    are rejected. No migration path is provided yet.
## Bug fixes
 
* `ai_observation()` validates `observed_at`, `window_start` and `window_end`
  as scalar `POSIXct` / `POSIXlt`, and errors if `window_end` is earlier than
  `window_start`. `detection_signal()` validates `detected_at` the same way.
* `ai_observation()` now raises `aitrace_error_type` when `system_version` is
  not a single positive integer. Previously, input such as `"abc"` was coerced
  to `NA` with only a base R warning.
## Internal
 
* New test file `tests/testthat/test-hardening.R` covers all changes above.
# AITrace 0.4.0
 
## New features: observation, monitoring, drift and detection
 
A recording layer for what happens to a system after deployment. It records
supplied facts and deterministic comparisons; it never invents measurements
or computes statistical tests.
 
* `ai_observation()` records supplied measurements.
* `monitoring_spec()` declares a metric with an optional criterion, baseline,
  drift tolerance and cadence.
* `evaluate_monitoring()` evaluates an observation against a spec using the
  existing evaluation criterion engine.
* `assess_drift()` returns `NO_DRIFT`, `DRIFT_DETECTED` or `INCONCLUSIVE`. No
  p-values or effect sizes. Without a tolerance, unequal numeric values are
  `INCONCLUSIVE` (the package does not guess what counts as meaningful
  change); equal values are `NO_DRIFT`. Assessments are stamped with the
  system id, version and fingerprint when attached.
* `detection_signal()` records a signal with explicit severity and status,
  optionally linked to an observation, monitoring spec, drift assessment,
  evaluation or incident.
* `link_detection_incident()` links a detection to an existing incident.
  Detections never create incidents automatically; Incident → Improvement →
  Change remains the closed loop.
* New system slots: `observations`, `monitoring_specs`, `drift_assessments`,
  `detections`. These are governance / operations metadata and do not change
  the material fingerprint.
* New tables: `observation_table()`, `drift_table()`, `detection_table()`.
* `validate_traceability()` checks `system_id` on observations and
  detections, and checks their optional references.
* New exported vocabulary `DEPLOYMENT_STATUS_LEVELS`, now used by
  `ai_change()` and `set_change_deployment()` instead of duplicated inline
  values.
## Bug fixes
 
* The package now installs. Without a `Collate:` field, `R/` files were
  loaded alphabetically and top-level `register_restorer()` calls ran before
  `utils.R` defined it, so `R CMD INSTALL` failed with
  `could not find function "register_restorer"`.
* `ai_system_fingerprint()`, `to_json()` and `registry_export()` no longer
  fail with `No method asJSON S3 class: aitrace_object` on systems that have
  a model, data asset, prompt, tool, guardrail or runtime attached.
  `to_list()` now recurses into plain lists.
* `evaluate_requirement(req, NA)` now returns `INCONCLUSIVE` instead of
  erroring. `evaluation()` accepts `NA` for `observed`, which makes the
  criterion engine's missing-observation handling reachable.
* `registry_transition()` (and so `system_approve()`, `system_deploy()`,
  etc.) now writes the default `"state -> X"` change-log note when no
  `reason` is supplied. Previously the note was blank because `reason`
  defaults to `""`.
* Removed a non-ASCII character from a string in `format.ai_change()`.
## Documentation and packaging
 
* `NAMESPACE` is generated by roxygen2. Six functions missing `@export`
  (`add_evaluation()`, `add_baseline_comparison()`,
  `add_evidence_requirement()`, `add_regression_assessment()`,
  `evaluation_table()`, `comparison_table()`) are now tagged and would no
  longer drop out of the API on re-documentation.
* All exported functions have complete `@param` / `@return` documentation.
* `R CMD check --as-cran` passes with 0 errors and 0 warnings.
## Internal
 
* Two tests targeted states the lifecycle never allows (`set_root_cause()`
  on a `DETECTED` incident; an `UNDER_REVIEW -> DEPLOYED` transition). The
  tests were corrected to exercise the intended guards; the guards were not
  loosened.
## Architecture
 
| Release | Layer                                              | Status   |
|---------|----------------------------------------------------|----------|
| 0.2.2   | Evidence, traceability, audit, fingerprint         | Frozen   |
| 0.2.3   | Evaluation semantics                               | Frozen   |
| 0.3.0   | Decision and change                                | Frozen   |
| 0.4.x   | Observation → monitoring → drift → detection       | Current  |
 
 
# AITrace 0.3.0
 
## New features: governance decisions and changes
 
* `ai_decision()` records a governance decision.
* `ai_change()` records a change to a system.
* `close_change()` binds a closed change to the resulting system version.
 
