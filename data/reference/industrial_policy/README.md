# Industrial Policy Strength reference inputs

- `illustrative_records.yml`: eleven US policy records used to test the data model (not a pilot, not
  authoritative). Facts are cited by `policy_evidence.csv` evidence id or statute; unknowns are left unknown.
- `illustrative_contexts.csv`: the cells they are scored in, with an industrial-maturity judgement and the
  cell's objectives for each. Maturity is a judgement per cell and is flagged where contested.
- `pilot/`: filled expert review sheets for the US calibration, one file per methodology version
  (`reviews_<version>.csv`, columns as `IPS_REVIEW_COLUMNS` in `R/industrial_policy/ips_pilot.R`). Empty until
  the pilot runs.

See `docs/industrial_policy_strength_dev.md`.
