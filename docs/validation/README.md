# QUEST+ validation scripts

Reproducibility scripts for [`../QUESTplus_validation.md`](../QUESTplus_validation.md).
They are not part of the package and no results are stored here.

- `qp_ref.py`: reference QUEST+ (Python `questplus`, logistic patched in).
  Install in a throw-away venv: `pip install questplus`.
- `qp_common.R`: shared helpers (simulated observers, grids).
- `qp_partA.R`: trial-by-trial replay against the reference.
- `qp_partB.R`, `qp_bootB.R`: closed-loop comparison and bootstrap.
- `qp_partC.R`, `qp_anaC.R`: threshold-grid comparison and analysis.
- `qp_partD.R`, `qp_anaD.R`: lapse / slope / false-alarm / stopping sensitivity.
- `combined_sim.R`, `combined_ana.R`: combined-mode detection/prior simulations
  ([`../combined_mode.md`](../combined_mode.md)).
- `heard_sim.R`, `heard_ana.R`: audibility floor / joint heard x recognised model
  ([`../heard_floor_study.md`](../heard_floor_study.md)). Usage:
  `Rscript docs/validation/heard_sim.R <main|robust|det20> <N> <workers> <out.csv>`
  then `Rscript docs/validation/heard_ana.R main.csv robust.csv det20.csv`.

The scripts were run from a scratch folder; paths inside them
(package location, output folder) must be adapted before re-running.
