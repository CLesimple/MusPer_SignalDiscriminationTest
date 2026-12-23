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
- `combined_sim.R`, `combined_ana.R`: combined mode (catch trials, prior).
- `floor_release_sim.R`, `floor_release_ana.R`: recognition floor (50 % / 80 %
  heard) and the 12/15 release rule, see [`../floor_release.md`](../floor_release.md). Run from the
  package root: `Rscript docs/validation/floor_release_sim.R <reps> <workers>
  <out.csv>` and `Rscript docs/validation/floor_release_ana.R <out.csv>`.
- `stimulus_cue_analysis.R`: music-vs-noise cue analysis of the shipped stimuli (analysis
  only), see [`../stimulus_cue_analysis.md`](../stimulus_cue_analysis.md). Run from the
  package root: `Rscript docs/validation/stimulus_cue_analysis.R`; it writes tables and
  figures to `docs/stimulus_cue_analysis/` and nothing into `inst/`.

The scripts were run from a scratch folder; paths inside them
(package location, output folder) must be adapted before re-running.
