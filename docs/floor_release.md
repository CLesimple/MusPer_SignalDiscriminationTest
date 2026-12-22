# Recognition floor and release rule (combined mode)

This document describes the **heard floor** and the **12/15 release rule**
of the combined mode (detection first, then recognition with a prior) and the
simulation that was run before wiring them into the app. Background and
alternatives: [combined_mode.md](combined_mode.md) and the heard-floor study of
PR #11 (`docs/heard_floor_study.md`, only available once that PR is merged).

## Design (as built)

Defaults per sample: **15 detection items, no catch trials, 25 recognition
items**; samples A-C (sample D stays selectable). With 3 samples this is
45 + 75 = **120 items per condition**.

1. **Detection** (15 items, no catch). Without catch trials the false-alarm rate
   cannot be estimated, so the detection engine uses a fixed guess rate
   (`detection_guess`, **default 0** since the release mode; earlier versions
   used 0.05, see [release_mode.md](release_mode.md)). The summary reports `guess_used = 0`,
   `fa_rate = NA`, `n_catch = 0`, `l80_db` (the 80 %-heard level
   `threshold + ln(4)/slope`) and `heard_inv_slope` (posterior mean of
   1/slope, so that the level of any heard fraction h is
   `threshold_db + qlogis(h) * heard_inv_slope`).
2. **Prior** for the recognition threshold: unchanged (Gaussian around the
   detection threshold, see [combined_mode.md](combined_mode.md)).
3. **Floor**: the recognition levels of a sample are restricted to
   `>= floor_db = ceiling(level_heard + floor_margin)`, where `level_heard` is
   the level at which the detection function reaches the fraction
   `floor_heard` (**default 0.5 = the detection threshold**; 0.8 = the
   80 %-heard level of the first version; margin default 0 dB). The level grid
   of the QUEST+ engine starts at the floor; the threshold grid is not
   restricted, so the estimate can still lie below the floor. If the detection
   result is unreliable (the same rules as the prior: too few signal trials,
   posterior SD > 6 dB, estimate at the grid edge, no result) there is **no
   floor** and `floor_reason` says why. `use_floor = FALSE` switches the floor
   off (`floor_reason = "disabled"`).
4. **Release rule**: after the **first 15 recognition items of the sample**
   (`release_n`; all of them presented at or above the floor) the number of
   correct answers is counted **once**. If it is `>= 12` (`release_k`), the
   floor is **lowered by `release_step_db` = 2 dB** for the remaining items
   (`floor_lowered_db = floor_db - 2`). The engine is rebuilt with the wider
   level grid and the history is replayed (nothing is discarded). It is not a
   rolling check: a rolling check would raise the false-release rate. With
   `n_recognition <= release_n` the release is moot. `release_k = NULL` disables
   it.

   *Design decision (user):* with the floor already at the 50 %-heard level
   there is no lower detection-based level to release to, so the floor is
   lowered by a **fixed step of 2 dB**, about the test-retest SD of the
   detection threshold (~2 dB). Bigger steps are possible
   (`release_step_db`); see the simulation.

Chance probability of **>= 12 correct out of 15 by pure guessing (p = 0.5) is
about 1.8 %** (0.0176; >= 13/15: 0.4 %, 0.0037). Listeners who need the floor
are not guessing but partly hear the item, so the practical false-release rate
is much higher (see below). The release is therefore a cheap, mostly harmless
2 dB step rather than a strong decision.

### Flags in the recognition summary

| column | meaning |
|---|---|
| `floor_applied` / `floor_db` | a floor was used / its level at the start (NA if none) |
| `floor_heard` | the heard fraction that defines the floor (0.5 / 0.8) |
| `floor_reason` | `ok`, `disabled`, `no_detection`, `too_few_trials`, `detection_uncertain`, `grid_edge`, `none` (single-task) |
| `floor_released`, `floor_release_trial`, `floor_release_correct` | rule fired / after which item (`release_n`; NA if not released) / how many of the first n were correct (NA if the run ended before the check) |
| `floor_release_step_db`, `floor_lowered_db`, `floor_final_db` | the step in dB / the lowered floor **level** (NA if not released) / the floor level in force at the end |
| `floor_hit` | the estimate is within 1 dB of the final floor, i.e. **censored**: the true recognition threshold may be lower |
| `floor_margin_db` | the margin added to the floor level |

The recognition history has `floor_db` (the floor in force at that trial).
The app's finish screen shows one line per sample (`musper_floor_overview()`).
Single-task runs have none of these columns.

## Simulation

`docs/validation/floor_release_sim.R` runs the **shipped code** (`session_new`
with priors, floors, release) against virtual observers; the analysis is
`docs/validation/floor_release_ana.R`. Observer: heard with
`H(L) = plogis(s_d (L - d_thr))`; when heard the answer is correct with
`P_rec(L)` (0.5 rising to 0.98), else 50 %; `P(correct) = 0.5 + H (P_rec - 0.5)`.
Truth is the level where P(correct) = 0.74 (the QUEST+ midpoint definition).
Grid: detection slope 0.35 / 0.75, FA rate 0 / 0.05 (the engine always assumes
0.05), recognition-minus-80 %-heard offset -5, -2, 0, 3, 6, 10, 15 dB,
recognition slope 0.25 / 0.5 / 1, error of the detection estimate
`delta` = -5, -3, 0, +3, +5 dB (positive = detection too high = floor too
high), **30 repetitions per cell, 12 600 runs per method**. Protocol: 15
detection items without catch, 25 recognition items. Methods (floor level /
release / step):

* **flat**: no prior, no floor; **prior**: prior only, no floor;
* **80 % none**: 80 %-heard floor, no release (the "hard floor");
* **80 % 13/15 -> 50 %**: the first PR #12 version (80 %-heard floor; 13/15
  releases to the 50 %-heard level);
* **80 % 12/15 -2 dB**; **50 % none**;
* **50 % 12/15 -2 dB** (**the built default**); **50 % 13/15 -2 dB**;
  **50 % 12/15 -5 dB** and **-10 dB** (larger steps, for reference).

Error is relative to the true recognition midpoint (dB; bias, SD, RMSE; 95 %
credible-interval coverage; share of trials presented below 50 % / 80 %
heard; floor hit = estimate within 1 dB of the final floor; released = share of
runs where the rule fired).

| all runs | bias | SD | RMSE | coverage | trials <50 % heard | trials <80 % heard | floor hit | released |
|---|---|---|---|---|---|---|---|---|
| flat | 0.09 | 3.59 | 3.59 | 0.96 | 9 % | 18 % | - | - |
| prior | -0.34 | 2.26 | 2.28 | 0.97 | 4 % | 15 % | - | - |
| 80 % none | -0.78 | 2.50 | 2.62 | 0.96 | 1 % | 8 % | 39 % | 0 % |
| 80 %, 13/15 -> 50 % (first PR #12) | -0.55 | 2.33 | 2.39 | 0.97 | 2 % | 11 % | 26 % | 34 % |
| 80 %, 12/15, -2 dB | -0.68 | 2.42 | 2.52 | 0.97 | 2 % | 9 % | 30 % | 59 % |
| 50 % none | -0.55 | 2.36 | 2.42 | 0.97 | 3 % | 12 % | 22 % | 0 % |
| **50 %, 12/15, -2 dB (built)** | -0.47 | 2.32 | **2.36** | 0.97 | 3 % | 13 % | 14 % | 56 % |
| 50 %, 13/15, -2 dB | -0.47 | 2.32 | 2.36 | 0.97 | 3 % | 13 % | 16 % | 28 % |
| 50 %, 12/15, -5 dB | -0.38 | 2.26 | 2.29 | 0.97 | 3 % | 14 % | 6 % | 56 % |
| 50 %, 12/15, -10 dB | -0.37 | 2.25 | 2.28 | 0.97 | 4 % | 14 % | 0 % | 56 % |

RMSE (dB) by observer class and error of the detection estimate (detection
correct, delta = 0 / **detection too high by 3-5 dB** / too low by 3-5 dB):

| class | prior | 80 % none | 80 %, 13/15 -> 50 % | 50 % none | **50 %, 12/15, -2 dB** | 50 %, 12/15, -5 dB |
|---|---|---|---|---|---|---|
| audibility-limited (offset <= 0) | 1.98 / 2.10 / 1.98 | 3.23 / 2.87 / 2.20 | 2.19 / **2.80** / 1.95 | 2.18 / 2.86 / 1.93 | 2.01 / **2.66** / 1.94 | 2.00 / **2.26** / 1.95 |
| small offset (3 dB) | 2.21 / 2.21 / 2.15 | 2.35 / 3.34 / 2.02 | 2.06 / 2.55 / 2.02 | 2.05 / 2.47 / 2.11 | 2.07 / 2.30 / 2.11 | 2.11 / 2.25 / 2.12 |
| normal offset (6-15 dB) | 2.60 / 2.26 / 2.77 | 2.45 / 2.38 / 2.69 | 2.46 / 2.20 / 2.69 | 2.55 / 2.22 / 2.75 | 2.56 / 2.20 / 2.75 | 2.56 / 2.21 / 2.75 |

Floor-hit rate (censored estimates) and release rate for audibility-limited
listeners (delta = 0 / detection too high 3-5 dB / too low 3-5 dB):

| | floor hit | released |
|---|---|---|
| 80 %, 13/15 -> 50 % | 46 % / 82 % / 17 % | 68 % / 92 % / 27 % |
| 50 %, 12/15, -2 dB | 17 % / 66 % / 1 % | 89 % / 97 % / 69 % |
| 50 %, 12/15, -5 dB | 2 % / 31 % / 0 % | 89 % / 97 % / 69 % |

Release behaviour by true need (P(correct) at the floor; "needed" = below 74 %,
i.e. the recognition threshold lies above the floor):

| method | floor needed: released (false release) | floor not needed: released |
|---|---|---|
| 80 %, 13/15 -> 50 % | 9 % | 84 % |
| 80 %, 12/15, -2 dB | 39 % | 98 % |
| 50 %, 13/15, -2 dB | 14 % | 88 % |
| **50 %, 12/15, -2 dB** | **47 %** | **99 %** |

Normal-offset listeners (floor appropriate) are released in 22 % of the runs
(delta = 0) with 50 %/12/15, against 4 % with 80 %/13/15.

### Reading of the results

* **50 % floor + 12/15 + 2 dB is equal to or slightly better than 80 % floor +
  13/15 -> 50 %** (RMSE 2.36 vs 2.39 overall; floor-hit 14 % vs 26 %; bias
  -0.47 vs -0.55). The price is slightly more items below 80 % heard (13 % vs
  11 %; below 50 %: 3 % vs 2 %), as expected from a lower floor.
* **Weak spot** (audibility-limited listeners, detection too high by 3-5 dB):
  RMSE 2.66 vs 2.80 for the first version: **slightly better, but still worse
  than the prior alone (2.10)**. 66 % of these runs end flagged as `floor_hit`
  (82 % before). With a 2 dB step the floor is still far above the true
  threshold of such a listener. A **5 dB step** brings this case to 2.26 (floor
  hit 31 %) and the overall RMSE to 2.29 (= prior alone, 2.28) at no cost for
  normal listeners; 10 dB adds nothing further. The user chose 2 dB (the
  observed test-retest SD of detection); `release_step_db = 5` is a one-argument
  change if the weak spot matters.
* **False releases are frequent but harmless.** With a 50 %-heard floor most
  listeners who need the floor already answer 12/15 correct (47 % of the "floor
  needed" runs fire the rule), because items at the detection threshold are
  already largely recognisable. The consequence is only that the floor drops by
  2 dB; the RMSE of normal-offset listeners is unchanged (2.56 vs 2.55 for no
  release). Using 13/15 halves the release rate but also misses more
  audibility-limited listeners; at a 2 dB step the accuracy is the same (2.36),
  so 12/15 is fine.
* **The floor does not improve accuracy.** The prior alone has the lowest RMSE
  (2.28). A 50 % floor (with release) costs about 0.08 dB RMSE and saves only
  about 1 percentage point of trials below 50 % heard (4 % -> 3 %); it mainly
  guarantees that no trial is far below audibility and makes the censoring
  explicit through `floor_hit`. Without the floor use `use_floor = FALSE`.
* Credible-interval coverage stays at 0.96-0.97 for all methods.
* The floor results are **not validated with real listeners**. The observer is a
  simple model in which recognition and audibility are coupled only through
  `P(correct) = 0.5 + H (P_rec - 0.5)`.

### What is not verified

Real listeners; real browser/touch/ASIO operation of the app (only the R test
suite and scripted runs with simulated observers); that the FA rate is
really near 0.05 without catch trials (an assumption that rests on the
conservative instruction: *if unsure, answer silence*); the model of how
recognition depends on audibility.

## Switching things off / changing them

* No floor: `run_test_combined(..., use_floor = FALSE)` or untick *Floor* in the
  app.
* 80 %-heard floor instead of 50 %: `floor_heard = 0.8` (app: *Floor level*).
* No release: `release_k = NULL` (the floor then stays for the whole run).
* Different release rule: `release_k`, `release_n`, `release_step_db` (the app
  has fields for all three); `release_step_db = 5` is the more generous variant
  discussed above.
* Different margin: `floor_margin = 2` (dB above the floor level).
* Different guess: `detection_guess = 0.02`.
