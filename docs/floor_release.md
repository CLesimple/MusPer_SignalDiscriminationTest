# Recognition floor and release rule (combined mode)

This document describes the **heard floor** and the **13/15 release rule** of
the combined mode (detection first, then recognition with a prior) and the
simulation that was run before wiring them into the app. Background and
alternatives: [combined_mode.md](combined_mode.md) and the heard-floor study of
PR #11 (`docs/heard_floor_study.md`, only available once that PR is merged).

## Design (as built)

Defaults per sample: **15 detection items, no catch trials, 25 recognition
items**; samples A-C (sample D stays selectable). With 3 samples this is
45 + 75 = **120 items per condition**.

1. **Detection** (15 items, no catch). Without catch trials the false-alarm rate
   cannot be estimated, so a **fixed guess rate of 0.05** (`detection_guess`) is
   used in the detection engine. The summary reports `guess_used = 0.05`,
   `fa_rate = NA`, `n_catch = 0`, and `l80_db` (the 80 %-heard level
   `threshold + ln(4)/slope`, posterior mean).
2. **Prior** for the recognition threshold: unchanged (Gaussian around the
   detection threshold, see [combined_mode.md](combined_mode.md)).
3. **Floor**: the recognition levels of a sample are restricted to
   `>= floor_db = ceiling(l80_db + floor_margin)` (margin default 0 dB; the
   level grid of the QUEST+ engine starts at the floor, the threshold grid is
   not restricted, so the estimate can still lie below the floor).
   If the detection result is unreliable (the same rules as the prior: too few
   signal trials, posterior SD > 6 dB, estimate at the grid edge, no result)
   there is **no floor** and `floor_reason` says why. `use_floor = FALSE`
   switches the floor off (`floor_reason = "disabled"`).
4. **Release rule**: after the **first 15 recognition items of the sample**
   (`release_n`; all of them presented at or above the floor) the number of
   correct answers is counted **once**. If it is `>= 13` (`release_k`), the
   floor is lowered for the remaining items to the **50 %-heard level**
   (`floor(detection threshold)`, never above the original floor), the engine
   is rebuilt with the wider level grid and the history is replayed (nothing is
   discarded). It is not a rolling check: a rolling check would raise the
   false-release rate. With `n_recognition <= release_n` the release is moot
   (it cannot lower anything for later items). `release_k = NULL` disables it.

Chance probability of **>= 13 correct out of 15 by pure guessing (p = 0.5) is
about 0.4 %** (0.0037). (Not 0.01 %.) Because items at 50 % heard are only partly
audible, a listener who needs the floor is slightly better than chance and
the practical false-release rate is higher (see below).

### Flags in the recognition summary

| column | meaning |
|---|---|
| `floor_applied` / `floor_db` | a floor was used / its level at the start (NA if none) |
| `floor_reason` | `ok`, `disabled`, `no_detection`, `too_few_trials`, `detection_uncertain`, `grid_edge`, `none` (single-task) |
| `floor_released`, `floor_release_trial`, `floor_release_correct` | rule fired / after which item (always `release_n`) / how many of the first n were correct |
| `floor_lowered_db`, `floor_final_db` | the lowered floor offered / the floor in force at the end |
| `floor_hit` | the estimate is within 1 dB of the final floor, i.e. **censored**: the true recognition threshold may be lower |
| `floor_l80_db`, `floor_margin_db` | the 80 %-heard level and margin behind the floor |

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
high), **40 repetitions per cell, 16 800 runs per method**. Protocol: 15 detection
items without catch, 25 recognition items. Methods:
**flat** (no prior, no floor), **prior** (prior only, no floor),
**hard** (prior + floor, no release = the hard floor of PR #11) and
**release** (prior + floor + 13/15 rule = what is built).

Error is relative to the true recognition midpoint (dB; bias, SD, RMSE; 95 %
credible-interval coverage; fraction of trials presented below 50 % / 80 %
heard).

| all runs | bias | SD | RMSE | coverage | trials <50 % heard | trials <80 % heard | floor hit | released |
|---|---|---|---|---|---|---|---|---|
| flat | 0.08 | 3.58 | 3.59 | 0.97 | 9 % | 18 % | - | - |
| prior | -0.34 | 2.26 | 2.28 | 0.97 | 4 % | 15 % | - | - |
| hard floor | -0.78 | 2.50 | 2.62 | 0.96 | 1 % | 8 % | 39 % | 0 % |
| **release** | -0.55 | 2.33 | 2.39 | 0.97 | 2 % | 11 % | 26 % | 34 % |

RMSE by observer class (detection correct, delta = 0 / detection too high by
3-5 dB / too low by 3-5 dB):

| class | prior | hard | release |
|---|---|---|---|
| audibility-limited (offset <= 0) | 1.98 / 2.09 / 1.99 | 3.23 / 2.86 / 2.22 | 2.23 / 2.80 / 1.96 |
| small offset (3 dB) | 2.10 / 2.20 / 2.12 | 2.28 / 3.32 / 2.01 | 2.00 / 2.49 / 2.01 |
| normal offset (6-15 dB) | 2.62 / 2.25 / 2.78 | 2.47 / 2.36 / 2.68 | 2.48 / 2.18 / 2.69 |

Release behaviour (delta = 0):

* Audibility-limited listeners (offset <= 0): the floor is released in **68 %**
  of the runs (91 % when detection is too high by 3-5 dB, 26 % when too low,
  because the floor is then already low). The floor-hit flag remains set in 46 %
  (82 % when detection was too high), i.e. these estimates are censored and
  should be read as "at or below the floor".
* Normal offsets (>= 6 dB, the floor is appropriate): released in 4 % of
  the runs overall (offset 6: 7-12 %; offset 10-15: 1-4 %).
* By true P(correct) at the floor: when the floor is truly needed (P < 0.6)
  the false-release rate is **8 %**; for P = 0.6-0.7 it is 37 %, which is the
  borderline where releasing is defensible. Listeners with P >= 0.74 at the
  floor (floor not needed) are released in only **65 %**, i.e. the rule misses
  about a third of them (the floor then stays and the estimate is flagged as
  `floor_hit`).
* No run fell back to "no floor" (the simulated detection was always
  reliable).

### Reading of the results

* The **prior alone has the lowest RMSE** (2.28 dB). A floor does not improve
  the accuracy of the recognition threshold; it **removes wasted trials**
  (trials below 50 % heard: 4 % to 2 %; below 80 % heard: 15 % to 11 %).
  The price is about **0.1 dB RMSE** (release vs. prior, all runs) and a small
  negative bias (-0.55 vs. -0.34 dB), because the floor censors the lower tail.
* The **release rule recovers most of the hard floor's loss** (RMSE 2.62 -> 2.39;
  audibility-limited 3.23 -> 2.23 at delta = 0) and gives the same results as
  the hard floor for normal offsets (it rarely fires there).
* **Weak spot**: audibility-limited listeners when the detection estimate is too
  high by 3-5 dB (RMSE 2.80 vs. 2.09 without floor): even after the release the
  first 15 items are all above a floor that is too high, and 9 % of these runs
  are still not released. Such runs are flagged (`floor_hit`), so they can be
  identified. The user considers errors of more than 3-5 dB unrealistic.
* Credible-interval coverage stays at 0.96-0.97 for all methods.
* The floor results are **not validated with real listeners**. The observer is a
  simple model in which recognition and audibility are coupled only through
  `P(correct) = 0.5 + H (P_rec - 0.5)`.

### What is not verified

Real listeners; real browser/touch/ASIO operation of the app (only the R test
suite and a scripted end-to-end run with simulated observers); that the FA rate is
really near 0.05 without catch trials (this is an assumption that rests on the
conservative instruction: *if unsure, answer silence*); the model of how
recognition depends on audibility.

## Switching things off

* No floor: `run_test_combined(..., use_floor = FALSE)` or untick *Floor* in the
  app.
* No release: `release_k = NULL` (the floor then stays for the whole run).
* Different margin: `floor_margin = 2` (dB above the 80 %-heard level).
* Different guess: `detection_guess = 0.02`.
