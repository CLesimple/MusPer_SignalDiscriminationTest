# Audibility floor and joint "heard x recognised" model for the recognition part

Simulation study, requested after the first pilots of the combined mode
([`combined_mode.md`](combined_mode.md)). **No package code was changed**; the
scripts are `docs/validation/heard_sim.R` and `heard_ana.R` (see
`docs/validation/README.md`). All numbers below come from simulated observers.

## Question

In the combined mode many recognition items are presented at levels the listener
cannot hear. When the soft part is not heard the answer is a coin flip
(P(correct) = 0.5), so those items carry little information. The idea: limit the
recognition levels to audible levels (e.g. the 80 % audibility level from the
detection stage), or model "heard x recognised" explicitly. Is that worth it?

## Virtual observers (assumptions)

All levels are on the same dB axis (the level of the soft part), as in the app.

* Heard: `H(L) = plogis(s_d (L - dthr))`, `dthr` = 50 %-heard level. The 80 %-heard
  level is `L80 = dthr + ln(4)/s_d`.
* Detection stage: `P(yes) = fa + (1 - fa - 0.02) H(L)`; catch trials `P(yes) = fa`.
* Recognition: when heard, correct with `P_rec(L) = 0.5 + (0.5 - 0.02) plogis(s_r (L - rthr_cond))`;
  when not heard, correct with 0.5. So
  `P(correct) = 0.5 + H(L) (P_rec(L) - 0.5)`.
* `rthr_cond` is the *recognition-given-heard* threshold. The *offset* is
  `rthr_cond - L80`: 0 means the sound is recognised as soon as it is (80 %)
  audible; negative means recognition would be possible below the 80 % audibility
  level.
* Two truths are used. `rthr_mid` = level where the **overall** P(correct) = 0.74,
  which is exactly the "midpoint of the recognition function" the shipped engine
  estimates (all methods are scored against it). `rthr_cond` is used only for the
  joint model's own threshold.
* Grid: `dthr` = -30 dB; `s_d` 0.35 / 0.75; FA 0 / 0.05; offsets -5, -2, 0, 3, 6, 10,
  15 dB; `s_r` 0.25 / 0.5 / 1.0 (0.25 is outside the engine's slope grid).
  120 repetitions per cell, 10 080 runs per method.
* Protocol as shipped: 10 detection items (catch rate 0.2, `fa_prior = c(0.5, 9.5)`)
  run through the real `session_new()` code, then 30 recognition items. The
  detection posterior comes from the same false-alarm refit as the app.

## Methods

| Method | Description |
|---|---|
| `flat` | recognition, flat prior (reference only) |
| `prior` | **current**: Gaussian prior (centre = detection threshold + 4, SD 8), no floor |
| `floor0_prior` | `prior` + presented levels >= L80 estimate (posterior mean of `thr + ln4/slope`) |
| `floor3_prior` | same, floor 3 dB *below* the L80 estimate (the "margin") |
| `floor0_flat` | floor without prior |
| `joint_flat` | joint model, flat prior on `rthr_cond` |
| `joint_prior` | joint model, same Gaussian prior as the current one |

Floors and prior fall back to "no floor / flat prior" when detection is
unreliable (same rules as the prior: SD > 6, grid edge, too few signal trials);
the joint model falls back to the flat engine. A floor hit = the estimate is at or
below the floor (a censored result). `rmse_cens` is the error vs
`max(truth, floor)`.

**Joint model.** `P(correct) = 0.5 + H_k(L)(P_rec(L) - 0.5)` with 25 stratified
draws `k` from the detection posterior (threshold, slope, after the false-alarm
refit) kept as an extra dimension of the grid, so detection uncertainty is
propagated (and can be updated by the recognition data). The grid is
`rthr_cond` (81) x `s_r` (5) x 25 draws. QUEST+ expected entropy is computed on
the (`rthr_cond`, `s_r`) marginal. It reports the posterior mean of `rthr_cond`;
for comparison with the shipped definition, the same posterior is mapped to the
level at which the overall curve is 0.74 (400 posterior draws). Both are scored.

## Results (10 detection items, 30 recognition items)

Error = estimate - `rthr_mid`, dB. Coverage = share of 95 % credible intervals
containing the truth. `<0.8 heard` = share of presented recognition trials with a
true P(heard) < 0.8. 18 % of the runs fall back (detection unreliable), so all
methods are identical there.

All runs (n = 10 080 per method):

| Method | bias | SD | RMSE | coverage | CI width | <0.8 heard | floor hit |
|---|---|---|---|---|---|---|---|
| flat | -0.05 | 2.95 | 2.95 | 0.96 | 12.6 | 0.18 | |
| **prior (current)** | -0.25 | 2.31 | **2.33** | 0.96 | 10.0 | 0.15 | |
| floor0_prior | -0.68 | 2.66 | 2.75 | 0.96 | 11.2 | 0.08 | 0.32 |
| floor3_prior | -0.34 | 2.38 | 2.41 | 0.96 | 10.3 | 0.14 | 0.13 |
| floor0_flat | -1.71 | 5.35 | 5.62 | 0.93 | 15.8 | 0.07 | 0.32 |
| joint_flat | -0.04 | 2.55 | 2.55 | 0.96 | 10.6 | 0.10 | |
| **joint_prior** | -0.00 | 2.25 | **2.25** | 0.96 | 8.9 | 0.10 | |

Runs with reliable detection (n = 8 248): prior 2.14, floor0_prior 2.68 (censored
RMSE 3.68), floor3_prior 2.24 (censored 2.47), floor0_flat 6.04, joint_flat 2.43,
joint_prior **2.03**; share of trials below 80 % heard: prior 0.15, floor0 0.06,
floor3 0.13, joint 0.08.

By true offset (reliable detection, RMSE / share of trials <0.8 heard):

| offset (dB) | prior | floor0_prior | floor3_prior | joint_prior | floor-hit floor0 / floor3 |
|---|---|---|---|---|---|
| -5 | 1.78 / 0.44 | 3.12 / 0.16 | 2.14 / 0.38 | 1.70 / 0.29 | 0.79 / 0.41 |
| -2 | 1.87 / 0.28 | 3.17 / 0.10 | 2.22 / 0.24 | 1.99 / 0.18 | 0.65 / 0.29 |
| 0 | 1.97 / 0.17 | 2.89 / 0.06 | 2.11 / 0.14 | 1.70 / 0.09 | 0.53 / 0.18 |
| 3 | 1.97 / 0.06 | 2.30 / 0.03 | 2.06 / 0.05 | 1.92 / 0.02 | 0.20 / 0.05 |
| 6 | 2.10 / 0.03 | 2.12 / 0.02 | 2.09 / 0.03 | 1.97 / 0.01 | 0.05 / 0.01 |
| 10 | 2.25 / 0.03 | 2.22 / 0.02 | 2.23 / 0.02 | 2.10 / 0.01 | 0.01 / 0.00 |
| 15 | 2.85 / 0.03 | 2.71 / 0.02 | 2.78 / 0.03 | 2.70 / 0.01 | 0.00 / 0.00 |

Coverage stays at 0.94-0.99 for all methods except `floor0_flat` (0.88-0.89 for
offset <= 0).

Joint model, its own threshold `rthr_cond` (reliable detection): RMSE 3.09 dB
(coverage 0.98) with the prior, **8.99 dB** with the flat prior. For offsets <= 0
the flat-prior joint model is essentially unidentified (RMSE 10-11 dB) because
the data cannot say how good recognition would be below the audibility limit;
credible intervals are then wide rather than wrong (coverage 0.92-1.00).

### Robustness: wrong detection estimate

The detection-derived quantities (prior centre, floor, joint detection draws) were
shifted by `delta`; truths unchanged (offsets 0, 5, 10; `s_r` 0.5; reliable
detection; 4 800 runs per delta). **Positive delta = the detection threshold is
too high (listener hears better than assumed).**

| delta | RMSE prior | floor0_prior | floor3_prior | floor0_flat | joint_flat | joint_prior |
|---|---|---|---|---|---|---|
| -10 | 2.33 | 2.29 | 2.32 | 2.35 | 2.40 | 2.24 |
| -5 | 2.01 | 1.97 | 1.97 | 2.57 | 2.37 | 1.87 |
| +5 | 1.67 | 2.49 | 2.10 | 9.00 | 1.94 | 1.81 |
| +10 | 1.81 | 2.97 | 2.43 | 12.78 | 3.37 | 3.60 |

Bias at delta +10: prior +0.06, floor0_prior -0.43, floor0_flat -10.3,
joint_prior **+2.28**. Coverage at delta +10: prior 0.98, floor0_prior 0.99,
joint_prior **0.70** (joint_flat 0.76). For delta -10 (detection too low) nothing
helps: the share of trials below 80 % heard rises to 0.20-0.21 for prior, floors
and joint_prior. The current prior is the most robust method; the joint model is
the most sensitive, because it trusts the detection function in the likelihood
and not only as a weak prior.

### 20 instead of 10 detection items (4 catch trials)

| | 10 items | 20 items |
|---|---|---|
| detection threshold error SD (dB) | 3.2 | 1.6 |
| L80 error SD (dB) | 3.4 | 1.9 |
| fallback rate | 18 % | 0.2 % |
| RMSE prior (all runs) | 2.33 | 2.07 |
| RMSE floor3_prior | 2.41 | 2.12 |
| RMSE floor0_prior (censored RMSE) | 2.75 (3.57) | 2.54 (3.33) |
| RMSE joint_prior | 2.25 | **1.92** |
| share <0.8 heard (prior / joint_prior) | 0.15 / 0.10 | 0.14 / 0.08 |

The longer detection stage helps every method, removes the fallbacks and is the
single most effective lever; it does not change the ranking.

## Where each method wins or loses

* **Current (`prior`)**: second-best RMSE, most robust to a wrong detection
  estimate, unbiased enough (-0.25 dB). Weakness: 15-18 % of the presented trials
  are not clearly audible (44 % if recognition is possible 5 dB below the 80 %
  audibility level).
* **Hard floor, no margin**: cuts inaudible trials (0.15 -> 0.06) but censors
  32 % of the estimates (53-79 % when offset <= 0, i.e. exactly the observers for
  whom recognition is limited by audibility), adds a negative bias (-0.7 dB) and
  makes the CI wider. Without a prior it is bad (RMSE 5.6-6.0) and collapses when
  the detection estimate is too high. Not recommended.
* **Floor with 3 dB margin**: RMSE and inaudible-trial share are almost identical
  to the current method (2.24 vs 2.14; 0.13 vs 0.15) and still 13 % censored
  results. It changes little; not worth the extra complexity.
* **Joint model with prior**: lowest RMSE for the shipped definition (2.03 vs 2.14
  with 10 items, 1.92 vs 2.07 with 20), narrower CI (8.9 vs 10.0), and fewest
  trials at low audibility (0.08-0.10 vs 0.15). It also provides a threshold free
  of audibility (`rthr_cond`) with a 3 dB RMSE, which the other methods cannot
  give. Loses when the detection estimate is too high by about 10 dB (coverage
  0.70) and needs the prior to identify `rthr_cond` when recognition is limited
  by audibility.

The gains are modest (about 5 % RMSE and about 7 fewer percentage points of
inaudible trials on average). The larger effect is at offsets <= 0 (0.17 -> 0.09
at offset 0).

## Recommendation

1. **Keep the current method** (Gaussian prior, no floor) as the default. No hard
   floor: it censors the estimate for exactly the observers it is meant to help.
2. **If fewer inaudible items matter**, the 20-item detection stage is cheapest
   (config only, +10 trials, removes the fallback and improves everything).
3. **If an audibility-independent recognition threshold is scientifically
   interesting**, prototype the joint model. Effort: a new engine (about 150 lines:
   grid over `rthr_cond` x `s_r` x detection draws, entropy on the marginal,
   posterior mean/CI and the mapping to the 0.74 midpoint), wiring in
   `.track_finish()` / `session_next()` so the detection posterior (threshold,
   slope grid after the refit) is passed to the recognition tracks (it is
   currently not stored, only `threshold_db`, `threshold_sd`, `guess_used`),
   saving the draws or their summary in the output, and tests. Add a
   plausibility check (detection and recognition on the same dB axis) before
   trusting it. Report both thresholds, and keep the current definition until
   pilot data agree with the simulation.
4. A floor is cheap to implement (build the recognition engine with
   `levels = seq(floor, 20)`; the engine already separates `levels` from
   `thresholds`) but is not recommended, see above.

## Verified / not verified

Verified (simulation only): relative behaviour of the five variants for the
observers above, including a +/-5 and +/-10 dB detection error and 10 vs 20
detection items; the detection stage and the false-alarm refit are the real app
code, the recognition loops use the package's QUEST+ functions.

Not verified:

* Real listeners. The key assumption, that the heard function from the detection
  task also gates recognition on the same dB axis (and that "not heard" means
  exactly 50 % correct), is the model's own and is not tested. Real listeners may
  recognise slightly below the yes/no detection criterion (the conservative
  "answer silence if unsure" instruction shifts the detection threshold upward).
* The joint model is a simulation prototype, not implemented in the package; the
  mapping to the 0.74 midpoint uses 400 posterior draws.
* Only `dthr` = -30 dB, the engine slope grid (0.2-1) and lapse 0.02 were used;
  detection thresholds near the grid edges were not simulated.
* The fallback rate (18 % with 10 items) is not broken down by reason (the SD
  gate is the likely cause; the 20-item run falls back in 0.2 %).
* Results with different recognition priors (offset/SD) were not repeated here
  (see `combined_mode.md`).
