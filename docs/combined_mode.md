# Combined mode: detection first, then recognition with a prior

This document explains the design of the **detect-then-recognise** mode
(`run_test_combined()` and the *Test mode* selector in the app), the prior that
links the two parts, and the simulations behind the defaults. The README only
contains the short usage description.

Scripts: `docs/validation/combined_sim.R` (simulation) and
`docs/validation/combined_ana.R` (summaries).

> **Update:** the shipped defaults are now **15 detection items, no catch
> trials (fixed guess, default 0 since the release mode) and 25 recognition items per sample, samples A-C**,
> plus a recognition floor at the 50 %-heard level (detection threshold) with a
> 12/15 release rule that lowers the floor by 2 dB:
> see [floor_release.md](floor_release.md). The 10/30/0.2 numbers and
> simulations below are the original design study and are kept for reference
> (catch-trial handling, prior); they describe the earlier defaults.

## Why

The recognition test (music vs. noise) is the main outcome. A QUEST+ run starts
with a flat prior over a threshold grid of -60 to +20 dB, so the first trials
are spent far from the threshold. The detection threshold of the same sample
(is there a soft sound at all?) is cheap to measure and tells where the
recognition threshold is likely to be. In the pilot, recognition minus detection
ranged from about -3 to +11 dB for samples A-C. The combined mode uses the
detection threshold as a **weakly informative prior** for the recognition
threshold.

## Design

* **Mode** (app, *Test mode*): *Detection, then recognition with prior from
  detection* (default) or *Single task* (unchanged behaviour of `run_test()`).
* **Trial numbers**: fixed, defaults (updated, see the note above) 15 detection
  trials (no catch trials) and 25 recognition trials per sample. QUEST+ only; adaptive stopping is not
  available in this mode.
* **Order**: all samples are interleaved within the detection part, then a
  transition screen with the recognition instruction, then all samples
  interleaved within the recognition part. Calibration, playback and the A/L
  shortcuts are the same as in the single task.
* **Prior** (`musper_recognition_prior()`): Gaussian over the recognition
  threshold, centre = detection threshold + `prior_offset` (default 4 dB),
  SD = sqrt(`prior_sd`^2 + detection posterior SD^2) with `prior_sd` = 8 dB;
  flat over the slope. The result is a posterior: the credible interval in the
  summary is the posterior interval and **includes the prior**.
* **Fallback to the flat prior** (`prior_reason` in the summary): `no_detection`,
  `too_few_trials` (< 5 signal trials), `detection_uncertain` (posterior SD >
  `max_detection_sd` = 6 dB), `grid_edge` (detection threshold within 3 dB of the
  grid ends -80/+20), `outside_grid`, or `disabled` (`use_prior = FALSE`).
* **Detection guess rate**: the false-alarm rate from the catch trials is
  smoothed as `(n_fa + a) / (n_catch + a + b)`. Single-task detection uses
  `c(0.5, 0.5)`. The combined mode uses **`fa_prior = c(0.5, 9.5)`** (shrinks
  towards 5 %), see the first experiment. Can be changed in
  `run_test_combined(fa_prior = ...)`; the app has no field for this and for the
  prior offset / SD.
* **Output**: `<subject>_<condition>_<stamp>_detection_{history,summary}.csv`
  and `..._recognition_*.csv`, same columns as the single tasks plus `run_id`
  (`<subject>_<condition>_<stamp>`) and `mode` (`detect_then_recognize`). The
  recognition summary also has `prior_used`, `prior_centre_db`, `prior_sd_db`,
  `prior_offset_db`, `prior_source_threshold_db`, `prior_reason`.
* **Training**: with the combined mode, training runs the detection examples
  (one with and one without the soft part), the transition screen, then one
  recognition example per sample. Single-task training is unchanged.

## Instruction texts

Detection (training and test intros, EN / DE), new conservative sentence:

* EN: "If you are guessing, or if you are not sure whether there is a soft
  sound, please answer NO (nothing / silence)."
* DE: "Wenn Sie raten oder nicht sicher sind, ob ein leiser Klang zu hören war,
  antworten Sie bitte mit Nein (nichts zu hören / Stille)."

Combined test headings: "Part 1 of 2: Is there a soft sound?" / "Part 2 of 2:
Music or noise?" (DE: "Teil 1 von 2: Ist ein leiser Klang zu hören?" / "Teil 2
von 2: Musik oder Rauschen?"). The recognition intro ends with "Please always
give an answer, even if you are not sure." (DE: "Bitte antworten Sie immer,
auch wenn Sie unsicher sind."). All texts are in `R/i18n.R`.

## Simulations

Simulated observers use the package's own engine, logistic psychometric
function, lapse 0.02, recognition guess 0.5, detection guess = the observer's
false-alarm rate (0, 0.05, 0.15) plus the real catch-trial handling. Slopes 0.5
and 0.75. Bias = mean(estimate - truth); RMSE in dB; coverage = fraction of
95 % posterior intervals containing the truth.

### Experiment A: 10 detection trials with 20 % catch trials

10 trials with 20 % catch trials give only **2 catch trials**. With the
single-task smoothing the guess rate is then at least 0.5/3 = 0.17 even if the
observer never gives a false alarm, which inflates the threshold. 400
repetitions per cell, 2 true thresholds (-30, -22 dB), 2 slopes.

Threshold (detection) error, RMSE in dB (bias in brackets):

| variant (trials / catch rate / smoothing) | FA 0 | FA 0.05 | FA 0.15 |
|---|---|---|---|
| 10 / 0.2 / c(0.5, 0.5) (single-task smoothing) | 3.98 (+2.6) | 5.73 (+3.2) | 8.94 (+4.4) |
| 10 / 0.3 / c(0.5, 0.5) | 3.90 (+1.7) | 5.61 (+2.4) | 8.93 (+3.7) |
| 15 / 0.2 / c(0.5, 0.5) | 1.91 (+1.0) | 4.09 (+1.8) | 7.33 (+3.6) |
| 40 / 0.2 / c(0.5, 0.5) | 0.86 (+0.3) | 1.27 (+0.3) | 2.69 (+0.7) |
| **10 / 0.2 / c(0.5, 9.5)** (shipped) | 2.29 (+0.1) | 2.99 (-0.2) | 6.11 (-1.5) |
| 10 / 0.3 / c(0.5, 9.5) | 2.74 (+0.2) | 3.78 (-0.2) | 7.03 (-1.3) |
| 10 / 0.2 / fixed 0.05 | 2.31 (+0.2) | 2.94 (-0.2) | 6.22 (-1.9) |

* With only 2 catch trials the single-task smoothing is **biased upwards by
  2-4 dB and has RMSE 4-9 dB**. This is a consequence of the few catch trials,
  not of the engine.
* Shrinking the false-alarm estimate towards 5 % (`c(0.5, 9.5)`) removes most
  of the bias and cuts the RMSE by about a half for FA <= 0.05; it is
  essentially as good as assuming a fixed 5 % guess rate, but still reacts to
  a clearly higher false-alarm rate. For a participant with a high false-alarm
  rate (0.15) the threshold is then slightly too low (-1.5 dB) and remains
  uncertain (RMSE 6 dB).
* 30 % catch trials does not help at 10 items (fewer signal trials). More items
  do: at 15 items the single-task smoothing is still biased; 40 items gives
  RMSE 0.9-2.7 dB.
* Fraction of detection runs with posterior SD <= 6 dB (needed for the prior):
  0.42-0.50 (single-task smoothing, FA 0-0.05) vs 0.87-0.92 (shipped smoothing)
  and 0.74 vs 0.27 at FA 0.15. The smoothing therefore also decides whether the
  prior is used.

**Decision**: the user's placeholders (10 detection trials, 20 % catch, 30
recognition trials) are kept. Only the guess smoothing of the *combined mode*
was changed to `c(0.5, 9.5)`. The single-task detection test is unchanged
(`c(0.5, 0.5)`, 40 trials).

**Recommendation / open point**: 10 trials remain crude: individual detection
thresholds have an SD of about 3 dB for well-behaved participants and 6 dB with
a high false-alarm rate. That is acceptable for a *prior* (the prior SD is
widened by the detection uncertainty), but **not** to be used as a stand-alone
detection threshold. If the detection threshold is itself an outcome, use the
single-task detection test (40 trials) or at least 15-20 trials with 4+ catch
trials in the combined mode.

### Experiment B: informative vs. flat prior for recognition (30 trials)

For each simulated participant a 10-trial detection run (shipped smoothing) is
followed by a 30-trial recognition run on the same simulated observer, once per
prior variant (same random responses stream). True detection threshold -30 or
-25 dB; true recognition - detection offset -5, 0, 5, 10, 15 dB; slopes 0.5 and
0.75; FA 0.05 and 0.15; 200 repetitions per cell (8 000 simulated participants, all
prior variants paired). Table shows recognition threshold error averaged over
the five offsets.

| prior | bias (dB) | SD (dB) | RMSE (dB) | 95 % coverage | mean posterior SD |
|---|---|---|---|---|---|
| flat (single-task behaviour) | -0.44 | 2.47 | 2.51 | 0.986 | 3.20 |
| offset 4, SD 5 | -0.44 | 1.98 | 2.02 | 0.985 | 2.32 |
| **offset 4, SD 8 (shipped)** | -0.44 | 1.89 | **1.94** | 0.988 | 2.47 |
| offset 4, SD 12 | -0.44 | 1.94 | 1.99 | 0.991 | 2.62 |
| offset 4, SD 16 | -0.46 | 2.04 | 2.09 | 0.989 | 2.75 |
| offset 4, SD 8, no SD gate (`max_detection_sd` = Inf) | -0.45 | 1.72 | 1.77 | 0.988 | 2.30 |
| wrong prior, offset -15 | -1.65 | 3.27 | 3.66 | 0.927 | 2.69 |
| wrong prior, offset +25 | +1.44 | 3.60 | 3.88 | 0.935 | 2.84 |

* The prior was used in 83 % (FA 0.05) and 73 % (FA 0.15) of the runs; the rest
  fell back to the flat prior (see `prior_reason`).
* The informative prior **helps**: RMSE falls from 2.5 to 1.9 dB (-23 %) and
  the intervals become about 20 % narrower, without losing coverage (0.986 ->
  0.988) and across the whole offset range -5...+15 dB. The result is not
  sensitive to the prior SD (5-16 dB are all similar); 8 dB was kept.
* **Robustness**: a *deliberately wrong* prior (centre 30 dB away from the
  truth at the extremes) **hurts**: at the worst offsets bias is -3.3 dB /
  +4.4 dB, RMSE 5.7-6.5 dB and coverage drops to about 0.8. Those are
  extreme mismatches. For true offsets of -5 ... +15 dB (the prior centre
  +4 dB is within -9 ... +11 dB of the truth, which covers the pilot range
  of -3 ... +11 dB) the shipped prior had lower RMSE than flat at every
  offset. If a participant's true offset is far outside that range, the 30
  trials do not fully recover.
* The SD gate (`max_detection_sd` = 6) cost about 0.17 dB RMSE in these
  simulations: the prior is already widened by the detection SD, so even
  uncertain detections are mostly harmless. The gate is kept for now as a
  conservative safeguard against pathological detection runs (these are not
  covered by the simulation: e.g. a participant who ignores the task). It could
  be relaxed (e.g. to 8-10 dB) if the real data show many fallbacks; check the
  `prior_reason` column in the pilot data.
* The residual bias of about -0.4 dB is also present with the flat prior, so it
  is not caused by the prior (its origin was not investigated).

### What the user should decide

1. Whether 10 detection trials are enough: good enough for a prior, not for a
   stand-alone detection threshold (see above).
2. Whether to keep the SD gate (`max_detection_sd` = 6) or relax it.
3. The prior centre (offset +4 dB) is based on the three pilot samples; check
   it with the full data. Detection threshold and recognition threshold of a
   given sample must always be saved together (they are, via `run_id`).

## Verified / not verified

Verified (automated tests, `tests/testthat/test-combined.R`, and the
simulations above): default trial counts 10/30/0.2; linked detection and
recognition files with `run_id`, `mode` and prior columns; prior construction
and each fallback reason; engine prior and refit; `fa_prior` effect; combined
training sequence (detection examples, then recognition examples); EN/DE
instruction texts; single-task `run_test()` behaviour unchanged.

Not verified: the Shiny UI of the combined mode in a real browser / on the
touch screen (the server logic was reviewed and the non-interactive path was run
with simulated observers); real ASIO / RME playback; real participants. The
simulated observers follow the model's own psychometric function, so the
simulation shows the statistical behaviour of the procedure, not how well real
listeners follow the "answer no if unsure" instruction.
