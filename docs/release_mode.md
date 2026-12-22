# Release mode and developer mode

One code path, two views of the same app. `run_app()` opens the **release**
(clinical) mode by default; `run_app(developer = TRUE)` (or
`options(musper.developer = TRUE)`, or the *Developer mode* checkbox at the very
bottom of the setup screen) exposes every parameter.

## Release mode

Fields on the setup screen: previous participant (drop-down), participant
number, condition, language (Deutsch default), playback / ASIO device, output
channel (1-based), *Calibration*, training gain of the soft part (default
-5 dB), *Training*, *Start test*. Below the fields a confirmation text lists
the fixed protocol (generated from the settings that will actually run, EN/DE).

Everything else is fixed by `musper_release_settings()`, the single place where
the release values live (the UI, the confirmation text, the run and the tests
all read it):

| setting | value |
|---|---|
| mode | detection, then recognition with the detection prior |
| samples | A, B, C (interleaved) |
| detection | 15 trials per sample, **no catch trials, guess rate 0** |
| recognition | 25 trials per sample |
| floor | on, at the 50 %-heard level (`floor_heard = 0.5`, margin 0) |
| release | 12 of the first 15 recognition items correct, floor lowered by 2 dB |
| training | conservative instruction, soft part at -5 dB |

In release mode hidden developer inputs are ignored by the server, so they
cannot change a clinical run.

## Developer mode

The full setup UI (test mode, task, engine, samples, interleaving, all counts,
catch rate, detection guess, floor and release settings). Switching with the
checkbox asks for confirmation when turning it **on**, is only possible on the
setup screen (not during a test), and switching off returns immediately to the
fixed release settings.

## What is recorded

Every combined run started from the app has two extra columns in all history and
summary files: `developer_mode` (`TRUE`/`FALSE`) and `release_config`
(`TRUE` when the settings that ran are identical to `musper_release_settings()`,
also in developer mode, so a release-equivalent run is recognisable). The guess
rate used is in `guess_used` (0 in the release). Single-task runs and runs from
`run_test_combined()` have no new columns.

## Samples

`inst/extdata/samples/` holds A, B and C only (sample D was removed from the
repository in a follow-up PR). Release mode loads A-C (intersection of A-C with
the available files); developer mode lists whatever sample folders exist.

## Detection guess rate 0 (combined mode)

The combined default of `detection_guess` changed from 0.05 to **0**
(`session_new()` accepts [0, 0.5); single-task runs are unchanged: engine guess
0.05 without catch trials). The instruction "answer *yes* only if you are sure"
is meant to make a false *yes* almost impossible.

*Numerics.* The QUEST+ likelihood is clamped at machine epsilon in the log, so
with guess 0 a *yes* at a level where the model says P(heard) is tiny does not
produce `-Inf`; the posterior stays finite (tested with 0, 1 and 15 initial
*yes* answers at a very low level). The false *yes* does not break the engine;
it pulls the threshold estimate down.

*Simulation* (`docs/validation/detection_guess_sim.R`, summary with
`detection_guess_ana.R`; 20 repetitions x 144 cells = 2 880 virtual runs of the
full release pipeline: 15 detection trials, no catch, prior, 50 % floor, 12/15
release with 2 dB, 25 recognition trials; detection slope 0.35/0.75, recognition
offsets -2/3/8 dB, recognition slope 0.25/1; listener false-alarm rate 0, 0.02,
0.05, 0.10; engine guess 0, 0.02, 0.05). With only 20 repetitions per cell,
differences below about 0.3 dB are noise.

| listener FA | engine guess | detection bias | detection RMSE | recognition bias | recognition RMSE | coverage |
|---|---|---|---|---|---|---|
| 0 | 0 | -0.06 | 1.56 | -0.17 | 2.21 | 0.96 |
| 0 | 0.05 | +0.30 | 1.55 | -0.23 | 2.15 | 0.96 |
| 0.02 | 0 | -0.07 | 1.64 | -0.43 | 2.07 | 0.97 |
| 0.02 | 0.05 | +0.19 | 1.66 | -0.39 | 2.01 | 0.98 |
| 0.05 | 0 | -0.49 | 1.86 | -0.10 | 2.32 | 0.95 |
| 0.05 | 0.05 | +0.07 | 1.74 | -0.04 | 2.36 | 0.97 |
| 0.10 | 0 | -1.01 | 2.82 | -0.32 | 2.19 | 0.98 |
| 0.10 | 0.05 | -0.65 | 2.20 | -0.23 | 2.19 | 0.96 |

Findings (simulated listeners only):

* **Honest listeners (FA 0-0.02): guess 0 is the least biased** detection
  setting (bias about -0.07 dB vs +0.2-0.3 dB with 0.05, RMSE 1.6 dB for both).
* **Listeners with real false alarms** (FA 0.05-0.10) bias the detection
  threshold downward with guess 0 (-0.5 / -1.0 dB, RMSE up to 2.8 dB); a guess
  of 0.05 halves that. This is the price of dropping the catch trials.
* **The recognition result is practically unaffected**: RMSE 2.0-2.4 dB and
  coverage 0.95-0.98 in every cell; the prior is weak and the floor sits
  relative to the detection estimate by design. Mean floor-minus-true-threshold
  is +0.5 dB with guess 0 (+0.8 dB with 0.05) for honest listeners.
* **Floor effect:** a floor more than 3 dB below the true detection threshold
  occurs in 0-1 % of runs for FA <= 0.02, in 4 % for FA 0.05 and 4-8 % for
  FA 0.10. A lowered floor only admits some more inaudible trials; it does not
  bias the recognition estimate in this simulation. The prior was used in
  ~100 % of the runs, floor hit 3-8 %, release 58-67 %.

Recommendation: guess 0 is acceptable for the conservative instruction. If a
listener tends to say *yes* for nothing, the detection threshold is too low
(by about 0.5-1 dB at FA 0.05-0.10), which the recognition part tolerates. The
guess can be raised in developer mode (`detection_guess = 0.02`-`0.05`) without
changing anything else.

Not verified: real listeners, a real false-alarm distribution, the app in a
browser / on a touch screen, ASIO playback.
