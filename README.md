# MusPer_SignalDiscriminationTest

Adaptive **single-interval music-vs-noise discrimination** testing for music
signals. `MusPer_SignalDiscriminationTest` estimates the level at which a
listener can reliably **tell real music from spectrally- and temporally-matched
noise**, for the **soft part of a music sample that immediately follows a loud
part**, in within-subject studies with hearing-impaired listeners.

The discrimination framing is deliberate: recognizing *music vs. noise* requires
first hearing the signal **and** resolving the fine detail the hearing aid is
meant to restore. Audibility is therefore a necessary precondition, but bare
low-frequency audibility (which can occur even unaided) is **not sufficient** to
pass — so the test measures *useful* audibility rather than mere energy
detection.

A **detection-threshold** option (soft part present vs. absent, with catch
trials) is available per run alongside the default recognition task; see
[Catch trials](#catch-trials-recognition-vs-detection).

## Installation

```r
# install.packages("remotes")
remotes::install_github("CLesimple/MusPer_SignalDiscriminationTest")
```

All R packages the test needs (`tuneR`, `jsonlite`, `shiny`) are listed under
`Imports` in `DESCRIPTION`, so they are installed automatically. Python
packages for the ASIO playback are installed separately, see below.

### Installing on a new computer

Checklist for a fresh test PC (Windows, RME sound card):

1. Install **R** (>= 4.0, <https://cran.r-project.org/>) and **Python** (>= 3.8,
   <https://www.python.org/downloads/>; tick *Add python.exe to PATH*). Rtools
   is not needed. Install the **RME driver** (ASIO) and connect the card.
2. For the **private repository** create a GitHub personal access token with
   read-only access to the repository (*Settings > Developer settings >
   Fine-grained tokens*, *Contents: Read-only*). Never write it into a script or
   commit it.
3. Install the package and its dependencies:

   ```r
   Sys.setenv(GITHUB_PAT = "<your token>")   # only for this R session
   install.packages("remotes")
   remotes::install_github("CLesimple/MusPer_SignalDiscriminationTest",
                           dependencies = TRUE)
   ```

4. Install the Python packages (`numpy`, `sounddevice`; the list is in
   `inst/python/requirements.txt`):

   ```r
   MusPerDiscrimination::install_python_deps("C:/Python310/python.exe")
   ```

   or, in a terminal: `python -m pip install -r requirements.txt`
   (file path from `MusPerDiscrimination::python_requirements_path()`).
5. **Check the PC**:

   ```r
   library(MusPerDiscrimination)
   check_setup(python = "C:/Python310/python.exe", device = "Fireface")
   ```

   `check_setup()` reports `ok` / `warn` / `fail` for the R version and
   packages, Python and its packages, the ASIO host API and RME device
   visibility, the sample folders (`_loud.wav`, `_soft.wav`, `_noise.wav`,
   mono, one sample rate), the calibration WAV, a stored calibration record
   and writable folders, each with a fix instruction. Use `audio = FALSE` on a
   PC without sound card (dry runs). A missing calibration record is only a
   warning: calibrate once in the app on each new PC (calibrations are
   stored per computer and are not copied with the package).
6. Run `run_app()` and do a dry run.

Steps 3-5 are automated by `inst/scripts/setup_new_pc.R` (after installation:
`system.file("scripts", "setup_new_pc.R", package = "MusPerDiscrimination")`);
copy it to the new PC, optionally set `MUSPER_PYTHON` / `MUSPER_DEVICE`, and
`source()` it. It asks for the token if `GITHUB_PAT` is not set and never
stores it.

Sample WAV files **including the matched `<id>_noise.wav` files** are part of the
package (`inst/extdata/samples`), so every PC gets identical stimuli. To
regenerate noise for a new sample (or deliberately for all) use
`make_all_matched_noise(samples_dir, seed = 1)`; note that a **new seed or
changed vocoder settings give different noise, i.e. different stimuli**, so
only regenerate the shipped files if you accept that results are no longer
comparable with earlier data. `check_setup()` reports missing noise files.

**Reproducibility (optional):** if you want the exact same R package versions
on every test PC, run `renv::init()` / `renv::snapshot()` on the validated PC
and keep the resulting `renv.lock`. No lockfile is shipped: it is tied to one R
version and extra maintenance, and the package already declares its
dependencies. Recording `sessionInfo()` or the output of `check_setup()` with
the study documentation is usually enough.

## Quick start (simulated observer)

You can exercise the full pipeline without any human input or real audio by
using the built-in simulated observer:

```r
library(MusPerDiscrimination)

# Run an adaptive single-interval music/noise discrimination test for one
# subject/condition using a simulated observer.
res <- run_test(
  subject_id = "S01",
  condition  = "progA",
  samples    = c("sampleA", "sampleB"),
  engine     = "questplus",
  observer   = simulate_observer(true_threshold = -12, slope = 0.5),
  output_dir = tempdir(),
  stimulus_loader = function(id, type) NULL  # no audio needed for the sim path
)

res$summary   # one row per sample with the estimated threshold
res$files     # paths to the history and summary CSV files
```

## Design decisions

This section records the key design decisions and the rationale behind them.

### Experiment goal

The test measures the level at which a listener can reliably **discriminate real
music from matched noise**, for the **soft part of a music excerpt that follows a
loud part**. This mirrors a realistic listening situation in which a quiet
passage can be hard to resolve after a loud one, and is particularly relevant
for hearing-impaired listeners. Hearing (detection) is not the goal per se —
**resolving useful content is**.

### Why discrimination instead of detection

A pure detection task ("did you hear the soft part?") is contaminated here:
the soft part contains **low-frequency energy that can be audible even unaided**,
so a listener could "detect" it without the hearing aid delivering any benefit.
Filtering out those low frequencies would fix the measurement but **break
ecological validity**.

A **music-vs-noise discrimination** task solves this:

- It **embeds detection** — you cannot label a signal "music" or "noise" without
  first hearing it and resolving enough structure to recognize it.
- When music and noise are **matched in spectrum and envelope**, bare
  low-frequency audibility is no longer a usable cue; the listener must rely on
  the **fine structure / harmonicity** that the hearing aid is there to restore.
- It keeps **real music recordings**, preserving ecological validity.

### Why single-interval

The system under test is **not stable enough** to guarantee identical behaviour
across two presentation intervals; a two-interval (2AFC) design would introduce
a **confounding variable from the system's own adaptation** between intervals.
A **single interval** means **one loud-to-soft level jump, tested right after** —
exactly the situation of interest — and is **technically more robust**.

The listener responds with one of two labels: **"music"** or **"noise"**.

### Matched noise via noise vocoding

The comparison noise is generated by a **channel (noise) vocoder** so that it
shares the music's **long-term spectrum and temporal envelope**, leaving
**fine structure / harmonicity** as the discriminating cue:

1. **Band-pass filter bank** splits the music into **16 bands** spaced on an
   **ERB/log scale** over    **64 Hz – 10 kHz**. The low edge is extended down to
   **64 Hz** because music carries substantial low-frequency energy, giving a
      more faithful spectral match. The upper edge is **10 kHz** to match the
      10 kHz low-pass of the soft stimuli, so the noise does not roll off earlier
      than the soft file (the earlier 8 kHz edge left a clear spectral mismatch
      above 8 kHz). `n_bands` stays at 16 (about 2 ERB per band instead of 1.9).
2. **Per-band envelope extraction** (rectify + low-pass, or Hilbert magnitude)
   captures the temporal envelope while discarding the carrier.
3. **Noise carrier substitution** — band-limited noise in each band is multiplied
   by that band's envelope.
4. **Resynthesis** sums the bands into the final matched-noise signal.
5. **Onset/offset (edge) matching** (`edge_match = TRUE`, `edge_ms = 150`,
   default on, applied to every sample). The FFT-domain filters are zero-phase
   and circular, so the plain vocoder smears band energy slightly before an
   onset and after an offset; for a soft file that fades in from digital
   silence, the noise would start earlier/louder and give a non-fine-structure
   cue. In the first and last 150 ms the noise is therefore rescaled so that
   its short-time power (5 ms Hann window) follows the soft file's. The gain
   is held for the first half of the edge region and then crossfaded to unity
   with a raised cosine (in dB), limited to -60 / +15 dB; a 2 ms raised-cosine
   fade makes the first and last sample exactly zero (no click). The body
   (everything beyond the edge regions) is bit-identical to the plain vocoder
   output for the same seed, so regenerating with `seed = 1` changes the noise
   files **only at their edges**. Use `edge_match = FALSE` for the plain
   vocoder.

The **music carrier is kept original** (original music vs. noise-vocoded noise)
rather than vocoding both sides, to **preserve ecological validity** — true music
recordings are the whole point of the paradigm.

`make_matched_noise()` generates the matched noise for a single signal, and
`make_all_matched_noise()` pre-generates a `<sample>_noise.wav` next to each
`<sample>_soft.wav` across every sample folder offline, so stimuli are
reproducible and calibrated. Band count, frequency range, and envelope cutoff
are exposed as parameters (defaults: `n_bands = 16`, range `64 Hz – 10 kHz`).

> **Stimulus preparation note:** the soft files are band-limited before the
> noise is generated: 5th-order low-pass at 10 kHz and 5th-order **high-pass at
> 60 Hz**. The high-pass removes very low-frequency energy that the vocoder
> (lowest band edge 64 Hz) cannot reproduce, so the bandwidth is consistent
> across all stimuli. The filtering is done outside the package; the noise is
> generated from the filtered soft files.

### Catch trials: recognition vs. detection

- **Recognition task (default, `task = "recognition"`)**: in a forced
  **music/noise** choice, a silent trial has **no valid answer**, so **no catch
  trials** are used. (Easy anchor trials at high gain could be added later.)
- **Detection task (`task = "detection"`)**: single-interval **yes/no**. The
  loud part is played, then the soft part is either **present** (music, at the
  adaptive level) or **absent** (silence). The listener answers *"I heard it"* /
  *"I did not hear it"*. About **20 % of trials are silent catch trials**
  (`catch_rate`, never the first trial), which do not update the adaptive
  engine. At the end the false-alarm rate is estimated (log-linear corrected)
  and QUEST+ is **refitted with it as the guess rate**, so the reported
  **detection threshold is corrected for guessing**. Levitt detection runs are
  uncorrected, but `fa_rate` is reported.
  Note the caveat above: bare detection can be satisfied by low-frequency
  audibility, so the detection threshold is typically lower than the
  recognition threshold.

### Adaptive engine

- The adaptive variable is a **broadband gain in dB applied to the soft part**;
  the threshold is reported in dB.
- Default engine is **QUEST+ (Bayesian)**, which places each trial at the most
  informative level, handles a single-interval psychometric function with a
  small lapse rate, and returns a **threshold with a confidence interval** in few
  trials.
- A **Levitt (1971) staircase** (2-down/1-up; 4 dB then 2 dB steps) is available
  as a fallback engine behind the same interface.

### Interleaving samples

When several samples are selected, their trials are **interleaved** by default
(`interleave = TRUE` in `run_test()`; "Interleave samples" checkbox in the app)
so the listener does not hear the same excerpt many times in a row. Each sample
keeps its **own adaptive track** (own engine state, level, `n_trials` and, for
detection, own catch trials), so the thresholds are estimated exactly as when
the samples are run separately. The order is random **in rounds** in which
every sample occurs once, and the same sample is never presented twice in a
row, so all samples finish together. Set `interleave = FALSE` (untick the box)
to run the samples one after another.

The history file is chronological (one row per trial); `trial` counts within a
sample and `trial_overall` is the presentation order. The summary file still has
one row per sample. In interleaved mode the app shows only the overall
progress ("Trial 12 of 80").

### Stopping rule and number of trials

By default every sample gets exactly `n_trials` trials. Optionally
(`adaptive_stop = TRUE` in `run_test()`; "Stop each sample early when precise
enough" in the app) each sample's track **stops early** once its estimate is
precise enough, with `n_trials` acting as the maximum:

- **QUEST+**: the posterior SD of the threshold is `<= stop_sd` dB (default 2)
  after at least `min_trials` trials. The default `min_trials` depends on the
  task: **30 for recognition, 40 for detection** (see
  `musper_default_min_trials()`), each capped at `n_trials` (default 40). So
  with the defaults, detection always runs the full 40 trials and the
  false-alarm correction has about 8 catch trials.
- **Levitt**: at least `stop_reversals` reversals (default 8; the first two are
  discarded by the estimate) after at least `min_trials` trials.

Finished samples drop out of the interleaved rounds; the session ends when all
samples have stopped or reached the cap. In detection, catch trials count
towards `min_trials` and the cap but do not move the track; with adaptive
stopping they are spread in blocks of 10 so an early stop still has
false-alarm data. The summary records `n_trials` (used), `n_trials_max`,
`stop_reason` (`criterion`, `cap`, or `fixed` for the default) and
`threshold_sd`. In detection the stopping SD is computed during the run, before
the final false-alarm correction, so the reported `threshold_sd` can be larger
than `stop_sd`.

Guidance: roughly 20-30 trials per threshold are enough with fixed slope and
lapse; use more if the slope is estimated. In detection, catch trials add
trials without informing the track, so plan extra trials.

The QUEST+ engine was validated against a reference implementation on
simulated observers (including lapse, slope-grid and stopping-rule
sensitivity): see [docs/QUESTplus_validation.md](docs/QUESTplus_validation.md).

### Samples and statistical treatment

- **4 fixed music samples** are used and treated as a **fixed effect**.
- The number of samples is **configurable** so it can be reduced after piloting
  if the test takes too long.
- Overall design: `listener x condition x sample`.

### Calibration

Calibration is a **one-time system calibration**, stored on disk and reused:

1. In the app (Calibration screen) or via `run_app()`, play the calibration
   signal (`calibration_65dBA.wav`: long-term-spectrum-matched noise, shipped or
   generated once with `make_calibration_signal()`), plus an optional 1 kHz
   check tone (`make_check_tone()`).
2. Watch an **external SPL meter** and adjust the RME output gain until it reads
   **65 dB(A)**; enter the reading, operator and gain notes.
3. A **calibration record** (JSON: date, operator, ASIO device / channel /
   sample rate, gain notes, SPL reading, digital-RMS-to-dB(A) offset, WAV md5)
   is saved to `calibration_dir()` (`cal_YYYYmmdd_HHMMSS.json`).

At every test start the **newest record is loaded automatically**
(`load_calibration()`); `check_calibration()` blocks the run if none exists or
if the device, channel, sample rate or calibration WAV changed. Recalibrating
adds a new record; older ones are kept as history (`list_calibrations()`).
There is **no expiry**. The calibration ID is written to every output row.

`calibrate_from_file()` anchors the file's digital RMS to 65 dB(A) SPL
(`20*log10(RMS)`); no A-weighting is applied in software.

**Level semantics:** the adaptive level is the gain in dB of the soft part
*relative to its file level* (the loud part is always at its file level). With
a calibration, `threshold_spl_db = threshold_db + offset_db +
20*log10(rms(soft))`. Each sample's maximum level is capped so playback never
clips.

### Running the test (touch UI + ASIO)

```r
library(MusPerDiscrimination)
run_app(output_dir = "results", python = "C:/Python310/python.exe")
```

`run_app()` opens the **release mode**: a full-screen, touch-friendly Shiny app
for the clinical test with few fields (participant number / previous
participant, condition, language, playback device, output channel, calibration,
training gain, *Training*, *Start test*) and a confirmation text with the fixed
protocol. `run_app(developer = TRUE)` (or `options(musper.developer = TRUE)`, or
the *Developer mode* checkbox at the bottom of the setup screen, confirmed by a
dialog and only on the setup screen) exposes all parameters: task =
detection/recognition, engine = QUEST+/Levitt, samples, counts and so on. Both
modes share one code path; the fixed release values live in
`musper_release_settings()` (samples A-C, interleaved, detection 15 / recognition
25 per sample, no catch trials, detection guess 0, floor at 50 %, release 12/15
with 2 dB). Output files of app-started combined runs carry `developer_mode` and
`release_config` columns. Details: [docs/release_mode.md](docs/release_mode.md).
The screens are **setup**, **calibration**, **test** (large *Music* / *Noise*
buttons, or *Heard* / *Not heard* for detection) and **done**. Sound is played **server-side, mono**

through an ASIO helper (`inst/python/asio_play.py`, one gapless loud + soft
file per trial as float32), not through the browser. Requirements:
`pip install sounddevice numpy` (or `install_python_deps()`; verify the whole PC
with `check_setup()`, see "Installing on a new computer"); use `list_audio_devices()` to find the RME
ASIO device and channel. For development without hardware, `new_playback("null")`
logs instead of playing.

Programmatic use: `run_test(..., task = "detection", calibration = load_calibration(), playback = new_playback("asio", device = "ASIO Fireface", channel = 1), responder = console_responder)`.
`playback_self_check()` verifies sample rate, channel routing and clipping.

**Keyboard shortcuts.** During a test trial and during training, press **A** for
the left answer button (green: *Music* / *Heard*) and **L** for the right one
(red: *Noise* / *Not heard*); a small "A" / "L" hint is shown on the buttons.
The keys follow the on-screen button positions, are case-insensitive, and are
only active while the answer buttons are shown (not during playback, on the
setup screen, in a dialog or while typing in a text/number field). Key repeat
and Ctrl/Alt/Shift combinations are ignored and one trial accepts one answer.

**Participant window (optional).** `run_app(participant_window = TRUE)` (or
`options(musper.participant_window = TRUE)`) starts the app in two-window mode:
the operator window (setup, calibration, training, start, progress with
"Trial x of N", per-sample counts and floor flags, abort) has an *Open
participant window* button that opens `?view=participant` in a second browser
window, which shows only the instructions and the answer buttons (touch
friendly, A/L shortcuts as before). The run state is kept in the R process, not
in a browser tab, so closing the participant window by accident and reopening
it resumes at the current trial; no trial is lost or recorded twice (answers
carry a trial id; duplicate or stale answers are ignored, buttons only exist
while a trial is waiting for an answer). A second run cannot be started while
one is active. Works in release and developer mode. The default is the
single-window mode, which behaves exactly as before. See
[docs/participant_window.md](docs/participant_window.md) for how it works, the
manual test checklist for the test PC, known limitations and crash recovery.

### Detection first, then recognition with a prior and a floor (combined mode, recommended)

The app's **Test mode** selector (developer mode; the release always uses the
combined mode) offers (default) *Detection, then recognition
with prior from detection* or *Single task* (exactly the single detection or
recognition test described above). The combined mode is the **recommended
mode**. Each sample is first run through a short **detection** part, then
through the **recognition** part; samples are interleaved within each part and a
transition screen with the recognition instruction separates the parts. Trial
numbers are fixed (QUEST+ only, no adaptive stopping). Defaults, per sample:

| part | items | notes |
|---|---|---|
| detection | **15** | **no catch trials** (`catch_rate = 0`), guess rate 0 (`detection_guess`) |
| recognition | **25** | prior from detection + floor, see below |

Default samples are **A-C** (the repository ships only these three), so one condition is
3 x (15 + 25) = **45 detection + 75 recognition = 120 items**.

**No catch trials (assumption and risk).** The detection instruction is
conservative (*if you are guessing or not sure whether there is a soft sound,
answer NO*; German: *Wenn Sie raten oder nicht sicher sind ... antworten Sie
bitte mit Nein*), and the design relies on this to keep the false-alarm rate
low instead of measuring it. **The false-alarm rate is therefore not
measured**; the detection engine uses a fixed guess rate of **0**
(`detection_guess`, reported as `guess_used`; `fa_rate` is `NA`). If listeners
nevertheless say "heard" for silence, the detection thresholds are too low; in
simulation a listener with 5-10 % false alarms biases the detection threshold
by about -0.5 to -1 dB with guess 0 and the recognition result is practically
unaffected (see [docs/release_mode.md](docs/release_mode.md)). A small guess
(0.02-0.05) can be set in developer mode.
Catch trials can still be switched on (`catch_rate` > 0: the guess is then
estimated with the `fa_prior` shrinkage as before).

**Prior.** The detection threshold of every sample becomes a weakly informative
Gaussian prior for its recognition threshold (centre = detection threshold +
4 dB, SD about 8 dB plus the detection uncertainty; flat over the slope). If
the detection result is unreliable, the flat prior is used.

**Floor.** The recognition levels of a sample are restricted to at or above the
**50 %-heard level** from the detection part (`floor_heard = 0.5`, i.e. the
detection threshold; margin 0 dB, `floor_margin`), because far below it many
items are inaudible and carry no information (P(correct) is 0.5 when the soft
part is not heard). The stricter **80 %-heard** floor stays selectable
(`floor_heard = 0.8`; the app has a field for it). If the detection result is
unreliable there is no floor (flagged). Switch off with `use_floor = FALSE` /
the *Floor* checkbox.

**Release rule.** If a listener is correct on **at least 12 of the first 15
recognition items** of a sample (`release_k`, `release_n`; evaluated once), the
floor is lowered by **2 dB** (`release_step_db`, about the test-retest SD of
the detection threshold) for the remaining items, because recognition then
evidently does not depend on clear audibility. Chance probability of >= 12/15 by
pure guessing is about **1.8 %** (>= 13/15: 0.4 %), but listeners who partly
hear the items reach it much more often: in simulation the rule fired in about
half of the runs (22 % for listeners who do not need the floor), so the 2 dB
step is a small, cheap adjustment rather than a strong decision. A larger step
(`release_step_db = 5`) was somewhat more accurate in the simulated weak spot
(see docs).

**Reading the output flags** (recognition summary; one overview line per sample
on the app's finish screen):

* `floor_db`, `floor_applied`, `floor_reason`: the floor used, or why none;
  `floor_heard` is the heard fraction that defines it.
* `floor_released`, `floor_release_trial`, `floor_release_step_db`,
  `floor_lowered_db`: whether and when the rule fired, the step, and the level
  it lowered the floor to; `floor_final_db` is the floor in force at the end.
* `floor_hit` = `TRUE`: the estimate lies within 1 dB of the final floor, so it
  is **censored**: the true recognition threshold may be lower. Read it as "at
  or below".

The threshold meanings differ: the **detection** threshold is the level where
the soft part is heard in about half of the trials for a *conservative
criterion* (answer NO if unsure); the **recognition** threshold is the
**midpoint of the recognition function, about 74 % correct** (guess 0.5, lapse
0.02), not the 50 % point.

**Why not the hard floor or the joint model?** A hard floor without release
censors up to 80 % of the estimates of audibility-limited listeners, and the
joint model (P(heard) x P(recognised)) is accurate but fragile when the
detection estimate is wrong; see the study in PR #11 (`docs/heard_floor_study.md`,
once merged). A 50 %-heard floor with the release rule is about as accurate as
the earlier 80 % floor with 13/15 (simulated RMSE 2.36 vs 2.39 dB) and
censors fewer estimates; it is not more accurate than the prior alone (2.28 dB),
its value being fewer inaudible trials and an explicit `floor_hit` flag. Numbers,
assumptions and limits (simulated observers only): [docs/floor_release.md](docs/floor_release.md).
Programmatically:
`run_test_combined("S01", "cond", observer = ..., training = TRUE)`.

Two sets of files are written, `<subject>_<condition>_<timestamp>_detection_*.csv`
and `..._recognition_*.csv`, in the usual format plus `run_id` and `mode`
columns (shared by both parts), the prior columns in the recognition summary
(`prior_used`, `prior_centre_db`, `prior_sd_db`, `prior_offset_db`,
`prior_source_threshold_db`, `prior_reason`), the floor columns above, and
`l80_db` (80 %-heard level) and `heard_inv_slope` in the detection summary. The recognition history
has `floor_db` per trial. Rationale and simulations:
[docs/combined_mode.md](docs/combined_mode.md),
[docs/floor_release.md](docs/floor_release.md).

### Training (practice run)

A short practice run to get participants used to the sounds and the task; run
it once before the real tests. In the app use **Training (practice)** on the
setup screen (same participant, condition, task, samples and language as the
test); programmatically use `run_training()` or `run_test(..., training = TRUE)`
(training first, then the test).

- **Level**: the soft part is played at a configurable gain relative to its file
  level (`level_db`, default **-5 dB**; app field *Training: gain of the soft
  part*). With the current stimuli the loud files are at -23 dBFS and the soft
  files at -43 dBFS, so -5 dB corresponds to a loud-soft difference of 25 dB:
  clearly audible, but still distinctly softer than the loud part, so
  participants get the impression of loud versus soft. Raise the gain (e.g. 0
  or +10) for an easier practice. The gain is capped so it never clips.
- **Trials, no adaptive engine**: recognition = one example per selected sample
  (4 with the default samples), half music and half noise in random order
  (with 1 sample: one music and one noise example). Detection = 2 examples, one
  with the soft part (cue) and one without (catch). In the **combined mode**
  the training runs both tasks in sequence: the detection examples first, then
  one recognition example per sample, with a transition screen (the recognition
  instruction) between them.
- **Feedback** after each trial (correct / not correct, and what it was, e.g.
  "That was music" or "There was no soft part"), plus a short instruction text
  before the first trial. All texts are in English and German (`R/i18n.R`).
- **Output**: training is saved **separately** as
  `<subjectID>_<condition>_<timestamp>_training.csv` (columns as in the history
  file plus `training = TRUE`; response labels stay canonical). It never enters
  the `_history.csv`/`_summary.csv` files and is ignored by the app's list of
  previous runs. Aborting a training saves nothing. `run_training(...,
  output_dir = NULL)` writes nothing.

### Language (English / German)

The test screen can be shown in **English** (default) or **German**, selected
with *Language / Sprache* on the app setup screen, `run_app(language = "de")`
(initial selection) or `run_test(..., language = "de")`. Recognition shows
*Zuhören* / *Musik* / *Rauschen*; detection shows *Ja, ich habe es gehört* /
*Nein, nichts zu hören*. Further participant-facing texts on the test and
finished screens are translated too (progress line "Durchgang x von y", abort
button/dialog "Abbrechen" / "Fortsetzen", "Test beendet", "Neuer Test", ...);
all strings are in `R/i18n.R` (`musper_text()`), so they are easy to adjust or
extend with another language. The operator screens (setup, calibration) stay in
English.

Only the displayed text changes. **Response labels in the history file stay
canonical** (`music`/`noise`, `yes`/`no`), so analyses are language independent;
the chosen language is stored in the `language` column of both output files.

> ASIO/RME playback and the Shiny UI have not been verified on real hardware
> in the development environment; do a dry run on the test PC first.

### Folder structure convention

Audio lives under `inst/extdata/` so it installs with the package and is found
at runtime via `system.file()`:

```
inst/extdata/
|-- calibration/
|   `-- calibration_65dBA.wav        # mono 44.1 kHz 16-bit, 65 dB(A) SPL reference
`-- samples/
    |-- sampleA/
    |   |-- sampleA_loud.wav
    |   |-- sampleA_soft.wav
    |   `-- sampleA_noise.wav         # shipped; generated by make_matched_noise()
    |-- sampleB/
    |   |-- sampleB_loud.wav
    |   |-- sampleB_soft.wav
    |   `-- sampleB_noise.wav
    `-- ...                           # one folder per sample (4 by default)
```

Each sample is **one folder**; the sample ID is the folder name, and the folder
must contain `<id>_loud.wav` and `<id>_soft.wav`; the matched `<id>_noise.wav`
is shipped for the four default samples (generate it with
`make_all_matched_noise()` for new samples).

### Output files

Each run writes **two CSV files** with unique, explicit names:

- `<subjectID>_<condition>_<timestamp>_history.csv` — the **full trial history
  for all samples in a single file** (one row per trial, in presentation
  order). Columns: `subject_id,
  condition, task, language, sample, trial, trial_overall, stimulus, level_db,
  response, response_correct, catch, engine, calibration_id`.
- `<subjectID>_<condition>_<timestamp>_summary.csv` — one row per sample with the
  final threshold. Columns: `subject_id, condition, task, language, sample,
  threshold_db, ci_lo, ci_hi, threshold_sd, engine, n_trials, n_trials_max,
  stop_reason, n_catch, hit_rate, fa_rate, guess_used, threshold_spl_db,
  calibration_id`. `n_trials` is the number of trials actually used,
  `n_trials_max` the cap, `stop_reason` is `fixed`, `criterion` or `cap`, and
  `threshold_sd` the QUEST+ posterior SD in dB (`NA` for Levitt).

Aborted runs are saved with a `_partial` suffix. In the app, IDs may contain
letters, digits, `.` and `-` only (no underscore).

The timestamp uses `YYYYMMDD_HHMMSS` so filenames are unique and sortable.

### Stimulus spectra (documentation of the stimuli)

`plot_stimulus_spectra()` documents the stimuli: for each sample it reads
`<id>_loud.wav`, `<id>_soft.wav` and `<id>_noise.wav` **at their original file
levels (no gain applied)** and shows the loud vs. soft level difference and how
well the matched noise reproduces the soft file.

```r
res <- plot_stimulus_spectra(output_dir = "stimulus_spectra",
                             formats = c("png", "pdf"))
res$summary
```

(or `source(system.file("scripts", "plot_stimulus_spectra.R", package =
"MusPerDiscrimination"))`). Arguments: `samples_dir` (default: shipped
samples), `ids`, `formats`, `nfft` (Welch segment length, default 16384).
With `output_dir = NULL` the figure is drawn on the current device.

Output per sample (`<id>_spectra.png`), four panels: (1) Welch long-term
average spectrum (dB re full scale per Hz, 1/12-octave smoothed, log axis,
~20 Hz-20 kHz); (2) 1/3-octave band levels; (3) noise minus soft band
difference; (4) temporal envelope (10 ms RMS frames). The shaded area is the
64 Hz-10 kHz range covered by the vocoder bands. Also written:
`all_samples_spectra.png` (overview) and `stimulus_match_summary.csv`
(RMS and peak dBFS per file, `loud_minus_soft_db`, `noise_minus_soft_db`,
mean/max absolute 1/3-octave deviation overall and within 64 Hz-10 kHz,
`shape_mean_abs_dev_db` = deviation after removing the overall level
offset, and `env_cor` = correlation of the dB envelopes). The summary also
reports onset/offset matching: `env_cor_ex_edges` (envelope correlation
without the first/last 100 ms), `first10_`/`last10_`/`first100_`/`last100_`
`noise_minus_soft_db` (RMS level difference in the first/last 10 ms and
100 ms) and the absolute amplitude of the first and last sample of soft and
noise (`first_sample_*`, `last_sample_*`; should be ~0 to avoid clicks).
Differences outside
64 Hz-10 kHz are expected because the vocoder only covers that range.

The committed figures in `docs/stimulus_spectra/` show the current samples A-C
(re-created with `plot_stimulus_spectra()` when sample D was removed; the
earlier figures predated the latest noise files).

## License

MIT (see `LICENSE`).
