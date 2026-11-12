# Stimulus and calibration data

This folder holds the audio files used by the package at run time. Two
sub-folders are expected:

```
inst/extdata/
├── calibration/
│   └── calibration_65dBA.wav      # played once to anchor playback level
└── samples/
    └── <id>/                      # one folder per music sample
        ├── <id>_loud.wav          # original (loud) music excerpt
        ├── <id>_soft.wav          # attenuated "soft part" (the test target)
        └── <id>_noise.wav         # matched noise-vocoded counterpart
```

## Naming convention

For a sample with identifier `<id>` (e.g. `sampleA`), the folder
`samples/<id>/` must contain:

| File              | Role                                                        |
|-------------------|-------------------------------------------------------------|
| `<id>_loud.wav`   | Source music excerpt at its original level.                 |
| `<id>_soft.wav`   | The soft part presented in the test; adaptive gain applies. |
| `<id>_noise.wav`  | Spectrum/envelope-matched noise generated from `_soft`.     |

The `_noise.wav` files are **shipped** with the package (copied unchanged from
the files generated for the study), so every PC uses identical stimuli.
Supply `_loud.wav` and `_soft.wav` for each new sample and generate its noise
once with [`make_all_matched_noise()`]. Do not regenerate the existing ones
casually: each seed gives a different noise realisation, i.e. different
stimuli, so thresholds would no longer be comparable with earlier data.
The default vocoder range is 64 Hz - 10 kHz (16 bands); noise files generated
with the older 64 Hz - 8 kHz default differ above 8 kHz. The soft files are
band-limited before the noise is generated (5th-order low-pass at 10 kHz and
5th-order high-pass at 60 Hz; done outside the package).
By default the noise onset/offset is also matched to the soft file's (first and
last 150 ms, `edge_match = TRUE`, `edge_ms = 150`) and the first/last sample is
exactly zero; only the edges differ from the plain vocoder output, the body is
unchanged for the same seed. Noise files generated before this step (plain
vocoder) can have a louder onset/offset than the soft file (notably sample A).

## Calibration

`calibration/calibration_65dBA.wav` is the reference signal used by
[`calibrate_from_file()`]. Play it back and set the physical output to the
labelled level (65 dB(A)) with an external SPL meter; the software then maps
digital level to dB SPL. No A-weighting is applied in software. If the file is
missing or invalid, `calibration_wav_path()` generates one with
`make_calibration_signal()`. The resulting calibration record is stored as
JSON in `calibration_dir()` and reloaded automatically (see the main README).

> **Note:** The `.gitkeep` files exist only to keep these otherwise-empty
> folders under version control. Replace them with your real WAV files.
