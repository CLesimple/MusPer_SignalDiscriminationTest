# Stimulus cue analysis: can listeners tell music from noise without "recognising" music?

**Status: analysis only.** No audio file, noise generator, app or package code was changed.
Script: [`docs/validation/stimulus_cue_analysis.R`](validation/stimulus_cue_analysis.R);
tables and figures: [`docs/stimulus_cue_analysis/`](stimulus_cue_analysis/).
Stimuli examined: samples A, B, C (`inst/extdata/samples/<id>/<id>_soft.wav` = music,
`<id>_noise.wav` = 16-band vocoder noise, `<id>_loud.wav` = loud lead-in), exactly as shipped.

## Questions from the user

1. Could the vocoder with only 16 channels add clear cues that separate noise from music?
2. Could a slightly noisy recording provide additional cues?

## Short answers

1. **Yes, to a degree.** The 16-band noise differs from the music in three ways that do not
   depend on "recognising music": (i) it fills the spectral valleys of the music (strongest in
   sample C), (ii) it has a smoother spectrum without harmonic peaks, and (iii) it has more
   fast (64-256 Hz, "rough") envelope fluctuation than the music. Cue (i) and (ii) shrink
   clearly when the vocoder has 32 bands and a little more with 48; cue (iii) does **not**
   change with the number of bands. Sample C is the most problematic sample.
2. **No evidence for it, and it would mostly work against a cue.** The soft music has no
   separate hiss floor or silent gaps that the noise lacks: the quietest 10 % of frames are
   10-13 dB below the RMS in both music and noise, and the vocoder reproduces the band
   envelopes (including any hiss in the recording). A noisy recording therefore tends to make
   the two stimuli *more* alike, not less. Limit: hiss that is hidden under quiet music cannot
   be separated from the music with this analysis.

Two further points that matter more than the numbers above: the **cues become strong as soon
as the stimulus is audible** (within about 5 dB of the audibility point, Figure 5), so they
are present across the whole range where the recognition threshold is measured; and the
noise is **one frozen excerpt per sample sharing the same carrier**, which makes learning of
the noise token plausible (section 6).

## Method and assumptions (read these before the numbers)

* Stimuli are mono 44.1 kHz; soft music and noise have the same RMS (-43.0 vs -43.0/-43.2/-43.1 dBFS),
  as designed. In the app the soft part is scaled by the adaptive gain.
* **Audibility proxy** (no listeners were tested): a 1/3-octave band counts as audible when the
  band power within one ERB exceeds the threshold in quiet (Terhardt approximation) plus an
  assumed hearing loss. Three profiles: *normal*; *mild-moderate* (half of the loss below);
  *moderate sloping* (125 Hz 10 dB, 250 Hz 15, 500 Hz 20, 1 kHz 25, 2 kHz 35, 4 kHz 50,
  8 kHz 65, 10 kHz 70 dB). Level conversion uses the 65 dB(A) calibration anchor. With this proxy
  the first band becomes audible at a soft gain of about -33 to -37 dB (normal) and -9 to -13 dB
  (moderate loss), which brackets the pilot range (about -35 to -10 dB), so the proxy is at
  least plausible. It ignores masking by room noise, recruitment, and individual differences.
* **Computational observer**: for 0.37-s windows (50 % overlap) of the audible part of the
  stimulus we compute six features: spectral fine-structure SD (`fs_sd`), spectral flatness
  (`flat`), crest factor (`crest`), 10th-percentile frame level (`p10`, gaps), slow (4-32 Hz)
  and fast (64-256 Hz) envelope modulation. d' = separation of music vs noise windows (noise
  windows pooled over many noise realisations). The "best-feature d'" is the maximum over
  features, so it is optimistic; it is capped at 5 in the figures. It shows **whether a cue
  exists**, not how much a real listener could use it; real listeners are far less sensitive
  than an ideal feature extractor.
* Noise with 16 / 32 / 48 bands was regenerated **in memory** with
  `make_matched_noise()` (24 seeds for 16 bands, 12 for 32 and 48). Nothing was written into
  `inst/`.
* **Reproducibility caveat.** Regenerating seed 1 in memory with the current generator
  correlates only 0.81-0.87 with the shipped `_noise.wav` (other seeds ~0), so the shipped
  files were produced with slightly different input or processing. The shipped files are the
  stimuli analysed everywhere except where "regenerated" is stated.

## 1. Spectral cues (Figures 1 and 2)

| | A | B | C |
|---|---|---|---|
| 1/3-octave level mismatch noise - music, mean &#124;dB&#124; (62 Hz-8 kHz), shipped file | 3.9 | 4.7 | 6.8 |
| ... largest single band, dB | 8.8 | 10.7 | **34** (500 Hz) |
| 1/12-octave mismatch, 16 / 32 / 48 bands (regenerated, seed 1), dB | 8.3 / 7.0 / 6.6 | 6.6 / 5.6 / 5.2 | 11.0 / 8.7 / 7.6 |
| fine-structure peaks per kHz (150-1500 Hz), music vs shipped noise | 2.9 vs 0.4 | 4.3 vs 0.4 | 2.9 vs 3.7 |
| peak-to-valley of fine structure, music vs noise, dB | 26.7 vs 14.1 | 31.0 vs 15.1 | 35.5 vs 30.3 |
| fine-structure flatness (0 = flat), music vs noise, dB | -14.2 vs -5.5 | -14.2 vs -3.8 | -28.1 vs -11.8 |

* The music's spectrum is very uneven (deep valleys between partials). A 16-band vocoder
  cannot reproduce valleys narrower than a band, so the noise **fills them** and is
  flatter (A, B). Valley filling makes the noise audible in bands where the music is still
  inaudible.
* Figure 2 (audibility map, red = audible only in the noise): for normal hearing and for the
  assumed losses there are bands where the noise becomes audible 5-30 dB (in soft gain) before
  the music does: sample A 1-4 kHz, sample B 1-2.5 kHz, **sample C 400-500 Hz and 1.6-2.5 kHz**.
  Music-only bands also exist (low frequencies, 100-400 Hz). Overall the proxy says the noise
  is detected 0-2.5 dB earlier than the music (A: 2.5 dB normal / 2.5 dB loss; B: 0.8 / 2.0;
  C: -0.2 / 1.8).
* 32 bands roughly halve the fine-structure d' (Figure 6, e.g. A at -25 dB: 5.1 to 2.1; B: 4.9 to 1.7;
  C: 2.1 to 0.6 at -25 dB) and reduce the 1/12-octave mismatch by 1-2.5 dB. 48 bands add little
  beyond 32. **Sample C's 500 Hz hole is still filled by about
  +30 dB with 48 bands**, because the music there is about 35 dB below its neighbours, so it
  is not a band-count problem alone.

## 2. Temporal cues (Figures 3 and 4)

* **Fast envelope modulation (64-256 Hz) is the largest, band-count-independent cue.**
  Depth about 0.18-0.22 in the music vs 0.35-0.37 in the noise (regenerated 16 bands); this
  gives window d' of roughly 1-9 (mostly 2-7) at every band count (Figure 3 bottom rows; table in
  `observer_dprime.csv`). Noise carriers have random beating that the music lacks, so this
  is an inherent "noisy/rough" cue, strongest above 1 kHz.
* Slow modulation (4-32 Hz), frame-level distribution and gaps are practically identical
  (noise inherits the music's slow envelope). Fraction of 10-ms frames more than 10 dB below
  the RMS: A 9.0 vs 10.5 %, B 4.5 vs 5.5 %, C 5.0 vs 5.0 %; more than 20 dB: 3.5 vs 3.0 %,
  1.5 vs 1.5 %, 1.0 vs 1.5 %. `p10` d' is below about 1.4 in all cases: **gaps are not a cue**.
* **Crest factor**: noise peaks are 3-5 dB higher relative to its RMS (A 18.6 vs 13.8 dB,
  B 18.3 vs 15.6, C 16.9 vs 12.9). This is a minor cue for listeners (level is matched in RMS).
* **Join with the loud part**: the level step and the first 100 ms of the soft head are
  practically identical for music and noise (step differs <= 0.6 dB, head level re body within
  0.7 dB), because the noise inherits the music's envelope. Spectral-shape continuity
  between the loud tail and the soft head is higher for music (correlation A 0.55 vs 0.20,
  B 0.36 vs -0.08, C 0.72 vs 0.48): a **weak** continuity cue, only usable if the listener
  can hear the spectrum of the first 100 ms.

## 3. How noisy are the recordings? (Question 2; Figure 4 bottom)

* The soft files are band-limited (60 Hz-10 kHz) and their spectra fall smoothly above
  about 5 kHz with no hiss plateau; no digital silence at the start (first non-zero sample
  at 1-6 ms).
* The quietest 10 % of 20-ms frames lie 13.1/10.4/9.9 dB below the RMS for the music and
  13.3/10.8/10.0 dB for the noise (A/B/C): there is no quiet floor in the music that the
  continuous noise lacks. Deep gaps do not exist (frames more than 30 dB below RMS: 1.5 %, 0 %,
  0 %). In the quiet frames the noise is about 5-8 dB *above* the music at mid/high
  frequencies in A, i.e. the noise is, if anything, fuller in the pauses.
* Because the vocoder passes the band envelope of whatever is in the recording, **recording
  hiss would be reproduced in the noise**. It would therefore not create a music-only or
  noise-only cue; it would make music and noise more alike. The only way a noisy recording
  could help the listener is by raising the *audibility* of the music at low levels (the music
  becomes "audible" via hiss), which would shift detection thresholds but not the
  recognition cue.

## 4. Computational observer (Figures 5 and 6)

Best-feature d' versus soft gain (shaded = about -35 to -10 dB, the pilot range):

* **Normal hearing**: d' jumps from 0 to > 3 (cap 5) at gain -30 to -35 dB, i.e. at the
  audibility point, and stays > 3 at all higher levels.
* **Assumed hearing loss**: d' is 0 while nothing is audible, then jumps to > 3 within 5 dB
  of the proxy's detection point (A: -15 mild / -5 moderate; B: -20 / -10 to -5; C: -20 / -10).
* Dominant features: fine structure (`fs_sd`), flatness and fast modulation; `crest` for B and C;
  `p10` and slow modulation are weak (d' mostly < 1.5).
* With 32/48 bands the best-feature d' decreases only slightly in the plots because the
  fast-modulation feature stays strong. The *spectral* features (`fs_sd`, `flat`) drop by
  a factor of about 2-3 (e.g. A, moderate loss, 0 dB gain: `fs_sd` 6.3 to 2.8 to 2.5).

Interpretation: with an ideal observer the cues are strong at **every** tested level, they
emerge together with audibility, and the number of bands cannot remove the fast-modulation
cue. Real older hearing-impaired listeners have poorer temporal resolution and spectral
resolution than this observer, so they will use these cues much less efficiently (especially
fine structure), but we cannot say how much less without listener data.

## 5. Per-sample summary

| Sample | Cues present | Strength at the pilot levels | Verdict |
|---|---|---|---|
| **A** | harmonic fine structure missing in the noise (peaks 0.4 vs 2.9 per kHz); fast modulation 0.35 vs 0.22; noise-only audible bands at 1-4 kHz, noise detected about 2.5 dB earlier | spectral cues strong at 16 bands (d' 4-6), about halved at 32/48; modulation d' 2-6 | moderate |
| **B** | fast modulation (d' 5-8) and crest; valley filling at 1-2.5 kHz; the weakest spectral mismatch (4.7 dB) | modulation dominates; spectral cues d' 2-3 (older HI) | moderate/low |
| **C** | largest valley filling (+34 dB at 500 Hz, +12 to +24 dB at 1-2 kHz) and a noise-only audible region 400-500 Hz, 15-30 dB in gain below where the music is audible there; fast modulation d' up to 9 | strongest and earliest cues for the assumed losses; 32 bands reduce the mismatch (6.8 to 4.4 dB) but the 500 Hz hole stays +30 dB | **most problematic** |

## 6. One fixed noise excerpt per sample (template learning)

* Each sample uses one frozen 2-s noise token (seed 1), repeated about 12 times per sample and
  condition (about half of the 25 recognition trials; the music token is equally frozen).
  Both tokens are identical on every trial, so a listener can memorise "this particular
  noise" or "this particular music" and decide from a few remembered fragments at levels where
  the general cues are only partly audible. Rapid formation of memories for repeated noise
  tokens is documented in the literature (Agus, Thorpe and Pressnitzer, 2010, *Neuron*; quoted
  from memory, not re-checked here). This would lower thresholds over trials and cannot be
  separated from true recognition.
* The three samples share largely the same carrier (same seed): median complex coherence of
  the noise carriers across samples over 250 Hz-4 kHz is **0.45** (shipped) and 0.48
  (regenerated seed 1), vs 0.07 for seed 1 vs seed 2. Learning the noise in one sample can
  therefore transfer to the other two samples, and to the second condition.
* The seed-1 realisation is **not an outlier**: against 24 regenerated seeds, |z| of the six
  features is at most 2.2 (A `fs_sd` 2.2, B `mod_fast` -2.0, all others below 2).

## Recommendations (nothing was changed)

1. **Question 1, channels:** 32 bands is a reasonable compromise (largest gain in spectral
   cue reduction, 48 adds little). It will not remove the fast-modulation cue; if this
   needs to be controlled, consider matching fast envelope statistics, but that moves the
   noise further from a "noise" and has side effects. More bands also let more
   music spectral detail (partials) leak into the "noise" (peaks per kHz in A rise from 0 to
   2.9 at 48 bands in the regenerated noise), so a purely perceptual pilot should decide.
2. **Sample C** first: check or change the matching in the 400-600 Hz region (the music has
   a hole that the noise fills), for instance by matching with a finer-resolution (e.g.
   1/12 octave) long-term spectrum, or consider replacing/trimming the excerpt.
3. **Template learning:** use several noise realisations per sample (e.g. 4-8 seeds,
   chosen at random per trial) and different seeds for A, B and C; with several music
   excerpts if possible. Also fix the reproducibility of the shipped noise files (document
   the exact input and generator version used).
4. **Cheap listener checks** (not done here): (a) compare the detection thresholds of the
   noise and the music with the same listeners (a noise-detection threshold more than a few
   dB lower than the music's flags noise-only audibility); (b) a control run of noise vs a
   different noise seed (or music vs music at a different level) to measure how much of the
   recognition is cue-based; (c) check whether the recognition threshold falls over the
   25 trials (learning).
5. Interpret the recognition threshold as "level at which music is distinguishable from
   noise" rather than purely "recognised as music" for these stimuli.

## Limits

No listeners; audibility proxy is simple (threshold in quiet plus assumed loss, no masking, no
recruitment, no individual variation); the observer is ideal and optimistic (maximum over six
features, windows from one excerpt treated as independent samples, d' saturated at 5); the
shipped noise could not be reproduced bit-exactly (r about 0.85), so the regenerated 16/32/48
comparison is indicative; the spectra of a quiet recording cannot separate hiss from quiet
music; one excerpt per sample.

## Figures

![Spectra](stimulus_cue_analysis/fig1_spectra.png)
*Fig. 1: long-term spectrum, fine structure and fine-structure residual per sample.*

![Audibility](stimulus_cue_analysis/fig2_audibility.png)
*Fig. 2: audibility map vs soft gain (grey both, blue music only, red noise only).*

![Temporal](stimulus_cue_analysis/fig3_temporal.png)
*Fig. 3: frame levels and envelope modulation spectra.*

![Join and floor](stimulus_cue_analysis/fig4_join_floor.png)
*Fig. 4: join with the loud part; spectrum of the quietest frames.*

![Observer](stimulus_cue_analysis/fig5_observer.png)
*Fig. 5: best-feature d' vs soft gain (16 bands).*

![Channels](stimulus_cue_analysis/fig6_channels.png)
*Fig. 6: best-feature d' with 16 / 32 / 48 bands, and spectral mismatch.*

## Reproduce

`Rscript docs/validation/stimulus_cue_analysis.R` from the package root (about 5-10 minutes for the
default 24/12 seeds; `CUE_SEEDS`, `CUE_SEEDS_ALT`, `CUE_CACHE` override). The script reads the
shipped stimuli read-only and writes only into `docs/stimulus_cue_analysis/`.
