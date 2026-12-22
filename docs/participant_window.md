# Participant window (two-window mode)

## Why

If the browser window that shows the answer buttons is closed by accident, the
test would have to start from scratch. In two-window mode the **operator**
window controls the run and a separate **participant** window only shows what
the listener needs. The run lives in the R process, so the participant window
can be closed and reopened at any time.

## Use

```r
run_app(participant_window = TRUE)            # or
options(musper.participant_window = TRUE); run_app()
```

* Operator window (normal address): setup, calibration, training, *Start test*;
  during a run it shows the part, "Trial x of N", the state (waiting for Start /
  playing / waiting for the answer), the trials done per sample, the floor of
  each sample (and "(released)"), whether a participant window is connected,
  the *Open participant window* button (`?view=participant`, opens in a window
  named `musper_participant`, so repeated clicks reuse it) and *Abort*.
* Participant window: waiting text, the instruction of the part with a *Start*
  button (so nothing plays before the participant starts), "Listen ...", the
  answer buttons, and the thank-you text at the end. Touch layout and the A / L
  keyboard shortcuts are unchanged.
* Works in release and developer mode. Training stays in the operator window.

**Default: single window.** The two-window mode is opt-in because the
single-window flow is the tested, known-good clinical path; the new mode adds a
second browser session and shared state. There is no switch in the release UI,
so the fixed release screen is unchanged. Single-window mode runs through the
same controller (one private instance per browser tab) but is otherwise
unchanged, including the answer handling without trial ids.

## How it works

`R/run_state.R` holds the run controller, independent of the UI:

```
idle -> [intro ->] next -> listen -> respond -> next ... -> idle
```

* `intro`: combined mode only, waits for the participant's *Start* of each part
  (detection, then recognition).
* `next`: the engine picks the next trial (or the part/run ends).
* `listen`: "Listen ..." is shown for one tick, then the trial is played
  server-side through the ASIO helper.
* `respond`: the answer buttons are shown; one answer is accepted.

Rules:

* Every trial has an increasing **trial id**. The answer buttons carry it
  (`data-trial`); the server accepts an answer only in phase `respond` and only
  if the id matches. A double click, a re-sent answer after a reconnect, or a
  delayed answer for an earlier trial is ignored.
* The buttons are rendered only in phase `respond`, so they are absent during
  playback and after a (re)connect until the state allows an answer.
* Only the **driver** session (the operator window that started the run)
  executes the automatic steps, so a trial is never advanced or played twice.
  If the operator window is closed and reopened it claims the driver role of
  the active run and shows the test screen again.
* **Run lock**: a second *Start* while a run is active is refused.
* The state is shared with the browser sessions through a reactive version
  counter, so every window re-renders when it changes.

## Reconnect behaviour and limitations

* A reopened participant window shows the current phase. In phase `respond`
  the buttons appear immediately; the trial is **not** played again (the
  participant may have heard it already). If the listener did not hear it, the
  operator has to wait for/accept the answer; there is no replay button.
* Keyboard focus belongs to the window: click the participant window once so
  A / L reach it.
* Closing the **operator** window during playback does not stop the trial; the
  run continues when an operator window is opened again (an unanswered trial is
  presented again at that point).
* Stopping the R process ends the run; see crash recovery below.
* Two participant windows would both show the buttons; the first valid answer
  for a trial wins, the rest are ignored.

## Crash recovery (not implemented)

Not implemented. The data needed exists (`session_write(partial = TRUE)` writes
the history of an aborted run, one row per trial with level, stimulus and
response). A resume function could replay the saved levels and responses
through a new engine with the same priors/floors, check that the resulting
posterior and next level equal the saved ones, and continue the run. It needs a
run id/config stored with the history (partly there: `run_cols`, `release_config`)
and a decision for runs that crashed mid-trial. It was left out because a wrong
replay would silently change the adaptive track, which is worse than restarting.

## Manual test checklist (test PC, before clinical use)

1. `run_app(participant_window = TRUE, output_dir = "results")`; check
   calibration/device as usual.
2. Operator window: fill in participant, *Start test*. Check that the operator
   window shows "Waiting for the participant to press Start" and
   "Participant window: not connected".
3. Click *Open participant window*. Check that "connected" appears, the
   instruction is shown, press *Start*. Sound must only begin now (RME).
4. Answer 3-4 trials with the touch screen and with A / L. Check the operator
   window counts up ("Trial x of N", per-sample counts).
5. Close the participant window while the answer buttons are shown (before
   answering). Reopen it with the button. Check that the same trial's buttons
   are shown, answer it.
6. Close the participant window during "Listen ..." and reopen it; check that
   the run continues and no dialog/error appears.
7. Double-tap an answer button quickly: only one answer must count.
8. Reload the operator window mid-run: it must show the test screen again and
   the run must continue.
9. Try *Start test* from a second operator window: it must be refused.
10. Finish the run (or *Abort*). In the CSV history check that the number of
    rows per sample equals the planned trials, `trial` has no gaps or
    duplicates, and each row's level/response is plausible.
11. Run once in single-window mode (default) to confirm nothing changed.

## Not verified

The logic is covered by unit tests (state transitions, idempotent/stale
answers, run lock, driver claim, abort, participant resume via
`shiny::testServer`). In addition, a scripted check against a real
`shiny::runApp()` server with three simultaneous websocket sessions (R
`websocket` client speaking the Shiny protocol, no browser) confirmed: the
operator monitor and the participant view update each other, a stale answer is
ignored, repeated answers for the same trial count once, a reopened participant
window resumes at the same trial, a reloaded operator window re-attaches to the
run, and a second *Start* is refused. Not verified: behaviour in real browsers
with two windows (window naming/pop-up blockers, front/back focus), touch
input, focus handling for A / L across windows, and ASIO playback.
