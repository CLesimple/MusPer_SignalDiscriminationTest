#' Fixed settings of the release (clinical) version of the app
#'
#' [run_app()] starts in **release mode** by default: the setup screen only
#' asks for participant, condition, language, playback device/channel,
#' calibration and training, and everything else is fixed to the values
#' returned here. This function is the single source of those values: the UI,
#' the test and the documentation all read them from here. **Developer mode**
#' (`run_app(developer = TRUE)`) exposes all parameters instead.
#'
#' The release protocol is the combined mode ([run_test_combined()]): detection
#' first, then recognition with a prior and a floor from the detection result;
#' samples A-C only, interleaved; 15 detection and 25 recognition items per
#' sample; no catch trials and a detection guess rate of 0 (the listener is
#' instructed to answer "no" unless sure); a floor at the 50 %-heard level
#' that is lowered by 2 dB when 12 of the first 15 recognition items of a
#' sample are correct.
#'
#' @return A named list: the arguments of [run_test_combined()] (`samples`,
#'   `interleave`, `n_detection`, `catch_rate`, `n_recognition`,
#'   `detection_guess`, `use_prior`, `use_floor`, `floor_heard`,
#'   `floor_margin`, `release_k`, `release_n`, `release_step_db`,
#'   `prior_offset`, `prior_sd`, `fa_prior`) plus `mode` (`"combined"`),
#'   `language` (`"de"`) and `training_level_db` (-5).
#' @examples
#' musper_release_settings()$n_detection
#' @seealso [run_app()], [musper_release_summary()]
#' @export
musper_release_settings <- function() {
  c(musper_combined_defaults(),
    list(mode = "combined", interleave = TRUE, use_prior = TRUE,
         language = "de", training_level_db = -5))
}

# Are the combined-mode parameters of `st` exactly the release values? Only the
# parameters that define the protocol are compared (not language or training).
.is_release_config <- function(st) {
  rel <- musper_release_settings()
  keys <- c("mode", "samples", "interleave", "n_detection", "n_recognition",
            "catch_rate", "detection_guess", "use_prior", "use_floor",
            "floor_heard", "floor_margin", "release_k", "release_n",
            "release_step_db")
  same <- function(k) {
    if (k == "samples") return(setequal(st[[k]], rel[[k]]))
    isTRUE(all.equal(st[[k]], rel[[k]]))
  }
  all(vapply(keys, same, logical(1)))
}

#' Short text that summarises a test configuration
#'
#' Builds the confirmation text shown on the setup screen of the release
#' version (English or German) **from the settings that are actually used**, so
#' it cannot drift from what runs: test mode, samples, number of items for
#' detection and recognition, catch trials, guess rate and the floor rule.
#'
#' @param language `"en"` or `"de"`.
#' @param settings List as returned by [musper_release_settings()].
#' @return Character vector, one element per line (the first is a title).
#' @examples
#' musper_release_summary("de")
#' @seealso [musper_release_settings()]
#' @export
musper_release_summary <- function(language = "de",
                                   settings = musper_release_settings()) {
  tx <- function(key) musper_text(key, language)
  st <- settings
  pct <- function(x) as.integer(round(100 * x))
  samples <- paste(sub("^sample", "", st$samples), collapse = ", ")
  catch <- if (st$catch_rate > 0) {
    sprintf(tx("rel_catch"), pct(st$catch_rate))
  } else {
    tx("rel_catch_none")
  }
  guess <- if (st$catch_rate > 0) {
    tx("rel_guess_est")
  } else {
    sprintf(tx("rel_guess"), format(st$detection_guess))
  }
  floor_line <- if (isTRUE(st$use_floor)) {
    sprintf(tx("rel_floor"), pct(st$floor_heard), format(st$release_step_db),
            as.integer(st$release_k), as.integer(st$release_n))
  } else {
    tx("rel_floor_off")
  }
  c(tx("rel_title"),
    tx("rel_mode"),
    sprintf(tx(if (isTRUE(st$interleave)) "rel_samples" else "rel_samples_seq"),
            samples),
    sprintf(tx("rel_items"), as.integer(st$n_detection),
            as.integer(st$n_recognition),
            as.integer(length(st$samples) *
                         (st$n_detection + st$n_recognition))),
    catch, guess, floor_line)
}
