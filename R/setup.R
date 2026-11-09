#' Check that this computer is ready to run the test
#'
#' Verifies everything needed on a (new) test PC and reports each finding as
#' `ok`, `warn`, `fail` or `skip`, with instructions on how to fix it:
#'
#' * **R**: R version and the required R packages (`tuneR`, `jsonlite`,
#'   `shiny`; they are installed automatically with the package).
#' * **Python** (only if `audio = TRUE`): the Python executable, its version,
#'   the Python packages `numpy` and `sounddevice`
#'   (see [install_python_deps()]), the ASIO host API and whether an ASIO
#'   output device (e.g. the RME card) is visible.
#' * **Files**: for every sample folder the `_loud.wav`, `_soft.wav` and
#'   `_noise.wav` files exist, are mono and share one sample rate; the
#'   calibration WAV; the calibration directory is writable; whether a
#'   calibration record is already stored (a missing record is only a warning,
#'   because the calibration is done in the app after the first setup).
#'
#' @param python Python executable. Defaults to
#'   `getOption("musper.python", "python")`.
#' @param samples_dir Samples directory. Defaults to the one shipped with the
#'   package (the same default as [run_app()]).
#' @param device Optional ASIO device name (or part of it) that must be
#'   visible, e.g. `"Fireface"`.
#' @param audio If `FALSE`, the Python/ASIO checks are skipped (e.g. on a
#'   development PC used only for dry runs without sound).
#' @param output_dir Optional results directory that must be writable.
#' @param print If `TRUE` (default) the report is printed.
#'
#' @return Invisibly, a data frame of class `"musper_setup_check"` with the
#'   columns `category`, `check`, `status`, `detail` and `fix`. The setup is
#'   ready when `all(result$status != "fail")`.
#' @examples
#' \dontrun{
#' check_setup(device = "Fireface")
#' }
#' @export
check_setup <- function(python = NULL, samples_dir = NULL, device = NULL,
                        audio = TRUE, output_dir = NULL, print = TRUE) {
  rows <- c(.check_r(),
            if (audio) .check_python(python, device) else
              list(.setup_row("python", "Python / ASIO", "skip",
                              "Skipped (audio = FALSE).")),
            .check_files(samples_dir),
            .check_dirs(output_dir))
  res <- do.call(rbind, rows)
  rownames(res) <- NULL
  class(res) <- c("musper_setup_check", "data.frame")
  if (print) print(res)
  invisible(res)
}

#' @export
print.musper_setup_check <- function(x, ...) {
  tag <- c(ok = "[ OK ]", warn = "[WARN]", fail = "[FAIL]", skip = "[SKIP]")
  cat("MusPerDiscrimination setup check\n\n")
  for (i in seq_len(nrow(x))) {
    cat(sprintf("%s %-9s %s%s\n", tag[[x$status[i]]], x$category[i],
                x$check[i],
                if (nzchar(x$detail[i])) paste0(" - ", x$detail[i]) else ""))
    if (x$status[i] %in% c("warn", "fail") && nzchar(x$fix[i])) {
      cat("         -> ", x$fix[i], "\n", sep = "")
    }
  }
  n_fail <- sum(x$status == "fail")
  n_warn <- sum(x$status == "warn")
  cat("\n")
  if (n_fail == 0) {
    cat("Ready for testing",
        if (n_warn > 0) sprintf(" (%d warning%s to review).", n_warn,
                                if (n_warn > 1) "s" else "") else ".", "\n",
        sep = "")
  } else {
    cat(sprintf("%d problem%s must be fixed before testing.\n", n_fail,
                if (n_fail > 1) "s" else ""))
  }
  invisible(x)
}

.setup_row <- function(category, check, status, detail = "", fix = "") {
  data.frame(category = category, check = check, status = status,
             detail = detail, fix = fix, stringsAsFactors = FALSE)
}

# Required R packages; must match `Imports` in DESCRIPTION (tested).
.musper_required_pkgs <- c("tuneR", "jsonlite", "shiny")

.check_r <- function() {
  rows <- list()
  add <- function(...) rows[[length(rows) + 1L]] <<- .setup_row("R", ...)
  ok_r <- getRversion() >= "4.0.0"
  add("R version", if (ok_r) "ok" else "fail", as.character(getRversion()),
      "Install R 4.0 or newer from https://cran.r-project.org/.")
  for (pkg in .musper_required_pkgs) {
    if (requireNamespace(pkg, quietly = TRUE)) {
      add(paste("package", pkg), "ok",
          as.character(utils::packageVersion(pkg)))
    } else {
      add(paste("package", pkg), "fail", "not installed",
          sprintf("install.packages(\"%s\")  (or reinstall MusPerDiscrimination with dependencies = TRUE)",
                  pkg))
    }
  }
  add("package MusPerDiscrimination", "ok",
      as.character(utils::packageVersion("MusPerDiscrimination")))
  rows
}

.resolve_python <- function(python) {
  if (file.exists(python) && !dir.exists(python)) {
    return(normalizePath(python))
  }
  unname(Sys.which(python))
}

.quote_exe <- function(path) if (grepl(" ", path, fixed = TRUE)) shQuote(path) else path

.python_fix <- paste0(
  "Install Python 3.8+ from https://www.python.org/downloads/ (tick 'Add ",
  "python.exe to PATH'), or pass python = \"C:/.../python.exe\" ",
  "(or options(musper.python = ...)).")

.check_python <- function(python, device) {
  py <- .resolve_python(.musper_python(python))
  if (!nzchar(py)) {
    return(list(.setup_row("python", "Python executable", "fail",
                           sprintf("'%s' not found", .musper_python(python)),
                           .python_fix)))
  }
  script <- system.file("python", "check_env.py",
                        package = "MusPerDiscrimination")
  out <- tryCatch(
    suppressWarnings(system2(.quote_exe(py), shQuote(script), stdout = TRUE,
                             stderr = FALSE)),
    error = function(e) NULL
  )
  info <- if (!is.null(out) && is.null(attr(out, "status"))) {
    tryCatch(jsonlite::fromJSON(paste(out, collapse = "")),
             error = function(e) NULL)
  }
  if (is.null(info)) {
    return(list(.setup_row("python", "Python executable", "fail",
                           sprintf("%s could not be run", py), .python_fix)))
  }
  .check_python_report(info, device, py)
}

# Turns the parsed output of inst/python/check_env.py into check rows.
.check_python_report <- function(info, device = NULL, exe = "") {
  rows <- list()
  add <- function(...) rows[[length(rows) + 1L]] <<- .setup_row("python", ...)
  py_ok <- numeric_version(info$python, strict = FALSE) >= "3.8"
  add("Python executable", if (isTRUE(py_ok)) "ok" else "fail",
      sprintf("Python %s (%s)", info$python, exe),
      "Install Python 3.8 or newer (https://www.python.org/downloads/).")

  pip_fix <- "MusPerDiscrimination::install_python_deps()"
  for (pkg in c("numpy", "sounddevice")) {
    v <- info$packages[[pkg]]
    if (is.null(v)) {
      detail <- info$errors[[pkg]]
      add(paste("Python package", pkg), "fail",
          if (is.null(detail)) "not installed" else detail, pip_fix)
    } else {
      add(paste("Python package", pkg), "ok", as.character(v))
    }
  }
  if (is.null(info$packages$sounddevice)) return(rows)

  if (!is.null(info$errors$portaudio)) {
    add("PortAudio", "fail", info$errors$portaudio,
        "Reinstall sounddevice: python -m pip install --force-reinstall sounddevice")
    return(rows)
  }
  hostapis <- unlist(info$hostapis)
  dev <- info$devices
  dev <- if (length(dev) > 0) as.data.frame(dev, stringsAsFactors = FALSE) else
    data.frame(name = character(), hostapi = character())
  has_asio <- any(grepl("ASIO", hostapis, ignore.case = TRUE))
  add("ASIO host API", if (has_asio) "ok" else "fail",
      if (has_asio) "available" else
        paste("not available; host APIs:", paste(hostapis, collapse = ", ")),
      paste("ASIO needs Windows, the sound card's ASIO driver (RME: install",
            "the RME driver package) and the Windows build of sounddevice."))
  if (!has_asio) return(rows)

  asio <- dev[grepl("ASIO", dev$hostapi, ignore.case = TRUE), , drop = FALSE]
  if (nrow(asio) == 0) {
    add("ASIO output device", "fail", "no ASIO output device visible",
        paste("Connect and power the sound card, install its driver and close",
              "other programs holding the ASIO device (DAW, other apps)."))
    return(rows)
  }
  rme <- grepl(.rme_pattern, asio$name, ignore.case = TRUE)
  add("RME device", if (any(rme)) "ok" else "warn",
      if (any(rme)) paste(unique(asio$name[rme]), collapse = "; ") else
        paste("no RME-looking ASIO device; found:",
              paste(unique(asio$name), collapse = "; ")),
      "Check the RME card is connected and its driver is installed.")
  if (!is.null(device) && nzchar(device)) {
    found <- any(grepl(tolower(device), tolower(asio$name), fixed = TRUE))
    add(paste0("ASIO device '", device, "'"), if (found) "ok" else "fail",
        if (found) "visible" else
          paste("not visible; ASIO devices:",
                paste(unique(asio$name), collapse = "; ")),
        "Use list_audio_devices() to find the exact device name.")
  }
  rows
}

.rme_pattern <- "RME|Fireface|Babyface|MADIface|Digiface|HDSP|Hammerfall|Raydat|UFX|UCX|ADI-"

.check_files <- function(samples_dir) {
  rows <- list()
  add <- function(...) rows[[length(rows) + 1L]] <<- .setup_row("files", ...)
  if (is.null(samples_dir)) {
    samples_dir <- system.file("extdata", "samples",
                               package = "MusPerDiscrimination")
  }
  ids <- if (nzchar(samples_dir) && dir.exists(samples_dir)) {
    list.dirs(samples_dir, full.names = FALSE, recursive = FALSE)
  } else {
    character(0)
  }
  if (length(ids) == 0) {
    add("Sample folders", "fail",
        sprintf("none found in '%s'", samples_dir),
        paste("Put one folder per sample in the samples directory, each with",
              "<id>_loud.wav and <id>_soft.wav (see README, 'Folder structure",
              "convention'), or pass samples_dir =."))
  } else {
    add("Sample folders", "ok", paste(ids, collapse = ", "))
    files <- list()
    for (id in ids) {
      parts <- c(loud = "_loud.wav", soft = "_soft.wav", noise = "_noise.wav")
      paths <- file.path(samples_dir, id, paste0(id, parts))
      names(paths) <- names(parts)
      missing <- names(paths)[!file.exists(paths)]
      if (length(missing) == 0) {
        add(paste("sample", id), "ok", "loud, soft and noise files present")
        files <- c(files, as.list(paths))
      } else {
        fix <- if (identical(missing, "noise")) {
          sprintf(paste0("make_all_matched_noise(\"%s\", seed = 1)  (needs a ",
                         "writable samples folder; copy it out of the R ",
                         "library first if necessary)"), samples_dir)
        } else {
          paste0("Add ", paste0(id, parts[missing], collapse = ", "),
                 " to ", file.path(samples_dir, id), ".")
        }
        add(paste("sample", id), "fail",
            paste("missing:", paste(paste0(id, parts[missing]), collapse = ", ")),
            fix)
      }
    }
    files <- unlist(files)
    if (length(files) > 0) rows <- c(rows, .check_wav_formats(files))
  }

  cal_wav <- system.file("extdata", "calibration", "calibration_65dBA.wav",
                         package = "MusPerDiscrimination")
  if (nzchar(cal_wav) && .valid_wav(cal_wav)) {
    add("Calibration WAV", "ok", "calibration_65dBA.wav present")
  } else {
    add("Calibration WAV", "warn",
        "calibration_65dBA.wav missing or invalid in the package",
        "It is regenerated on first use; or run make_calibration_signal().")
  }
  cal <- tryCatch(load_calibration(), error = function(e) NULL)
  if (is.null(cal)) {
    add("Calibration record", "warn", "none stored yet",
        paste("Run the calibration once in run_app() (Calibration screen);",
              "it is then stored and reused."))
  } else {
    add("Calibration record", "ok",
        sprintf("%s (device %s)", cal$id,
                if (is.null(cal$device)) "?" else cal$device))
  }
  rows
}

.check_wav_formats <- function(paths) {
  hdr <- lapply(paths, function(p) {
    tryCatch(tuneR::readWave(p, header = TRUE), error = function(e) NULL)
  })
  bad <- vapply(hdr, is.null, logical(1))
  add <- function(status, detail, fix = "") {
    list(.setup_row("files", "Stimulus format", status, detail, fix))
  }
  if (any(bad)) {
    return(add("fail", paste("unreadable:", paste(basename(paths[bad]),
                                                  collapse = ", ")),
               "Re-export these files as PCM WAV."))
  }
  channels <- vapply(hdr, function(h) as.numeric(h$channels), numeric(1))
  rates <- vapply(hdr, function(h) as.numeric(h$sample.rate), numeric(1))
  if (any(channels != 1)) {
    return(add("fail", paste("not mono:",
                             paste(basename(paths[channels != 1]),
                                   collapse = ", ")),
               "All stimuli must be mono WAV files."))
  }
  if (length(unique(rates)) > 1) {
    return(add("fail",
               paste("mixed sample rates:",
                     paste(sort(unique(rates)), collapse = ", "), "Hz"),
               "Resample all stimuli to one sample rate."))
  }
  add("ok", sprintf("%d mono files, %g Hz", length(paths), rates[1]))
}

.check_dirs <- function(output_dir) {
  rows <- list()
  add <- function(...) rows[[length(rows) + 1L]] <<- .setup_row("files", ...)
  writable <- function(dir) {
    ok <- dir.exists(dir) || dir.create(dir, recursive = TRUE, showWarnings = FALSE)
    if (!ok) return(FALSE)
    f <- tempfile(tmpdir = dir)
    res <- tryCatch(file.create(f), warning = function(w) FALSE,
                    error = function(e) FALSE)
    if (isTRUE(res)) unlink(f)
    isTRUE(res)
  }
  cal_dir <- calibration_dir()
  add("Calibration directory", if (writable(cal_dir)) "ok" else "fail",
      cal_dir, "Make the folder writable, or set options(musper.calibration_dir = ...).")
  if (!is.null(output_dir)) {
    add("Results directory", if (writable(output_dir)) "ok" else "fail",
        output_dir, "Choose a writable folder for run_app(output_dir = ...).")
  }
  rows
}

#' Install the Python packages needed for ASIO playback
#'
#' Runs `python -m pip install -r requirements.txt` with the requirements file
#' shipped in the package (`numpy`, `sounddevice`). Equivalent to
#' `python -m pip install -r <path from python_requirements_path()>`.
#'
#' @param python Python executable. Defaults to
#'   `getOption("musper.python", "python")`.
#' @param upgrade If `TRUE`, upgrade already installed packages.
#' @return Invisibly `TRUE` if pip succeeded, `FALSE` otherwise.
#' @examples
#' \dontrun{
#' install_python_deps("C:/Python310/python.exe")
#' }
#' @export
install_python_deps <- function(python = NULL, upgrade = FALSE) {
  py <- .resolve_python(.musper_python(python))
  if (!nzchar(py)) {
    stop("Python executable not found. ", .python_fix, call. = FALSE)
  }
  args <- c("-m", "pip", "install", if (upgrade) "--upgrade",
            "-r", shQuote(python_requirements_path()))
  status <- system2(.quote_exe(py), args)
  ok <- identical(as.integer(status), 0L)
  if (!ok) {
    warning("pip failed (exit status ", status, "). Check the internet ",
            "connection / proxy and run check_setup().", call. = FALSE)
  }
  invisible(ok)
}

#' @rdname install_python_deps
#' @return `python_requirements_path()`: path of the shipped
#'   `requirements.txt`.
#' @export
python_requirements_path <- function() {
  path <- system.file("python", "requirements.txt",
                      package = "MusPerDiscrimination")
  if (!nzchar(path)) stop("requirements.txt not found in the package.",
                          call. = FALSE)
  path
}
