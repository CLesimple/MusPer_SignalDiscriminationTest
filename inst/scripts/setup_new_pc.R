# Setup script for a fresh test PC.
#
# 1. Install R (>= 4.0) and Python (>= 3.8, tick "Add python.exe to PATH"),
#    plus the sound card driver (RME). Rtools is NOT needed.
# 2. Create a GitHub personal access token with read-only access to the
#    repository (Settings > Developer settings > Fine-grained tokens >
#    Repository access: this repository only; Contents: Read-only).
# 3. Run this script (copy it to the PC, or find it after installation with
#    system.file("scripts", "setup_new_pc.R", package = "MusPerDiscrimination")):
#
#      Sys.setenv(GITHUB_PAT = "<your token>")   # not saved anywhere
#      source("setup_new_pc.R")
#
#    If GITHUB_PAT is not set, you are asked for the token once (it is only
#    kept in this R session, never written to disk).
#
# Optional settings (set before sourcing):
#   MUSPER_PYTHON   path of python.exe, e.g. "C:/Python310/python.exe"
#   MUSPER_DEVICE   part of the ASIO device name to look for, e.g. "Fireface"
#   MUSPER_REPO     GitHub repository, default below

repo   <- Sys.getenv("MUSPER_REPO", "CLesimple/MusPer_SignalDiscriminationTest")
python <- Sys.getenv("MUSPER_PYTHON", "python")
device <- Sys.getenv("MUSPER_DEVICE", "")

if (getRversion() < "4.0.0") stop("R 4.0 or newer is required.")

if (!requireNamespace("remotes", quietly = TRUE)) {
  install.packages("remotes")
}

token <- Sys.getenv("GITHUB_PAT")
if (!nzchar(token)) {
  token <- trimws(readline("GitHub token (read-only access to the repository): "))
  if (!nzchar(token)) stop("A GitHub token is needed for the private repository.")
  Sys.setenv(GITHUB_PAT = token)
}

# dependencies = TRUE also installs everything listed in DESCRIPTION.
remotes::install_github(repo, dependencies = TRUE, upgrade = "never")

library(MusPerDiscrimination)
install_python_deps(python)
check_setup(python = python, device = if (nzchar(device)) device else NULL)
