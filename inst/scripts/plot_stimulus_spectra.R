# Plot long-term spectra, 1/3-octave levels and envelopes of the shipped
# stimuli (loud / soft / matched noise) at their original file levels.
#
# Run with:
#   source(system.file("scripts", "plot_stimulus_spectra.R",
#                      package = "MusPerDiscrimination"))

library(MusPerDiscrimination)

out_dir <- file.path(getwd(), "stimulus_spectra")
res <- plot_stimulus_spectra(output_dir = out_dir, formats = c("png", "pdf"))

print(round(t(res$summary[, -1]), 2))
message("Figures and stimulus_match_summary.csv written to: ", out_dir)
