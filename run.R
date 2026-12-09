# Run from the root of the extracted project: Rscript --vanilla run.R
needed <- c("digest", "ggplot2", "mgcv", "ranger")
missing <- needed[!vapply(needed, requireNamespace, logical(1), quietly = TRUE)]
if (length(missing)) stop("Install the missing R packages before running: ", paste(missing, collapse = ", "))
scripts <- c("R/01_panel.R", "R/02_models.R", "R/03_results.R",
             "R/05_triplets.R", "R/06_extension_figures.R", "R/07_interpret.R",
             "R/08_eligibility.R", "R/09_explanations.R",
             "R/10_paper_tables.R", "R/04_report.R")
stopifnot(file.exists("data/processed/spxw_quotes.csv.gz"), all(file.exists(scripts)))
for (directory in c("build", "results", "figures", "report")) dir.create(directory, showWarnings = FALSE)
for (script in scripts) {
  message("Running ", script)
  status <- system2(file.path(R.home("bin"), "Rscript"), c("--vanilla", script))
  if (status != 0L) stop(script, " exited with status ", status)
}
writeLines(capture.output({print(sessionInfo()); print(vapply(needed, function(p) as.character(packageVersion(p)), character(1)))}), "results/session_info.txt")
message("Completed. Report: report/SPXW_Report.pdf")
