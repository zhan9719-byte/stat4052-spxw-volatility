# Run from the repository root after the analysis has written results/.
python <- Sys.which(c("python3", "python"))
python <- unname(python[nzchar(python)])
if (!length(python)) stop("Install Python 3 and the plotting dependencies listed in README.md.")
status <- system2(python[1L], c("report/prepare.py", "--compile"))
if (status != 0L) stop("The LaTeX report could not be built. See the output above.")
