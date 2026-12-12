# ===================================================================== #
#  This open-source project is publicly available at:                   #
#  https://github.com/msberends/EpiSODIC                                #
#                                                                       #
#  Licensed as GPL-v2.0.                                                #
#                                                                       #
#  Developed at the University Medical Center Groningen, and non-profit #
#  organisation Certe Medical Diagnostics & Advice, in the Netherlands. #
#                                                                       #
#  This R package is free software; you can freely use and distribute   #
#  it for both personal and commercial purposes under the terms of the  #
#  GNU General Public License version 2.0 (GNU GPL-2), as published by  #
#  the Free Software Foundation.                                        #
#                                                                       #
#  We created this package for both routine data analysis and academic  #
#  research and it was publicly released in the hope that it will be    #
#  useful, but it comes WITHOUT ANY WARRANTY OR LIABILITY.              #
# ===================================================================== #

# Outbreak size and duration by pathogen in the Worldwide Database for
# Nosocomial Outbreaks, as published with Hurford, Lin and Wu (PLOS ONE
# 2015; 10(9): e0138216; doi:10.1371/journal.pone.0138216; CC BY 4.0),
# for data-raw/validation/outbreak_realism_literature.md.
#
# The supplement (S1 Dataset) is unpacked in
# data-raw/literature/hurford_2015/Data files/: one CSV per pathogen,
# with classic Mac line endings and Latin-1 text. Run from the package
# root:
#
#   Rscript data-raw/literature/hurford_2015_summary.R

data_dir <- file.path("data-raw", "literature", "hurford_2015", "Data files")
files <- list.files(data_dir, pattern = "\\.csv$", full.names = TRUE)
if (length(files) == 0) stop("no Hurford 2015 CSV files in ", data_dir, call. = FALSE)
read_one <- function(path) {
  text <- gsub("\r", "\n", readChar(path, file.size(path), useBytes = TRUE), useBytes = TRUE)
  x <- utils::read.csv(text = text, check.names = FALSE, stringsAsFactors = FALSE, encoding = "latin1")
  for (column in c("Cases (patient)", "Duration (days)")) {
    if (!column %in% names(x)) stop(basename(path), " has no column ", column, call. = FALSE)
  }
  data.frame(
    pathogen = sub("\\.csv$", "", basename(path)),
    cases = suppressWarnings(as.numeric(x[["Cases (patient)"]])),
    days = suppressWarnings(as.numeric(x[["Duration (days)"]]))
  )
}
outbreaks <- do.call(rbind, lapply(files, read_one))
# An outbreak without a patient count cannot be placed on a size
# distribution; it is left out, not counted as zero.
outbreaks <- outbreaks[!is.na(outbreaks$cases) & outbreaks$cases > 0, , drop = FALSE]
quartiles <- function(v) {
  v <- v[!is.na(v)]
  sprintf("%.0f [%.0f-%.0f]", stats::median(v), stats::quantile(v, 0.25), stats::quantile(v, 0.75))
}
summarise <- function(x) {
  data.frame(
    outbreaks = nrow(x),
    cases_median_iqr = quartiles(x$cases),
    under_3 = sprintf("%.0f%%", 100 * mean(x$cases < 3)),
    under_5 = sprintf("%.0f%%", 100 * mean(x$cases < 5)),
    days_median_iqr = quartiles(x$days),
    days_reported = sum(!is.na(x$days))
  )
}
by_pathogen <- do.call(rbind, lapply(split(outbreaks, outbreaks$pathogen), summarise))
print(rbind(by_pathogen, all = summarise(outbreaks)))
