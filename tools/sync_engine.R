# Copy the calculations of the standardsetting package into the app, so that it
# also runs in the browser (shinylive), where the package is not available.
# Run from the project root: Rscript tools/sync_engine.R <path to package>
args <- commandArgs(trailingOnly = TRUE)
pkg <- if (length(args)) args[1] else "../standardsetting"
files <- c("cutscores", "angoff", "irt", "bookmark", "compromise", "examinee", "multiple", "diagnostics", "plot")
code <- unlist(lapply(file.path(pkg, "R", paste0(files, ".R")), readLines, encoding = "UTF-8"))
code <- code[!grepl("^#'", code)]
code <- code[!(code == "NULL")]
v <- read.dcf(file.path(pkg, "DESCRIPTION"), "Version")
dir.create("R/engine", showWarnings = FALSE)
writeLines(c(sprintf("# Generated from the standardsetting package %s by tools/sync_engine.R.", v),
             "# Do not edit here: change the package and run the script again.", code),
           "R/engine/standardsetting.R", useBytes = TRUE)
load(file.path(pkg, "data", "angoff3.rda")); load(file.path(pkg, "data", "angoff3_items.rda"))
load(file.path(pkg, "data", "exam_scores.rda"))
long <- do.call(rbind, lapply(names(angoff3), function(k) {
  m <- angoff3[[k]]
  data.frame(cut = k, item = rownames(m)[row(m)], panelist = colnames(m)[col(m)], rating = as.vector(m))
}))
write.csv(long, "data/several_angoff.csv", row.names = FALSE)
write.csv(angoff3_items, "data/several_items.csv", row.names = FALSE)
write.csv(exam_scores, "data/several_scores.csv", row.names = FALSE)
