# Export the app with shinylive, to put on the gh-pages branch.
# Run from the project root: Rscript tools/publish.R <output_dir>
# The browser cannot install the standardsetting package from GitHub, so the
# copy installed on this computer goes along in lib/. Update it first:
#   remotes::install_github("rcastaneda2/standardsetting")
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else file.path(tempdir(), "site")
stage <- file.path(tempdir(), "app")
unlink(stage, recursive = TRUE); dir.create(file.path(stage, "lib", "standardsetting"), recursive = TRUE)
file.copy(c("app.R", "R", "data", "www"), stage, recursive = TRUE)
pkg <- find.package("standardsetting")
file.copy(file.path(pkg, c("DESCRIPTION", "NAMESPACE", "LICENSE", "COPYRIGHTS", "Meta", "R")), file.path(stage, "lib", "standardsetting"), recursive = TRUE)
shinylive::export(stage, out, template_params = list(title = "Standard Setting"))
file.create(file.path(out, ".nojekyll"))
cat("Site written to", out, "with standardsetting", as.character(packageVersion("standardsetting")), "\n")
