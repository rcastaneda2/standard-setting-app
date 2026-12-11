# Export the app with shinylive into ../standard_setting_site for the gh-pages branch.
# Run from the project root: Rscript tools/publish.R <output_dir>
args <- commandArgs(trailingOnly = TRUE)
out <- if (length(args)) args[1] else file.path(tempdir(), "site")
stage <- file.path(tempdir(), "app")
unlink(stage, recursive = TRUE); dir.create(stage)
file.copy(c("app.R", "R", "data"), stage, recursive = TRUE)
shinylive::export(stage, out, template_params = list(title = "Standard Setting"))
file.create(file.path(out, ".nojekyll"))
cat("Site written to", out, "\n")
