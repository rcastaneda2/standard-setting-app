# Every cut score, standard error and diagnostic in this app is calculated by
# the standardsetting package: https://github.com/rcastaneda2/standardsetting
# The functions are called as ss$angoff(), ss$bookmark() and so on.
#
# The browser version (shinylive) cannot install packages from GitHub, so
# tools/publish.R puts a copy of the installed package in lib/. The name is
# held in a variable because shinylive would otherwise look for the package in
# its own repository.
load_engine <- function(name = "standardsetting", at_least = "0.1.0") {
  # Not requireNamespace(): the browser's R replaces it with a version that
  # tries to download the package.
  installed <- function() nzchar(system.file(package = name))
  if (!installed() && dir.exists(file.path("lib", name))) .libPaths(c(normalizePath("lib"), .libPaths()))
  if (!installed() || utils::packageVersion(name) < at_least) {
    stop("This app needs the standardsetting package, version ", at_least, " or later. Install it with\n",
         "  install.packages(\"remotes\"); remotes::install_github(\"rcastaneda2/standardsetting\")", call. = FALSE)
  }
  sapply(getNamespaceExports(name), getExportedValue, ns = name, simplify = FALSE)
}
ss <- load_engine()
