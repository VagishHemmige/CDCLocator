# Rebuild the articles that show live results, and README.md.
#
# Three articles call the HIV.gov Locator API. Their sources are kept as
# vignettes/<name>.Rmd.orig. This script knits each into vignettes/<name>.Rmd
# with the results written in, so R CMD check, CRAN and the pkgdown site build
# them without calling the API. It also rebuilds README.md from README.Rmd.
#
# Run it on the maintainer's machine, from the package folder, with the
# Locator credentials set (for example in ~/.Renviron):
#
#   Rscript tools/precompute-articles.R
#
# It installs the package into a temporary library (your own library is not
# changed), makes about 30 small API requests and takes a minute or two.
# Review the changes with `git diff` before committing.

articles <- c("CDCLocator", "services-and-searching", "working-with-results")
creds <- c("CDC_LOCATOR_CLIENT_ID", "CDC_LOCATOR_CLIENT_TOKEN")

is_cdclocator <- file.exists("DESCRIPTION") &&
  identical(unname(read.dcf("DESCRIPTION", "Package")[1, 1]), "CDCLocator")
if (!is_cdclocator) {
  stop("Run this from the CDCLocator package folder.", call. = FALSE)
}
if (!all(nzchar(Sys.getenv(creds)))) {
  stop(
    "Set CDC_LOCATOR_CLIENT_ID and CDC_LOCATOR_CLIENT_TOKEN first.",
    call. = FALSE
  )
}

# Install the working copy into a temporary library, so library(CDCLocator)
# in the articles loads this version.
lib <- tempfile("cdclocator-lib-")
dir.create(lib)
on.exit(unlink(lib, recursive = TRUE), add = TRUE)
message("Installing CDCLocator into a temporary library")
install.packages(".", lib = lib, repos = NULL, type = "source", quiet = TRUE)

# Knit each article in a fresh R process, so nothing carries over between
# articles. An error in any chunk stops the knit.
outputs <- character()
for (name in articles) {
  input <- file.path("vignettes", paste0(name, ".Rmd.orig"))
  output <- file.path("vignettes", paste0(name, ".Rmd"))
  message("Knitting ", input)
  callr::r(
    function(input, output) {
      options(width = 80)
      knitr::knit(input, output, quiet = TRUE, envir = new.env())
    },
    args = list(input, output),
    libpath = c(lib, .libPaths()),
    show = TRUE
  )
  outputs <- c(outputs, output)
}

message("Building README.md")
devtools::build_readme()
outputs <- c(outputs, "README.md")

# Each rebuilt file must contain results, and neither credential value.
values <- Sys.getenv(creds)
for (file in outputs) {
  text <- paste(readLines(file, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
  if (any(vapply(values, grepl, logical(1), x = text, fixed = TRUE))) {
    stop(
      "A credential value appears in ", file, ". Do not commit it; ",
      "restore it with `git restore ", file, "`.",
      call. = FALSE
    )
  }
  if (!grepl("#>", text, fixed = TRUE)) {
    stop(file, " has no results in it. Check the knit.", call. = FALSE)
  }
}

message(
  "Done: ", paste(outputs, collapse = ", "), ".\n",
  "No credential values found in them. Review with `git diff`, then commit."
)
