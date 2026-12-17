# Writes THIRD_PARTY_LICENSES.txt: every R package installed in the image,
# with its version, licence and where its source code is published, so that
# the licences of bundled software (several GPL) are respected.
ip <- installed.packages(fields = c("License", "Repository", "URL"))
github <- c(
  gamlss2       = paste0("https://github.com/gamlss-dev/gamlss2/tree/", Sys.getenv("GAMLSS2_SHA")),
  gamlss2charts = paste0("https://github.com/megardn/gamlss2charts/tree/", Sys.getenv("GAMLSS2CHARTS_SHA")),
  gamlssTools   = paste0("https://github.com/BGDlab/gamlssTools/tree/", Sys.getenv("GAMLSSTOOLS_SHA")),
  distributions3 = "https://cran.r-project.org/src/contrib/Archive/distributions3/distributions3_0.3.0.tar.gz"
)
cran_snapshot <- getOption("repos")[["CRAN"]]
src <- ifelse(ip[, "Package"] %in% names(github), github[ip[, "Package"]],
       ifelse(!is.na(ip[, "Priority"]), paste0("R ", R.version$major, ".", R.version$minor, " (https://cran.r-project.org)"),
              paste0(cran_snapshot, "/src/contrib (", ip[, "Package"], "_", ip[, "Version"], ".tar.gz)")))
lines <- sprintf("%-22s %-12s %-34s %s", ip[, "Package"], ip[, "Version"],
                 gsub("\\s+", " ", ip[, "License"]), src)
lines <- lines[order(tolower(ip[, "Package"]))]
header <- c(
  "Third-party software in this image",
  "==================================",
  "",
  "The app's own files are licensed under CC BY-NC-ND 4.0 (see LICENSE).",
  "The software below is not: each package keeps its own licence, whose full",
  "text is installed with it (see the LICENSE files under the package",
  "directories in .libPaths(); GPL texts are in R.home('share/licenses')).",
  "Source code for each package is published at the location given.",
  sprintf("Base image: rocker/r-ver:%s.%s (Ubuntu). R: GPL-2 | GPL-3.", R.version$major, R.version$minor),
  "",
  sprintf("%-22s %-12s %-34s %s", "Package", "Version", "Licence", "Source"),
  strrep("-", 110)
)
writeLines(c(header, lines), "THIRD_PARTY_LICENSES.txt")
message("Wrote THIRD_PARTY_LICENSES.txt (", length(lines), " packages)")
