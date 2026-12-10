# Pre-render step for the website: extract the R code from each day's slides
# into dayN.R, so it can be downloaded from the site.
for (f in Sys.glob("day*.qmd")) {
  knitr::purl(f, output = sub("\\.qmd$", ".R", f), quiet = TRUE)
}
