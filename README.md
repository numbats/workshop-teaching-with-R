# workshop-teaching-with-R

This repository contains materials for a ten-day workshop, taught by Di Cook, Mitchell O'Hara-Wild and Jack Jewson, at the National University of Samoa, focusing on how to teach using open-source software, in particular R. The workshop is financially supported by the Pacific Community (SPC).

The website is at <https://numbats.github.io/workshop-teaching-with-R/>.

## Building the website

The site is a Quarto website. Render it from the project folder with

```
quarto render
```

The output is written to `docs/`, which is served by GitHub Pages (Settings > Pages > Deploy from a branch > `main`, `/docs`). Rendering also extracts the R code from each day's slides into `dayN.R`.
