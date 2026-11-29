# ggnext paper (The R Journal)

Package article following the `rjtools` layout
(<https://rjournal.github.io/rjtools/>).

| File | Purpose |
|---|---|
| `ggnext.Rmd` | Article source (`type: package`) |
| `ggnext.bib` | References |
| `figures/` | Static PNGs used in the article (rendered from the package gallery) |
| `motivation-letter/` | Cover letter |

## Build and check

```r
# install.packages("remotes"); remotes::install_github("rjournal/rjtools")
pandoc::pandoc_activate(version = "3.1.6")
rmarkdown::render("ggnext.Rmd", output_format = "all")
rjtools::initial_check_article(path = ".")
```

Code chunks are `eval = FALSE` except tables and figures, so the article
renders without running interactive output. Figures are static PNGs; the
interactive HTML versions are on the package site.
