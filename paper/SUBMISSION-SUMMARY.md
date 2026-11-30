# ggnext paper: submission summary (for a local Claude session)

Task for the local session: open the Google Form below in your signed-in
Chrome, fill it using the details here, and **stop before submitting** so
the corresponding author (Mahesh Divakaran) can review and click Submit.

Form: https://docs.google.com/forms/d/e/1FAIpQLScbntzM7w2HsFDSBbRCOZAXpWZkEDmHYECHwGYmh6xAG753nQ/viewform

## Paper

- **Title:** ggnext: A Next-Generation Grammar of Graphics
- **Article type:** package article, The R Journal (`rjtools` layout)
- **Corresponding author:** Mahesh Divakaran
- **Repository:** https://github.com/itsmdivakaran/ggnext (branch `paper`, folder `paper/`)
- **Package site:** https://itsmdivakaran.github.io/ggnext/
- **Files:** `paper/ggnext.Rmd` (source), `paper/ggnext.bib`, `paper/figures/`, `paper/motivation-letter/motivation-letter.md`

## Abstract

ggplot2 made the grammar of graphics the default way to build statistical figures in R, but anyone who wants hover tooltips, animation, a clinical survival plot or a SHAP summary ends up stacking extension packages, each with its own conventions. The ggnext package keeps the grammar's vocabulary (aesthetics, geoms, stats, scales, coordinates, facets, themes joined with `+`) and rebuilds the machinery underneath on S7 classes. A plot is first reduced to a plain computed-geometry buffer. A static SVG writer and a self-contained HTML/canvas writer both read that one buffer, so a static figure and its interactive twin cannot drift apart. Interactivity and animation are grammar verbs, `interact()` and `animate()`, not a conversion step. Every constructor also accepts a plot as the first argument of the native pipe. The package adds `plot_data()`, which returns exactly the numbers a figure draws, and `validate_plot()`, a small linter for common graphical mistakes. Its catalogue of about eighty geoms covers layout diagrams (Sankey, treemap, network, radar), machine-learning diagnostics (SHAP, ROC, calibration) and clinical graphics (Kaplan-Meier, forest, swimmer, CONSORT). The only hard dependency is S7. This article describes the design, walks through the main features with short examples, and is candid about what is missing.

## Authors

| # | Name | Affiliation | ORCID | Email |
|---|---|---|---|---|
| 1 | Mahesh Divakaran | Amity University Lucknow | 0000-0002-3488-0857 | itsmdivakaran@gmail.com |
| 2 | Gunjan Singh | Amity University Lucknow | 0000-0001-6356-4493 | - |
| 3 | Jayadevan Shreedharan | Gulf Medical University | 0000-0001-5350-2408 | - |
| 4 | Rasin R S | St. Thomas' College (Autonomous), Thrissur | 0000-0002-8393-5869 | - |
| 5 | Rakesh Poduval | IMMO Information Technology Private Limited | - | - |
| 6 | Prasanth V. P. | Cochin University of Science and Technology | 0009-0005-8660-0035 | - |

## Cover letter

Dear Editors,

We would like to submit "ggnext: A Next-Generation Grammar of Graphics" to
The R Journal as a package article.

ggnext reimplements the layered grammar of graphics on S7 classes. A plot is
computed once into a plain geometry buffer, and both the static SVG writer and
the self-contained interactive HTML writer read that buffer. Interactivity and
animation are grammar verbs (`interact()`, `animate()`), constructors work with
both `+` and the native pipe, `plot_data()` exports the exact values a figure
draws, and `validate_plot()` flags common graphical mistakes. The catalogue of
about eighty geoms includes layout, machine-learning and clinical layers.

We think the article suits the journal because it describes a design that other
graphics packages could reuse (one computed buffer, many outputs) and because
it states the package's limits openly. The package is on CRAN, has a test
suite, and has a documentation site with a gallery and cookbook.

The manuscript has not been published or submitted elsewhere.

Sincerely,
Mahesh Divakaran (corresponding author), on behalf of all authors


## Open items to confirm before submitting

- The paper has not been knitted or run through `rjtools::initial_check_article()` (R was not available when it was written).
- Confirm authorship and affiliations, the "on CRAN" claim, and the geom count (about eighty; README says 78).
- Bibliography details for CRAN packages were written from memory and need checking.
- Confirm this form is the journal's official submission route. The R Journal submissions page could not be read.
