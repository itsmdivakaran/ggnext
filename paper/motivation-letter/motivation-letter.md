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
