# geom_raincloud(): half violin + box + raw points + paired links.
#
# marks_of() comes from helper-buffer.R.

rc_data <- function() {
  data.frame(
    id = rep(1:6, 2),
    period = factor(rep(c("Before", "After"), each = 6),
                    levels = c("Before", "After")),
    score = c(52, 60, 45, 70, 58, 49, 40, 48, 36, 55, 47, 38)
  )
}

rc_plot <- function(...) {
  ggnext(rc_data(), aes(period, score, color = period, group = id)) +
    geom_raincloud(...)
}

mtypes <- function(marks) vapply(marks, function(m) m$type, character(1))

test_that("stat_raincloud box matches stats::quantile and Tukey whiskers", {
  d <- rc_data()
  values <- list(
    x = ifelse(d$period == "Before", 1, 2), y = d$score,
    group = as.character(d$id), color = as.character(d$period)
  )
  out <- compute_stat(stat_raincloud(), values)
  box1 <- which(out$role == "box" & out$x == 1)
  y1 <- d$score[d$period == "Before"]
  q <- unname(stats::quantile(y1, c(0.25, 0.5, 0.75)))
  expect_equal(c(out$lower[box1], out$middle[box1], out$upper[box1]), q)
  expect_equal(out$ymin[box1], min(y1))
  expect_equal(out$ymax[box1], max(y1))
})

test_that("the cloud is stats::density, peak-scaled to `width`", {
  d <- rc_data()
  values <- list(
    x = ifelse(d$period == "Before", 1, 2), y = d$score,
    group = as.character(d$id)
  )
  out <- compute_stat(stat_raincloud(width = 0.4, n = 64), values)
  cloud <- which(out$role == "cloud" & out$group == "cloud\r1")
  dens <- stats::density(d$score[d$period == "Before"], n = 64)
  expect_equal(out$y[cloud], dens$x)
  # First slot draws on the left: flat edge at xmax, curve reaches left.
  expect_equal(out$xmin[cloud], out$xmax[cloud] - dens$y / max(dens$y) * 0.4)
  expect_equal(max(out$xmax[cloud] - out$xmin[cloud]), 0.4)
})

test_that("side = 'auto' faces the points of neighbouring slots together", {
  d <- rc_data()
  values <- list(
    x = ifelse(d$period == "Before", 1, 2), y = d$score,
    group = as.character(d$id)
  )
  out <- compute_stat(stat_raincloud(offset = 0.2), values)
  pts_x <- out$x[out$role == "point"]
  # Slot 1's cloud is on the left, so its points sit right of centre (1.2);
  # slot 2's cloud is on the right, so its points sit left of centre (1.8).
  expect_equal(sort(unique(pts_x)), c(1.2, 1.8))
})

test_that("paired = TRUE draws one link per subject, joining the two slots", {
  d <- rc_data()
  values <- list(
    x = ifelse(d$period == "Before", 1, 2), y = d$score,
    group = as.character(d$id)
  )
  out <- compute_stat(stat_raincloud(paired = TRUE), values)
  is_link <- out$role == "link"
  expect_equal(sum(is_link), 6)
  expect_equal(out$y[is_link], d$score[d$period == "Before"])
  expect_equal(out$yend[is_link], d$score[d$period == "After"])
  expect_true(all(out$x[is_link] < out$xend[is_link]))
  # Not paired: no link rows.
  none <- compute_stat(stat_raincloud(), values)
  expect_false("link" %in% none$role)
})

test_that("paired = TRUE without a subject id warns instead of failing", {
  d <- rc_data()
  p <- ggnext(d, aes(period, score)) + geom_raincloud(paired = TRUE)
  expect_warning(marks_of(p), "must name the subject")
})

test_that("raincloud marks: 2 polygons, 2 boxes, 12 points, 6 links", {
  m <- marks_of(rc_plot(paired = TRUE))
  t <- mtypes(m)
  expect_equal(sum(t == "polygon"), 2)
  expect_equal(sum(t == "rect"), 2)
  expect_equal(sum(t == "circle"), 12)
  # 6 links, plus per box 2 whisker stems and a median line.
  expect_equal(sum(t == "line"), 6 + 2 * 3)
  # Clouds draw first, points last.
  expect_equal(t[1], "polygon")
  expect_equal(t[length(t)], "circle")
})

test_that("raincloud renders to SVG and the data export has the roles", {
  p <- rc_plot(paired = TRUE)
  svg <- render(p)
  expect_true(grepl("<svg", svg, fixed = TRUE))
  expect_false(grepl("=\"NA\"", svg, fixed = TRUE))
  pd <- plot_data(p)
  expect_setequal(unique(pd$role), c("cloud", "box", "point", "link"))
})

test_that("an invalid `side` is reported", {
  expect_error(marks_of(rc_plot(side = "up")), "side")
})
