# Raincloud: half violin + box + raw points + paired links --------------------
#
# A raincloud shows each x slot's distribution three ways at once: a half
# violin (the "cloud"), a Tukey box, and the raw observations (the "rain").
# With `paired = TRUE` and a `group` aesthetic naming the subject, the rain is
# joined across neighbouring slots, so before/after designs show every
# subject's change. Layout per slot, in x slot units:
#
#   cloud | box | points      (slot drawn on the left)
#   points | box | cloud      (slot drawn on the right)
#
# With side = "auto" the first half of the slots draw their cloud on the left
# and the rest on the right, so the points of neighbouring slots face each
# other and the paired links stay short.

#' @include classes.R geoms.R stats.R
NULL

#' StatRaincloud: cloud, box, points and links per x slot
#'
#' @param width Maximum half-violin width in x slot units.
#' @param n Number of density evaluation points.
#' @param side `"auto"`, `"left"` or `"right"`: which side of each slot the
#'   cloud is drawn on.
#' @param gap Distance from the slot centre to the cloud's flat edge.
#' @param box_width Box width in x slot units.
#' @param offset Distance from the slot centre to the points.
#' @param coef Whisker length multiplier.
#' @param paired Join each subject's points across slots.
#' @noRd
StatRaincloud <- new_class("StatRaincloud", parent = Stat,
  properties = list(
    width = class_numeric, n = class_numeric, side = class_character,
    gap = class_numeric, box_width = class_numeric, offset = class_numeric,
    coef = class_numeric, paired = class_logical
  ),
  constructor = function(width = 0.4, n = 101, side = "auto", gap = 0.12,
                         box_width = 0.12, offset = 0.22, coef = 1.5,
                         paired = FALSE) {
    new_object(Stat(name = "raincloud"), width = width, n = n, side = side,
               gap = gap, box_width = box_width, offset = offset, coef = coef,
               paired = paired)
  }
)

# One block of stat output rows. Every block carries every column so the
# blocks can be stacked; columns a role does not use stay NA.
rc_piece <- function(role, n, group, color, ...) {
  cols <- list(
    x = NA_real_, y = NA_real_, xmin = NA_real_, xmax = NA_real_,
    xend = NA_real_, yend = NA_real_, lower = NA_real_, middle = NA_real_,
    upper = NA_real_, ymin = NA_real_, ymax = NA_real_, xwidth = NA_real_
  )
  given <- list(...)
  cols[names(given)] <- given
  df <- data.frame(
    lapply(cols, function(v) rep_len(v, n)),
    role = rep(role, n), group = rep_len(group, n),
    stringsAsFactors = FALSE
  )
  df$color <- rep_len(color, n)
  df
}

method(compute_stat, StatRaincloud) <- function(stat, values) {
  x <- values$x
  y <- values$y
  subject <- values$group
  has_color <- !is.null(values$color)
  color <- values$color
  if (is.factor(color)) color <- as.character(color)
  if (!has_color) color <- rep(NA_character_, length(x))
  na_color <- color[NA_integer_][1]

  if (!stat@side %in% c("auto", "left", "right")) {
    stop("geom_raincloud(): `side` must be \"auto\", \"left\" or \"right\".",
         call. = FALSE)
  }

  slots <- sort(unique(x))
  k <- length(slots)
  # +1 puts the cloud on the right of its slot, -1 on the left.
  cloud_dir <- vapply(seq_len(k), function(i) {
    switch(stat@side,
      left = -1, right = 1,
      auto = if (i <= ceiling(k / 2)) -1 else 1
    )
  }, numeric(1))
  point_x <- slots - cloud_dir * stat@offset

  pieces <- list()
  for (i in seq_len(k)) {
    idx <- which(x == slots[i])
    yy <- y[idx]
    col <- color[idx][1]
    d <- cloud_dir[i]

    # Cloud: half violin with its flat edge `gap` away from the slot centre.
    dens <- stats::density(
      check_density_group(yy, "geom_raincloud", slots[i]), n = stat@n
    )
    half <- (dens$y / max(dens$y)) * stat@width
    edge <- slots[i] + d * stat@gap
    pieces[[length(pieces) + 1]] <- rc_piece(
      "cloud", length(half), paste0("cloud\r", slots[i]), col,
      x = edge, y = dens$x,
      xmin = if (d < 0) edge - half else edge,
      xmax = if (d < 0) edge else edge + half
    )

    # Box: quartiles, with whiskers to the furthest point inside coef * IQR.
    q <- stats::quantile(yy, c(0.25, 0.5, 0.75), names = FALSE)
    iqr <- q[3] - q[1]
    pieces[[length(pieces) + 1]] <- rc_piece(
      "box", 1, paste0("box\r", slots[i]), col,
      x = slots[i], lower = q[1], middle = q[2], upper = q[3],
      ymin = min(yy[yy >= q[1] - stat@coef * iqr]),
      ymax = max(yy[yy <= q[3] + stat@coef * iqr]),
      xwidth = stat@box_width
    )

    # Rain: every raw observation.
    pieces[[length(pieces) + 1]] <- rc_piece(
      "point", length(yy), subject[idx], color[idx],
      x = point_x[i], y = yy
    )
  }

  # Links: join each subject's points across the slots it appears in. That
  # only makes sense when `group` names a subject, i.e. each subject has at
  # most one observation per slot.
  if (isTRUE(stat@paired)) {
    slot_of <- match(x, slots)
    if (any(duplicated(data.frame(subject, slot_of)))) {
      warning(
        "geom_raincloud(paired = TRUE): `group` must name the subject, with ",
        "one observation per subject in each slot, so nothing was linked. ",
        "Map it with e.g. aes(group = id).", call. = FALSE
      )
    } else {
      n_links <- 0
      for (rows in split(seq_along(x), subject)) {
        rows <- rows[order(slot_of[rows])]
        if (length(rows) < 2) next
        from <- rows[-length(rows)]
        to <- rows[-1]
        n_links <- n_links + length(from)
        pieces[[length(pieces) + 1]] <- rc_piece(
          "link", length(from), subject[from], na_color,
          x = point_x[slot_of[from]], xend = point_x[slot_of[to]],
          y = y[from], yend = y[to]
        )
      }
      if (n_links == 0) {
        warning(
          "geom_raincloud(paired = TRUE): no subject appears in more than ",
          "one slot, so nothing was linked.", call. = FALSE
        )
      }
    }
  }

  out <- as.list(do.call(rbind, pieces))
  if (!has_color) out$color <- NULL
  out
}

#' Cloud, box, points and links per x slot
#'
#' @param width Maximum half-violin width in x slot units.
#' @param n Number of density evaluation points.
#' @param side `"auto"` (default), `"left"` or `"right"`: which side of each
#'   slot the cloud is drawn on. `"auto"` puts the first half of the slots on
#'   the left and the rest on the right.
#' @param gap Distance from the slot centre to the cloud's flat edge.
#' @param box_width Box width in x slot units.
#' @param offset Distance from the slot centre to the points.
#' @param coef Whisker length multiplier (Tukey's 1.5 by default).
#' @param paired Join each subject's points across slots; needs a `group`
#'   aesthetic naming the subject.
#' @return A `StatRaincloud` object, to pass as a layer's `stat`.
#' @export
stat_raincloud <- function(width = 0.4, n = 101, side = "auto", gap = 0.12,
                           box_width = 0.12, offset = 0.22, coef = 1.5,
                           paired = FALSE) {
  StatRaincloud(width = width, n = n, side = side, gap = gap,
                box_width = box_width, offset = offset, coef = coef,
                paired = paired)
}

#' GeomRaincloud: half violin, box, raw points and paired links
#' @noRd
GeomRaincloud <- new_class("GeomRaincloud", parent = Geom,
  constructor = function() {
    new_object(Geom(
      name = "raincloud",
      default_params = list(
        color = "#4A6DB5", alpha = 0.45, linewidth = 1.5, size = 3,
        link_color = "#808080", link_alpha = 0.4
      )
    ))
  }
)

method(build_marks, GeomRaincloud) <- function(geom, scaled) {
  p <- scaled$params
  role <- scaled$role
  marks <- list()

  # Clouds first, so everything else draws on top of them.
  cloud_rows <- which(role == "cloud")
  for (idx in unname(split(cloud_rows, factor(scaled$group[cloud_rows],
                                              levels = unique(scaled$group[cloud_rows]))))) {
    col <- scaled$color[idx][1]
    marks[[length(marks) + 1]] <- mk_polygon(
      c(scaled$xmin[idx], rev(scaled$xmax[idx])),
      c(scaled$y[idx], rev(scaled$y[idx])),
      fill = col, alpha = scaled$alpha[idx][1],
      stroke = col, stroke_width = p$linewidth
    )
  }

  for (i in which(role == "link")) {
    marks[[length(marks) + 1]] <- mk_line(
      c(scaled$x[[i]], scaled$xend[[i]]), c(scaled$y[[i]], scaled$yend[[i]]),
      stroke = col_to_hex(p$link_color), width = 1, alpha = p$link_alpha
    )
  }

  for (i in which(role == "box")) {
    col <- scaled$color[[i]]
    x <- scaled$x[[i]]
    half <- (scaled$xwidth[[i]] / 2) / scaled$xspan
    lw <- p$linewidth
    marks <- c(marks, list(
      mk_line(c(x, x), c(scaled$upper[[i]], scaled$ymax[[i]]), stroke = "#000000", width = lw),
      mk_line(c(x, x), c(scaled$lower[[i]], scaled$ymin[[i]]), stroke = "#000000", width = lw),
      mk_rect(x - half, x + half, scaled$lower[[i]], scaled$upper[[i]],
              fill = col, alpha = 0.9, stroke = "#000000", stroke_width = lw),
      mk_line(c(x - half, x + half), rep(scaled$middle[[i]], 2),
              stroke = "#000000", width = lw * 1.5)
    ))
  }

  for (i in which(role == "point")) {
    marks[[length(marks) + 1]] <- mk_circle(
      scaled$x[[i]], scaled$y[[i]], r = p$size, fill = scaled$color[[i]],
      alpha = 0.8
    )
  }
  marks
}

#' Raincloud layer
#'
#' A half violin (the cloud), a box plot and the raw observations (the rain)
#' for each x slot. With `paired = TRUE` and `aes(group = <subject id>)`, each
#' subject's observations are joined across slots, which suits before/after
#' designs. Map `color` to the slot variable to colour each slot.
#'
#' With `side = "auto"` the first half of the slots draw the cloud on the left
#' and the rest on the right, so neighbouring slots' points face each other.
#'
#' @param mapping,data,color,alpha As in [geom_point()]; `alpha` is the
#'   cloud's fill opacity.
#' @param size Radius of the raw points in px.
#' @param linewidth Stroke width of the cloud outline and the box.
#' @param width Maximum half-violin width in x slot units.
#' @param side Where the cloud sits in each slot: `"auto"`, `"left"` or
#'   `"right"`.
#' @param paired Join each subject's points across slots.
#' @param link_color,link_alpha Colour and opacity of the paired links.
#' @return A [Layer].
#' @examples
#' d <- data.frame(
#'   id = rep(1:12, 2),
#'   period = rep(c("Before", "After"), each = 12),
#'   score = c(c(52, 60, 45, 70, 58, 49, 63, 55, 47, 66, 51, 59),
#'             c(40, 48, 36, 55, 47, 38, 50, 42, 35, 53, 41, 46))
#' )
#' ggnext(d, aes(period, score, color = period, group = id)) +
#'   geom_raincloud(paired = TRUE)
#' @export
geom_raincloud <- function(mapping = NULL, data = NULL, color = NULL,
                           alpha = NULL, size = NULL, linewidth = NULL,
                           width = 0.4, side = "auto", paired = FALSE,
                           link_color = NULL, link_alpha = NULL) {
  Layer(
    geom = GeomRaincloud(),
    stat = stat_raincloud(width = width, side = side, paired = paired),
    mapping = mapping, data = data,
    params = drop_null(list(
      color = color, alpha = alpha, size = size, linewidth = linewidth,
      link_color = link_color, link_alpha = link_alpha
    ))
  )
}
