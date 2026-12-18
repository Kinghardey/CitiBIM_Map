# CitiBIM map maker - adaptive raster/vector map engine
# Depends only on: terra, sf, png, grid (grid ships with R)
#
# citibim_map() takes a raster or vector layer, an optional AOI
# polygon and an optional DEM, and writes one finished map page (PNG or PDF)
# with the fixed CitiBIM layout: title, logo, relief-shaded map, legend,
# north arrow, scale bar, write-up, author and credits.

suppressPackageStartupMessages({
  library(terra)
  library(sf)
  library(png)
  library(grid)
})

CITIBIM_BLUE <- "#065784"

# Default class table. The dashboard will let users edit label and colour.
citibim_lulc_classes <- function() {
  data.frame(
    value = 1:5,
    label = c("Vegetation", "Water", "Built up Area", "Farmland", "Bare ground"),
    color = c("#2e7d32", "#1e78d2", "#e60000", "#fdca5b", "#bdbdbd"),
    stringsAsFactors = FALSE
  )
}

# ---- helpers ---------------------------------------------------------------

.utm_crs <- function(lon, lat) {
  zone <- max(1, min(60, floor((lon + 180) / 6) + 1))
  paste0("EPSG:", if (lat >= 0) 32600 + zone else 32700 + zone)
}

.nice_km <- function(x_km) {
  p <- 10^floor(log10(x_km))
  m <- x_km / p
  c(1, 2, 5, 10)[max(which(c(1, 2, 5, 10) <= m))] * p
}

.wrap_text <- function(text, width_in, fontsize) {
  paras <- strsplit(text, "\n", fixed = TRUE)[[1]]
  out <- character(0)
  for (p in paras) {
    words <- strsplit(trimws(p), "[ \t\r\n]+")[[1]]
    line <- ""
    for (w in words) {
      trial <- if (nzchar(line)) paste(line, w) else w
      wid <- convertWidth(stringWidth(trial), "in", valueOnly = TRUE) * fontsize / get.gpar("fontsize")$fontsize
      if (wid > width_in && nzchar(line)) {
        out <- c(out, line)
        line <- w
      } else {
        line <- trial
      }
    }
    out <- c(out, line)
  }
  out
}

# ---- soft drop shadow helpers -------------------------------------------------

# moving-average blur down the rows (zero padding at the edges)
.blur_v <- function(x, k) {
  n <- nrow(x)
  cs <- rbind(0, apply(x, 2, cumsum))
  i <- seq_len(n)
  hi <- pmin(i + k, n); lo <- pmax(i - k - 1, 0)
  (cs[hi + 1, , drop = FALSE] - cs[lo + 1, , drop = FALSE]) / (2 * k + 1)
}
# three box blurs in both directions approximate a Gaussian blur
.box_blur <- function(m, k, times = 3) {
  for (j in seq_len(times)) m <- t(.blur_v(t(.blur_v(m, k)), k))
  m
}
# move a matrix down by dr rows and right by dc columns (negative = up / left)
.shift <- function(m, dr, dc) {
  nr <- nrow(m); nc <- ncol(m)
  out <- matrix(0, nr, nc)
  r_from <- seq_len(nr)[seq_len(nr) - dr >= 1 & seq_len(nr) - dr <= nr]
  c_from <- seq_len(nc)[seq_len(nc) - dc >= 1 & seq_len(nc) - dc <= nc]
  out[r_from, c_from] <- m[r_from - dr, c_from - dc]
  out
}

# ---- data preparation -------------------------------------------------------

.compose_image <- function(r, hs, classes, relief_strength, shadow = TRUE,
                           shadow_strength = 0.6, shadow_blur = 0.012,
                           shadow_offset = 0.010, sun_azimuth = 315,
                           transparent_outside = FALSE) {
  v <- values(r)[, 1]
  idx <- match(v, classes$value)
  has <- !is.na(idx)
  if (!any(has)) stop("No drawable raster cells remain at the chosen resolution; increase max_cells.")

  rgbm <- t(col2rgb(classes$color)) / 255
  base <- matrix(1, nrow = length(v), ncol = 3)
  base[has, ] <- rgbm[idx[has], ]

  if (!is.null(hs)) {
    h <- values(hs)[, 1]
    hmed <- median(h, na.rm = TRUE)
    h[is.na(h)] <- hmed
  } else {
    h <- rep(0, length(v)); hmed <- 0
  }

  # inside the data: colour multiplied by the shading
  f_in <- pmin(pmax(1 + relief_strength * 1.5 * (h - hmed), 0.55), 1.2)
  # outside the data: pale grey relief that fades to white away from the edge
  d <- if (is.null(hs)) rep(0, length(v)) else suppressWarnings(values(distance(r))[, 1])
  d[!is.finite(d)] <- Inf
  pad_m <- max(res(r)) * ceiling(0.06 * max(ncol(r), nrow(r)))
  fade <- pmax(0, 1 - d / pad_m)^1.5
  f_out <- 1 - (1 - pmin(pmax(1 + 1.2 * relief_strength * (h - hmed), 0.6), 1)) * fade

  out <- base
  out[has, ] <- pmin(base[has, ] * f_in[has], 1)
  out[!has, ] <- f_out[!has]

  # soft drop shadow: the land footprint, pushed away from the sun and blurred,
  # darkens only the cells outside the data
  if (shadow) {
    n_max <- max(nrow(r), ncol(r))
    k <- max(1, round(shadow_blur * n_max))
    off <- shadow_offset * n_max
    dr <- round(off * cos(sun_azimuth * pi / 180))     # + = down (south)
    dc <- round(-off * sin(sun_azimuth * pi / 180))    # + = right (east)
    land <- matrix(as.numeric(has), nrow = nrow(r), byrow = TRUE)
    sh <- .box_blur(.shift(land, dr, dc), k)
    sh <- pmin(as.vector(t(sh))[!has] * shadow_strength, 0.9)
    out[!has, ] <- out[!has, ] * (1 - sh)
  }
  if (transparent_outside) {
    # Land stays opaque. Outside it, the pale relief and shadow become a black
    # overlay whose opacity reproduces the same look over white, so a basemap
    # underneath shows through instead of being hidden by a white box.
    alpha <- rep(1, length(v))
    alpha[!has] <- 1 - out[!has, 1]
    out[!has, ] <- 0
    return(matrix(rgb(out[, 1], out[, 2], out[, 3], alpha),
                  nrow = nrow(r), ncol = ncol(r), byrow = TRUE))
  }
  matrix(rgb(out[, 1], out[, 2], out[, 3]),
         nrow = nrow(r), ncol = ncol(r), byrow = TRUE)
}

# ---- drawing ----------------------------------------------------------------

.draw_north_arrow <- function(cx, cy) {
  hh <- 0.30; hw <- 0.11
  grid.polygon(unit(c(cx, cx - hw, cx), "in"), unit(c(cy + hh, cy - hh * 0.8, cy - hh * 0.35), "in"),
               gp = gpar(fill = "black", col = "black"))
  grid.polygon(unit(c(cx, cx + hw, cx), "in"), unit(c(cy + hh, cy - hh * 0.8, cy - hh * 0.35), "in"),
               gp = gpar(fill = "white", col = "black", lwd = 0.8))
  grid.text("N", x = unit(cx, "in"), y = unit(cy + hh + 0.13, "in"),
            gp = gpar(fontsize = 11, fontface = "bold", col = "#222222"))
}

# Scale bar length: the largest "nice" ground distance (1, 2, 2.5, 5 x 10^n) whose bar is
# no wider than max_in inches at the current map scale, in metres below 1 km and in km above.
# The bar therefore follows the scale actually drawn, not a fixed share of the data extent.
.scale_bar_spec <- function(in_per_m, max_in = 1.7) {
  max_m <- max_in / in_per_m
  use_km <- max_m >= 1000
  unit_m <- if (use_km) 1000 else 1
  x <- max_m / unit_m * (1 + 1e-9)             # tolerance so a bar re-fitted to its own width keeps its length
  p <- 10^floor(log10(x))
  nice <- c(1, 2, 2.5, 5, 10)
  len <- nice[max(which(nice <= x / p))] * p
  list(len = len, unit = if (use_km) "km" else "m", width = len * unit_m * in_per_m)
}

# Four alternating segments, labelled at 0, the middle and the end, with the printed
# ratio underneath (true when the page is printed at its full size).
.draw_scale_bar <- function(x0, y0, spec, in_per_m) {
  w <- spec$width
  h <- 0.07
  seg <- w / 4
  for (i in 0:3)
    grid.rect(unit(x0 + i * seg, "in"), unit(y0, "in"), unit(seg, "in"), unit(h, "in"),
              just = c("left", "bottom"),
              gp = gpar(fill = if (i %% 2 == 0) "black" else "white", col = "black", lwd = 0.8))
  num <- function(v) format(v, scientific = FALSE, trim = TRUE, big.mark = ",")
  lab <- function(x, t, just) grid.text(t, unit(x, "in"), unit(y0 + h + 0.09, "in"),
                                        just = just, gp = gpar(fontsize = 8, col = "#222222"))
  lab(x0, "0", "left")
  lab(x0 + w / 2, num(spec$len / 2), "centre")
  lab(x0 + w, paste(num(spec$len), spec$unit), "right")
  ratio <- signif(1 / (in_per_m * 0.0254), 2)
  grid.text(paste0("Scale 1:", num(ratio)),
            unit(x0 + w, "in"), unit(y0 - 0.06, "in"), just = c("right", "top"),
            gp = gpar(fontsize = 6.5, col = "#555555"))
}

# Share of each class (percent of classified cells inside the AOI)
.class_pct <- function(classes, fr) {
  cnt <- fr$count[match(classes$value, fr$value)]
  cnt[is.na(cnt)] <- 0
  if (sum(cnt) == 0) return(rep(0, length(cnt)))
  100 * cnt / sum(cnt)
}

# Ring (doughnut) wedge from angle a0 to a1, in radians clockwise from 12 o'clock
.ring_xy <- function(cx, cy, r_out, r_in, a0, a1) {
  n <- max(3, ceiling(abs(a1 - a0) / (2 * pi) * 240) + 2)
  a <- seq(a0, a1, length.out = n)
  list(x = c(cx + r_out * sin(a), cx + r_in * sin(rev(a))),
       y = c(cy + r_out * cos(a), cy + r_in * cos(rev(a))))
}

# Doughnut chart with a soft shadow, plus a label row per class
# (swatch, class name, percentage). Anchored bottom-right: x_right, y0 (inches).
.draw_doughnut <- function(classes, pct, title, x_right, y0, bw = 1.95,
                           r_out = 0.62, r_in = 0.34, fs = 8.5) {
  n <- nrow(classes); rh <- 0.20
  x_left <- x_right - bw
  cx <- x_left + bw / 2
  cy <- y0 + n * rh + 0.22 + r_out

  # soft shadow: a few faint, slightly growing rings pushed down and right
  for (k in 1:5) {
    g <- (k - 1) * 0.012
    ring <- .ring_xy(cx + 0.025, cy - 0.035, r_out + g, max(0.01, r_in - g), 0, 2 * pi)
    nn <- length(ring$x) / 2
    grid.path(unit(ring$x, "in"), unit(ring$y, "in"), id = rep(1:2, each = nn),
              rule = "evenodd", gp = gpar(fill = rgb(0, 0, 0, 0.035), col = NA))
  }

  # wedges, starting at 12 o'clock and running clockwise
  frac <- pct / sum(pct)
  edges <- c(0, cumsum(frac)) * 2 * pi
  for (i in seq_len(n)) {
    if (frac[i] <= 0) next
    w <- .ring_xy(cx, cy, r_out, r_in, edges[i], edges[i + 1])
    grid.polygon(unit(w$x, "in"), unit(w$y, "in"),
                 gp = gpar(fill = classes$color[i], col = "white", lwd = 1))
  }

  # labels
  for (i in seq_len(n)) {
    yy <- y0 + (n - i) * rh + rh / 2
    grid.rect(unit(x_left, "in"), unit(yy, "in"), unit(0.13, "in"), unit(0.13, "in"),
              just = "left", gp = gpar(fill = classes$color[i], col = NA))
    grid.text(classes$label[i], unit(x_left + 0.22, "in"), unit(yy, "in"),
              just = "left", gp = gpar(fontsize = fs, col = "#222222"))
    grid.text(sprintf("%.1f%%", pct[i]), unit(x_right, "in"), unit(yy, "in"),
              just = "right", gp = gpar(fontsize = fs, col = "#222222"))
  }
  grid.text(title, unit(cx, "in"), unit(cy + r_out + 0.20, "in"),
            just = c("centre", "bottom"),
            gp = gpar(fontsize = 10.5, fontface = "bold", col = "#222222"))
}

# Horizontal bar chart: class name on top, bar below it, percentage at the right.
.draw_bars <- function(classes, pct, title, x_right, y0, bw = 1.95, fs = 8.5) {
  n <- nrow(classes); rh <- 0.36
  x_left <- x_right - bw
  bar_max <- bw - 0.55
  top <- max(pct, 1e-9)
  for (i in seq_len(n)) {
    yy <- y0 + (n - i) * rh
    grid.text(classes$label[i], unit(x_left, "in"), unit(yy + 0.25, "in"),
              just = "left", gp = gpar(fontsize = fs, col = "#222222"))
    grid.rect(unit(x_left, "in"), unit(yy + 0.05, "in"),
              unit(max(0.01, bar_max * pct[i] / top), "in"), unit(0.10, "in"),
              just = c("left", "bottom"), gp = gpar(fill = classes$color[i], col = NA))
    grid.text(sprintf("%.1f%%", pct[i]), unit(x_right, "in"), unit(yy + 0.10, "in"),
              just = "right", gp = gpar(fontsize = fs, col = "#222222"))
  }
  grid.text(title, unit(x_left, "in"), unit(y0 + n * rh + 0.05, "in"),
            just = c("left", "bottom"),
            gp = gpar(fontsize = 10.5, fontface = "bold", col = "#222222"))
}

# Chart dispatcher for compatible categorical data.
.draw_chart <- function(chart, classes, pct, title, x_right, y0) {
  switch(chart,
    doughnut = .draw_doughnut(classes, pct, title, x_right, y0),
    bar      = .draw_bars(classes, pct, title, x_right, y0))
}

# Africa locator image (a ready-made PNG), anchored to the bottom-left corner of
# the map frame.
.draw_africa_inset <- function(file, x_left, y_bottom, width_in = 1.15) {
  if (is.null(file)) return(invisible(NULL))
  if (!file.exists(file)) {
    warning("Africa inset not found: ", file, " (skipping)")
    return(invisible(NULL))
  }
  img <- readPNG(file)
  hh <- width_in * nrow(img[, , 1]) / ncol(img[, , 1])
  grid.raster(img, x = unit(x_left, "in"), y = unit(y_bottom, "in"),
              width = unit(width_in, "in"), height = unit(hh, "in"),
              just = c("left", "bottom"), interpolate = TRUE)
}

# ---- adaptive layer and legend model ----------------------------------------
# Single layer per map. Explicit symbology overrides automatic detection.
.layer_input <- function(x, layer = NULL) {
  if (inherits(x, "SpatRaster")) return(x)
  if (inherits(x, "SpatVector")) return(st_as_sf(x))
  if (inherits(x, "sfc")) return(st_sf(geometry = x))
  if (inherits(x, "sf")) return(x)
  if (!is.character(x) || length(x) != 1L || !file.exists(x))
    stop("Supply an existing GIS file, SpatRaster, SpatVector or sf object.")
  if (tolower(tools::file_ext(x)) %in% c("shp", "gpkg", "geojson", "json", "kml", "gml", "fgb")) {
    if (is.null(layer)) return(st_read(x, quiet = TRUE))
    return(st_read(x, layer = layer, quiet = TRUE))
  }
  if (!is.null(layer)) stop("layer is only supported for vector files.")
  rast(x)
}
.read_aoi <- function(x) {
  if (is.null(x)) return(NULL)
  a <- .layer_input(x)
  if (!inherits(a, "sf") || is.na(st_crs(a)) || !nrow(a) ||
      !all(st_geometry_type(a) %in% c("POLYGON", "MULTIPOLYGON")))
    stop("AOI must be a nonempty polygon layer with a defined CRS.")
  st_make_valid(a)
}
.palette <- function(n, palette = NULL, sequential = FALSE) {
  if (is.null(palette)) {
    if (sequential) return(grDevices::hcl.colors(n, "Blues 3", rev = TRUE))
    return(grDevices::hcl.colors(n, "Dark 3"))
  }
  if (!length(palette)) stop("palette must contain valid colours.")
  grDevices::col2rgb(palette)
  if (length(palette) == n) return(palette)
  grDevices::colorRampPalette(palette)(n)
}
.class_table <- function(values, labels = as.character(values), colors) {
  data.frame(value = values, label = labels, color = colors, stringsAsFactors = FALSE)
}
.validate_classes <- function(classes, observed) {
  if (!is.data.frame(classes) || !all(c("value", "label", "color") %in% names(classes)) ||
      !nrow(classes) || anyNA(classes[, c("value", "label", "color")]) ||
      anyDuplicated(as.character(classes$value)) || any(!nzchar(as.character(classes$label))))
    stop("classes must have unique, nonmissing value, label and color columns.")
  classes$label <- as.character(classes$label)
  classes$color <- as.character(classes$color)
  grDevices::col2rgb(classes$color)
  missing <- setdiff(as.character(observed), as.character(classes$value))
  if (length(missing)) stop("Missing class definitions for: ", paste(head(missing, 8), collapse = ", "))
  classes
}
# Labels for classes made from breaks, e.g. "0.12 to 3.4" (4 significant figures).
citibim_break_labels <- function(breaks, digits = 4) {
  b <- sort(unique(as.numeric(breaks)))
  f <- function(x) format(signif(x, digits), trim = TRUE, scientific = FALSE, big.mark = ",")
  paste(f(head(b, -1)), "to", f(tail(b, -1)))
}
# Public compatibility helper for the future Shiny UI.
citibim_legend_options <- function(geometry, symbology) {
  kind <- match.arg(geometry, c("point", "line", "polygon", "raster"))
  mode <- match.arg(symbology, c("single", "categorical", "graduated", "continuous"))
  if (kind == "raster" && !mode %in% c("categorical", "continuous")) stop("Incompatible raster symbology.")
  if (kind != "raster" && mode == "continuous") stop("Use graduated symbology for numeric vector attributes.")
  if (mode == "continuous") "ramp" else if (mode == "graduated") {
    if (kind == "line") c("flow", "symbols") else "symbols"
  } else if (mode == "categorical" && kind %in% c("point", "polygon", "raster")) {
    c("symbols", "doughnut", "bar")
  } else "symbols"
}
.legend_choice <- function(chart, kind, mode, n) {
  allowed <- citibim_legend_options(kind, mode)
  if (chart == "auto") chart <- if (mode == "continuous") "ramp" else if (
    mode == "graduated" && kind == "line") "flow" else if (
    kind == "raster" && mode == "categorical" && n <= 10) "doughnut" else "symbols"
  if (!chart %in% allowed) stop("Legend '", chart, "' is not compatible with ", kind,
    " / ", mode, ". Choose: ", paste(allowed, collapse = ", "), ".")
  chart
}
# A raster has no attribute selector. Use explicit categorical/continuous when
# the sampled-value heuristic is ambiguous (e.g. integer elevation data).
.raster_model <- function(r, aoi, mode, classes, palette, nodata, legacy,
                          max_cells, dem, z_exag, sun_altitude, sun_azimuth, fast = FALSE,
                          class_breaks = NULL) {
  if (nlyr(r) != 1L) stop("Select one raster band before mapping.")
  if (is.na(st_crs(crs(r)))) stop("Raster has no defined CRS.")
  cat_labels <- if (is.factor(r)) levels(r)[[1]] else NULL
  if (!is.null(cat_labels)) r <- r + 0 # retain numeric category IDs, not labels
  if (legacy && is.null(nodata)) nodata <- 0
  if (!is.null(nodata) && (!is.numeric(nodata) || any(!is.finite(nodata)))) stop("nodata must contain finite numeric codes.")
  # One no-data code on a file-based raster is set as the file's NA flag, which costs
  # nothing; rewriting every cell takes many seconds on a large raster.
  flag_ok <- length(nodata) == 1L && !terra::inMemory(r) && is.na(suppressWarnings(terra::NAflag(r)))
  if (flag_ok) terra::NAflag(r) <- nodata else for (v in nodata) r <- terra::ifel(r == v, NA, r)
  a_v <- NULL
  if (!is.null(aoi)) {
    a_v <- vect(st_transform(aoi, crs(r)))
    r <- crop(r, a_v)
    if (!fast) r <- mask(r, a_v)
  }
  if (mode == "auto") {
    if (!is.null(classes) || legacy || !is.null(cat_labels) || !is.null(class_breaks)) mode <- "categorical" else {
      s <- terra::spatSample(r, size = min(ncell(r), 10000), method = "regular", na.rm = TRUE, as.df = TRUE)[[1]]
      s <- s[is.finite(s)]
      mode <- if (length(s) && all(s == round(s)) && length(unique(s)) <= 20) "categorical" else "continuous"
    }
  }
  if (!mode %in% c("categorical", "continuous")) stop("Raster symbology must be categorical or continuous.")
  if (mode == "continuous" && !is.null(classes)) stop("Use palette, not classes, for a continuous raster.")
  cb <- NULL
  if (!is.null(class_breaks)) {
    # Continuous values grouped into classes 1..n (for example natural breaks). The outer
    # classes are open-ended, so no cell is lost if the breaks came from a sample.
    if (mode != "categorical") stop("class_breaks needs categorical symbology.")
    cb <- sort(unique(as.numeric(class_breaks)))
    if (length(cb) < 2L || any(!is.finite(cb))) stop("class_breaks must hold at least two finite values.")
    if (length(cb) - 1L > 50L) stop("class_breaks makes more than 50 classes.")
    inner <- cb[-c(1L, length(cb))]
    rcl <- cbind(c(-Inf, inner), c(inner, Inf), seq_len(length(inner) + 1L))
    r <- terra::classify(r, rcl, include.lowest = TRUE, right = TRUE, wopt = list(datatype = "INT1U"))
  }
  if (fast) {
    # Preview: shrink first and mask afterwards. Class shares are then approximate.
    f0 <- max(1, ceiling(sqrt(ncell(r) / max_cells)))
    if (f0 > 1) r <- aggregate(r, f0, fun = if (mode == "categorical") "modal" else "mean", na.rm = TRUE)
    if (!is.null(a_v)) r <- mask(r, a_v)
  }
  rng <- NULL
  if (mode == "continuous") {
    rng <- unlist(terra::global(r, "range", na.rm = TRUE)[1, ], use.names = FALSE)
    if (length(rng) != 2L || any(!is.finite(rng))) stop("Raster has no finite values inside the map area.")
  }
  pct <- NULL
  if (mode == "categorical") {
    # Class codes are integral. Integer rasters need no check; others are checked, then rounded.
    if (!grepl("^INT", terra::datatype(r)[1])) {
      if (terra::global(abs(r - round(r)), "max", na.rm = TRUE)[1, 1] > 1e-9)
        stop("Categorical raster codes must be integers; use continuous symbology or reclassify first.")
      r <- round(r)
    }
    fr <- freq(r)
    if (is.null(fr) || !nrow(fr)) stop("No classified cells inside the map area.")
    rng <- range(fr$value)
    if (is.null(classes) && legacy) classes <- citibim_lulc_classes()
    if (is.null(classes)) {
      if (nrow(fr) > 50) stop("More than 50 raster classes; reclassify or select continuous symbology.")
      lab <- as.character(fr$value)
      if (!is.null(cb)) {
        bl <- citibim_break_labels(cb)
        ok <- fr$value >= 1 & fr$value <= length(bl)
        lab[ok] <- bl[fr$value[ok]]
      }
      if (!is.null(cat_labels)) {
        k <- match(fr$value, cat_labels[[1]])
        lab[!is.na(k)] <- as.character(cat_labels[[2]][k[!is.na(k)]])
      }
      classes <- .class_table(fr$value, lab, .palette(nrow(fr), palette))
    }
    classes <- .validate_classes(classes, fr$value)
    classes$value <- as.numeric(as.character(classes$value))
    if (anyNA(classes$value) || anyDuplicated(classes$value) || any(classes$value != round(classes$value))) stop("Raster classes$value must be unique integer codes.")
    pct <- .class_pct(classes, fr)
  } else {
    colors <- if (is.null(palette)) c("#f7fbff", "#6baed6", "#08306b") else palette
    classes <- .class_table(seq_len(256), colors = .palette(256, colors, TRUE))
  }
  fact <- max(1, ceiling(sqrt(ncell(r) / max_cells)))
  if (fact > 1) r <- aggregate(r, fact, fun = if (mode == "categorical") "modal" else "mean", na.rm = TRUE)
  # Always use a metre-based UTM CRS, including input CRSs in feet/degrees.
  b <- st_bbox(st_transform(st_as_sfc(st_bbox(c(xmin = xmin(r), ymin = ymin(r), xmax = xmax(r), ymax = ymax(r)), crs = st_crs(crs(r)))), 4326))
  target <- .utm_crs(mean(b[c("xmin", "xmax")]), mean(b[c("ymin", "ymax")]))
  if (st_crs(crs(r)) != st_crs(target))
    r <- project(r, target, method = if (mode == "categorical") "near" else "bilinear")
  if (!is.null(aoi)) r <- mask(r, vect(st_transform(aoi, crs(r))))
  if (mode == "continuous") {
    # Convert values to colour indices only AFTER continuous resampling.
    r <- if (diff(rng) == 0) terra::ifel(is.na(r), NA, 128) else
      clamp(round(1 + 255 * (r - rng[1]) / diff(rng)), 1, 256, values = TRUE)
  }
  pad <- max(1, ceiling(0.06 * max(ncol(r), nrow(r))))
  r <- extend(r, pad)
  list(kind = "raster", mode = mode, classes = classes, pct = pct, range = rng,
       r = r, extent = ext(r), hs = .hillshade(dem, r, z_exag, sun_altitude, sun_azimuth),
       crs = crs(r, describe = TRUE), crs_sf = st_crs(crs(r)), metric = "classified cells")
}
.hillshade <- function(dem, template, z_exag, altitude, azimuth) {
  if (is.null(dem)) return(NULL)
  d <- if (inherits(dem, "SpatRaster")) dem else rast(dem)
  if (nlyr(d) != 1L) stop("DEM must have one band.")
  d <- project(d, template, method = "bilinear") * z_exag
  h <- shade(terrain(d, "slope", unit = "radians"), terrain(d, "aspect", unit = "radians"),
             angle = altitude, direction = azimuth)
  if (!any(is.finite(values(h)))) return(NULL)
  h
}
.vector_model <- function(v, aoi, mode, field, classes, breaks, n_classes, palette,
                          symbol_color, symbol_label, point_size, line_width, size_range, stroke_color,
                          dem, max_cells, z_exag, sun_altitude, sun_azimuth) {
  if (is.na(st_crs(v))) stop("Vector has no defined CRS.")
  v <- v[!st_is_empty(v), , drop = FALSE]
  if (!nrow(v)) stop("Vector has no nonempty features.")
  typ <- unique(as.character(st_geometry_type(v)))
  kind <- if (all(typ %in% c("POINT", "MULTIPOINT"))) "point" else if (
    all(typ %in% c("LINESTRING", "MULTILINESTRING"))) "line" else if (
    all(typ %in% c("POLYGON", "MULTIPOLYGON"))) "polygon" else
    stop("Use a layer with one geometry family: points, lines or polygons.")
  b <- st_bbox(st_transform(if (is.null(aoi)) v else aoi, 4326))
  target <- .utm_crs(mean(b[c("xmin", "xmax")]), mean(b[c("ymin", "ymax")]))
  v <- st_transform(v, target)
  if (kind == "polygon") v <- st_make_valid(v)
  a <- if (is.null(aoi)) NULL else st_transform(aoi, target)
  if (!is.null(a)) {
    v <- suppressWarnings(st_intersection(v, st_union(st_geometry(a))))
    # Discard lower-dimensional boundary touches after clipping.
    v <- v[!st_is_empty(v) & st_dimension(v) == match(kind, c("point", "line", "polygon")) - 1L, , drop = FALSE]
  }
  if (!nrow(v)) stop("No vector features inside the AOI.")
  if (any(st_geometry_type(v) == "GEOMETRYCOLLECTION"))
    v <- suppressWarnings(st_collection_extract(v, switch(kind, point = "POINT", line = "LINESTRING", polygon = "POLYGON")))
  v <- v[!st_is_empty(v), , drop = FALSE]
  if (!nrow(v)) stop("No drawable vector features.")
  if (mode == "auto") mode <- if (is.null(field)) "single" else if (!is.null(breaks)) "graduated" else "categorical"
  if (mode != "graduated" && !is.null(breaks)) stop("breaks requires graduated symbology and a numeric field.")
  if (!mode %in% c("single", "categorical", "graduated")) stop("Vector symbology must be single, categorical or graduated.")
  if (mode != "single" && (is.null(field) || !field %in% names(st_drop_geometry(v))))
    stop("Select an existing attribute using field.")
  pct <- NULL
  if (mode == "single") {
    if (is.null(classes)) classes <- .class_table(1, if (is.null(symbol_label)) switch(kind, point = "Locations", line = "Lines", polygon = "Area") else symbol_label, symbol_color)
    classes <- .validate_classes(classes, classes$value)
    if (nrow(classes) != 1) stop("Single symbology requires exactly one class.")
    idx <- rep(1L, nrow(v))
  } else if (mode == "categorical") {
    vals <- as.character(v[[field]])
    # Missing attributes are omitted explicitly, not silently treated as a class.
    keep <- !is.na(vals)
    if (any(!keep)) warning(sum(!keep), " features with missing class attributes omitted.")
    v <- v[keep, , drop = FALSE]; vals <- vals[keep]
    if (!length(vals)) stop("No nonmissing category values.")
    obs <- sort(unique(vals))
    if (is.null(classes)) {
      if (length(obs) > 50) stop("More than 50 categories; group values before mapping.")
      classes <- .class_table(obs, colors = .palette(length(obs), palette))
    }
    classes <- .validate_classes(classes, obs)
    idx <- match(vals, as.character(classes$value))
    used <- sort(unique(idx))
    if (length(used) < nrow(classes)) {         # categories the AOI clips away stay out of the legend
      classes <- classes[used, , drop = FALSE]; rownames(classes) <- NULL
      idx <- match(idx, used)
    }
    weights <- if (kind == "polygon") as.numeric(st_area(v)) else rep(1, nrow(v))
    sums <- vapply(seq_len(nrow(classes)), function(i) sum(weights[idx == i]), numeric(1))
    pct <- if (sum(sums) > 0) 100 * sums / sum(sums) else rep(0, length(sums))
  } else {
    vals <- v[[field]]
    if (!is.numeric(vals)) stop("Graduated symbology requires a numeric attribute.")
    keep <- is.finite(vals)
    if (any(!keep)) warning(sum(!keep), " features with missing/nonfinite values omitted.")
    v <- v[keep, , drop = FALSE]; vals <- vals[keep]
    if (!length(vals)) stop("No finite graduated values.")
    if (is.null(breaks)) breaks <- if (min(vals) == max(vals)) c(min(vals), max(vals)) else seq(min(vals), max(vals), length.out = n_classes + 1L)
    if (!is.numeric(breaks) || length(breaks) < 2L || any(!is.finite(breaks)) ||
        (any(diff(breaks) <= 0) && !(length(breaks) == 2 && diff(breaks) == 0 && all(vals == breaks[1]))) ||
        min(vals) < breaks[1] || max(vals) > tail(breaks, 1)) stop("breaks must increase and cover all mapped values.")
    n <- length(breaks) - 1L
    idx <- if (n == 1L && diff(breaks) == 0) rep(1L, length(vals)) else cut(vals, breaks, include.lowest = TRUE, labels = FALSE)
    fmt <- function(x) format(x, digits = 7, trim = TRUE, scientific = FALSE)
    labels <- if (n == 1L && diff(breaks) == 0) fmt(breaks[1]) else
      paste0(ifelse(seq_len(n) == 1L, "[", "("), fmt(head(breaks, -1)), ", ", fmt(tail(breaks, -1)), "]")
    if (is.null(classes)) classes <- .class_table(seq_len(n), labels,
      if (kind == "polygon") .palette(n, palette, TRUE) else rep(symbol_color, n))
    classes <- .validate_classes(classes, seq_len(n))
    if (nrow(classes) != n) stop("Provide exactly one class for each graduated interval.")
    idx <- match(idx, as.numeric(as.character(classes$value)))
  }
  sizes <- rep(if (kind == "point") point_size else line_width, nrow(classes))
  if (mode == "graduated" && kind != "polygon") {
    sr <- if (is.null(size_range)) if (kind == "point") c(2, 6) else c(0.6, 4) else size_range
    if (length(sr) != 2L || any(!is.finite(sr)) || any(sr <= 0) || sr[1] > sr[2]) stop("size_range must contain two positive increasing sizes in mm.")
    n <- nrow(classes)
    sizes <- (if (n == 1L) mean(sr) else seq(sr[1], sr[2], length.out = n))[as.numeric(as.character(classes$value))]
  }
  if ("size" %in% names(classes) && kind != "polygon") sizes <- classes$size
  if (!is.numeric(sizes) || any(!is.finite(sizes) | sizes <= 0)) stop("Symbol sizes must be positive numbers in mm.")
  classes$size <- sizes
  b <- st_bbox(if (is.null(a)) v else a)
  # A lone point or a perfectly horizontal/vertical line still has an extent.
  span <- max(b["xmax"] - b["xmin"], b["ymax"] - b["ymin"], 1000)
  pad <- span * 0.06
  e <- ext(as.numeric(b["xmin"] - pad), as.numeric(b["xmax"] + pad), as.numeric(b["ymin"] - pad), as.numeric(b["ymax"] + pad))
  # Terrain is drawn later over the whole map frame (see .frame_relief), so the
  # relief does not stop at the edge of the vector data.
  bg <- NULL
  list(kind = kind, mode = mode, classes = classes, pct = pct, vector = v, idx = idx,
       extent = e, crs = data.frame(name = st_crs(v)$Name), crs_sf = st_crs(v), background = bg, dem = dem, stroke = stroke_color,
       metric = if (kind == "polygon") "feature area" else "feature count")
}

# Style options shared by every vector type. Anything missing or invalid falls back to the
# default, which reproduces the original look:
#   shape         point symbol: circle, square, diamond, triangle, triangle_down
#   fill_opacity  points and polygons, 0 to 1
#   outline       outline colour of points and polygons
#   outline_width outline width in mm (NA = original thin line, 0 = no outline)
#   line_opacity  lines, 0 to 1
#   dash          lines and polygon outlines: solid, dashed, dotted, dotdash
#   casing        colour of the line outline, casing_width its extra width in mm (0 = none)
.vector_style <- function(x = NULL, stroke = "#333333") {
  d <- list(shape = "circle", fill_opacity = 1, outline = stroke, outline_width = NA_real_,
            line_opacity = 1, dash = "solid", casing = "#FFFFFF", casing_width = 0)
  if (is.list(x)) for (k in intersect(names(x), names(d)))
    if (!is.null(x[[k]]) && length(x[[k]]) == 1L && !is.na(x[[k]])) d[[k]] <- x[[k]]
  ok_col <- function(cl) !inherits(try(grDevices::col2rgb(cl), silent = TRUE), "try-error")
  if (!ok_col(d$outline)) d$outline <- stroke
  if (!ok_col(d$casing)) d$casing <- "#FFFFFF"
  pchs <- c(circle = 21, square = 22, diamond = 23, triangle = 24, triangle_down = 25)
  if (!d$shape %in% names(pchs)) d$shape <- "circle"
  d$pch <- unname(pchs[d$shape])
  if (!d$dash %in% c("solid", "dashed", "dotted", "dotdash")) d$dash <- "solid"
  d$fill_opacity <- min(1, max(0, as.numeric(d$fill_opacity)))
  d$line_opacity <- min(1, max(0, as.numeric(d$line_opacity)))
  d$outline_width <- if (is.na(d$outline_width)) NA_real_ else min(3, max(0, as.numeric(d$outline_width)))
  d$casing_width <- min(3, max(0, as.numeric(d$casing_width)))
  d
}
.vs_fill <- function(vs, col) if (vs$fill_opacity >= 1) col else grDevices::adjustcolor(col, alpha.f = vs$fill_opacity)
.vs_line_col <- function(vs, col) if (vs$line_opacity >= 1) col else grDevices::adjustcolor(col, alpha.f = vs$line_opacity)
.vs_lwd <- function(vs, default) if (is.na(vs$outline_width)) default else max(vs$outline_width * 96 / 25.4, 0.01)
.vs_outline_col <- function(vs) if (!is.na(vs$outline_width) && vs$outline_width <= 0) NA else vs$outline
.vs_of <- function(L) if (is.null(L$vstyle)) .vector_style(NULL, if (is.null(L$stroke)) "#333333" else L$stroke) else L$vstyle
.vs_extra_h <- function(L) if (!is.null(L$vstyle) && identical(L$kind, "line")) 2 * L$vstyle$casing_width / 25.4 else 0

# Draw actual vector geometry, including multipart features and polygon holes.
# Native viewport coordinates are metres; symbol sizes remain physical mm.
.draw_vector <- function(L) {
  if (!is.null(L$background)) {
    bgm <- L$background
    if (isTRUE(L$bg_transparent)) {
      # grey relief becomes a black overlay so a basemap underneath shows through
      g <- col2rgb(bgm)[1, ] / 255
      bgm <- matrix(rgb(0, 0, 0, 1 - g), nrow = nrow(bgm), byrow = FALSE)
    }
    grid.raster(as.raster(bgm), width = unit(1, "npc"), height = unit(1, "npc"), interpolate = TRUE)
  }
  vs <- .vs_of(L)
  geoms <- st_geometry(L$vector)
  if (L$kind == "line" && vs$casing_width > 0) {
    # line outline: all casings first, so one casing never covers a neighbouring line
    for (i in seq_along(geoms)) {
      g <- geoms[[i]]; cl <- L$classes[L$idx[i], , drop = FALSE]
      parts <- if (class(g)[2] == "LINESTRING") list(g) else g
      for (xy in parts) grid.lines(unit(xy[, 1], "native"), unit(xy[, 2], "native"),
        gp = gpar(col = vs$casing, lwd = (cl$size + 2 * vs$casing_width) * 96 / 25.4,
                  lineend = "round", linejoin = "round"))
    }
  }
  for (i in seq_along(geoms)) {
    g <- geoms[[i]]; cl <- L$classes[L$idx[i], , drop = FALSE]
    type <- class(g)[2]
    if (type == "POINT" || type == "MULTIPOINT") {
      xy <- if (type == "POINT") matrix(as.numeric(g), nrow = 1) else g
      grid.points(unit(xy[, 1], "native"), unit(xy[, 2], "native"), pch = vs$pch,
        size = unit(cl$size, "mm"),
        gp = gpar(fill = .vs_fill(vs, cl$color), col = .vs_outline_col(vs), lwd = .vs_lwd(vs, 0.5)))
    } else if (type %in% c("LINESTRING", "MULTILINESTRING")) {
      parts <- if (type == "LINESTRING") list(g) else g
      for (xy in parts) grid.lines(unit(xy[, 1], "native"), unit(xy[, 2], "native"),
        gp = gpar(col = .vs_line_col(vs, cl$color), lwd = cl$size * 96 / 25.4, lty = vs$dash,
                  lineend = if (vs$dash == "solid") "round" else "butt", linejoin = "round"))
    } else if (type %in% c("POLYGON", "MULTIPOLYGON")) {
      polys <- if (type == "POLYGON") list(g) else g
      for (p in polys) {
        xy <- do.call(rbind, p)
        grid.path(unit(xy[, 1], "native"), unit(xy[, 2], "native"), id = rep(seq_along(p), vapply(p, nrow, integer(1))),
          rule = "evenodd",
          gp = gpar(fill = .vs_fill(vs, cl$color), col = .vs_outline_col(vs), lwd = .vs_lwd(vs, 0.6), lty = vs$dash))
      }
    } else stop("Unexpected geometry after clipping: ", type)
  }
  if (isTRUE(L$flow_arrows) && L$kind == "line") {
    for (i in seq_along(geoms)) {
      g <- geoms[[i]]; cl <- L$classes[L$idx[i], , drop = FALSE]
      parts <- if (class(g)[2] == "LINESTRING") list(g) else g
      for (xy in parts)
        .flow_heads(xy, cl$size, cl$color, L$in_per_m, L$arrow_spacing, isTRUE(L$flow_reverse))
    }
  }
}

.draw_symbol_legend <- function(L, title, x_right, y0, bw = 2.05, available_h = 5) {
  cl <- L$classes; n <- nrow(cl); fs <- 8.5
  vs <- .vs_of(L)
  rh <- if (L$kind %in% c("point", "line")) max(0.24, max(cl$size) / 25.4 + 0.09 + .vs_extra_h(L)) else 0.23
  labels <- lapply(cl$label, .wrap_text, width_in = bw - 0.62, fontsize = fs)
  heights <- vapply(labels, function(x) max(rh, length(x) * 0.15 + 0.08), numeric(1))
  title_lines <- .wrap_text(title, bw, 10.5)
  th <- length(title_lines) * 0.19 + 0.12
  if (sum(heights) + th > available_h) stop("Legend does not fit the map panel. Reduce classes or shorten labels.")
  xl <- x_right - bw; yy <- y0 + sum(heights)
  for (i in seq_len(n)) {
    cy <- yy - heights[i] / 2
    if (L$kind == "point") grid.points(unit(xl + 0.22, "in"), unit(cy, "in"), pch = vs$pch,
      size = unit(cl$size[i], "mm"),
      gp = gpar(fill = .vs_fill(vs, cl$color[i]), col = .vs_outline_col(vs), lwd = .vs_lwd(vs, 0.5))) else if (L$kind == "line") {
      xs <- unit(c(xl + 0.02, xl + 0.42), "in"); ys <- unit(rep(cy, 2), "in")
      if (vs$casing_width > 0)
        grid.lines(xs, ys, gp = gpar(col = vs$casing, lwd = (cl$size[i] + 2 * vs$casing_width) * 96 / 25.4, lineend = "round"))
      grid.lines(xs, ys, gp = gpar(col = .vs_line_col(vs, cl$color[i]), lwd = cl$size[i] * 96 / 25.4, lty = vs$dash,
                                   lineend = if (vs$dash == "solid") "round" else "butt"))
    } else if (L$kind == "polygon")
      grid.rect(unit(xl + 0.22, "in"), unit(cy, "in"), unit(0.24, "in"), unit(0.14, "in"),
        gp = gpar(fill = .vs_fill(vs, cl$color[i]), col = .vs_outline_col(vs), lwd = .vs_lwd(vs, 0.6), lty = vs$dash)) else
      grid.rect(unit(xl + 0.22, "in"), unit(cy, "in"), unit(0.24, "in"), unit(0.14, "in"),
        gp = gpar(fill = cl$color[i], col = NA, lwd = 0.6))
    lines <- labels[[i]]
    for (j in seq_along(lines)) grid.text(lines[j], unit(xl + 0.52, "in"), unit(cy + (length(lines) + 1 - 2*j)*0.075, "in"), just = "left", gp = gpar(fontsize = fs, col = "#222222"))
    yy <- yy - heights[i]
  }
  for (j in seq_along(title_lines)) grid.text(title_lines[j], unit(xl, "in"), unit(y0 + sum(heights) + th - j * 0.19 + 0.06, "in"), just = "left", gp = gpar(fontsize = 10.5, fontface = "bold", col = "#222222"))
}
.draw_ramp <- function(L, title, x_right, y0, bw = 1.95) {
  x <- x_right - bw; w <- bw - 0.1
  grid.raster(as.raster(matrix(L$classes$color, nrow = 1)), unit(x, "in"), unit(y0 + 0.3, "in"), width = unit(w, "in"), height = unit(0.17, "in"), just = "left", interpolate = TRUE)
  rr <- L$range
  if (diff(rr) == 0) {
    grid.rect(unit(x, "in"), unit(y0 + 0.3, "in"), unit(w, "in"), unit(0.17, "in"), just = "left", gp = gpar(fill = L$classes$color[128], col = NA))
    ticks <- rr[1]; pos <- 0.5
  } else { ticks <- seq(rr[1], rr[2], length.out = 3); pos <- c(0, 0.5, 1) }
  # round the labels to a sensible number of decimals for the size of the range
  dig <- if (diff(rr) == 0) 2 else max(0, 2 - ceiling(log10(abs(diff(rr)))))
  tick_txt <- formatC(round(ticks, dig), format = "f", digits = dig, big.mark = ",")
  for (i in seq_along(ticks)) grid.text(tick_txt[i], unit(x + pos[i]*w, "in"), unit(y0 + 0.09, "in"), just = if (pos[i] == 0) "left" else if (pos[i] == 1) "right" else "centre", gp = gpar(fontsize = 8))
  ls <- .wrap_text(title, bw, 10.5)
  for (i in seq_along(ls)) grid.text(ls[i], unit(x, "in"), unit(y0 + 0.49 + (length(ls)-i)*0.18, "in"), just = "left", gp = gpar(fontsize = 10.5, fontface = "bold"))
}
# Flexible chart rows for new layers. Long class labels wrap, rather than
# overlapping the percentage column. Original Shiroro chart stays unchanged.
.draw_wrapped_chart <- function(chart, L, title, x_right, y0, available_h, bw = 2.05, compact = FALSE) {
  cl <- L$classes; pct <- L$pct; n <- nrow(cl); fs <- 8.5
  xl <- x_right - bw
  metric_h <- if (L$kind == "raster") 0.04 else 0.18     # rasters have no "Share of ..." line
  labs <- lapply(cl$label, .wrap_text, width_in = if (chart == "doughnut") bw - 0.82 else bw - 0.10, fontsize = fs)
  heights <- vapply(labs, function(x) max(if (chart == "doughnut") 0.22 else 0.36,
      length(x) * 0.15 + (if (chart == "doughnut") 0.05 else 0.21)), numeric(1))
  tl <- .wrap_text(title, bw, 10.5)
  rows_top <- y0 + metric_h + sum(heights)
  ring_h <- if (chart == "doughnut") (if (compact) 1.08 else 1.48) else 0
  total_h <- metric_h + sum(heights) + ring_h + length(tl) * 0.19 + 0.13
  if (total_h > available_h) stop("Chart does not fit. Reduce classes, shorten labels, or use chart = 'symbols'.")
  yy <- rows_top
  for (i in seq_len(n)) {
    ls <- labs[[i]]
    if (chart == "doughnut") {
      cy <- yy - heights[i] / 2
      grid.rect(unit(xl + 0.065, "in"), unit(cy, "in"), unit(0.13, "in"), unit(0.13, "in"), gp = gpar(fill = cl$color[i], col = NA))
      for (j in seq_along(ls)) grid.text(ls[j], unit(xl + 0.22, "in"), unit(cy + (length(ls)+1-2*j)*0.075, "in"), just = "left", gp = gpar(fontsize = fs))
      grid.text(sprintf("%.1f%%", pct[i]), unit(x_right, "in"), unit(cy, "in"), just = "right", gp = gpar(fontsize = fs))
    } else {
      for (j in seq_along(ls)) grid.text(ls[j], unit(xl, "in"), unit(yy - 0.09 - (j-1)*0.15, "in"), just = "left", gp = gpar(fontsize = fs))
      by <- yy - heights[i] + 0.08
      if (pct[i] > 0) grid.rect(unit(xl, "in"), unit(by, "in"), unit((bw - 0.60)*pct[i]/max(pct), "in"), unit(0.10, "in"), just = "left", gp = gpar(fill = cl$color[i], col = NA))
      grid.text(sprintf("%.1f%%", pct[i]), unit(x_right, "in"), unit(by, "in"), just = "right", gp = gpar(fontsize = fs))
    }
    yy <- yy - heights[i]
  }
  if (chart == "doughnut") {
    cx <- xl + bw/2; cy <- rows_top + ring_h / 2
    ro <- if (compact) 0.44 else 0.60; ri <- if (compact) 0.24 else 0.33
    for (k in 1:5) {
      g <- (k-1)*0.012; ring <- .ring_xy(cx+0.025, cy-0.035, ro+g, ri-g, 0, 2*pi)
      grid.path(unit(ring$x, "in"), unit(ring$y, "in"), id = rep(1:2, each = length(ring$x)/2), rule = "evenodd", gp = gpar(fill = rgb(0,0,0,0.035), col = NA))
    }
    edges <- c(0, cumsum(pct/sum(pct)))*2*pi
    for (i in seq_len(n)) if (pct[i] > 0) {
      ring <- .ring_xy(cx, cy, ro, ri, edges[i], edges[i+1])
      grid.polygon(unit(ring$x, "in"), unit(ring$y, "in"), gp = gpar(fill = cl$color[i], col = "white", lwd = 1))
    }
  }
  tx <- if (chart == "doughnut") xl + bw / 2 else xl
  for (j in seq_along(tl)) grid.text(tl[j], unit(tx, "in"), unit(rows_top + ring_h + 0.12 + (length(tl)-j)*0.19, "in"), just = if (chart == "doughnut") "centre" else "left", gp = gpar(fontsize = 10.5, fontface = "bold"))
  if (L$kind != "raster")
    grid.text(paste("Share of", L$metric), unit(x_right, "in"), unit(y0, "in"), just = "right", gp = gpar(fontsize = 7, col = "#555555"))
}

.draw_adaptive_legend <- function(chart, L, title, x_right, y0, available_h, compact = FALSE) {
  if (chart == "flow") return(.draw_flow_legend(L, title, x_right, y0, available_h = available_h))
  if (chart == "symbols") return(.draw_symbol_legend(L, title, x_right, y0, available_h = available_h))
  if (chart == "ramp") {
    if (0.7 + 0.18 * length(.wrap_text(title, 1.95, 10.5)) > available_h) stop("Colour ramp does not fit the panel.")
    return(.draw_ramp(L, title, x_right, y0))
  }
  if (is.null(L$pct) || sum(L$pct) <= 0) stop("No positive class totals for the selected chart.")
  # (new layers are measured exactly by .draw_wrapped_chart; the fixed sums below are for the original LULC chart)
  if (nrow(L$classes) > 12 || (isTRUE(L$legacy) && ((chart == "bar" && nrow(L$classes)*0.36 + 0.45 > available_h) || (chart == "doughnut" && nrow(L$classes)*0.20 + 1.9 > available_h))))
    stop("Chart does not fit. Use fewer classes or chart = 'symbols'.")
  # The original LULC chart layout is unchanged. Vector charts identify their denominator.
  if (!isTRUE(L$legacy)) return(.draw_wrapped_chart(chart, L, title, x_right, y0, available_h, compact = compact))
  .draw_chart(chart, L$classes, L$pct, title, x_right, y0)
}

# ---- flow-size legend and direction arrows ----------------------------------
# For graduated LINE layers (e.g. river discharge): line width shows flow size,
# arrowheads show flow direction. Direction follows the line's vertex order
# (start -> end); set flow_reverse = TRUE if the lines were digitised upstream.

# Filled arrowhead as a polygon. (tx, ty) is the tip; (ux, uy) the unit
# direction; all lengths in the same units as the coordinates.
.head_xy <- function(tx, ty, ux, uy, len, halfw) {
  bx <- tx - ux * len; by <- ty - uy * len
  list(x = c(tx, bx - uy * halfw, bx + uy * halfw),
       y = c(ty, by + ux * halfw, by - ux * halfw))
}

.flow_legend_dims <- function(L, title, bw) {
  cl <- L$classes
  line_len <- 0.62
  rh <- pmax(0.27, cl$size / 25.4 + 0.13)
  labels <- lapply(cl$label, .wrap_text, width_in = bw - line_len - 0.20, fontsize = 8.5)
  heights <- pmax(rh, vapply(labels, function(x) length(x) * 0.15 + 0.08, numeric(1)))
  tl <- .wrap_text(title, bw, 10.5)
  list(labels = labels, heights = heights, tl = tl, line_len = line_len,
       th = length(tl) * 0.19 + 0.12, note_h = 0.22)
}

.draw_flow_legend <- function(L, title, x_right, y0, bw = 2.05, available_h = 5) {
  cl <- L$classes; n <- nrow(cl); fs <- 8.5
  d <- .flow_legend_dims(L, title, bw)
  if (sum(d$heights) + d$th + d$note_h > available_h)
    stop("Legend does not fit the map panel. Reduce classes or shorten labels.")
  xl <- x_right - bw
  yy <- y0 + d$note_h + sum(d$heights)
  for (i in seq_len(n)) {
    cy <- yy - d$heights[i] / 2
    w_in <- cl$size[i] / 25.4
    len <- max(0.11, 2.2 * w_in); hw <- 0.55 * len
    x0 <- xl + 0.02; x1 <- xl + 0.02 + d$line_len        # x1 = arrow tip
    grid.lines(unit(c(x0, x1 - 0.85 * len), "in"), unit(rep(cy, 2), "in"),
               gp = gpar(col = cl$color[i], lwd = cl$size[i] * 96 / 25.4, lineend = "butt"))
    hd <- .head_xy(x1, cy, 1, 0, len, hw)
    grid.polygon(unit(hd$x, "in"), unit(hd$y, "in"),
                 gp = gpar(fill = cl$color[i], col = cl$color[i], lwd = 0.5))
    lines <- d$labels[[i]]
    for (j in seq_along(lines))
      grid.text(lines[j], unit(xl + d$line_len + 0.12, "in"),
                unit(cy + (length(lines) + 1 - 2 * j) * 0.075, "in"),
                just = "left", gp = gpar(fontsize = fs, col = "#222222"))
    yy <- yy - d$heights[i]
  }
  for (j in seq_along(d$tl))
    grid.text(d$tl[j], unit(xl, "in"),
              unit(y0 + d$note_h + sum(d$heights) + d$th - j * 0.19 + 0.06, "in"),
              just = "left", gp = gpar(fontsize = 10.5, fontface = "bold", col = "#222222"))
  grid.text(if (isTRUE(L$flow_arrows)) "Line width = flow size; arrow = flow direction"
            else "Line width = flow size",
            unit(xl, "in"), unit(y0 + 0.06, "in"), just = "left",
            gp = gpar(fontsize = 7, col = "#555555"))
}

# Arrowheads along every line, evenly spaced; one per line if it is short.
.flow_heads <- function(xy, size_mm, color, in_per_m, spacing_in, reverse) {
  xy <- xy[, 1:2, drop = FALSE]
  if (nrow(xy) < 2) return(invisible(NULL))
  seg <- sqrt(diff(xy[, 1])^2 + diff(xy[, 2])^2)
  cum <- c(0, cumsum(seg)); total <- cum[length(cum)]
  if (total * in_per_m < 0.30) return(invisible(NULL))      # too short for an arrow
  k <- max(1, floor(total * in_per_m / spacing_in))
  len_in <- max(0.09, 2.2 * size_mm / 25.4)
  len <- len_in / in_per_m; hw <- 0.5 * len
  for (j in seq_len(k)) {
    d <- (j - 0.5) / k * total
    i <- findInterval(d, cum, all.inside = TRUE)
    if (seg[i] <= 0) next
    t <- (d - cum[i]) / seg[i]
    ux <- (xy[i + 1, 1] - xy[i, 1]) / seg[i]; uy <- (xy[i + 1, 2] - xy[i, 2]) / seg[i]
    if (reverse) { ux <- -ux; uy <- -uy }
    px <- xy[i, 1] + t * (xy[i + 1, 1] - xy[i, 1])
    py <- xy[i, 2] + t * (xy[i + 1, 2] - xy[i, 2])
    hd <- .head_xy(px + ux * len / 2, py + uy * len / 2, ux, uy, len, hw)
    grid.polygon(unit(hd$x, "native"), unit(hd$y, "native"),
                 gp = gpar(fill = color, col = "white", lwd = 0.4))
  }
}

# ---- layout rule: keep the map clear of the fixed furniture ------------------
# North arrow, Africa inset, scale bar and legend sit at fixed positions. For a
# wide or oddly shaped AOI the map could run underneath them, so the map is
# nudged, and if needed shrunk, until the DATA (not just its bounding box) is
# clear of all four.

# Height (inches) the legend/chart will need, matching the drawing functions.
.legend_height <- function(chart, L, title, bw = 2.05, compact = FALSE) {
  n <- nrow(L$classes)
  if (chart == "flow") {
    d <- .flow_legend_dims(L, title, bw)
    return(sum(d$heights) + d$th + d$note_h)
  }
  if (chart == "symbols") {
    cl <- L$classes
    rh <- if (L$kind %in% c("point", "line")) max(0.24, max(cl$size) / 25.4 + 0.09 + .vs_extra_h(L)) else 0.23
    labels <- lapply(cl$label, .wrap_text, width_in = bw - 0.62, fontsize = 8.5)
    heights <- vapply(labels, function(x) max(rh, length(x) * 0.15 + 0.08), numeric(1))
    return(sum(heights) + length(.wrap_text(title, bw, 10.5)) * 0.19 + 0.12)
  }
  if (chart == "ramp") return(0.7 + 0.18 * (length(.wrap_text(title, 1.95, 10.5)) - 1))
  if (isTRUE(L$legacy)) return(if (chart == "doughnut") n * 0.20 + 1.9 else n * 0.36 + 0.45)
  dn <- chart == "doughnut"
  labs <- lapply(L$classes$label, .wrap_text, width_in = if (dn) bw - 0.82 else bw - 0.10, fontsize = 8.5)
  heights <- vapply(labs, function(x) max(if (dn) 0.22 else 0.36,
                    length(x) * 0.15 + (if (dn) 0.05 else 0.21)), numeric(1))
  (if (L$kind == "raster") 0.04 else 0.18) + sum(heights) + (if (dn) (if (compact) 1.08 else 1.48) else 0) +
    length(.wrap_text(title, bw, 10.5)) * 0.19 + 0.13
}

# Coarse map of where the data is: offsets (metres) of occupied cells from the
# extent centre, plus the half cell size. Uses the AOI polygon when given.
.occupancy <- function(L, aoi = NULL, n = 70) {
  e <- L$extent
  w <- xmax(e) - xmin(e); h <- ymax(e) - ymin(e)
  tmpl <- rast(xmin = xmin(e), xmax = xmax(e), ymin = ymin(e), ymax = ymax(e),
               resolution = max(w, h) / n, crs = L$crs_sf$wkt)
  occ <- if (!is.null(aoi)) {
    rasterize(vect(st_transform(aoi, L$crs_sf)), tmpl, field = 1, touches = TRUE)
  } else if (L$kind == "raster") {
    fact <- max(1, floor(max(ncol(L$r), nrow(L$r)) / n))
    aggregate(ifel(is.na(L$r), 0, 1), fact, fun = "max")
  } else {
    rasterize(vect(L$vector), tmpl, field = 1, touches = TRUE)
  }
  v <- values(occ)[, 1]
  keep <- which(!is.na(v) & v > 0)
  if (!length(keep)) return(NULL)
  xy <- xyFromCell(occ, keep)
  list(dx = xy[, 1] - (xmin(e) + xmax(e)) / 2,
       dy = xy[, 2] - (ymin(e) + ymax(e)) / 2,
       half = max(res(occ)) / 2)
}

# rects: list of c(xmin, xmax, ymin, ymax) in frame inches (already padded).
# Returns list(s, cx, cy, moved) or NULL if no clear placement exists.
.solve_layout <- function(L, aoi, frame_w, map_h, rects, s0, edge = 0.10) {
  default <- list(s = s0, cx = frame_w / 2, cy = map_h / 2, moved = FALSE)
  occ <- tryCatch(.occupancy(L, aoi), error = function(e) NULL)
  if (is.null(occ)) return(default)
  hits <- function(s, cx, cy) {
    x <- cx + occ$dx * s; y <- cy + occ$dy * s; hh <- occ$half * s
    for (rc in rects)
      if (any(x + hh >= rc[1] & x - hh <= rc[2] & y + hh >= rc[3] & y - hh <= rc[4])) return(TRUE)
    FALSE
  }
  if (!hits(s0, default$cx, default$cy)) return(default)
  for (f in c(1, 0.94, 0.88, 0.82, 0.76, 0.70, 0.64, 0.58, 0.52)) {
    s <- f * s0; hh <- occ$half * s
    cx_lo <- edge - min(occ$dx) * s + hh; cx_hi <- frame_w - edge - max(occ$dx) * s - hh
    cy_lo <- edge - min(occ$dy) * s + hh; cy_hi <- map_h - edge - max(occ$dy) * s - hh
    if (cx_lo > cx_hi || cy_lo > cy_hi) next
    g <- expand.grid(cx = unique(c(seq(cx_lo, cx_hi, by = 0.2), cx_hi)),
                     cy = unique(c(seq(cy_lo, cy_hi, by = 0.2), cy_hi)))
    g <- g[order((g$cx - default$cx)^2 + (g$cy - default$cy)^2), ]
    for (i in seq_len(nrow(g)))
      if (!hits(s, g$cx[i], g$cy[i]))
        return(list(s = s, cx = g$cx[i], cy = g$cy[i], moved = TRUE))
  }
  NULL
}

# ---- terrain over the whole map frame (vector layers) --------------------------
# Builds the relief for exactly the area of the dotted frame, as a black overlay
# whose opacity follows the hillshade, so it sits over the basemap like a real
# terrain layer. Returns NULL (with a warning) if the DEM cannot be read.
.frame_relief <- function(dem, L, cx_in, cy_in, in_per_m, frame_w, frame_h,
                          z_exag, altitude, azimuth) {
  tryCatch({
    e <- L$extent
    mx <- (xmin(e) + xmax(e)) / 2; my <- (ymin(e) + ymax(e)) / 2
    tmpl <- rast(nrows = max(10, round(frame_h * 200)), ncols = max(10, round(frame_w * 200)),
                 xmin = mx - cx_in / in_per_m, xmax = mx + (frame_w - cx_in) / in_per_m,
                 ymin = my - cy_in / in_per_m, ymax = my + (frame_h - cy_in) / in_per_m,
                 crs = L$crs_sf$wkt)
    hs <- .hillshade(dem, tmpl, z_exag, altitude, azimuth)
    if (is.null(hs)) return(NULL)
    z <- values(hs)[, 1]; ok <- is.finite(z); mid <- median(z, na.rm = TRUE)
    z <- pmin(1, pmax(0.75, 0.96 + 0.5 * (z - mid)))
    z[!ok] <- 1   # no elevation data here: fully transparent
    matrix(rgb(0, 0, 0, 1 - z), nrow = nrow(tmpl), ncol = ncol(tmpl), byrow = TRUE)
  }, error = function(e) {
    warning("Terrain could not be drawn (", conditionMessage(e), "); drawing without it.",
            call. = FALSE)
    NULL
  })
}

# ---- online basemap -----------------------------------------------------------
# Fetches open map tiles (default: OpenStreetMap) for exactly the area of the
# map frame, converts them to a pale grey so they stay in the background, and
# returns a colour matrix plus the attribution text. Returns NULL (with a
# warning) when the tiles cannot be fetched, so the map is then drawn without
# a basemap.
.fetch_basemap <- function(L, cx_in, cy_in, in_per_m, frame_w, frame_h,
                           provider, zoom, cachedir, fade) {
  if (!requireNamespace("maptiles", quietly = TRUE)) {
    warning("Package 'maptiles' is not installed, so no basemap was drawn. ",
            "Run install.packages(\"maptiles\").", call. = FALSE)
    return(NULL)
  }
  old <- options(HTTPUserAgent = "CitiBIM-MapMaker/1.0 (R maptiles)")
  on.exit(options(old), add = TRUE)
  tryCatch({
    e <- L$extent
    mx <- (xmin(e) + xmax(e)) / 2
    my <- (ymin(e) + ymax(e)) / 2
    fr <- c(xmin = mx - cx_in / in_per_m, xmax = mx + (frame_w - cx_in) / in_per_m,
            ymin = my - cy_in / in_per_m, ymax = my + (frame_h - cy_in) / in_per_m)
    bb <- st_as_sfc(st_bbox(fr[c("xmin", "ymin", "xmax", "ymax")], crs = L$crs_sf))
    bb <- st_transform(bb, 4326)
    dir.create(cachedir, showWarnings = FALSE, recursive = TRUE)
    args <- list(x = bb, provider = provider, crop = FALSE, project = FALSE,
                 cachedir = cachedir, verbose = FALSE)
    if (!is.null(zoom)) args$zoom <- zoom
    tl <- do.call(maptiles::get_tiles, args)
    tmpl <- rast(nrows = max(10, round(frame_h * 150)), ncols = max(10, round(frame_w * 150)),
                 xmin = fr[["xmin"]], xmax = fr[["xmax"]], ymin = fr[["ymin"]], ymax = fr[["ymax"]],
                 crs = L$crs_sf$wkt)
    p <- terra::project(tl, tmpl, method = "bilinear")
    m <- terra::values(p)
    if (ncol(m) < 3) stop("tiles do not have colour bands")
    m <- m[, 1:3, drop = FALSE]
    if (max(m, na.rm = TRUE) > 1.5) m <- m / 255
    m[is.na(m)] <- 1
    lum <- 0.299 * m[, 1] + 0.587 * m[, 2] + 0.114 * m[, 3]
    shade <- 1 - (1 - lum) * fade            # greyscale, lightened toward white
    credit <- tryCatch(maptiles::get_credit(provider),
                       error = function(e) "\u00a9 OpenStreetMap contributors")
    list(img = matrix(grDevices::gray(pmin(1, pmax(0, shade))),
                      nrow = nrow(tmpl), ncol = ncol(tmpl), byrow = TRUE),
         credit = credit)
  }, error = function(e) {
    warning("Basemap unavailable (", conditionMessage(e), "); drawing the map without it.",
            call. = FALSE)
    NULL
  })
}

# ---- locator map: states and LGAs from GRID3 GeoJSON -------------------------------
# citibim_load_boundaries() reads the two boundary files once and standardises them.
# citibim_map(boundaries = <that object>, locator = list(...)) draws the top-right inset.

.or <- function(a, b) if (is.null(a) || !length(a)) b else a

# lower-case letters and digits only; the FCT spellings are treated as one name
.norm_key <- function(x) {
  k <- gsub("[^a-z0-9]", "", tolower(iconv(as.character(x), to = "ASCII//TRANSLIT")))
  k[k %in% c("fct", "fctabuja", "abuja", "abujafct", "federalcapitalterritory",
             "federalcapitalterritoryabuja")] <- "fct"
  k
}

.pick_col <- function(x, patterns) {
  nms <- setdiff(names(x), attr(x, "sf_column"))
  for (p in patterns) {
    hit <- nms[grepl(p, nms, ignore.case = TRUE)]
    if (length(hit)) return(hit[1])
  }
  NULL
}

.read_boundary <- function(src) {
  if (inherits(src, "sf")) return(src)
  if (!is.character(src) || length(src) != 1L)
    stop("A boundary source must be an sf object, a file path or a web address.")
  path <- src
  if (grepl("^https?://", src)) {
    path <- tempfile(fileext = ".geojson")
    old <- options(timeout = max(120, getOption("timeout")))
    on.exit(options(old), add = TRUE)
    utils::download.file(src, path, mode = "wb", quiet = TRUE)
  }
  st_read(path, quiet = TRUE)
}

# valid MULTIPOLYGONs in lon/lat; simplified only if the file is very detailed
.tidy_polys <- function(x, max_points = 300000) {
  if (is.na(st_crs(x))) st_crs(x) <- 4326 else x <- st_transform(x, 4326)
  x <- suppressWarnings(st_make_valid(x))
  g <- st_geometry(x)
  is_gc <- as.character(st_geometry_type(g)) == "GEOMETRYCOLLECTION"
  for (i in which(is_gc)) {
    part <- suppressWarnings(st_collection_extract(g[i], "POLYGON"))
    g[i] <- if (length(part)) st_union(part) else st_sfc(st_multipolygon(), crs = 4326)
  }
  g <- tryCatch(suppressWarnings(st_cast(g, "MULTIPOLYGON")),
                error = function(e) stop("The boundary file must contain polygons."))
  keep <- !st_is_empty(g)
  x <- x[keep, ]; g <- g[keep]
  tol <- 0.002
  while (nrow(st_coordinates(g)) > max_points && tol < 0.1) {
    g <- suppressWarnings(st_cast(st_simplify(g, dTolerance = tol, preserveTopology = TRUE), "MULTIPOLYGON"))
    tol <- tol * 2
  }
  st_geometry(x) <- g
  x
}

citibim_load_boundaries <- function(states, lgas = NULL, state_col = NULL, lga_col = NULL,
                                    lga_state_col = NULL, max_points = 300000) {
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)

  s <- .tidy_polys(.read_boundary(states), max_points)
  sc <- .or(state_col, .pick_col(s, c("^state_?name$", "^statename$", "^admin1_?name", "^adm1_?(en|name)",
                                      "^shape_?name$", "^name$", "^state$")))
  if (is.null(sc))
    stop("Could not find the state name column. Columns in the states file: ",
         paste(setdiff(names(s), attr(s, "sf_column")), collapse = ", "), ". Set STATE_COL.")
  st <- st_sf(state = trimws(as.character(s[[sc]])), key = .norm_key(s[[sc]]),
              geometry = st_geometry(s))
  if (anyDuplicated(st$key)) warning("Some state names appear twice in the states file.", call. = FALSE)
  out <- list(states = st, lgas = NULL)

  if (!is.null(lgas)) {
    l <- .tidy_polys(.read_boundary(lgas), max_points)
    lc <- .or(lga_col, .pick_col(l, c("^lga_?name(_x)?$", "^lganame", "^admin2_?name", "^adm2_?(en|name)",
                                      "^shape_?name$", "^name$", "^lga$")))
    if (is.null(lc))
      stop("Could not find the LGA name column. Columns in the LGA file: ",
           paste(setdiff(names(l), attr(l, "sf_column")), collapse = ", "), ". Set LGA_COL.")
    lsc <- .or(lga_state_col, .pick_col(l, c("^state_?name$", "^statename$", "^admin1_?name",
                                             "^adm1_?(en|name)", "^state$")))
    skey <- if (!is.null(lsc)) .norm_key(l[[lsc]]) else rep(NA_character_, nrow(l))
    m <- match(skey, st$key)
    if (anyNA(m)) {                       # no state column, or a name that does not match: use position
      todo <- which(is.na(m))
      pts <- suppressWarnings(st_point_on_surface(st_geometry(l)[todo]))
      hit <- st_intersects(pts, st)
      m[todo] <- vapply(hit, function(i) if (length(i)) i[1] else NA_integer_, 1L)
    }
    if (anyNA(m))
      warning(sum(is.na(m)), " LGAs could not be matched to a state and are left out of the locator map.",
              call. = FALSE)
    ok <- !is.na(m)
    lname <- trimws(as.character(l[[lc]]))[ok]
    out$lgas <- st_sf(id = seq_len(sum(ok)), lga = lname, state = st$state[m[ok]], skey = st$key[m[ok]],
                      label = paste0(lname, ", ", st$state[m[ok]]), geometry = st_geometry(l)[ok])
  }
  structure(out, class = "citibim_boundaries")
}

# choices for the dropdowns: state names, and LGA ids named "LGA, State"
citibim_boundary_choices <- function(bnd) {
  lg <- NULL
  if (!is.null(bnd$lgas)) {
    o <- order(bnd$lgas$label)
    lg <- stats::setNames(bnd$lgas$id[o], bnd$lgas$label[o])
  }
  list(states = sort(unique(bnd$states$state)), lgas = lg)
}

.locator_select <- function(bnd, loc) {
  level <- tolower(.or(loc$level, "state"))
  if (level == "state") {
    nm <- .or(loc$names, loc$states)
    if (is.null(nm)) return(NULL)
    k <- .norm_key(nm)
    hit <- bnd$states$key %in% k
    if (!any(hit)) { warning("None of the chosen states were found in the boundary file.", call. = FALSE); return(NULL) }
    if (any(!k %in% bnd$states$key))
      warning("Not found in the boundary file: ", paste(nm[!k %in% bnd$states$key], collapse = ", "), call. = FALSE)
    return(list(level = "state", sel_states = bnd$states[hit, ]))
  }
  if (is.null(bnd$lgas)) { warning("No LGA boundaries were loaded.", call. = FALSE); return(NULL) }
  lg <- bnd$lgas
  if (!is.null(loc$ids)) hit <- lg$id %in% as.integer(loc$ids) else {
    k <- .norm_key(.or(loc$names, loc$lgas))
    hit <- .norm_key(lg$lga) %in% k | .norm_key(lg$label) %in% k
    if (!is.null(loc$state)) hit <- hit & lg$skey %in% .norm_key(loc$state)
  }
  if (!any(hit)) { warning("None of the chosen LGAs were found in the boundary file.", call. = FALSE); return(NULL) }
  sel <- lg[hit, ]
  list(level = "lga", sel_lgas = sel,
       parent_states = bnd$states[bnd$states$key %in% sel$skey, ],
       ctx_lgas = lg[lg$skey %in% sel$skey, ])
}

# Works out which locator to show from the study area (an sf object or geometry, any CRS).
# If at least `lga_cover` of the area lies inside one LGA, that LGA is chosen. Otherwise (the area
# is bigger than an LGA, or spans several) the state(s) holding at least `state_min` of the area
# are chosen. Returns list(level, ids or names, text), or NULL if nothing can be decided.
citibim_detect_locator <- function(bnd, area, lga_cover = 0.90, state_min = 0.05) {
  if (!inherits(bnd, "citibim_boundaries") || is.null(area)) return(NULL)
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)

  a <- tryCatch({
    g <- suppressWarnings(st_make_valid(st_transform(st_geometry(area), 4326)))
    g <- g[!st_is_empty(g)]
    if (!length(g)) NULL else {
      g <- st_union(g)
      # points and lines have no area, so give them a thin buffer (about 100 m)
      if (!any(vapply(g, function(z) inherits(z, c("POLYGON", "MULTIPOLYGON")), TRUE)))
        g <- suppressWarnings(st_buffer(g, 0.001))
      g
    }
  }, error = function(e) NULL)
  if (is.null(a)) return(NULL)

  ea <- "EPSG:6933"                       # equal-area, so shares of area are fair
  area_of <- function(x) as.numeric(sum(st_area(st_transform(x, ea))))
  ta <- tryCatch(area_of(a), error = function(e) NA_real_)
  if (!is.finite(ta) || ta <= 0) return(NULL)
  # share of the study area that falls inside each polygon
  share <- function(polys) vapply(seq_along(polys), function(i) tryCatch({
    x <- suppressWarnings(st_intersection(polys[i], a))
    if (any(st_geometry_type(x) == "GEOMETRYCOLLECTION")) x <- st_collection_extract(x, "POLYGON")
    if (!length(x) || all(st_is_empty(x))) 0 else area_of(x) / ta
  }, error = function(e) 0), 0)

  if (!is.null(bnd$lgas)) {
    lg <- bnd$lgas
    k <- which(lengths(st_intersects(st_geometry(lg), a)) > 0)
    if (length(k)) {
      sh <- share(st_geometry(lg)[k])
      j <- which.max(sh)
      if (sh[j] >= lga_cover)
        return(list(level = "lga", ids = lg$id[k[j]], state = lg$state[k[j]],
                    text = paste0("The study area lies within ", lg$lga[k[j]], " LGA, ",
                                  lg$state[k[j]], " State.")))
    }
  }
  st <- bnd$states
  k <- which(lengths(st_intersects(st_geometry(st), a)) > 0)
  if (!length(k)) return(NULL)
  sh <- share(st_geometry(st)[k])
  keep <- sh >= state_min
  if (!any(keep)) keep <- sh == max(sh)
  nm <- st$state[k[keep]]
  list(level = "state", names = nm, state = nm,
       text = if (length(nm) == 1L) {
         if (is.null(bnd$lgas)) paste0("The study area lies in ", nm, " State.")
         else paste0("The study area is larger than one LGA or spans several, so ", nm, " State is shown.")
       } else paste0("The study area spans ", paste(nm, collapse = ", "), ", so these states are shown."))
}

# everything the drawing needs, including the box size (so the layout can reserve room).
# width_in is the width of the locator shape itself; the box adds room for the shadow.
.locator_prepare <- function(bnd, loc, width_in = 1.11, landscape = FALSE, sun_azimuth = 315) {
  if (is.null(loc) || is.null(bnd)) return(NULL)
  if (!inherits(bnd, "citibim_boundaries"))
    stop("boundaries must be made with citibim_load_boundaries().")
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)
  sel <- .locator_select(bnd, loc)
  if (is.null(sel)) return(NULL)

  view <- if (sel$level == "state") bnd$states else sel$parent_states
  bb <- st_bbox(view)
  crs <- sprintf("+proj=laea +lat_0=%.5f +lon_0=%.5f +datum=WGS84 +units=m +no_defs",
                 mean(bb[c("ymin", "ymax")]), mean(bb[c("xmin", "xmax")]))
  tf <- function(x) st_transform(st_geometry(x), crs)
  layers <- if (sel$level == "state") list(base = tf(bnd$states), high = tf(sel$sel_states)) else
    list(base = tf(sel$ctx_lgas), high = tf(sel$sel_lgas), outline = tf(sel$parent_states))
  sil <- layers[[if (sel$level == "state") "base" else "outline"]]   # silhouette that casts the shadow
  vb <- st_bbox(sil)
  dx <- vb[["xmax"]] - vb[["xmin"]]; dy <- vb[["ymax"]] - vb[["ymin"]]
  pad <- 0.03 * max(dx, dy)
  vb <- c(xmin = vb[["xmin"]] - pad, xmax = vb[["xmax"]] + pad, ymin = vb[["ymin"]] - pad, ymax = vb[["ymax"]] + pad)
  dx <- vb[["xmax"]] - vb[["xmin"]]; dy <- vb[["ymax"]] - vb[["ymin"]]

  # box = the shape plus room for the shadow, which falls to the lower right
  pad_l <- 0.05; pad_t <- 0.05; pad_r <- 0.13; pad_b <- 0.13
  s <- min(width_in / dx, (if (landscape) 0.89 else 1.19) / dy)       # inches per metre
  map_w <- dx * s; map_h <- dy * s
  w <- map_w + pad_l + pad_r; h <- map_h + pad_t + pad_b
  box <- c(xmin = vb[["xmin"]] - pad_l / s, xmax = vb[["xmax"]] + pad_r / s,
           ymin = vb[["ymin"]] - pad_b / s, ymax = vb[["ymax"]] + pad_t / s)

  # soft drop shadow: the silhouette, pushed away from the sun and blurred
  dpi_s <- 220
  nc <- max(8, round(w * dpi_s)); nr <- max(8, round(h * dpi_s))
  r0 <- terra::rast(xmin = box[["xmin"]], xmax = box[["xmax"]], ymin = box[["ymin"]], ymax = box[["ymax"]],
                    ncols = nc, nrows = nr, crs = crs)
  rr <- terra::rasterize(terra::vect(sf::st_sf(geometry = sil)), r0, field = 1, background = 0)
  m <- matrix(terra::values(rr)[, 1], nrow = nr, byrow = TRUE)
  off <- 0.035 * dpi_s
  dr <- round(off * cos(sun_azimuth * pi / 180)); dc <- round(-off * sin(sun_azimuth * pi / 180))
  sh <- .box_blur(.shift(m, dr, dc), max(1, round(0.03 * dpi_s)))
  alpha <- pmin(sh * 0.55, 0.9)
  shadow <- matrix(grDevices::rgb(0, 0, 0, alpha = as.vector(alpha)), nrow = nr)

  list(w = w, h = h, level = sel$level, layers = layers, box = box, shadow = shadow)
}

# polygons as grid paths: one path per feature, holes handled by the even-odd rule
.sfc_paths <- function(g) {
  g <- g[!st_is_empty(g)]
  if (!length(g)) return(NULL)
  g <- suppressWarnings(st_cast(g, "MULTIPOLYGON"))
  co <- st_coordinates(g)
  ring <- cumsum(c(TRUE, diff(co[, "L3"]) != 0 | diff(co[, "L2"]) != 0 | diff(co[, "L1"]) != 0))
  list(x = co[, "X"], y = co[, "Y"], id = ring, pid = co[, "L3"])
}
.draw_paths <- function(g, gp) {
  p <- .sfc_paths(g)
  if (is.null(p)) return(invisible(NULL))
  grid.path(p$x, p$y, id = p$id, pathId = p$pid, rule = "evenodd", default.units = "native", gp = gp)
}

.draw_locator <- function(P, x_right, y_top, just = c("right", "top")) {
  if (is.null(P)) return(invisible(NULL))
  # The viewport's native units are metres of the locator's own projection.
  pushViewport(viewport(x = unit(x_right, "in"), y = unit(y_top, "in"), width = unit(P$w, "in"),
                        height = unit(P$h, "in"), just = just,
                        xscale = c(P$box[["xmin"]], P$box[["xmax"]]), yscale = c(P$box[["ymin"]], P$box[["ymax"]])))
  grid.raster(P$shadow, x = unit(0.5, "npc"), y = unit(0.5, "npc"), width = unit(1, "npc"),
              height = unit(1, "npc"), interpolate = TRUE)
  if (P$level == "state") {
    .draw_paths(P$layers$base, gpar(fill = "white", col = "#9a9a9a", lwd = 0.4))
    .draw_paths(P$layers$high, gpar(fill = CITIBIM_BLUE, col = NA))
  } else {
    .draw_paths(P$layers$base, gpar(fill = "white", col = "#b5b5b5", lwd = 0.3))
    .draw_paths(P$layers$high, gpar(fill = CITIBIM_BLUE, col = NA))
    .draw_paths(P$layers$outline, gpar(fill = NA, col = "#555555", lwd = 0.9))
  }
  popViewport()
}

# ---- Africa locator: vector map from a hosted file, Nigeria highlighted ------------
# citibim_load_africa() reads the Africa polygons (country boundaries) once and
# finds Nigeria by itself: a name or ISO-code column that says "Nigeria"/"NGA",
# or, failing that, the polygon that contains a point in Nigeria. The result is
# drawn by the same code as the state locator, so the two insets match.
citibim_load_africa <- function(src, name_col = NULL, max_points = 300000) {
  old <- suppressMessages(sf::sf_use_s2(FALSE))
  on.exit(suppressMessages(sf::sf_use_s2(old)), add = TRUE)

  a <- .tidy_polys(.read_boundary(src), max_points)
  n <- nrow(a)
  props <- setdiff(names(a), attr(a, "sf_column"))
  is_txt <- vapply(props, function(p) is.character(a[[p]]) || is.factor(a[[p]]), logical(1))
  txt <- props[is_txt]

  nig <- rep(FALSE, n)
  for (cn in if (!is.null(name_col)) name_col else txt) {
    k <- .norm_key(a[[cn]])
    hit <- !is.na(k) & k %in% c("nigeria", "federalrepublicofnigeria", "nga", "ng")
    if (any(hit)) { nig <- hit; break }
  }
  if (!any(nig)) {                                  # fall back to position
    pt <- st_sfc(st_point(c(8.7, 9.1)), crs = 4326)
    nig <- lengths(st_intersects(st_geometry(a), pt)) > 0
  }
  if (!any(nig)) stop("Nigeria could not be found in the Africa file.")

  nm_col <- .or(name_col, .pick_col(a, c("^name$", "^name_?en$", "^admin$", "^country$", "^country_?na",
                                         "^sovereignt$", "^shape_?name$", "^cntry_?name$", "^name_?long$")))
  nm <- if (!is.null(nm_col)) trimws(as.character(a[[nm_col]])) else paste0("area", seq_len(n))
  key <- paste0("area", seq_len(n)); key[nig] <- "nigeria"
  structure(list(states = st_sf(state = nm, key = key, geometry = st_geometry(a)), lgas = NULL),
            class = "citibim_boundaries")
}

.africa_prepare <- function(af, width_in, landscape = FALSE, sun_azimuth = 315)
  .locator_prepare(af, list(level = "state", names = "nigeria"), width_in, landscape, sun_azimuth)

# ---- coordinate ticks in decimal degrees ------------------------------------------
# Short tick marks just outside the four edges of the map frame, with decimal-degree
# labels outside the frame too (no grid lines, nothing drawn over the map). The interval is chosen so labels stay at least about 1.25 inches
# apart; coord_interval overrides it (in degrees).

.grid_interval <- function(span_lon, span_lat, w_in, h_in, min_gap = 1.25) {
  cand <- c(0.005, 0.01, 0.02, 0.05, 0.1, 0.2, 0.25, 0.5, 1, 2, 5, 10, 20)
  n_w <- max(3, floor(w_in / min_gap) + 1); n_h <- max(3, floor(h_in / min_gap) + 1)
  ok <- floor(span_lon / cand) + 1 <= n_w & floor(span_lat / cand) + 1 <= n_h
  if (any(ok)) cand[which(ok)[1]] else cand[length(cand)]
}

.deg_label <- function(v, d, axis) {
  dec <- 0
  while (dec < 4 && abs(d * 10^dec - round(d * 10^dec)) > 1e-9) dec <- dec + 1
  hemi <- if (axis == "lon") ifelse(v >= 0, "E", "W") else ifelse(v >= 0, "N", "S")
  paste0(formatC(abs(v), format = "f", digits = dec), "\u00b0", hemi)
}

.draw_graticule <- function(L, cx_in, cy_in, in_per_m, frame_w, frame_h, interval = NULL,
                            label_sides = c("bottom", "left"), fs = 6.5, col = "#444444") {
  e <- L$extent
  xc <- (xmin(e) + xmax(e)) / 2; yc <- (ymin(e) + ymax(e)) / 2
  n <- 121
  sx <- seq(0, frame_w, length.out = n); sy <- seq(0, frame_h, length.out = n)
  pts <- rbind(data.frame(edge = "bottom", x = sx, y = 0),
               data.frame(edge = "top",    x = sx, y = frame_h),
               data.frame(edge = "left",   x = 0,  y = sy),
               data.frame(edge = "right",  x = frame_w, y = sy))
  # frame position (inches) -> map coordinates -> longitude / latitude
  X <- xc + (pts$x - cx_in) / in_per_m
  Y <- yc + (pts$y - cy_in) / in_per_m
  ll <- st_coordinates(st_transform(st_as_sf(data.frame(X = X, Y = Y), coords = c("X", "Y"),
                                             crs = L$crs_sf), 4326))
  if (anyNA(ll)) return(invisible(NULL))
  pts$lon <- ll[, 1]; pts$lat <- ll[, 2]
  d <- if (is.null(interval)) .grid_interval(diff(range(pts$lon)), diff(range(pts$lat)), frame_w, frame_h) else interval

  tick_len <- 0.05; off <- 0.13
  for (nm in c("bottom", "top", "left", "right")) {
    p <- pts[pts$edge == nm, ]
    along_x <- nm %in% c("bottom", "top")            # longitudes run along the top and bottom
    val <- if (along_x) p$lon else p$lat
    pos <- if (along_x) p$x else p$y
    t <- round(seq(ceiling(min(val) / d - 1e-9) * d, max(val), by = d), 8)
    if (!length(t)) next
    at <- stats::approx(val, pos, xout = t)$y
    keep <- !is.na(at) & at > 0.20 & at < (if (along_x) frame_w else frame_h) - 0.20
    t <- t[keep]; at <- at[keep]
    if (!length(at)) next
    seg <- switch(nm,
      bottom = list(at, 0, at, -tick_len),
      top    = list(at, frame_h, at, frame_h + tick_len),
      left   = list(0, at, -tick_len, at),
      right  = list(frame_w, at, frame_w + tick_len, at))
    grid.segments(unit(seg[[1]], "in"), unit(seg[[2]], "in"), unit(seg[[3]], "in"), unit(seg[[4]], "in"),
                  gp = gpar(col = col, lwd = 0.6))
    if (nm %in% label_sides) {
      lbl <- .deg_label(t, d, if (along_x) "lon" else "lat")
      if (along_x) {
        ly <- if (nm == "bottom") -off else frame_h + off
        grid.text(lbl, unit(at, "in"), unit(ly, "in"), gp = gpar(fontsize = fs, col = col))
      } else {
        lx <- if (nm == "left") -off else frame_w + off
        grid.text(lbl, unit(lx, "in"), unit(at, "in"), rot = 90, gp = gpar(fontsize = fs, col = col))
      }
    }
  }
  invisible(d)
}

# Area of interest style: fill colour and opacity, outline colour and width, and whether it
# is listed in the legend. Anything missing or invalid falls back to the default.
.aoi_style <- function(x = NULL) {
  d <- list(fill = "#FFFFFF", fill_opacity = 0, outline = "#444444", width = 0.9,
            legend = TRUE, label = "Area of interest")
  if (is.list(x)) for (k in intersect(names(x), names(d))) if (!is.null(x[[k]]) && length(x[[k]]) == 1L && !is.na(x[[k]])) d[[k]] <- x[[k]]
  ok_col <- function(cl) !inherits(try(grDevices::col2rgb(cl), silent = TRUE), "try-error")
  if (!ok_col(d$fill)) d$fill <- "#FFFFFF"
  if (!ok_col(d$outline)) d$outline <- "#444444"
  d$fill_opacity <- min(1, max(0, as.numeric(d$fill_opacity)))
  d$width <- min(8, max(0.1, as.numeric(d$width)))
  d$legend <- isTRUE(d$legend)
  d$label <- if (is.character(d$label) && nzchar(trimws(d$label))) trimws(d$label) else "Area of interest"
  d
}
.aoi_fill_col <- function(st) if (st$fill_opacity <= 0) NA else grDevices::adjustcolor(st$fill, alpha.f = st$fill_opacity)

# the area of interest, drawn over the data (inside the data viewport)
.draw_aoi_outline <- function(a, crs_sf, st = .aoi_style()) {
  if (is.null(a)) return(invisible(NULL))
  g <- tryCatch(st_geometry(st_transform(a, crs_sf)), error = function(e) NULL)
  if (!is.null(g)) .draw_paths(g, gpar(fill = .aoi_fill_col(st), col = st$outline, lwd = st$width))
}
# one legend row for the area of interest, same swatch size as the polygon legends
.aoi_legend_h <- 0.30
.draw_aoi_legend_row <- function(st, x_right, y0, bw = 2.05) {
  xl <- x_right - bw; cy <- y0 + .aoi_legend_h / 2 - 0.02
  grid.rect(unit(xl + 0.22, "in"), unit(cy, "in"), unit(0.24, "in"), unit(0.14, "in"),
            gp = gpar(fill = .aoi_fill_col(st), col = st$outline, lwd = max(0.6, st$width)))
  lines <- .wrap_text(st$label, bw - 0.62, 8.5)
  for (j in seq_along(lines))
    grid.text(lines[j], unit(xl + 0.52, "in"), unit(cy + (length(lines) + 1 - 2 * j) * 0.075, "in"),
              just = "left", gp = gpar(fontsize = 8.5, col = "#222222"))
}

# credits: join the parts, adding a full stop where one is missing
.join_credits <- function(parts) {
  parts <- trimws(parts[nzchar(trimws(parts))])
  if (!length(parts)) return("")
  parts <- ifelse(grepl("[.!?]$", parts), parts, paste0(parts, "."))
  paste(parts, collapse = " ")
}

# ---- main function ----------------------------------------------------------

citibim_map <- function(raster = NULL,
                        aoi = NULL,
                        dem = NULL,
                        classes = NULL,
                        title = "Map title",
                        subtitle = "",
                        author = "",
                        credits = "",
                        writeup = "",
                        legend_title = "Legend",
                        chart = "symbols",  # auto, symbols, doughnut, bar, flow, ramp
                        logo = "CitiBIM Logo blue.png",
                        out_file = "map.png",
                        page = c(8.27, 11.69),     # A4 portrait, inches
                        dpi = 200,
                        orientation = "portrait",  # portrait, landscape, or auto (landscape for wide AOIs)
                        max_cells = 2e6,           # raster size used for drawing
                        relief_strength = 1.6,
                        z_exag = 4,
                        sun_altitude = 40,
                        sun_azimuth = 315,
                        shadow = TRUE,             # soft drop shadow at the edges
                        shadow_strength = 0.6,
                        shadow_blur = 0.012,       # fraction of the map size
                        shadow_offset = 0.010,
                        frame_margin = 0.12,        # gap between page edge and dotted map frame, inches
                        inset = "Africa_inset.png",   # Africa PNG, bottom-left corner (NULL = none)
                        inset_width = 1.15,
                        boundaries = NULL,            # from citibim_load_boundaries()
                        locator = NULL,               # list(level = "state", names = c("Niger")) or list(level = "lga", ids = c(12))
                        locator_width = 1.11,         # width of the top-right locator shape, inches
                        boundary_credit = "Boundaries: GRID3 Nigeria (CIESIN, Columbia University)",
                        africa = NULL,                # from citibim_load_africa(): vector Africa inset, Nigeria highlighted
                        africa_credit = "",           # source of the Africa file, added to Credits when it is drawn
                        coord_ticks = TRUE,           # tick marks and decimal-degree labels on the map frame
                        coord_interval = NULL,        # degrees between ticks; NULL = chosen automatically
                        coord_labels = c("bottom", "left"),  # sides that get labels (ticks are on all four)
                        aoi_outline = "auto",         # draw the AOI: auto = on for vector layers, TRUE/FALSE to force
                        aoi_style = NULL,             # list(fill, fill_opacity, outline, width, legend, label); see .aoi_style()
                        fast = FALSE,                 # quick preview: shrink the raster before masking
                        asset = NULL, vector = NULL, layer = NULL,
                        symbology = "auto", field = NULL, breaks = NULL,
                        n_classes = 5L, palette = NULL, nodata = NULL,
                        class_breaks = NULL,         # raster: break values (n + 1) that group continuous cells into classes 1..n
                        symbol_color = CITIBIM_BLUE, symbol_label = NULL,
                        point_size = 3, line_width = 0.8, size_range = NULL,
                        stroke_color = "#333333",
                        vector_style = NULL,         # list(shape, fill_opacity, outline, outline_width, line_opacity, dash, casing, casing_width); see .vector_style()
                        basemap = "OpenStreetMap",   # open tile provider, NULL = no basemap
                        basemap_fade = 0.6,          # 0 = invisible, 1 = full grey strength
                        basemap_zoom = NULL,         # NULL = automatic; lower = fewer tiles
                        basemap_cache = file.path(tools::R_user_dir("citibim", "cache"), "tiles"),
                        flow_arrows = TRUE,         # chart = "flow": arrowheads on the lines
                        flow_reverse = FALSE,       # TRUE if lines were digitised upstream
                        arrow_spacing = 1.2,        # inches between arrowheads on long lines
                        auto_layout = TRUE) {       # nudge/shrink the map to clear the furniture

  chart <- match.arg(chart, c("auto", "symbols", "doughnut", "bar", "flow", "ramp"))
  mode <- match.arg(symbology, c("auto", "single", "categorical", "graduated", "continuous"))
  if (sum(!vapply(list(raster, asset, vector), is.null, logical(1))) != 1L)
    stop("Provide exactly one of asset, raster or vector.")
  if (length(max_cells) != 1L || !is.finite(max_cells) || max_cells < 100) stop("max_cells must be at least 100.")
  if (length(n_classes) != 1L || !is.finite(n_classes) || n_classes != as.integer(n_classes) || n_classes < 1 || n_classes > 50) stop("n_classes must be an integer from 1 to 50.")
  x <- if (!is.null(asset)) asset else if (!is.null(vector)) vector else raster
  if (!nzchar(trimws(writeup))) warning("No write-up supplied. Every CitiBIM map should have one.", call. = FALSE)
  a <- .read_aoi(aoi)
  obj <- .layer_input(x, layer)
  if (inherits(obj, "SpatRaster")) {
    if (!is.null(field) || !is.null(breaks)) stop("field and breaks are vector options.")
    # Preserve the existing Shiroro test and its original zero-as-NoData convention.
    legacy <- (is.character(x) && tolower(basename(x)) == "shiroro_lulc_2025.tif") ||
      (!is.null(classes) && identical(classes, citibim_lulc_classes()))
    L <- .raster_model(obj, a, mode, classes, palette, nodata, legacy,
                         max_cells, dem, z_exag, sun_altitude, sun_azimuth, fast, class_breaks)
    L$legacy <- legacy
  } else {
    if (!is.null(class_breaks)) stop("class_breaks is a raster option.")
    L <- .vector_model(obj, a, mode, field, classes, breaks, n_classes, palette,
                         symbol_color, symbol_label, point_size, line_width, size_range,
                         stroke_color, dem, max_cells, z_exag, sun_altitude, sun_azimuth)
    L$vstyle <- .vector_style(vector_style, stroke_color)
  }
  chart <- .legend_choice(chart, L$kind, L$mode, nrow(L$classes))

  orientation <- match.arg(orientation, c("portrait", "landscape", "auto"))
  if (orientation == "auto") {
    ex <- L$extent
    orientation <- if ((xmax(ex) - xmin(ex)) / (ymax(ex) - ymin(ex)) > 1.15) "landscape" else "portrait"
    page <- if (orientation == "landscape") sort(page, decreasing = TRUE) else sort(page)
  } else if (orientation == "landscape") page <- sort(page, decreasing = TRUE)
  landscape <- orientation == "landscape"
  if (landscape) {                                          # keep the legend area tall enough
    inset_width <- min(inset_width, 0.95)
    locator_width <- min(locator_width, 0.86)
  }
  draw_outline <- !is.null(a) && (if (identical(aoi_outline, "auto")) L$kind != "raster" else isTRUE(aoi_outline))
  aoi_st <- .aoi_style(aoi_style)
  aoi_h <- if (draw_outline && aoi_st$legend) .aoi_legend_h else 0   # legend row for the AOI, under the legend

  pw <- page[1]; ph <- page[2]
  margin <- if (landscape) 0.40 else 0.45
  header_h <- if (landscape) 0.95 else 1.05
  footer_h <- if (landscape) 1.45 else 2.55              # slim footer on landscape pages
  # The frame sits clear of the header and footer rules. Sides that carry coordinate
  # labels get extra room outside the frame for the ticks and labels.
  lab_sides <- if (isTRUE(coord_ticks)) coord_labels else character(0)
  lab_pad <- 0.20                                  # room for ticks + labels, inches
  gap_v <- 0.12                                    # gap between frame and header / footer rule
  frame_x0 <- frame_x1 <- frame_margin + (if (any(c("left", "right") %in% lab_sides)) lab_pad else 0)  # kept symmetric
  frame_y0 <- margin + footer_h + gap_v + (if ("bottom" %in% lab_sides) lab_pad else 0)
  frame_y1 <- ph - margin - header_h - gap_v - (if ("top" %in% lab_sides) lab_pad else 0)
  map_h <- frame_y1 - frame_y0                     # height of the dotted frame
  map_w <- pw - 2 * margin                 # header and footer width
  frame_w <- pw - frame_x0 - frame_x1      # width of the dotted map frame

  ext_r <- L$extent
  W_m <- ext_r$xmax - ext_r$xmin
  H_m <- ext_r$ymax - ext_r$ymin
  # Every layer type uses the whole frame (legend, scale bar and inset sit over
  # the empty corners, as on the land cover map).
  reserve <- 0
  content_w <- frame_w - reserve
  if (content_w <= 0 || map_h <= 0) stop("Page too small for the map and legend.")
  content_h <- if (reserve == 0) map_h else map_h - 1.35
  if (content_h <= 0) stop("Page too short for the north arrow and map.")
  s0 <- min(content_w / W_m, content_h / H_m)
  PA <- NULL                                  # vector Africa inset; falls back to the PNG if unavailable
  if (!is.null(africa))
    PA <- tryCatch(.africa_prepare(africa, inset_width, landscape, sun_azimuth),
                   error = function(e) {
                     warning("The Africa map could not be drawn (", conditionMessage(e),
                             "); using the PNG inset instead.", call. = FALSE)
                     NULL })
  png_inset <- is.null(PA) && !is.null(inset) && file.exists(inset)
  inset_w <- if (!is.null(PA)) PA$w else inset_width
  inset_h <- if (!is.null(PA)) PA$h else if (png_inset) {
    im <- readPNG(inset); inset_width * dim(im)[1] / dim(im)[2]
  } else 0
  P <- .locator_prepare(boundaries, locator, locator_width, landscape, sun_azimuth)
  loc_h <- if (is.null(P)) 0 else P$h
  # Layout rule: keep the data clear of the fixed north arrow, inset, scale bar
  # and legend. Default placement is centred; only moves the map if needed.
  cx_in <- content_w / 2
  cy_in <- map_h / 2 - (if (reserve == 0) 0 else 0.425)
  in_per_m <- s0
  sb0 <- .scale_bar_spec(s0)                     # widest the scale bar can be on this page
  bar_w0 <- sb0$width
  # Locator and legend share the right-hand side. Preference order: (1) locator top right with a
  # full-size legend, (2) a smaller doughnut ring, (3) the locator beside the Africa inset at the
  # bottom left, with the full ring, (4) the smaller ring there too.
  loc_bl <- FALSE; compact <- FALSE
  loc_x <- if (inset_h > 0) 0.18 + inset_w + 0.12 else 0.18
  fits <- function(cmp, avail) {
    h <- tryCatch(.legend_height(chart, L, legend_title, compact = cmp), error = function(e) NA_real_)
    is.na(h) || h <= avail
  }
  avail_top <- map_h - 0.75 - aoi_h - loc_h - 0.25
  avail_bl  <- map_h - 0.75 - aoi_h - 0.25
  if (!fits(FALSE, avail_top)) {
    if (chart == "doughnut" && fits(TRUE, avail_top)) {
      compact <- TRUE
    } else if (loc_h > 0 && loc_x + P$w < frame_w - 2.5) {
      loc_bl <- TRUE
      if (chart == "doughnut" && !fits(FALSE, avail_bl) && fits(TRUE, avail_bl)) compact <- TRUE
      message("The locator map was moved next to the Africa inset to make room for the legend.")
    } else if (chart == "doughnut" && loc_h == 0 && fits(TRUE, avail_bl)) compact <- TRUE
  }
  if (isTRUE(auto_layout) && reserve == 0) {
    legend_h <- .legend_height(chart, L, legend_title, compact = compact)
    pad <- 0.08
    rects <- list(
      c(0.15 - pad, 0.80 + pad, map_h - 1.12 - pad, map_h - 0.12 + pad),                       # north arrow
      c(frame_w - 0.25 - max(bar_w0, 1.0) - 0.05 - pad, frame_w - 0.20 + pad, 0.10 - pad, 0.70 + pad),   # scale bar and ratio
      c(frame_w - 0.25 - 2.05 - pad, frame_w - 0.20 + pad, 0.70, 0.75 + aoi_h + legend_h + 0.10 + pad) # legend (+ AOI row)
    )
    if (inset_h > 0) rects[[length(rects) + 1]] <- c(0.18 - pad, 0.18 + inset_w + pad,
                                                      0.10 - pad, 0.10 + inset_h + pad)       # Africa image, bottom-left
    if (loc_h > 0) rects[[length(rects) + 1]] <- if (loc_bl)
      c(loc_x - pad, loc_x + P$w + pad, 0.10 - pad, 0.10 + loc_h + pad)                              # locator, bottom left
    else c(frame_w - 0.09 - P$w - pad, frame_w - 0.09 + pad, map_h - 0.11 - loc_h - pad, map_h - 0.11 + pad)  # locator, top right
    lay <- .solve_layout(L, a, frame_w, map_h, rects, s0)
    if (is.null(lay)) {
      warning("This map is too large or too wide to clear the north arrow, inset, legend ",
              "and scale bar, even when scaled down. Shorten the legend or use fewer classes.",
              call. = FALSE)
    } else {
      if (lay$moved)
        message(sprintf("Layout adjusted: map scaled to %.0f%% and moved to clear the north arrow, inset, legend and scale bar.",
                        100 * lay$s / s0))
      in_per_m <- lay$s; cx_in <- lay$cx; cy_in <- lay$cy
    }
  }
  img_w <- W_m * in_per_m
  img_h <- H_m * in_per_m
  L$in_per_m <- in_per_m
  L$flow_arrows <- chart == "flow" && L$kind == "line" && isTRUE(flow_arrows)
  L$flow_reverse <- flow_reverse
  L$arrow_spacing <- arrow_spacing

  # online basemap covering the whole map frame (NULL if off or unavailable)
  bm <- NULL
  if (!is.null(basemap)) {
    bm <- .fetch_basemap(L, cx_in = cx_in,
                         cy_in = cy_in,
                         in_per_m = in_per_m, frame_w = frame_w, frame_h = map_h,
                         provider = basemap, zoom = basemap_zoom,
                         cachedir = basemap_cache, fade = basemap_fade)
  }
  L$bg_transparent <- !is.null(bm)
  relief <- NULL
  if (L$kind != "raster" && !is.null(L$dem))
    relief <- .frame_relief(L$dem, L, cx_in = cx_in, cy_in = cy_in, in_per_m = in_per_m,
                            frame_w = frame_w, frame_h = map_h,
                            z_exag = z_exag, altitude = sun_altitude, azimuth = sun_azimuth)
  if (L$kind == "raster")
    img <- .compose_image(L$r, L$hs, L$classes, relief_strength, shadow,
                          shadow_strength, shadow_blur, shadow_offset, sun_azimuth,
                          transparent_outside = !is.null(bm))
  credits_txt <- .join_credits(c(credits,
                                 if (!is.null(P) && nzchar(boundary_credit)) boundary_credit,
                                 if (!is.null(PA) && nzchar(africa_credit)) africa_credit,
                                 if (!is.null(bm)) paste0("Basemap: ", gsub("\u00a9 ", "\u00a9\u00a0", bm$credit, fixed = TRUE))))

  ext_f <- tolower(tools::file_ext(out_file))
  if (!ext_f %in% c("png", "pdf")) stop("out_file must end in .png or .pdf.")
  if (ext_f == "pdf") pdf(out_file, width = pw, height = ph) else
    png(out_file, width = pw, height = ph, units = "in", res = dpi)
  on.exit(dev.off(), add = TRUE)

  grid.newpage()
  panel <- function(x, y, w, h) viewport(unit(x, "in"), unit(y, "in"), unit(w, "in"),
                                         unit(h, "in"), just = c("left", "bottom"))

  # header: title, subtitle, logo
  pushViewport(panel(margin, ph - margin - header_h, map_w, header_h))
  grid.text(title, x = unit(0, "in"), y = unit(header_h - 0.38, "in"), just = "left",
            gp = gpar(fontsize = 24, fontface = "bold", col = CITIBIM_BLUE))
  if (nzchar(subtitle))
    grid.text(subtitle, x = unit(0, "in"), y = unit(header_h - 0.72, "in"), just = "left",
              gp = gpar(fontsize = 12, col = "#444444"))
  lg <- readPNG(logo)
  lg_h <- 0.62; lg_w <- lg_h * ncol(lg[, , 1]) / nrow(lg[, , 1])
  grid.raster(lg, x = unit(map_w, "in"), y = unit(header_h - 0.05, "in"),
              width = unit(lg_w, "in"), height = unit(lg_h, "in"), just = c("right", "top"))
  grid.lines(unit(c(0, map_w), "in"), unit(c(0.02, 0.02), "in"),
             gp = gpar(col = CITIBIM_BLUE, lwd = 2))
  popViewport()

  # map panel: dotted grey frame, map centred inside, fixed north arrow
  # (top-left), fixed scale bar (bottom-right) and legend above the scale bar
  pushViewport(panel(frame_x0, frame_y0, frame_w, map_h))
  pushViewport(viewport(clip = "on"))      # map layers must not spill outside the frame
  if (!is.null(bm))
    grid.raster(as.raster(bm$img), width = unit(1, "npc"), height = unit(1, "npc"),
                interpolate = TRUE)
  if (!is.null(relief))
    grid.raster(as.raster(relief), width = unit(1, "npc"), height = unit(1, "npc"),
                interpolate = TRUE)
  pushViewport(viewport(x = unit(cx_in, "in"), y = unit(cy_in, "in"),
                        width = unit(img_w, "in"), height = unit(img_h, "in"),
                        xscale = c(ext_r$xmin, ext_r$xmax), yscale = c(ext_r$ymin, ext_r$ymax), clip = "on"))
  if (L$kind == "raster") grid.raster(as.raster(img), width = unit(1, "npc"), height = unit(1, "npc"),
              interpolate = FALSE) else .draw_vector(L)
  if (draw_outline) .draw_aoi_outline(a, L$crs_sf, aoi_st)
  popViewport()
  popViewport()
  # frame is drawn after the map image so the image cannot paint over its edges
  grid.rect(gp = gpar(col = "#8c8c8c", fill = NA, lty = "dotted", lwd = 1))
  if (isTRUE(coord_ticks))
    tryCatch(.draw_graticule(L, cx_in, cy_in, in_per_m, frame_w, map_h, coord_interval, coord_labels),
             error = function(e) warning("Coordinate ticks skipped: ", conditionMessage(e), call. = FALSE))
  sb <- .scale_bar_spec(in_per_m, max_in = bar_w0)   # never wider than the space reserved for it
  .draw_north_arrow(0.45, map_h - 0.75)
  .draw_scale_bar(frame_w - 0.25 - sb$width, 0.25, sb, in_per_m)
  if (aoi_h > 0) .draw_aoi_legend_row(aoi_st, frame_w - 0.25, 0.75)
  .draw_adaptive_legend(chart, L, legend_title, frame_w - 0.25, 0.75 + aoi_h,
                        if (loc_bl) avail_bl else avail_top, compact = compact)
  if (!is.null(PA)) .draw_locator(PA, 0.18, 0.10, just = c("left", "bottom")) else
    .draw_africa_inset(inset, 0.18, 0.10, inset_width)
  if (loc_bl) .draw_locator(P, loc_x, 0.10, just = c("left", "bottom")) else
    .draw_locator(P, frame_w - 0.09, map_h - 0.11)
  popViewport()

  # footer: write-up (left), details (right)
  pushViewport(panel(margin, margin, map_w, footer_h))
  grid.lines(unit(c(0, map_w), "in"), unit(c(footer_h - 0.05, footer_h - 0.05), "in"),
             gp = gpar(col = CITIBIM_BLUE, lwd = 1))
  col_w <- map_w * (if (landscape) 0.50 else 0.60); gutter <- 0.3; right_w <- map_w - col_w - gutter
  grid.text("About this map", unit(0, "in"), unit(footer_h - 0.30, "in"), just = "left",
            gp = gpar(fontsize = 11, fontface = "bold", col = CITIBIM_BLUE))
  lines <- .wrap_text(writeup, col_w, 9)
  for (i in seq_along(lines))
    grid.text(lines[i], unit(0, "in"), unit(footer_h - 0.55 - (i - 1) * 0.17, "in"),
              just = "left", gp = gpar(fontsize = 9, col = "#222222"))

  rx <- col_w + gutter
  yy <- footer_h - 0.30
  field <- function(lbl, val) {
    grid.text(lbl, unit(rx, "in"), unit(yy, "in"), just = "left",
              gp = gpar(fontsize = 9, fontface = "bold", col = CITIBIM_BLUE))
    yy <<- yy - 0.20
    for (ln in .wrap_text(val, right_w, 9)) {
      grid.text(ln, unit(rx, "in"), unit(yy, "in"), just = "left",
                gp = gpar(fontsize = 9, col = "#222222"))
      yy <<- yy - 0.17
    }
    yy <<- yy - 0.10
  }
  if (landscape) {
    # two columns of details: Author + Credits, then Projection + Date
    col2 <- (map_w - col_w - gutter) / 2
    right_w <- col2 - 0.15
    if (nzchar(author))  field("Author", author)
    if (nzchar(credits_txt)) field("Credits", credits_txt)
    rx <- rx + col2; yy <- footer_h - 0.30
    field("Projection", L$crs$name[1])
    field("Date", format(Sys.Date(), "%d %B %Y"))
  } else {
    if (nzchar(author))  field("Author", author)
    if (nzchar(credits_txt)) field("Credits", credits_txt)
    field("Projection", L$crs$name[1])
    field("Date", format(Sys.Date(), "%d %B %Y"))
  }
  grid.text(paste0("\u00a9 ", format(Sys.Date(), "%Y"), " CitiBIM Nigeria Limited"),
            unit(map_w, "in"), unit(0.02, "in"), just = c("right", "bottom"),
            gp = gpar(fontsize = 8, col = "#666666"))
  popViewport()

  invisible(out_file)
}
