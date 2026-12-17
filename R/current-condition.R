utils::globalVariables(c("current", "hi", "lo", "mid", "position"))

#' The urban mask of the current condition
#'
#' The urban mask of the current condition: NA where `LandTypeCC_reporting` (`ccrep`) is urban (class 17 of the 2020
#' Land Cover of Canada), 1 elsewhere; NULL without the layer, of which InitMulti() warns. InitMulti() masks the year-0
#' maps by it, and the bc event its year-0 seral map (see mask_cc()).
#'
#' @param ccrep A raster of the reporting land cover of the current condition, or `NULL`.
#' @return A SpatRaster, or `NULL`.
#'
#' @export
urban_mask <- function(ccrep) {
  if (is.null(ccrep)) {
    return(NULL)
  }
  terra::ifel(ccrep == 17L, NA, 1L)
}

#' Mask a current-condition raster by the urban mask
#'
#' Mask a year-0 current-condition raster by `urbanMask` (NA where urban) and write it under
#' `ccDir`, returning the new path. Returns the ORIGINAL path unchanged if the source is missing or
#' the geometries do not line up, so a grid mismatch degrades to "uncorrected" loudly rather than
#' producing a silently wrong current-condition value.
#' 
#' The copy keeps the source's `<rep>/<prefix>_year<YYYY>.tif` tail (`<ccDir>/rep01/vegTypeMap_year0000.tif`):
#' nrvtools labels every per-map result from that path and errors on anything else, so the
#' `_cc/cc_vegTypeMap.tif` name this used to write stopped the lm/pm summaries the first time the
#' correction actually ran.
#'
#' @param f The year-0 current-condition raster file.
#' @param urbanMask The urban mask, from [urban_mask()].
#' @param ccDir The folder the masked copy goes under.
#' @return The path of the masked copy, or `f` itself where it could not be made.
#'
#' @export
mask_cc <- function(f, urbanMask, ccDir) {
  if (!file.exists(f)) return(f)
  outFile <- file.path(ccDir, basename(dirname(f)), basename(f))
  dir.create(dirname(outFile), recursive = TRUE, showWarnings = FALSE)
  r <- terra::rast(f)
  if (!isTRUE(terra::compareGeom(r, urbanMask, stopOnError = FALSE))) {
    warning("NRV_summary: current-condition layer does not match ", basename(f),
            "; leaving it uncorrected (urban will count as forest).", call. = FALSE)
    return(f)
  }
  terra::mask(r, urbanMask, filename = outFile, overwrite = TRUE,
              wopt = list(datatype = terra::datatype(r)))
  outFile
}

#' Crop polygons to the study area
#'
#' Clip reporting polygons to the study area.
#' 
#' terra::crop(), NOT sf::st_crop(): st_crop() clips to the study area's BOUNDING BOX, so for a
#' non-rectangular study area it keeps polygon area lying outside it. Clipping ANSR by the
#' WF_Hinton FMA gives 15,428 km2 / 23 features by bbox versus 9,594 km2 / 22 by geometry -- a 61\%
#' overstatement that every per-reporting-polygon metric would inherit. terra::crop() intersects
#' GEOMETRY, and as a side benefit does not emit sf's "attribute variables are assumed to be
#' spatially constant" warning (138 per summaries run); the attributes here are labels (Name), so
#' there was never anything to re-apportion.
#' 
#' Returns sf: callers index the result as a data frame (`rptPoly[[col]]`, `rptPoly[cond, ]`), and
#' `[[` on a SpatVector returns a one-column data.frame rather than a vector.
#'
#' @param x Polygons (an sf or SpatVector) to crop.
#' @param y The study area (a SpatVector or sf).
#' @return An sf object.
#'
#' @export
crop_to_study_area <- function(x, y) {
  ## vect() errors on SpatVector input, so only convert what is not already one.
  xv <- if (inherits(x, "SpatVector")) x else terra::vect(x)
  yv <- if (inherits(y, "SpatVector")) y else terra::vect(y)
  ## a CRS mismatch makes terra::crop() return an empty SpatVector rather than erroring, which
  ## downstream reads as "this layer has no polygons in the study area" -- reproject instead.
  if (!terra::same.crs(xv, yv)) {
    yv <- terra::project(yv, terra::crs(xv))
  }
  sf::st_as_sf(terra::crop(xv, yv))
}

#' The NRV range of each polygon and metric
#'
#' The NRV range of each poly x metric: smallest min, largest max and median of the mean, over the times of
#' `period` (the NRV years); NAs are ignored, so one all-NA year does not blank a range, and a poly x metric with
#' no value in the period has none. `env` has poly, metric, time, mean, min and max.
#'
#' @param env Envelope rows: poly, metric, time, mean, min, max.
#' @param period The NRV years.
#' @noRd
nrv_range <- function(env, period) {
  env <- env[env$time >= min(period) & env$time <= max(period), , drop = FALSE]
  env <- env[!(is.na(env$min) & is.na(env$max) & is.na(env$mean)), , drop = FALSE]
  if (!nrow(env)) {
    return(data.frame(poly = character(0), metric = character(0), lo = numeric(0), hi = numeric(0),
                      mid = numeric(0)))
  }
  byMetric <- split(env, paste(env$poly, env$metric, sep = "\r"))
  out <- do.call(rbind, lapply(byMetric, function(e) {
    data.frame(poly = e$poly[1L], metric = e$metric[1L], lo = min(e$min, na.rm = TRUE),
               hi = max(e$max, na.rm = TRUE), mid = stats::median(e$mean, na.rm = TRUE))
  }))
  rownames(out) <- NULL
  out
}

#' The current condition against the NRV range
#'
#' The current condition against the NRV, one row per poly x metric: the NRV range (lo, hi) and middle (mid) of
#' `nrv_range()`, the current condition (`current`, the mean of `cc`: poly, metric, mean) and where it falls:
#' "inside", "above" or "below" the range.
#'
#' @param env Envelope rows: poly, metric, time, mean, min, max.
#' @param cc Current-condition rows: poly, metric, mean.
#' @param period The NRV years.
#' @return A data frame, one row per poly and metric.
#'
#' @export
nrv_comparison <- function(env, cc, period) {
  nrv <- nrv_range(env, period)
  cc <- cc[is.finite(cc$mean), c("poly", "metric", "mean"), drop = FALSE]
  nrv <- merge(nrv, stats::setNames(cc, c("poly", "metric", "current")), by = c("poly", "metric"))
  tol <- 1e-9 * pmax(1, abs(nrv$lo), abs(nrv$hi)) ## a value equal to an end is inside
  nrv$position <- ifelse(nrv$current < nrv$lo - tol, "below", ifelse(nrv$current > nrv$hi + tol, "above", "inside"))
  nrv
}

#' Colours of the current condition by its position against the NRV
#'
#' where the current condition falls against the NRV range (`nrv_comparison()`'s `position`): its colour and legend
#' label, on every figure that colours the current condition
#'
#' @return A named character vector.
#'
#' @export
position_colour <- function() c(inside = "#1b9e77", below = "#2166ac", above = "#7b3294")

#' Legend labels of the current condition positions
#'
#' @return A named character vector.
#'
#' @export
position_labels <- function() {
  c(inside = "inside the NRV range", below = "below the NRV range", above = "above the NRV range")
}

#' Legend name of the tick at the NRV middle
#'
#' The legend name of the tick at the NRV middle, on the overview and on the combined figure
#'
#' @return A character string.
#'
#' @export
nrv_mid_label <- function() "median of NRV-year means"

#' Split ids into pages
#'
#' `ids` in pages of at most `perPage`: a list of id vectors.
#'
#' @param ids The ids to split.
#' @param perPage Panels (or ids) per page.
#' @return A list of id vectors.
#'
#' @export
id_pages <- function(ids, perPage = 12L) {
  unname(split(ids, ceiling(seq_along(ids) / perPage)))
}

#' Split the overview rows into pages
#'
#' `.ccOverviewData()` in pages of at most `perPage` panels: a list of data frames, each with only its own panels.
#'
#' @param d Rows of the overview, one per panel.
#' @param perPage Panels (or ids) per page.
#' @return A list of data frames.
#'
#' @export
cc_overview_pages <- function(d, perPage = 24L) {
  lapply(id_pages(unique(d$panel), perPage), function(ids) d[d$panel %in% ids, , drop = FALSE])
}

#' Panel grid and canvas of an overview page
#'
#' Panel grid and canvas (inches) of a page of `nPanels` panels, four to a row. Unlike `.figLayout()`, rows are
#' not capped at three: a page holds up to 24 panels, and the height follows its rows.
#'
#' @param nPanels The number of panels.
#' @return A list(ncol, nrow, width, height).
#'
#' @export
cc_overview_layout <- function(nPanels) {
  ncol <- max(1L, min(4L, as.integer(nPanels)))
  nrow <- max(1L, as.integer(ceiling(nPanels / ncol)))
  list(ncol = ncol, nrow = nrow, width = max(8, 4 * ncol), height = 2 + 1.1 * nrow)
}

#' One page of the current-condition overview figure
#'
#' One page of the overview (`d`: rows of `.ccOverviewData()`), one facet per subregion x metric on its own x
#' scale. The grey bar is the NRV range (smallest min to largest max over the NRV years), the tick the median
#' of the NRV-year means, the dot the current condition, coloured by its position against the range.
#'
#' @param d Rows of [cc_overview_pages()].
#' @param title The figure title.
#' @return A ggplot.
#'
#' @export
current_condition_overview <- function(d, title = "Current condition relative to the NRV") {
  positionColour <- position_colour()
  positionLabels <- position_labels()
  midLabel <- nrv_mid_label()
  d$panel <- factor(d$panel, levels = unique(d$panel))
  lay <- cc_overview_layout(nlevels(d$panel))
  ggplot2::ggplot(d) +
    ggplot2::geom_segment(ggplot2::aes(x = lo, xend = hi, y = 0, yend = 0), colour = "grey75", linewidth = 4) +
    ggplot2::geom_point(ggplot2::aes(x = mid, y = 0, shape = midLabel), size = 3) +
    ggplot2::geom_point(ggplot2::aes(x = current, y = 0, colour = position), size = 3) +
    ggplot2::scale_colour_manual(values = positionColour, breaks = names(positionColour),
                                 labels = unname(positionLabels), drop = FALSE, name = "current condition") +
    ggplot2::scale_shape_manual(values = stats::setNames(124, midLabel), name = NULL) +
    ggplot2::facet_wrap(~panel, scales = "free_x", ncol = lay$ncol, labeller = ggplot2::label_wrap_gen(30)) +
    ggplot2::labs(x = "metric value (grey bar: NRV range over the NRV years)", y = NULL, title = title) +
    ggplot2::theme_bw(base_size = 9) +
    ggplot2::theme(legend.position = "bottom", axis.text.y = ggplot2::element_blank(),
                   axis.ticks.y = ggplot2::element_blank(), panel.grid.major.y = ggplot2::element_blank(),
                   panel.grid.minor.y = ggplot2::element_blank())
}

#' The age classes from young to old
#'
#' The age classes from young to old: the run's (`ageClasses`), else the default ones; any other class comes after
#' them, by name.
#'
#' @param ageClasses The run's age classes, or `NULL` for the default ones.
#' @return A character vector.
#'
#' @export
cc_all_age_order <- function(ageClasses = NULL) {
  if (length(ageClasses)) as.character(ageClasses) else c("Young", "Immature", "Mature", "Old")
}

