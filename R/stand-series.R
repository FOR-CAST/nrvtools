utils::globalVariables(c("position", "value"))

#' A figure title with its page number
#'
#' @param title The figure title.
#' @param page The page number.
#' @param nPages The number of pages.
#' @return A character string.
#'
#' @export
page_title <- function(title, page, nPages) {
  if (nPages > 1L) paste0(title, " (page ", page, " of ", nPages, ")") else title
}

#' Display names of vegetation types
#'
#' Display names of vegetation types: the labels of LandWeb's reporting groups
#' (LandWebUtils::landweb_report_groups(); "Bl Spruce" for Bl_Spruce), else the code with its
#' underscores as spaces.
#'
#' @param x Vegetation type codes.
#' @return A character vector.
#'
#' @export
veg_type_labels <- function(x) {
  x <- as.character(x)
  g <- LandWebUtils::landweb_report_groups()
  lab <- g$label[match(x, g$code)]
  ifelse(is.na(lab), gsub("_", " ", x, fixed = TRUE), lab)
}

#' Full names of species codes
#'
#' The full names (`sppEquiv`'s EN_generic_full) of species `code`s, NA for a code without one or when `sppEquiv` has
#' no such column. A code shared by several sppEquiv rows (a merged species) takes all of their names, joined by " / ".
#'
#' @param code Species codes.
#' @param sppEquiv The species equivalency table, or `NULL`.
#' @param sppEquivCol The column of `sppEquiv` that holds the codes.
#' @return A character vector.
#'
#' @export
spp_full_names <- function(code, sppEquiv = NULL, sppEquivCol = "LandR") {
  if (is.null(sppEquiv) || !"EN_generic_full" %in% names(sppEquiv)) {
    return(rep(NA_character_, length(code)))
  }
  vapply(code, function(cd) {
    nm <- unique(stats::na.omit(sppEquiv[["EN_generic_full"]][sppEquiv[[sppEquivCol]] %in% cd]))
    if (length(nm)) paste(nm, collapse = " / ") else NA_character_
  }, character(1), USE.NAMES = FALSE)
}

#' Fill the metrics absent from a snapshot with zero
#'
#' A vegetation type absent from a snapshot leads 0\% of it: every metric of `rows` (rep, time, metric, value)
#' at every rep x time, 0 where missing; `metrics` adds metrics found elsewhere (e.g. only in the current condition).
#'
#' @param rows Rows of rep, time, metric, value.
#' @param metrics Further metrics to fill.
#' @return A data frame.
#'
#' @export
fill_absent_metrics <- function(rows, metrics = character(0)) {
  grid <- expand.grid(rep = unique(rows$rep), time = unique(rows$time), metric = union(unique(rows$metric), metrics),
                      stringsAsFactors = FALSE)
  out <- merge(grid, rows, by = c("rep", "time", "metric"), all.x = TRUE)
  out$value[is.na(out$value)] <- 0
  out[order(out$rep, out$time, out$metric), ]
}

#' The largest value of each stand-level metric
#'
#' The largest value of each stand-level metric over the replicates' snapshots and the current condition: a type that
#' leads only today (0 in every replicate) still counts, and one above the threshold only today.
#'
#' @param series Rows of the replicates' snapshots (metric, value).
#' @param ccRows Rows of the current condition (metric, value).
#' @return A named numeric vector.
#'
#' @export
lead_max <- function(series, ccRows) tapply(c(series$value, ccRows$value), c(series$metric, ccRows$metric), max)

#' One stand-level figure over time
#'
#' One stand-level figure: each rep a thin line, the median over reps bold, the current condition a circle, the
#' NRV years shaded. `data` = list(series = (rep, time, class, value), cc = (time, class, value, and position),
#' period =, title =, ylab =). Classes are coloured and named in a legend on the right (the class only, in as many
#' columns as it takes to fit); when `cc` has a `position` the figure is of one class, drawn in black, and the
#' circle is filled by its position against the NRV range (`position_colour()`).
#'
#' @param data A list(series = (rep, time, class, value), cc = (time, class, value), period, title, ylab).
#' @return A ggplot.
#'
#' @export
stand_series_panels <- function(data) {
  d <- data$series
  cc <- data$cc
  nClass <- length(unique(d$class))
  byPosition <- "position" %in% names(cc)
  med <- stats::aggregate(value ~ class + time, d, stats::median)
  gg <- ggplot2::ggplot(d, ggplot2::aes(time, value, colour = class)) +
    ggplot2::annotate("rect", xmin = min(data$period), xmax = max(data$period), ymin = -Inf, ymax = Inf,
                      alpha = 0.15, fill = "orange") +
    ggplot2::geom_line(ggplot2::aes(group = interaction(class, rep)), alpha = 0.35, linewidth = 0.3) +
    ggplot2::geom_line(data = med, linewidth = 1)
  gg <- if (byPosition) {
    gg +
      ggplot2::scale_colour_manual(values = stats::setNames(rep("black", nClass), unique(d$class)), guide = "none") +
      ggplot2::geom_point(data = cc, ggplot2::aes(time, value, fill = position), inherit.aes = FALSE,
                          shape = 21, colour = "black", size = 3.5, stroke = 1) +
      ggplot2::scale_fill_manual(values = position_colour(), labels = function(b) unname(position_labels()[b]),
                                 name = "current condition")
  } else {
    gg + ggplot2::geom_point(data = cc, shape = 1, size = 2.5, stroke = 1) +
      ggplot2::guides(colour = ggplot2::guide_legend(ncol = ceiling(nClass / 12)))
  }
  gg +
    ggplot2::labs(x = "Simulation year", y = data$ylab, colour = NULL, title = data$title,
                  caption = "thin lines: replicates; bold: median; circle: current condition; shaded: NRV years") +
    ggplot2::theme_bw(base_size = 12) +
    ggplot2::theme(legend.position = if (nClass > 1L || byPosition) "right" else "none")
}

#' The pixels of the reporting area
#'
#' The pixels of the reporting area, once: the annual row counts pixel groups within them every year.
#'
#' @param pixelGroupMap The pixelGroupMap raster.
#' @param studyAreaReporting The reporting area polygons.
#' @return A logical vector.
#'
#' @export
reporting_cells <- function(pixelGroupMap, studyAreaReporting) {
  !is.na(terra::values(terra::mask(terra::rast(pixelGroupMap, vals = 1), studyAreaReporting), mat = FALSE))
}

#' One row of annual landscape scalars
#'
#' One row of landscape scalars from `cohortData` and `nPerGroup`, the number of reporting-area pixels in each
#' pixel group (`tabulate()` of the pixelGroupMap values; no rasters are made). The forested pixels are those of
#' the pixel groups in `cohortData`. Same definitions as the maps of `map_generators` (but at year 0, which this row takes at the
#' end of the year from the cohorts, the maps take the age layer by default): leading species from
#' `LandR::leadingByPixelGroup()` (what `vegTypeMapGenerator()` uses), stand age biomass-weighted
#' and floored to 10 years as `standAgeMapGenerator()` does. propYoung and propOld: stand age below the first
#' positive and at or above the last of the `ageClassCutOffs` (the module's first and last age classes);
#' totalBiomassTg: B (g/m2) times pixels times `pixelHa`; lead_<species>: proportion of the forested pixels
#' led by each species ("Mixed" included).
#'
#' @param time The year.
#' @param cohortData The cohortData table.
#' @param nPerGroup Reporting-area pixels in each pixel group.
#' @param pixelHa The area of a pixel in hectares.
#' @param ageClassCutOffs The age class cut-offs.
#' @param vegLeadingProportion Passed to `LandR::leadingByPixelGroup()`.
#' @param mixedType Passed to `LandR::leadingByPixelGroup()`.
#' @param sppEquiv The species equivalency table, or `NULL`.
#' @param sppEquivCol The column of `sppEquiv` that holds the codes.
#' @return A one-row data frame.
#'
#' @export
annual_series_row <- function(time, cohortData, nPerGroup, pixelHa, ageClassCutOffs,
                             vegLeadingProportion, mixedType, sppEquiv, sppEquivCol) {
  weightN <- function(pg) {
    n <- nPerGroup[pg]
    n[is.na(n)] <- 0
    n
  }
  w <- rowsum(cbind(ageB = cohortData$age * cohortData$B, B = cohortData$B), cohortData$pixelGroup)
  age <- data.frame(pixelGroup = as.integer(rownames(w)), age = floor(w[, "ageB"] / w[, "B"] / 10) * 10)
  lead <- LandR::leadingByPixelGroup(cohortData, vegLeadingProportion, mixedType = mixedType, sppEquiv = sppEquiv,
                                     sppEquivCol = sppEquivCol)
  nAge <- weightN(age$pixelGroup)
  nLead <- weightN(lead$pixelGroup)
  nForest <- sum(nAge)
  byLead <- tapply(nLead, as.character(lead$leading), sum) / sum(nLead)
  cuts <- ageClassCutOffs[ageClassCutOffs > min(ageClassCutOffs)]
  data.frame(
    time = time, propYoung = sum(nAge[age$age < min(cuts)]) / nForest, propOld = sum(nAge[age$age >= max(cuts)]) / nForest,
    meanStandAge = sum(age$age * nAge) / nForest,
    totalBiomassTg = sum(as.numeric(cohortData$B) * weightN(cohortData$pixelGroup)) * 0.01 * pixelHa / 1e6,
    as.list(stats::setNames(as.numeric(byLead), paste0("lead_", names(byLead))))
  )
}

