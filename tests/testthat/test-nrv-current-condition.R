## The current-condition helpers moved from NRV_summary: the urban mask, the NRV range and the position of the
## current condition against it, and the overview figure's layout.

## two metrics on very different scales, with a transient at time 100 before the later times
overviewEnv <- function(polys = "ELF") {
  g <- expand.grid(poly = polys, time = c(100, 200, 300), metric = c("ai", "area_mn"), stringsAsFactors = FALSE)
  base <- ifelse(g$metric == "ai", 10, 5000) * ifelse(g$time == 100, 5, 1)
  data.frame(poly = g$poly, time = g$time, metric = g$metric, mean = base, min = base - 2, max = base + 2)
}

test_that("the NRV range spans the NRV years, not the times before them", {
  r <- nrv_range(overviewEnv(), period = c(100, 300))
  r <- r[r$metric == "ai", ]
  expect_equal(c(r$lo, r$hi), c(8, 52)) ## the time-100 envelope is part of the NRV
  expect_equal(r$mid, median(c(50, 10, 10)))
  r2 <- nrv_range(overviewEnv(), period = c(200, 300))
  expect_equal(c(r2$lo[r2$metric == "ai"], r2$hi[r2$metric == "ai"]), c(8, 12))
})

test_that("an all-NA year does not blank a subregion's NRV range", {
  env <- overviewEnv()
  i <- env$metric == "ai" & env$time == 200
  env[i, c("mean", "min", "max")] <- NA_real_
  r <- nrv_range(env, period = c(100, 300))
  r <- r[r$metric == "ai", ]
  expect_equal(c(r$lo, r$hi), c(8, 52))
  expect_equal(r$mid, median(c(50, 10)))
  ## a metric with no value at all in the period has no range, and no warning
  env$min[env$metric == "area_mn"] <- NA_real_
  env$max[env$metric == "area_mn"] <- NA_real_
  env$mean[env$metric == "area_mn"] <- NA_real_
  expect_no_warning(r <- nrv_range(env, period = c(100, 300)))
  expect_false("area_mn" %in% r$metric)
})

test_that("a year that is only partly NA still leaves the range of the other values", {
  env <- overviewEnv()
  i <- env$metric == "ai" & env$time == 200
  env$min[i] <- NA_real_ ## the max and mean of that year remain
  r <- nrv_range(env, period = c(100, 300))
  r <- r[r$metric == "ai", ]
  expect_equal(c(r$lo, r$hi), c(8, 52))
  env$mean[i] <- NA_real_
  r <- nrv_range(env, c(100, 300))
  expect_equal(r$mid[r$metric == "ai"], median(c(50, 10)))
})

test_that("an all-NA NRV year does not blank the range, whichever of min, max and mean is missing", {
  env <- data.frame(poly = "E", metric = "a", time = c(700, 800, 900, 1000),
                    mean = c(5, NA, 5, 5), min = c(2, NA, NA, 3), max = c(8, NA, 9, NA))
  r <- nrv_range(env, c(700, 1000))
  expect_equal(c(r$lo, r$hi, r$mid), c(2, 9, 5))
})

test_that("the current condition is inside, above or below the NRV range of the NRV years only", {
  env <- data.frame(poly = "E", metric = rep(c("a", "b", "c"), each = 3), time = rep(c(0, 700, 1000), 3),
                    mean = 5, min = c(0, 2, 3, 0, 2, 3, 0, 2, 3), max = c(100, 8, 9, 100, 8, 9, 100, 8, 9))
  cc <- data.frame(poly = "E", metric = c("a", "b", "c"), mean = c(9, 50, 1))
  r <- nrv_comparison(env, cc, c(700, 1000))
  r <- r[order(r$metric), ]
  expect_identical(r$position, c("inside", "above", "below")) ## 9 is the top of the range: inside
  expect_equal(r$lo, rep(2, 3))
  expect_equal(r$hi, rep(9, 3))
})

test_that("the canvas follows the page's panel count, up to 24 panels", {
  expect_equal(cc_overview_layout(24L)$nrow, 6L)
  expect_gt(cc_overview_layout(24L)$height, cc_overview_layout(12L)$height)
  expect_gt(cc_overview_layout(12L)$height, cc_overview_layout(4L)$height)
  expect_equal(cc_overview_layout(1L)$ncol, 1L)
})

test_that("a page of the overview holds at most perPage panels, each panel once", {
  d <- data.frame(panel = rep(sprintf("P%02d", 1:40), each = 2), x = 1)
  pp <- cc_overview_pages(d)
  expect_length(pp, 2L)
  expect_lte(max(vapply(pp, function(p) length(unique(p$panel)), integer(1))), 24L)
  expect_equal(sort(unlist(lapply(pp, function(p) unique(p$panel)))), sort(unique(d$panel)))
  expect_length(cc_overview_pages(d[0, , drop = FALSE]), 0L)
})

test_that("id_pages splits the ids into pages of at most perPage", {
  p <- id_pages(1:210)
  expect_length(p, 18L)
  expect_identical(sort(unlist(p)), 1:210)
  expect_length(p[[18L]], 6L)
  expect_identical(id_pages(1:13)[[2L]], 13L)
  expect_identical(id_pages(character(0)), list())
})

test_that("a page is drawn on each metric's real scale, in a facet_wrap, by position", {
  env <- overviewEnv(c("A", "B"))
  cc <- data.frame(poly = c("A", "B"), metric = "ai", mean = c(11, 2))
  d <- nrv_comparison(env, cc, c(100, 300))
  d$panel <- paste0(d$poly, ": ", d$metric)
  gg <- current_condition_overview(d, title = "t")
  b <- ggplot2::ggplot_build(gg)
  expect_s3_class(gg$facet, "FacetWrap")
  expect_true(gg$facet$params$free$x)
  expect_equal(length(unique(b$layout$layout$PANEL)), 2L)
  x <- unlist(lapply(b$data, function(l) c(l$x, l$xmin, l$xend)))
  expect_true(all(c(8, 52, 11) %in% x)) ## raw min, max and current condition; not 0-1
  expect_identical(ggplot2::ggplot_build(gg)$plot$scales$get_scales("shape")$get_labels(), nrv_mid_label())
  expect_identical(names(position_labels()), names(position_colour()))
})

test_that("the masked current-condition maps keep the <rep>/<prefix>_year<YYYY>.tif path nrvtools parses", {
  ## nrvtools labels each per-map result `<rep>.<prefix>_year<YYYY>_<polyName>` from the file path
  ## and stops on anything else
  dir <- withr::local_tempdir()
  src <- file.path(dir, "maskCC", "rep01", "vegTypeMap_year0000.tif")
  dir.create(dirname(src), recursive = TRUE, showWarnings = FALSE)
  r <- terra::rast(nrows = 2, ncols = 2, xmin = 0, xmax = 2, ymin = 0, ymax = 2, crs = "EPSG:3857", vals = 1:4)
  terra::writeRaster(r, src, overwrite = TRUE, datatype = "INT2U")
  mask <- terra::rast(r, vals = c(1L, NA, 1L, 1L)) ## cell 2 is urban

  ccDir <- file.path(dir, "maskCC", "_cc")
  out <- mask_cc(src, mask, ccDir)

  expect_identical(normalizePath(out), normalizePath(file.path(ccDir, "rep01", "vegTypeMap_year0000.tif")))
  label <- paste0(basename(dirname(out)), ".", tools::file_path_sans_ext(basename(out)), "_ANC")
  expect_identical(.parse_metric_labels(label), list(rep = 1L, time = 0L, poly = "ANC"))
  expect_identical(terra::values(terra::rast(out), mat = FALSE), c(1L, NA, 3L, 4L))

  ## a grid mismatch leaves the map uncorrected, loudly, and returns the original path
  other <- terra::rast(nrows = 3, ncols = 3, xmin = 0, xmax = 3, ymin = 0, ymax = 3, crs = "EPSG:3857", vals = 1L)
  expect_warning(same <- mask_cc(src, other, ccDir), "does not match")
  expect_identical(same, src)
  ## a missing source is returned as it is
  expect_identical(mask_cc(file.path(dir, "none.tif"), mask, ccDir), file.path(dir, "none.tif"))
})

test_that("urban_mask is NA where the land cover is urban (class 17), and NULL without the layer", {
  lc <- terra::rast(nrows = 2, ncols = 2, vals = c(17L, 1L, 17L, 5L))
  expect_equal(terra::values(urban_mask(lc), mat = FALSE), c(NA, 1, NA, 1))
  expect_null(urban_mask(NULL))
})

test_that("crop_to_study_area returns sf polygons inside the study area, in the polygons' CRS", {
  sq <- function(x0, x1) sf::st_polygon(list(rbind(c(x0, 0), c(x1, 0), c(x1, 10), c(x0, 10), c(x0, 0))))
  polys <- sf::st_sf(Name = c("a", "b"), geometry = sf::st_sfc(sq(0, 10), sq(10, 20), crs = "EPSG:3857"))
  area <- sf::st_sf(geometry = sf::st_sfc(sq(0, 12), crs = "EPSG:3857"))
  out <- crop_to_study_area(polys, area)
  expect_s3_class(out, "sf")
  expect_identical(out$Name, c("a", "b"))
  expect_equal(as.numeric(sf::st_area(out)), c(100, 20))
})
