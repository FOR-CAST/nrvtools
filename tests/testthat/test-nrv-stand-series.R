## The figure and series helpers moved from NRV_summary.

test_that("page_title numbers a figure's pages only when there are several", {
  expect_identical(page_title("t", 1L, 1L), "t")
  expect_identical(page_title("t", 2L, 3L), "t (page 2 of 3)")
})

test_that("the display names of vegetation types are LandWeb's group labels", {
  skip_if_not_installed("LandWebUtils")
  expect_equal(
    veg_type_labels(c("Bl_Spruce", "Wh_Spruce", "Doug_fir", "Decid", "Mixed", "Pice_mar", NA)),
    c("Bl Spruce", "Wh Spruce", "Doug fir", "Decid", "Mixed", "Pice mar", NA)
  )
})

test_that("a merged species code is named with all of its names", {
  sppEquiv <- data.frame(LandR = c("Pice_mar", "Pice_gla", "Pice_gla"),
                         EN_generic_full = c("Black spruce", "White spruce", "Engelmann spruce"))
  expect_identical(spp_full_names(c("Pice_gla", "Pice_mar", "Betu_pap"), sppEquiv),
                   c("White spruce / Engelmann spruce", "Black spruce", NA))
  expect_identical(spp_full_names("Pice_mar"), NA_character_) ## no sppEquiv
})

test_that("a type absent from a snapshot leads 0% of it, also one found only in the current condition", {
  rows <- data.frame(rep = c(1, 1, 2), time = c(0, 100, 0), metric = c("lead_A", "lead_B", "lead_A"), value = c(5, 7, 3))
  out <- fill_absent_metrics(rows, "lead_C")
  expect_identical(nrow(out), 2L * 2L * 3L)
  expect_equal(out$value[out$rep == 2 & out$time == 100 & out$metric == "lead_A"], 0)
  expect_equal(sum(out$value[out$metric == "lead_C"]), 0)
})

test_that("lead_max counts a type that leads only in the current condition", {
  series <- data.frame(metric = c("lead_A", "lead_B", "lead_C"), value = c(60, 0.3, 0))
  cc <- data.frame(metric = c("lead_A", "lead_B", "lead_C"), value = c(50, 5, 4))
  lm <- lead_max(series, cc)
  expect_equal(lm[["lead_B"]], 5)
  expect_equal(lm[["lead_C"]], 4)
})

test_that("the stand-level figure draws reps, their median and the current condition", {
  s <- data.frame(rep = rep(1:2, each = 3), time = rep(c(0, 500, 1000), 2), class = "Old", value = 1:6)
  g <- stand_series_panels(list(series = s, cc = data.frame(time = 0, class = "Old", value = 2),
                                period = c(700, 1000), title = "t", ylab = "y"))
  expect_s3_class(g, "ggplot")
  expect_silent(ggplot2::ggplot_build(g))
})

test_that("a position colours the current condition: inside green, below blue, above purple", {
  expect_identical(unname(position_colour()[c("inside", "below", "above")]), c("#1b9e77", "#2166ac", "#7b3294"))
  s <- data.frame(rep = rep(1:2, each = 3), time = rep(c(0, 500, 1000), 2), class = "Old", value = 1:6)
  g <- stand_series_panels(list(series = s, cc = data.frame(time = 0, class = "Old", value = 2, position = "above"),
                                period = c(700, 1000), title = "t", ylab = "y"))
  b <- ggplot2::ggplot_build(g)
  pt <- b$data[[length(b$data)]]
  expect_identical(pt$fill, "#7b3294")
})

test_that("the age classes run young to old, the run's own when it has them", {
  expect_identical(cc_all_age_order(), c("Young", "Immature", "Mature", "Old"))
  expect_identical(cc_all_age_order(c("a", "b")), c("a", "b"))
})

test_that("reporting_cells keeps the pixels inside a reporting area smaller than the map", {
  pgm <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 400, vals = rep(1:4, 4))
  half <- terra::as.polygons(terra::ext(0, 200, 0, 400))
  terra::crs(half) <- terra::crs(pgm)
  cells <- reporting_cells(pgm, half)
  expect_identical(sum(cells), 8L)
  expect_identical(tabulate(terra::values(pgm, mat = FALSE)[cells]), c(4L, 4L)) ## groups 1 and 2 only
})

test_that("the annual row is the same as with a join of the leading species onto every cohort", {
  skip_if_not_installed("LandR")
  ## pixelGroups 1 and 2 have two deciduous species (summed for the mixedwood decision), 3 is pure conifer,
  ## 4 has a tie between two conifers
  cd <- data.table::data.table(
    pixelGroup = c(1L, 1L, 1L, 2L, 2L, 2L, 3L, 4L, 4L),
    speciesCode = factor(c("Pice_mar", "Betu_pap", "Popu_tre", "Pice_mar", "Betu_pap", "Popu_tre", "Pice_mar",
                           "Pinu_ban", "Pice_mar")),
    age = c(30L, 60L, 90L, 50L, 150L, 160L, 70L, 20L, 80L),
    B = c(2500L, 1500L, 1000L, 7000L, 2000L, 1000L, 800L, 500L, 500L)
  )
  sppEquiv <- data.table::data.table(LandR = c("Pice_mar", "Betu_pap", "Popu_tre", "Pinu_ban"),
                                     Type = c("Conifer", "Deciduous", "Deciduous", "Conifer"))
  pgm <- terra::rast(nrows = 4, ncols = 4, xmin = 0, xmax = 400, ymin = 0, ymax = 400, vals = rep(c(1, 2, 3, 4), 4))
  nPerGroup <- tabulate(terra::values(pgm, mat = FALSE))
  cuts <- c(0L, 40L, 80L, 120L)
  got <- annual_series_row(7, cd, nPerGroup, 1, cuts, 0.75, 2L, sppEquiv, "LandR")

  ## the row as it was made: vegTypeGenerator() joins `leading` onto every cohort row, one row per group kept
  lead <- LandR::vegTypeGenerator(cd, 0.75, mixedType = 2L, sppEquiv = sppEquiv, sppEquivCol = "LandR",
                                  doAssertion = FALSE)
  lead <- lead[!duplicated(lead$pixelGroup), ]
  expect_identical(sort(as.character(lead$leading[order(lead$pixelGroup)])),
                   sort(c("Mixed", "Mixed", "Pice_mar", "Pice_mar")))  ## (the case is not trivial)
  byLead <- tapply(nPerGroup[lead$pixelGroup], as.character(lead$leading), sum) / sum(nPerGroup[lead$pixelGroup])
  expect_identical(unlist(got[paste0("lead_", names(byLead))], use.names = FALSE), as.numeric(byLead))
  expect_setequal(grep("^lead_", names(got), value = TRUE), paste0("lead_", names(byLead)))
  expect_identical(annual_series_row(7, cd, nPerGroup, 1, cuts, 0.75, 2L, sppEquiv, "LandR"), got)
})
