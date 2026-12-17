## File helpers moved from NRV_summary: a run's saved files are found by the year and replicate in the
## path's own fields; unanchored greps matched a year such as "0" or "2820" or a replicate such as
## "rep1" anywhere in the path.

touch <- function(files) {
  for (f in files) {
    dir.create(dirname(f), recursive = TRUE, showWarnings = FALSE)
    file.create(f)
  }
  invisible(files)
}

test_that("file_year reads the year from the file name, NA where there is none", {
  f <- c("o/rep01/vegTypeMap_year0700.tif", "o/2820/standAgeMap_year0000.tif", "o/cohortData.qs2")
  expect_equal(file_year(f), c(700L, 0L, NA))
  expect_type(file_year(f), "integer")
})

test_that("aux.xml sidecars carry no year", {
  expect_true(is.na(file_year("o/rep01/pixelGroupMap_year0700.tif.aux.xml")))
})

test_that("file_year reads a cohort part file's year from its own folder only", {
  ## the parquet cohorts are `<rep>/cohortData/year=<YYYY>/part-0.parquet`: the year is the folder's
  expect_identical(file_year("run_2820/rep01/cohortData/year=0700/part-0.parquet"), 700L)
  f <- c("run_2820/rep01/x.parquet", "o/year=0700/rep01/part-0.parquet", "o/rep01/cohortData/year=07x0/part-0.parquet",
         "o/rep01/cohortData/year=0700/part-1.parquet", "o/rep01/cohortData/xyear=0700/part-0.parquet",
         "o/year=0700/part-0.parquet/x.tif")
  expect_identical(file_year(f), rep(NA_integer_, length(f)))
})

test_that("cohort files are told apart by layout, and by replicate folder", {
  qs <- c("o/rep01/cohortData_year0700.qs2", "o/rep01/cohortData.qs2", "o/rep01/vegTypeMap_year0700.tif")
  expect_identical(is_cohort_qs2(qs), c(TRUE, FALSE, FALSE))
  pq <- c("o/rep01/cohortData/year=0700/part-0.parquet", "o/rep01/other/year=0700/part-0.parquet", qs[1])
  expect_identical(is_cohort_part(pq), c(TRUE, FALSE, FALSE))
  expect_identical(rep_folder(c(pq[1], qs[3])), c("o/rep01", "o/rep01"))
})

test_that("cohort_file pairs the files of a folder and year, whatever the year's padding", {
  rep1 <- file.path("o", "rep01")
  rep2 <- file.path("o", "rep02")
  built <- "cohortData_year0700.qs2"
  padded <- file.path(rep1, "cohortData_year700.qs2")
  ## a file padded differently beside the pixelGroupMap of that year
  expect_identical(cohort_file(rep1, 700L, built, files = padded), padded)
  ## its replicate folder counts: another folder's file of that year is not taken
  other <- file.path(rep2, "cohortData_year700.qs2")
  expect_identical(cohort_file(rep1, 700L, built, files = other), file.path(rep1, built))
  expect_identical(cohort_file(c(rep1, rep2), c(700L, 700L), c(built, built), files = c(padded, other)),
                   c(padded, other))
  ## another year's is not either
  expect_identical(cohort_file(rep1, 1000L, "cohortData_year1000.qs2", files = padded),
                   file.path(rep1, "cohortData_year1000.qs2"))
  ## the file named as the caller names it is kept when it is among them
  ## (the other candidate sorts before it, so taking the first by name would give that one)
  exact <- file.path(rep1, built)
  early <- file.path(rep1, "cohortData_year00700.qs2")
  expect_true(early < exact)
  expect_identical(cohort_file(rep1, 700L, built, files = c(early, exact)), exact)
  ## none named so: the first by name
  expect_identical(cohort_file(rep1, 700L, built, files = c(padded, early)), early)
  ## without candidates, the path is built as before
  expect_identical(cohort_file(rep1, 700L, built), file.path(rep1, built))
  ## the part file wins over a .qs2 of any padding, when it exists and is a candidate
  r1 <- file.path(withr::local_tempdir(), "rep01")
  pq <- touch(file.path(r1, "cohortData", "year=0700", "part-0.parquet"))
  qs <- touch(file.path(r1, "cohortData_year700.qs2"))
  expect_identical(cohort_file(r1, 700L, built, files = c(qs, pq)), pq)
  expect_identical(cohort_file(r1, 700L, built, files = qs), qs)
})

test_that("rep_year_file takes the file of a folder and year, else builds the name padded to padL", {
  rep1 <- file.path("o", "rep01")
  four <- file.path(rep1, sprintf("pixelGroupMap_year%04d.tif", c(700, 1000)))
  other <- file.path(rep1, sprintf("pixelGroupMap_year%05d.tif", c(700, 1000)))
  found <- c(four, other)
  expect_identical(rep_year_file(rep1, c(700, 1000), "pixelGroupMap", "tif", found, 4L), four)
  ## no four-digit file of the year: the first by name of the others
  expect_identical(rep_year_file(rep1, 700, "pixelGroupMap", "tif", other, 4L), other[1])
  ## without a file of the year: the name padded to padL digits
  expect_identical(rep_year_file(rep1, 0, "flammableMap", "tif", found, 3L), file.path(rep1, "flammableMap_year000.tif"))
  expect_identical(rep_year_file(rep1, c(0, 1000), "x", "tif"), file.path(rep1, c("x_year0000.tif", "x_year1000.tif")))
  ## a folder's file is not another folder's, nor a name's another name's
  expect_identical(rep_year_file(file.path("o", "rep02"), 700, "pixelGroupMap", "tif", found, 4L),
                   file.path("o", "rep02", "pixelGroupMap_year0700.tif"))
  expect_identical(rep_year_file(rep1, 700, "Map", "tif", found, 4L), file.path(rep1, "Map_year0700.tif"))
  expect_identical(year_file_name("a", 5, "tif", 4L), "a_year0005.tif")
})

test_that("check_cohort_file stops, naming both formats' paths, when a cohort file is missing", {
  rep1 <- file.path(withr::local_tempdir(), "rep01")
  dir.create(rep1)
  f <- file.path(rep1, "cohortData_year0000.qs2")
  expect_error(
    check_cohort_file(f, "cannot make the year-0 seral stage map"),
    paste0("cannot make the year-0 seral stage map; missing:\n", f, " or ",
           file.path(rep1, "cohortData", "year=0000", "part-0.parquet")),
    fixed = TRUE
  )
  ## and it does not stop when either format is there
  file.create(f)
  expect_identical(check_cohort_file(f, "x"), f)
})

test_that("snapshot files pair by rep folder and year", {
  f <- function(kind, ext) c(sprintf("o/rep2/%s_year2120.%s", kind, ext), sprintf("o/rep1/%s_year2020.%s", kind, ext),
                             sprintf("o/rep1/%s_year2120.%s", kind, ext))
  s <- snapshot_table(f("standAgeMap", "tif"), f("vegTypeMap", "tif"), f("pixelGroupMap", "tif"), f("cohortData", "qs2"))
  expect_identical(nrow(s), 3L)
  i <- s$rep == "rep2"
  expect_identical(s$time[i], 2120)
  expect_identical(s$cd[i], "o/rep2/cohortData_year2120.qs2")
  expect_identical(s$vtm[i], "o/rep2/vegTypeMap_year2120.tif")
})

test_that("snapshot files pair by rep folder and year, the parquet cohorts too", {
  f <- function(kind) sprintf("o/rep%d/%s_year%04d.tif", c(2, 1, 1), kind, c(2120, 2020, 2120))
  cd <- sprintf("o/rep%d/cohortData/year=%04d/part-0.parquet", c(1, 2, 1), c(2120, 2120, 2020))
  s <- snapshot_table(f("standAgeMap"), f("vegTypeMap"), f("pixelGroupMap"), cd)
  expect_identical(nrow(s), 3L)
  i <- s$rep == "rep2"
  expect_identical(s$time[i], 2120)
  expect_identical(s$cd[i], "o/rep2/cohortData/year=2120/part-0.parquet")
  expect_identical(s$vtm[i], "o/rep2/vegTypeMap_year2120.tif")
})

test_that("files_by_rep splits map files by their replicate folder", {
  f <- c("o/rep1/a_year0700.tif", "o/rep2/a_year0700.tif", "o/rep1/a_year1000.tif")
  expect_identical(files_by_rep(f), list(rep1 = f[c(1, 3)], rep2 = f[2]))
})

test_that("vtm_codes gives the type code of each pixel", {
  r <- terra::rast(nrows = 2, ncols = 2, vals = c(1L, 2L, 2L, 3L))
  levels(r) <- data.frame(ID = 1:3, values = c("Decid", "Pine", "Fir"))
  expect_identical(vtm_codes(r), c("Decid", "Pine", "Pine", "Fir"))
})
