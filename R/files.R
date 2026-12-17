#' The year of each saved file
#'
#' The year of each saved file, from the `_year<digits>.<ext>` of its name (NA for a name without one), or,
#' for a file named `part-0.parquet` in a folder named `year=<digits>` (a cohort part file), from that folder.
#' No other folder is read, so digits in a folder name are never taken for a year.
#'
#' @param files Character vector of file paths.
#' @return An integer vector, `NA` for a name without a year.
#'
#' @export
file_year <- function(files) {
  files <- as.character(files)
  b <- basename(files)
  pat <- "^.*_year([0-9]+)\\.[^.]*$"
  yr <- as.integer(ifelse(grepl(pat, b), sub(pat, "\\1", b), NA))
  part <- b %in% "part-0.parquet" & grepl("^year=[0-9]+$", basename(dirname(files)))
  yr[part] <- as.integer(sub("^year=", "", basename(dirname(files[part]))))
  yr
}

#' Which files are cohortData files of the .qs2 layout
#'
#' TRUE for each cohortData file of the .qs2 layout, `cohortData_year<digits>.qs2` (runs before 2.0.0.9046,
#' and `cohortDataFormat = "qs2"`)
#'
#' @param files Character vector of file paths.
#' @return A logical vector.
#'
#' @export
is_cohort_qs2 <- function(files) {
  grepl("^cohortData_year[0-9]+\\.qs2$", basename(as.character(files)))
}

#' Which files are cohortData part files of the parquet layout
#'
#' TRUE for each cohortData part file of the parquet layout, `cohortData/year=<digits>/part-0.parquet`
#' (nrvtools::write_cohort_parquet()), by its name and its two folders
#'
#' @param files Character vector of file paths.
#' @return A logical vector.
#'
#' @export
is_cohort_part <- function(files) {
  files <- as.character(files)
  basename(files) %in% "part-0.parquet" & grepl("^year=[0-9]+$", basename(dirname(files))) &
    basename(dirname(dirname(files))) %in% "cohortData"
}

#' The replicate folder of each saved file
#'
#' The replicate folder of each saved file: the folder it is in, or, for a cohort part file, the folder that
#' holds its cohortData folder
#'
#' @param files Character vector of file paths.
#' @return A character vector.
#'
#' @export
rep_folder <- function(files) {
  files <- as.character(files)
  out <- dirname(files)
  part <- is_cohort_part(files)
  out[part] <- dirname(dirname(out[part]))
  out
}

#' The cohortData part file of a replicate folder and year
#'
#' The cohortData part file of replicate folder `repDir` and year `year`:
#' `<repDir>/cohortData/year=<YYYY>/part-0.parquet`, as nrvtools::write_cohort_parquet() names it
#'
#' @param repDir The replicate folder (character).
#' @param year The year (integer-valued).
#' @noRd
cohort_part_path <- function(repDir, year) {
  file.path(repDir, "cohortData", sprintf("year=%04d", as.integer(year)), "part-0.parquet")
}

#' The cohortData file of a replicate folder and year
#'
#' The cohortData file of replicate folder `repDir` and year `year`, in either format: the part file (see
#' cohort_part_path()) when there is one, else the .qs2 file of that year. With both, the part file. Without `files`,
#' the .qs2 is `<repDir>/<qs2>`, named as the caller names it. With `files` (mod$cohortFiles, the cohort files
#' InitMulti() found), the .qs2 is the one of `files` in the same replicate folder and of the same year, however the
#' year is padded (`cohortData_year700.qs2` goes with `pixelGroupMap_year0700.tif`): the one named as the caller
#' names it if it is among them, else the first by name (InitMulti() warns when there are several; see
#' pick_rep_year_file()). Only .qs2 files are matched this way; a part file is always the exact `year=<YYYY>` path, and
#' counts only if it is one of `files`: given an outputsDF, only a part file it lists. Where `files` has no .qs2 of
#' that folder and year, the answer is `<repDir>/<qs2>`. Every caller in mode 'multi' passes `files`, so all choose
#' the same file of a replicate-year.
#'
#' @param repDir The replicate folder (character).
#' @param year The year (integer-valued).
#' @param qs2 File name of the .qs2 cohortData file, as the caller names it.
#' @param files The cohort files found, or `NULL`.
#' @return A character vector.
#'
#' @export
cohort_file <- function(repDir, year, qs2, files = NULL) {
  pq <- cohort_part_path(repDir, year)
  found <- file.exists(pq) & (is.null(files) | pq %in% files)
  out <- file.path(repDir, qs2)
  if (!is.null(files) && length(files)) {
    out <- pick_rep_year_file(out, repDir, year, files[is_cohort_qs2(files)])
    found <- rep_len(found, length(out))
    pq <- rep_len(pq, length(out))
  }
  as.character(ifelse(found, pq, out)) ## character(0) for no files, not logical(0)
}

#' The file of a replicate folder and year among candidates
#'
#' For each path `built[i]`, of replicate folder `repDir[i]` and year `year[i]`, the one of `candidates` in that
#' folder and of that year (see rep_folder() and file_year()), however the year is padded: `built[i]` itself if it
#' is among them, else the first by name; `built[i]` where there is none. The rule by which cohort_file() and
#' rep_year_file() choose the file of a replicate-year.
#'
#' @param built The path built for the file, returned where `candidates` has none.
#' @param repDir The replicate folder(s).
#' @param year The year(s).
#' @param candidates Character vector of files to choose from.
#' @return A character vector.
#'
#' @export
pick_rep_year_file <- function(built, repDir, year, candidates) {
  n <- max(length(built), length(repDir), length(year))
  out <- rep_len(built, n)
  repDir <- rep_len(repDir, n)
  year <- rep_len(as.integer(year), n)
  cRep <- rep_folder(candidates)
  cYear <- file_year(candidates)
  for (i in seq_len(n)) {
    hit <- candidates[cRep == repDir[i] & cYear %in% year[i]]
    if (length(hit) && !out[i] %in% hit) {
      out[i] <- sort(hit)[1]
    }
  }
  out
}

#' Name of a file saved for a year
#'
#' `<prefix>_year<YYYY>.<ext>`, the year padded to `padL` digits, as mode 'single' names its files (`padL` is the
#' number of digits of the run's last year)
#'
#' @param prefix The file name prefix, e.g. `"pixelGroupMap"`.
#' @param year The year (integer-valued).
#' @param ext The file extension, without the dot.
#' @param padL Number of digits the year is padded to.
#' @return A character string.
#'
#' @export
year_file_name <- function(prefix, year, ext, padL) {
  paste0(prefix, "_year", SpaDES.core::paddedFloatToChar(year, padL = padL), ".", ext)
}

#' The file of a replicate folder and year
#'
#' The file `<prefix>_year<digits>.<ext>` of replicate folder `repDir` and year `year`, chosen from `files` (the files
#' InitMulti() found) by its folder and year, however the year is padded: of several, the one padded to `padL`
#' digits, else the first by name (see pick_rep_year_file()). Where `files` has none,
#' `<repDir>/<prefix>_year<YYYY>.<ext>` with the year padded to `padL` digits (see year_file_name()), so that a
#' message about a missing file names it as mode 'single' would have.
#'
#' @param repDir The replicate folder (character).
#' @param year The year (integer-valued).
#' @param prefix The file name prefix, e.g. `"pixelGroupMap"`.
#' @param ext The file extension, without the dot.
#' @param files The files found, or `NULL`.
#' @param padL Number of digits the year is padded to.
#' @return A character vector.
#'
#' @export
rep_year_file <- function(repDir, year, prefix, ext, files = NULL, padL = 4L) {
  built <- file.path(repDir, year_file_name(prefix, year, ext, padL))
  if (!length(files)) {
    return(built)
  }
  isType <- grepl(paste0("^", prefix, "_year[0-9]+\\.", ext, "$"), basename(files))
  pick_rep_year_file(built, repDir, year, files[isType])
}

#' Both cohortData file names that would do
#'
#' `files`, each .qs2 cohort path followed by the part file that would also do ("<qs2> or <part file>"): what a
#' message about missing files names
#'
#' @param files Character vector of file paths.
#' @return A character vector.
#'
#' @export
cohort_candidates <- function(files) {
  isCd <- is_cohort_qs2(files)
  files[isCd] <- paste(files[isCd], "or", cohort_part_path(dirname(files[isCd]), file_year(files[isCd])))
  files
}

#' Stop when a cohortData file is missing
#'
#' Stops when the cohort file `f` (from cohort_file()) of a year InitMulti() does not check, e.g. year 0, is missing,
#' naming both formats' paths
#'
#' @param f The cohort file path(s), from [cohort_file()].
#' @param what What the file is, for the error message.
#' @return `f`, invisibly.
#'
#' @export
check_cohort_file <- function(f, what) {
  if (!all(file.exists(f))) {
    stop("NRV_summary: ", what, "; missing:\n", paste(cohort_candidates(f[!file.exists(f)]), collapse = "\n"),
         call. = FALSE)
  }
  invisible(f)
}

#' Split map files by replicate
#'
#' split a per-replicate map-file vector (`.../rep<NN>/<map>_year<YYYY>.tif`) into a named list by rep.
#'
#' @param files Character vector of file paths.
#' @return A named list of file vectors.
#'
#' @export
files_by_rep <- function(files) {
  split(files, basename(dirname(files)))
}

#' The snapshot files of each replicate and time
#'
#' The snapshot files of each rep and time, one row each: rep (the rep folder), time, sam, vtm, pgm, cd. A cohort
#' part file is keyed by its folders (see rep_folder(), file_year()), every other file by its own name and folder.
#'
#' @param sam Paths of the stand-age maps.
#' @param vtm Paths of the vegetation-type maps (or a vegTypeMap raster).
#' @param pgm Paths of the pixel-group maps.
#' @param cd Paths of the cohortData files.
#' @return A data frame.
#'
#' @export
snapshot_table <- function(sam, vtm, pgm, cd) {
  key <- function(f, col) {
    part <- is_cohort_part(f)
    time <- rep(NA_real_, length(f))
    time[part] <- file_year(f[part])
    time[!part] <- as.numeric(sub("^.*_year([0-9.]+)\\.[^.]*$", "\\1", basename(f[!part])))
    d <- data.frame(rep = basename(rep_folder(f)), time = time, f)
    names(d)[3] <- col
    d
  }
  Reduce(function(a, b) merge(a, b, by = c("rep", "time")),
         list(key(sam, "sam"), key(vtm, "vtm"), key(pgm, "pgm"), key(cd, "cd")))
}

#' The vegetation type code of each pixel of a vegTypeMap
#'
#' The vegetation type code of each pixel of a saved vegTypeMap (its levels: ID, code)
#'
#' @param vtm A saved vegTypeMap raster.
#' @return A character vector.
#'
#' @export
vtm_codes <- function(vtm) {
  lv <- terra::levels(vtm)[[1]]
  lv[[2]][match(terra::values(vtm, mat = FALSE), lv[[1]])]
}

