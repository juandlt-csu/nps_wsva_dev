#' @title Convert the NHC SLOSH storm surge maps to a format R can read
#'
#' @description
#' Rewrites the national NHC National Storm Surge Risk Maps (SLOSH MOM
#' inundation, `us_Category<n>_MOM_Inundation_HIGH.tif`) with DEFLATE
#' compression, so `terra` and `sf` can read them. The maps as published are
#' LERC-compressed, and the GDAL built into the CRAN binaries of `terra` and
#' `sf` can't decode LERC ("missing codec LERC"). Neither can Homebrew's GDAL
#' (3.13.2, checked 2026-11-18). This function therefore calls an external
#' `gdal_translate` that can, such as the conda-forge build
#' (`conda create -n wava-gdal -c conda-forge gdal`). It only needs running
#' again when NHC releases a new version of the maps.
#'
#' The cell values are copied unchanged: 1 to 20 are feet of inundation above
#' ground, 21 is "greater than 20 feet", 99 is a levee and 255 is NoData (dry
#' or outside the model). Each national map is 347,032 by 243,836 cells
#' (about 3 m, NAD83), so each conversion takes a while.
#'
#' The Southern California maps (`scp_Category1/2_MOM_Inundation_HIGH.tif`)
#' are LZW-compressed and read directly, so they aren't converted here.
#'
#' Source: NOAA National Hurricane Center, National Storm Surge Risk Maps,
#' version 4 (June 2026), <https://www.nhc.noaa.gov/nationalsurge/>.
#'
#' @param slosh_dir String. The folder with the national maps,
#'   `us_Category<n>_MOM_Inundation_HIGH.tif`. Stops with an error if the
#'   folder or a requested category's file doesn't exist. Default:
#'   `all/coast_comp_data/NHC National Storm Surge Risk Maps/US_SLOSH_MOM_Inundation_v4_20260617`
#'   in the shared data folder, see [npswavacore::wava_data_path()].
#' @param categories Integer vector. The hurricane categories (1 to 5) to
#'   convert. Default: `c(3, 5)`, the Cat 3 map for the exposure test and the
#'   Cat 5 map for telling dry supplies from supplies outside the model.
#' @param output_dir String. The folder for the converted maps, created if
#'   needed. Each keeps its source file name. Default:
#'   `rapid/inputs/storm_surge/slosh` in the shared data folder.
#' @param gdal_bin String. The folder holding a `gdal_translate` that reads
#'   LERC. The function converts a 1-cell window first and stops with an
#'   error if that fails. Default: the `WAVA_GDAL_BIN` environment variable,
#'   or, if that isn't set, the folder of the `gdal_translate` on the `PATH`.
#' @param overwrite Logical. What to do when a converted map already exists
#'   in `output_dir`.
#'   * `TRUE`: converts it again and replaces the file.
#'   * `FALSE`: skips that category.
#'
#'   Default: `FALSE`.
#' @param verbose Logical. Whether to print progress.
#'   * `TRUE`: prints each step, the time per map and the run time.
#'   * `FALSE`: runs silently.
#'
#'   Default: `TRUE`.
#'
#' @return Invisibly, a tibble with one row per category: `category`,
#'   `source_file`, `output_file` and `status` (`"written"` or `"skipped"`).
#'   Each converted map is opened with `terra` to check R can read it.
#' @seealso [process_storm_surge_data()] and [calc_storm_surge_exposure()],
#'   the other storm surge steps.

process_slosh_data <- function(slosh_dir = npswavacore::wava_data_path("all", "coast_comp_data",
                                                                       "NHC National Storm Surge Risk Maps",
                                                                       "US_SLOSH_MOM_Inundation_v4_20260617"),
                               categories = c(3, 5),
                               output_dir = npswavacore::wava_data_path("rapid", "inputs",
                                                                        "storm_surge", "slosh"),
                               gdal_bin = Sys.getenv("WAVA_GDAL_BIN", dirname(Sys.which("gdal_translate"))),
                               overwrite = FALSE,
                               verbose = TRUE) {

  source_files <- file.path(slosh_dir, sprintf("us_Category%d_MOM_Inundation_HIGH.tif", categories))
  gdal_translate <- file.path(gdal_bin, "gdal_translate")

  # Input validation
  stopifnot(
    "slosh_dir does not exist"                      = dir.exists(slosh_dir),
    "categories must be whole numbers from 1 to 5"  = length(categories) > 0 && all(categories %in% 1:5),
    "a requested category's map is not in slosh_dir" = all(file.exists(source_files)),
    "no gdal_translate in gdal_bin; set WAVA_GDAL_BIN to a GDAL that reads LERC" =
      nzchar(gdal_bin) && file.exists(gdal_translate)
  )

  if (verbose) {
    message("Starting SLOSH map conversion...")
    start_time <- Sys.time()
  }

  # Point the external GDAL at its own PROJ database, if it has one, so it
  # doesn't pick up another installation's
  proj_dir <- file.path(dirname(gdal_bin), "share", "proj")
  gdal_env <- if (dir.exists(proj_dir)) c(paste0("PROJ_DATA=", proj_dir), paste0("PROJ_LIB=", proj_dir)) else character()

  run_gdal_translate <- function(args) {
    system2(gdal_translate, args, env = gdal_env, stdout = TRUE, stderr = TRUE)
  }

  # Check this GDAL decodes LERC: convert one cell of the first map
  test_file <- tempfile(fileext = ".tif")
  test_out <- suppressWarnings(run_gdal_translate(c("-q", "-srcwin", 0, 0, 1, 1,
                                                    shQuote(source_files[1]), shQuote(test_file))))
  if (!is.null(attr(test_out, "status")) || !file.exists(test_file)) {
    stop("The GDAL at ", gdal_bin, " can't read LERC-compressed files:\n",
         paste(test_out, collapse = "\n"),
         "\nSet WAVA_GDAL_BIN to one that can, e.g. the conda-forge build.")
  }
  unlink(test_file)

  if (!dir.exists(output_dir)) dir.create(output_dir, recursive = TRUE)

  results <- purrr::map2(categories, source_files, function(category, source_file) {

    output_file <- file.path(output_dir, basename(source_file))

    if (file.exists(output_file) && !overwrite) {
      if (verbose) message("Category ", category, ": ", output_file, " exists, skipping")
      return(tibble::tibble(category, source_file, output_file, status = "skipped"))
    }

    if (verbose) message("Category ", category, ": converting ", basename(source_file), "...")
    map_start <- Sys.time()

    # Write to a temporary name first, so an interrupted run leaves no
    # half-written map under the real name
    partial_file <- sub("\\.tif$", ".partial.tif", output_file)
    out <- run_gdal_translate(c("-q",
                                "--config", "GDAL_NUM_THREADS", "ALL_CPUS",
                                "-co", "COMPRESS=DEFLATE",
                                "-co", "TILED=YES",
                                "-co", "BIGTIFF=YES",
                                "-co", "NUM_THREADS=ALL_CPUS",
                                shQuote(source_file), shQuote(partial_file)))
    if (!is.null(attr(out, "status"))) {
      unlink(partial_file)
      stop("gdal_translate failed for ", basename(source_file), ":\n", paste(out, collapse = "\n"))
    }

    # Check R can open the result before giving it the real name
    terra::rast(partial_file)
    file.rename(partial_file, output_file)

    if (verbose) {
      took <- Sys.time() - map_start
      message("  written to ", output_file, " (", round(took, 1), " ", attr(took, "units"), ")")
    }

    tibble::tibble(category, source_file, output_file, status = "written")
  }) |>
    dplyr::bind_rows()

  # Report timing
  if (verbose) {
    total_time <- Sys.time() - start_time
    message("\nSLOSH map conversion completed in ",
            round(total_time, 2), " ", attr(total_time, "units"))
  }

  invisible(results)
}
