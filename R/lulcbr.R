.lulcbr_cerrado_dir <- function(version, year) {
    base_dir <- "data/derived/masks/base/lulcbr_cerrado"
    base_dir <- .project_env_variable("MASK_LULCBR_CERRADO_BASE_DIR", base_dir)

    fs::path(base_dir) / version / year
}

.lulcbr_cerrado_rds <- function(lulcbr_dir) {
    fs::path(lulcbr_dir) / "lulcbr.rds"
}

#' @title Load one year of LULCBR Cerrado as a class cube
#'
#' @param year Integer year, 2016 to 2025.
#' @param version Version of the source rasters.
#' @param multicores Number of cores.
#' @param memsize Memory available, in GB.
#' @param progress Show the progress bar of `sits_cube()`.
#'
#' @export
load_lulcbr_cerrado <- function(year, version = "v1", multicores = 2L,
                                memsize = 4L, progress = FALSE) {
    lulcbr_dir <- .lulcbr_cerrado_dir(version, year)
    lulcbr_rds <- .lulcbr_cerrado_rds(lulcbr_dir)

    if (fs::file_exists(lulcbr_rds)) {
        return(readRDS(lulcbr_rds))
    }

    lulcbr <- sits::sits_cube(
        source = "MPC", collection = "LANDSAT-C2-L2",
        data_dir = lulcbr_dir,
        multicores = multicores, memsize = memsize,
        parse_info = c(
            "satellite", "sensor", "tile", "start_date", "end_date",
            "band", "version"
        ),
        bands = "class",
        labels = labels_cerrado_classification(),
        version = version,
        progress = progress
    )
    saveRDS(lulcbr, lulcbr_rds)
    lulcbr
}
