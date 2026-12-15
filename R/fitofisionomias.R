#' @title Fitofisionomias output legend
#'
#' @description Same natural-class names LULCBR itself uses for 2..6
#' (`labels_cerrado_classification()`) plus "0" for a pixel that was never
#' natural in any of the 10 years. `reclassify_cer_fitofisionomias()`'s
#' only other possible value, 255, is NoData and carries no label.
#'
#' @export
labels_fitofisionomias_cerrado <- function() {
    lulcbr_labels <- labels_cerrado_classification()
    c("0" = "NaoNatural", lulcbr_labels[c("2", "3", "4", "5", "6")])
}

.fitofisionomias_cerrado_dir <- function(version) {
    base_dir <- "data/derived/masks/base/fitofisionomias_cerrado"
    base_dir <- .project_env_variable("MASK_FITOFISIONOMIAS_CERRADO_BASE_DIR", base_dir)

    fs::path(base_dir) / version
}

#' @title Load a Fitofisionomias synthesis raster as a class_cube
#'
#' @param fito_file Path returned by `reclassify_cer_fitofisionomias()`.
#' @param version    Version tag for the cached sits-named copy.
#'
#' @export
load_fitofisionomias_cerrado <- function(fito_file, version = "v1",
                                         multicores = 2L, memsize = 4L,
                                         progress = FALSE) {
    fito_dir <- .fitofisionomias_cerrado_dir(version)
    fs::dir_create(fito_dir)
    named <- fito_dir / sprintf(
        "FITO_SYN_MOSAIC_2016-01-01_2025-12-31_class_%s.tif", version
    )
    fs::file_copy(fito_file, named, overwrite = TRUE)
    sits::sits_cube(
        source = "MPC", collection = "LANDSAT-C2-L2",
        data_dir = fito_dir,
        multicores = multicores, memsize = memsize,
        parse_info = c(
            "satellite", "sensor", "tile", "start_date", "end_date",
            "band", "version"
        ),
        bands = "class",
        labels = labels_fitofisionomias_cerrado(),
        version = version,
        progress = progress
    )
}
