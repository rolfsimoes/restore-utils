#' @title Add overviews into tiff files
#'
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#'
#' @param cube a sits classification cube.
#'
#' @returns character with classified files.
#'
#' @export
gdal_addo <- function(cube) {
    # Combine file info
    files <- dplyr::bind_rows(cube[["file_info"]])

    # Add overviews into tiff files
    purrr::map(files[["path"]], sf::gdal_addo)

    # Return !
    return(invisible(files))
}

#' @title Warp files into an existing template
#'
#' @description Warps `base_files` into `file`, which keeps its grid.
#' It does the work of `sits:::.gdal_merge_into()` of `sits` dev, with the
#' `resampling` argument that the CRAN release 2.0.0 lacks. The exact
#' transformation (`-et 0`) is used because each block is warped on its own
#' and the approximate one can give a pixel two values in two blocks.
#'
#' @param file         Existing file to be written to (with path).
#' @param base_files   Files to be copied from (with path).
#' @param resampling   Resampling method of gdalwarp (option `-r`).
#'
#' @returns Name of the file that was written to.
#'
#' @keywords internal
#' @noRd
.gdal_warp_into <- function(file, base_files, resampling = "near") {
    tryCatch(
        {
            sf::gdal_utils(
                util = "warp", source = base_files, destination = file[[1L]],
                options = c(
                    "-wo", "NUM_THREADS=1", "-r", resampling,
                    "-et", "0", "-q"
                ),
                quiet = TRUE
            )
        },
        error = function(e) {
            unlink(file)
            stop(e)
        },
        finally = unlink(paste0(file, ".aux.xml"))
    )
    file
}
