#' @title Rasterize vector segments using GDAL
#'
#' @description
#' Converts vector segments to raster format using \code{gdalUtilities::gdal_rasterize}.
#' The function reads a vector file, converts class attributes to numeric values,
#' and rasterizes them at the specified resolution.
#'
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#'
#' @param file Input vector file path (e.g., .gpkg, .shp)
#' @param res Target resolution for the output raster (in map units)
#' @param output_dir Directory where the output raster will be saved
#' @param crs Output CRS
#' @param style Optional data frame with columns 'name', 'index', and 'color'
#'   for class mapping. If NULL, classes are automatically numbered.
#' @param type GDAL data type for output raster (default: "Int16")
#' @param gdal_config Named list of additional configuration options to pass
#'   to gdalUtilities::gdal_rasterize. These will override or extend default
#'   GDAL options. Example: list(co = c("COMPRESS=LZW"), init = 0)
#'
#' @returns Path to the generated raster file
#'
#' @examples
#' \dontrun{
#' gdal_rasterize_segments(
#'   file = "segments.gpkg",
#'   res = 30,
#'   output_dir = "output/"
#' )
#' }
#'
#' @export
gdal_rasterize_segments <- function(file, res, output_dir, crs = crs_bdc(),
                                    style = NULL, type = "Int16", gdal_config = list()) {
    stopifnot(!is.null(res))
    stopifnot(!is.null(file))
    stopifnot(!is.null(output_dir))

    # create output dir
    fs::dir_create(output_dir, recurse = TRUE)

    # expand paths
    file <- fs::path_expand(file)
    output_dir <- fs::path_expand(output_dir)

    # define output files
    output_file_base <- fs::path(output_dir) / fs::path_file(file) |>
                        fs::path_ext_remove()

    output_file <- stringr::str_c(output_file_base, ".tif")
    output_style <- stringr::str_c(output_file_base, ".qml")

    if (fs::file_exists(output_file)) {{
        return(output_file)
    }}

    file_sf <- sf::st_read(file, quiet = TRUE)

    if (is.null(style)) {
        cli::cli_alert_warning(
            paste0(
                "Style not defined. Using random colors, ",
                "which is not recommended"
            )
        )

        file_sf <- file_sf |>
            dplyr::mutate(class_num = .data[["class"]] |>
                              as.factor() |>
                              as.numeric())

        style <- file_sf |>
            tibble::as_tibble() |>
            dplyr::select(dplyr::all_of(c("class", "class_num"))) |>
            dplyr::distinct(.data[["class"]], .data[["class_num"]]) |>
            dplyr::mutate(color = pals::brewer.piyg(n = dplyr::n())) |>
            dplyr::rename("index" = "class_num",
                          "color" = "color",
                          "name" = "class") |>
            dplyr::arrange(.data[["index"]])

    } else {
        file_sf <- file_sf |>
            dplyr::rename("name" = "class") |>
            dplyr::left_join(style |> dplyr::select(dplyr::all_of(c(
                "name", "index"
            )))) |>
            dplyr::mutate(
                class_num = .data[["index"]]
            )
    }

    file_bbox <- sf::st_bbox(file_sf)

    # Create vector file with `class` converted
    file_gpkg <- fs::file_temp(ext = ".gpkg")

    sf::st_write(obj = file_sf, dsn = file_gpkg)

    # Prepare default GDAL rasterize options
    default_config <- list(
        src_datasource = file_gpkg,
        dst_filename   = output_file,
        a              = "class_num",
        at             = TRUE,
        q              = TRUE,
        tr             = c(res, res),
        te             = file_bbox,
        ot             = type,
        init           = 255,
        a_nodata       = 255,
        co             = c(
            "COMPRESS=ZSTD",
            "PREDICTOR=2",
            "ZSTD_LEVEL=1",
            "BIGTIFF=YES"
        ),
        a_srs          = crs_bdc()
    )

    # Merge user config with defaults (user config takes precedence)
    final_config <- utils::modifyList(default_config, gdal_config)

    # Rasterize using merged configuration
    do.call(gdalUtilities::gdal_rasterize, final_config)

    # Save style
    sits:::.colors_qml(color_table = style, file = output_style)

    # Return!
    output_file
}

#' @title Burn a vector layer onto a cube's grid, block by block
#'
#' @description Burns `vector` onto the grid of `cube` and returns a
#' `class_cube`. Only the geometry of `cube` is used. Pixels the vector does
#' not cover get `init`.
#'
#' @param cube A raster cube that defines the destination grid.
#' @param vector Path to a vector file readable by OGR.
#' @param field Attribute to burn: a field of `vector`, or a column of `sql`.
#' @param sql Optional OGR SQL `SELECT` that derives the features and `field`.
#' @param init Class value of the pixels the vector does not cover.
#' @param labels Named vector of the burned codes and their class names.
#'
#' @keywords internal
.rasterize_cube <- function(cube, vector, field, sql = NULL, init, labels,
                            band = "class", multicores, memsize,
                            output_dir, version, progress) {
    # Parallel workers are separate processes and cannot resolve a lazy
    # promise against the caller's environment, so force every argument now.
    force(cube); force(vector); force(field); force(sql); force(init)
    force(labels); force(band); force(output_dir); force(version)
    band_conf <- sits:::.conf_derived_band(
        derived_class = "class_cube", band = band
    )
    miss_value <- sits:::.miss_value(band_conf)
    # `init` is a class value: equal to the missing value it would be NoData
    stopifnot(init != miss_value)
    options <- c("-a", field)
    if (!is.null(sql)) {
        options <- c(options, "-sql", sql)
    }

    block <- sits:::.raster_file_blocksize(
        sits:::.raster_open_rast(sits:::.tile_path(cube))
    )
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0L),
        npaths = 1L, nbytes = 4L, proc_bloat = sits:::.conf("processing_bloat")
    )
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize, memsize = memsize,
        multicores = multicores
    )
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize, block = block,
        image_size = sits:::.tile_size(sits:::.tile(cube)),
        memsize = memsize, multicores = multicores
    )

    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)

    out_cube <- sits:::.cube_foreach_tile(cube, function(tile) {
        out_file <- sits:::.file_derived_name(
            tile = tile, band = band, version = version, output_dir = output_dir
        )
        if (all(sits:::.raster_is_valid(out_file, output_dir = output_dir))) {
            class_tile <- sits:::.tile_derived_from_file(
                file = out_file, band = band, base_tile = tile,
                derived_class = "class_cube", labels = labels,
                update_bbox = FALSE
            )
            return(sits:::.tile_update_label(
                tile = class_tile, labels = labels,
                multicores = multicores, memsize = memsize
            ))
        }
        chunks <- sits:::.tile_chunks_create(
            tile = tile, overlap = 0L, block = block
        )
        block_files <- sits:::.jobs_map_parallel_chr(chunks, function(chunk) {
            block <- sits:::.block(chunk)
            block_file <- sits:::.file_block_name(
                pattern = sits:::.file_pattern(out_file), block = block,
                output_dir = output_dir
            )
            if (all(sits:::.raster_is_valid(block_file))) {
                return(block_file)
            }
            # The template is filled with the missing value, not `init`, so
            # the pixels the burn does not reach read back as NA.
            tmp_file <- sits:::.file_block_name(
                pattern = sits:::.file_pattern(out_file, suffix = "_tmp"),
                block = block, output_dir = output_dir
            )
            sits:::.gdal_template_block(
                block = block, bbox = sits:::.bbox(chunk), file = tmp_file,
                nlayers = 1L, miss_value = miss_value,
                data_type = sits:::.data_type(band_conf)
            )
            sf::gdal_utils(
                util = "rasterize", source = vector, destination = tmp_file,
                options = options, quiet = TRUE
            )
            values <- sits:::.raster_get_values(sits:::.raster_open_rast(tmp_file))
            values[is.na(values)] <- init
            sits:::.raster_write_block(
                files = block_file, block = block, bbox = sits:::.bbox(chunk),
                values = values, data_type = sits:::.data_type(band_conf),
                missing_value = miss_value, crop_block = NULL
            )
            unlink(tmp_file)
            gc()
            block_file
        }, progress = progress)
        class_tile <- sits:::.tile_derived_merge_blocks(
            file = out_file, band = band, labels = labels, base_tile = tile,
            block_files = block_files, derived_class = "class_cube",
            multicores = sits:::.jobs_multicores(), update_bbox = FALSE
        )
        sits:::.tile_update_label(
            tile = class_tile, labels = labels,
            multicores = multicores, memsize = memsize
        )
    })
    class(out_cube) <- c("class_cube", class(out_cube))
    out_cube
}
