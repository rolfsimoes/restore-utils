#' @title Reclassify temporal consistency using reference class
#' 
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' 
#' @description The function checks over time whether a class is 
#'              present and, if so, reclassifies previous years 
#'              to the target class. This temporal consistency is useful for 
#'              classes that can not be presented in the future if they are not 
#'              present in the past (e.g., forest in INPE-PRODES maps, we can't 
#'              have something else in the past and forest in the future as we are 
#'              not creating original forest).
#' 
#' @param files Character vector of input files
#' @param reference_id Integer representing the reference class id
#' @param target_id Integer representing the target class id
#' @param version Character representing the version
#' @param multicores Integer representing the number of cores
#' @param memsize Integer representing the memory size
#' @param output_dir Character representing the output directory
#' 
#' @returns Character representing the output file
#' 
#' @keywords internal
#' @export
.reclassify_temporal_consistency_reference <- function(files,
                                                       reference_id,
                                                       target_id,
                                                       version,
                                                       multicores,
                                                       memsize,
                                                       output_dir) {
    # Create output directory
    output_dir <- fs::path(output_dir)
    fs::dir_create(output_dir)
    # Define output file
    out_filename <- .reclassify_temp_filename(version)
    out_file <- fs::path(output_dir) / out_filename
    # If result already exists, return it!
    if (file.exists(out_file)) {
        return(out_file)
    }
    # The following functions define optimal parameters for parallel processing
    rast_template <- sits:::.raster_open_rast(files)
    image_size <- list(
        nrows = sits:::.raster_nrows(rast_template),
        ncols = sits:::.raster_ncols(rast_template)
    )
    # Get block size
    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(files))
    # Check minimum memory needed to process one block
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0),
        npaths = length(files),
        nbytes = 8,
        proc_bloat = sits:::.conf("processing_bloat")
    )
    # Update multicores parameter based on size of a single block
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize,
        memsize = memsize,
        multicores = multicores
    )
    # Update block parameter based on the size of memory and number of cores
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize,
        block = block,
        image_size = image_size,
        memsize = memsize,
        multicores = multicores
    )
    # Create chunks
    chunks <- sits:::.chunks_create(
        block = block,
        overlap = 0,
        image_size = image_size,
        image_bbox = sits:::.bbox(
            sits:::.raster_bbox(rast_template),
            default_crs = terra::crs(rast_template)
        )
    )
    # Update chunk to save extra information
    chunks[["files"]] <- rep(list(files), nrow(chunks))
    chunks[["out_filename"]] <- out_filename
    chunks[["reference_id"]] <- reference_id
    chunks[["target_id"]] <- target_id
    # Start workers
    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)
    # Process data!
    block_files <- sits:::.jobs_map_parallel_chr(chunks, function(chunk) {
        # Get chunk block
        block <- sits:::.block(chunk)
        # Get extra context defined by restoreutils
        files <- chunk[["files"]][[1]]
        out_filename <- chunk[["out_filename"]]
        target_id <- chunk[["target_id"]][[1]]
        reference_id <- chunk[["reference_id"]]
        # Define block file name / path
        block_file <- sits:::.file_block_name(
            pattern = tools::file_path_sans_ext(out_filename),
            block = block,
            output_dir = output_dir
        )
        # If block already exists, return it!
        if (file.exists(block_file)) {
            return(block_file)
        }
        # Read raster values
        values <- sits:::.raster_read_rast(files = files, block = block)
        # Call trajectory function in cpp
        values <- restoreutils:::C_trajectory_temporal_consistency_reference(
            data = values,
            reference_class = reference_id,
            target_class = target_id
        )
        # Prepare and save results as raster
        sits:::.raster_write_block(
            files = block_file,
            block = block,
            bbox = sits:::.bbox(chunk),
            values = values,
            data_type = "INT1U",
            missing_value = 255,
            crop_block = NULL
        )
        # Free memory
        gc()
        # Returned block file
        block_file
    }, progress = TRUE)
    # Merge raster blocks
    sits:::.raster_merge_blocks(
        out_files = out_file,
        base_file = files,
        block_files = block_files,
        data_type = "INT1U",
        missing_value = 255,
        multicores = multicores
    )
    # Remove block files
    unlink(block_files)
    # Return!
    return(out_file)
}

#' @title Extract temporal results in brick format to individual maps
#' 
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' 
#' @description The function extracts the temporal results in brick format to individual maps by year.
#' 
#' @param years Integer vector of years
#' @param output_dir Character representing the output directory
#' @param file_brick Character representing the input brick file
#' @param version Character representing the version of the classification
#' 
#' @returns Character vector of output files
#' 
#' @keywords internal
#' @export
reclassify_temporal_results_to_maps <- function(years, output_dir, file_brick, version = "v1") {
    output_dir <- fs::path(output_dir)
    fs::dir_create(output_dir)

    purrr::map_chr(seq_len(length(years)), function(idx) {
        year <- years[idx]
        out_file <- .reclassify_sits_name(version, year)
        out_file <- output_dir / out_file

        message("Processing: ", year)

        sf::gdal_utils(
            util = "translate",
            source = as.character(fs::path_expand(file_brick)),
            destination = as.character(fs::path_expand(out_file)),
            options = sits:::.gdal_params(
                list(
                    "-b"     = as.character(idx),
                    "-of"    = "GTiff",
                    "-co"    = "TILED=YES",
                    "-co"    = "COMPRESS=LZW",
                    "-co"    = "INTERLEAVE=BAND",
                    "-co"    =  "PREDICTOR=2"
                )
            ),
            quiet = FALSE
        )

        sf::gdal_addo(out_file)

        out_file
    })
}

#' @title Remap pixels
#' 
#' @author Felipe Carlos, \email{efelipecarlos@@gmail.com}
#' @author Felipe Carvalho, \email{felipe.carvalho@@inpe.br}
#' 
#' @description The function remaps the pixels of a raster file from a 
#'              source to a target based on a set of rules.
#' 
#' @param file Character representing the input file
#' @param file_out Character representing the output file
#' @param rules tibble with columns `source` and `target` representing the 
#'              remapping rules
#' @param multicores Integer representing the number of cores
#' @param memsize Integer representing the memory size
#' @param output_dir Character representing the output directory
#' 
#' @returns Character representing the output file
#' 
#' @export
reclassify_remap_pixels <- function(file,
                                    file_out,
                                    rules,
                                    multicores,
                                    memsize,
                                    output_dir) {
    # Create output directory
    output_dir <- fs::path(output_dir)
    fs::dir_create(output_dir)
    # If result already exists, return it!
    if (file.exists(file_out)) {
        return(file_out)
    }
    out_filename <- fs::path_file(file_out)
    # The following functions define optimal parameters for parallel processing
    rast_template <- sits:::.raster_open_rast(file)
    image_size <- list(
        nrows = sits:::.raster_nrows(rast_template),
        ncols = sits:::.raster_ncols(rast_template)
    )
    # Get block size
    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(file))
    # Check minimum memory needed to process one block
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0),
        npaths = length(file),
        nbytes = 8,
        proc_bloat = sits:::.conf("processing_bloat")
    )
    # Update multicores parameter based on size of a single block
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize,
        memsize = memsize,
        multicores = multicores
    )
    # Update block parameter based on the size of memory and number of cores
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize,
        block = block,
        image_size = image_size,
        memsize = memsize,
        multicores = multicores
    )
    # Create chunks
    chunks <- sits:::.chunks_create(
        block = block,
        overlap = 0,
        image_size = image_size,
        image_bbox = sits:::.bbox(
            sits:::.raster_bbox(rast_template),
            default_crs = terra::crs(rast_template)
        )
    )
    # Update chunk to save extra information
    chunks[["file"]] <- file
    chunks[["rules"]] <- list(rules)
    # Start workers
    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)
    # Process data!
    block_files <- sits:::.jobs_map_parallel_chr(chunks, function(chunk) {
        # Get chunk block
        block <- sits:::.block(chunk)
        # Get extra context defined by restoreutils
        file <- chunk[["file"]]
        rules <- chunk[["rules"]][[1]]
        # Define block file name / path
        block_file <- sits:::.file_block_name(
            pattern = tools::file_path_sans_ext(out_filename),
            block = block,
            output_dir = output_dir
        )
        # If block already exists, return it!
        if (file.exists(block_file)) {
            return(block_file)
        }
        # Read raster values
        values <- sits:::.raster_read_rast(files = file, block = block)
        for (rule_idx in seq_len(nrow(rules))) {
            rule <- rules[rule_idx,]

            values <- restoreutils:::C_remap_values(
                data   = values,
                source = rule[["source"]],
                target = rule[["target"]]
            )
        }
        # Prepare and save results as raster
        sits:::.raster_write_block(
            files = block_file,
            block = block,
            bbox = sits:::.bbox(chunk),
            values = values,
            data_type = "INT1U",
            missing_value = 255,
            crop_block = NULL
        )
        # Free memory
        gc()
        # Returned block file
        block_file
    }, progress = TRUE)
    # Merge raster blocks
    sits:::.raster_merge_blocks(
        out_files = file_out,
        base_file = file,
        block_files = block_files,
        data_type = "INT1U",
        missing_value = 255,
        multicores = multicores
    )
    # Remove block files
    unlink(block_files)
    # Return!
    return(file_out)
}

#' @title Apply a function to the blocks of rasters on one grid
#'
#' @description Reads `files` block by block, calls `fn` on the values
#'              (one column per file) and writes its result, one column per
#'              output file. Block files go to a new folder, so no block of an
#'              earlier run is reused; each output is merged there and then
#'              moved to its name.
#'
#' @param files Character vector of input files, all on the same grid.
#' @param out_files Character vector of output files.
#' @param fn Function of a values matrix that returns a matrix with
#'           `length(out_files)` columns.
#' @param data_type Data type of the outputs (e.g. "INT1U", "FLT4S").
#' @param missing_value NoData value of the outputs.
#' @param multicores Integer representing the number of cores.
#' @param memsize Integer representing the memory size.
#' @param output_dir Folder of the block files.
#'
#' @returns Character vector of the output files.
#'
#' @keywords internal
#' @noRd
.reclassify_block_apply <- function(files, out_files, fn, data_type,
                                    missing_value, multicores, memsize,
                                    output_dir) {
    # the closures below run in other processes: no promise may reach them
    force(files); force(out_files); force(fn)
    force(data_type); force(missing_value)
    out_files <- as.character(out_files)
    block_dir <- fs::dir_create(fs::file_temp("blocks_", tmp_dir = output_dir))
    on.exit(fs::dir_delete(block_dir), add = TRUE)
    # The following functions define optimal parameters for parallel processing
    rast_template <- sits:::.raster_open_rast(files)
    image_size <- list(
        nrows = sits:::.raster_nrows(rast_template),
        ncols = sits:::.raster_ncols(rast_template)
    )
    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(files[[1]]))
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0),
        npaths = length(files) + length(out_files),
        nbytes = 8,
        proc_bloat = sits:::.conf("processing_bloat")
    )
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize,
        memsize = memsize,
        multicores = multicores
    )
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize,
        block = block,
        image_size = image_size,
        memsize = memsize,
        multicores = multicores
    )
    chunks <- sits:::.chunks_create(
        block = block,
        overlap = 0,
        image_size = image_size,
        image_bbox = sits:::.bbox(
            sits:::.raster_bbox(rast_template),
            default_crs = terra::crs(rast_template)
        )
    )
    patterns <- tools::file_path_sans_ext(basename(out_files))
    block_dir <- as.character(block_dir)
    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)
    block_files <- sits:::.jobs_map_parallel(chunks, function(chunk) {
        block <- sits:::.block(chunk)
        block_files <- vapply(patterns, function(pattern) {
            sits:::.file_block_name(
                pattern = pattern, block = block, output_dir = block_dir
            )
        }, character(1), USE.NAMES = FALSE)
        values <- sits:::.raster_read_rast(files = files, block = block)
        values <- as.matrix(fn(values))
        sits:::.raster_write_block(
            files = block_files,
            block = block,
            bbox = sits:::.bbox(chunk),
            values = values,
            data_type = data_type,
            missing_value = missing_value,
            crop_block = NULL
        )
        gc()
        block_files
    }, progress = FALSE)
    merged <- file.path(block_dir, basename(out_files))
    sits:::.raster_merge_blocks(
        out_files = merged,
        base_file = files[[1]],
        block_files = block_files,
        data_type = data_type,
        missing_value = missing_value,
        multicores = multicores
    )
    for (i in seq_along(out_files)) {
        fs::dir_create(dirname(out_files[[i]]))
        unlink(out_files[[i]])
        fs::file_move(merged[[i]], out_files[[i]])
    }
    out_files
}

#' @title Grid of a raster file
#'
#' @description The geotransform, size and WKT of a raster, with its bounds
#'              computed from the geotransform in double precision.
#'
#' @param file Character representing the raster file.
#'
#' @returns List with `gt`, `ncols`, `nrows`, `wkt` and `bounds`
#'          (xmin, ymin, xmax, ymax).
#'
#' @keywords internal
#' @noRd
.raster_grid <- function(file) {
    ds <- methods::new(gdalraster::GDALRaster, file, read_only = TRUE)
    on.exit(ds$close(), add = TRUE)
    gt <- ds$getGeoTransform()
    ncols <- ds$getRasterXSize()
    nrows <- ds$getRasterYSize()
    list(
        gt = gt,
        ncols = ncols,
        nrows = nrows,
        wkt = sf::gdal_crs(file)$wkt,
        bounds = c(gt[[1]], gt[[4]] + gt[[6]] * nrows,
                   gt[[1]] + gt[[2]] * ncols, gt[[4]])
    )
}

# full precision, so a bound written as text reads back as the same double
.gdal_num <- function(x) {
    sprintf("%.17g", x)
}

#' @title Validate an `aux_cubes` argument: named list, distinct valid names
#' @keywords internal
.reclassify_check_aux_cubes <- function(aux_cubes) {
    if (!length(aux_cubes)) {
        return(invisible(aux_cubes))
    }
    nm <- names(aux_cubes)
    if (is.null(nm) || any(!nzchar(nm))) {
        stop("`aux_cubes` must be a fully named list")
    }
    if (any(duplicated(nm))) {
        stop("`aux_cubes` names must be distinct")
    }
    if ("cube" %in% nm) {
        stop("`aux_cubes` cannot use the reserved name \"cube\"")
    }
    for (x in aux_cubes) {
        if (!inherits(x, "class_cube")) {
            stop("every element of `aux_cubes` must be a class_cube")
        }
        sits:::.check_raster_cube_files(x)
    }
    invisible(aux_cubes)
}

#' @title Expand `resampling` to one value per name in `aux_cubes`
#' @description A single unnamed value applies to every cube in
#' `aux_cubes`; a named vector/list overrides per cube, "near" elsewhere.
#' "none" is accepted as a value: the cube must already be on the grid of
#' the tile (see `align_cerrado_sources()`).
#' @keywords internal
.reclassify_resampling_per_cube <- function(resampling, nm) {
    if (!length(nm)) {
        return(list())
    }
    if (is.null(names(resampling))) {
        out <- stats::setNames(rep(resampling[[1L]], length(nm)), nm)
        return(as.list(out))
    }
    out <- stats::setNames(rep("near", length(nm)), nm)
    common <- intersect(names(resampling), nm)
    out[common] <- unlist(resampling[common])
    as.list(out)
}

#' @title Build the reclassify function for N named cubes
#'
#' @description Generalizes `sits:::.recl_labels_expr_fn()`'s rule DSL from
#' exactly `cube`/`mask` to `cube` plus every name in `aux_cubes`: each
#' literal label in a rule (`cube == "X"`, `lulcbr %in% c(...)`, ...)
#' resolves against the label lookup table of whichever symbol it is being
#' compared to, picked by name.
#'
#' @keywords internal
.reclassify_expr_fn <- function(rules, labels_cube, labels_aux_cubes,
                                exclude_mask_na, preserve_cube_na) {
    if (!all(sits:::.has_name(rules))) {
        stop("`rules` must be a fully named list")
    }
    labels_rule <- setdiff(names(rules), labels_cube)
    names(labels_rule) <- max(sits:::.as_int(names(labels_cube))) +
        seq_along(labels_rule)
    labels <- c(labels_cube, labels_rule)
    labels_code <- sits:::.as_int(names(labels))
    names(labels_code) <- unname(labels)

    label_as_int <- function(label, lut) {
        valid <- label %in% names(lut)
        if (!all(valid)) {
            warning(
                sprintf("invalid label(s) %s", paste0(label[!valid], collapse = ", ")),
                call. = FALSE
            )
            label <- label[valid]
            if (!length(label)) {
                stop("all provided label(s) is(are) invalid")
            }
        }
        unname(lut[label])
    }

    rule_as_int <- function(rule) {
        luts <- c(list(cube = labels_cube), labels_aux_cubes)
        luts <- lapply(luts, function(x) {
            lut <- as.integer(names(x))
            names(lut) <- unname(x)
            lut
        })
        env <- list(
            `(` = function(x) {
                if (!is.call(x)) return(x)
                as.call(list(as.symbol("("), x))
            },
            `!` = function(x) as.call(list(as.symbol("!"), x)),
            `|` = function(e1, e2) as.call(list(as.symbol("|"), e1, e2)),
            `&` = function(e1, e2) as.call(list(as.symbol("&"), e1, e2)),
            `==` = function(e1, e2) {
                if (is.character(e1) && is.symbol(e2)) {
                    e1 <- label_as_int(e1, luts[[as.character(e2)]])
                } else if (is.character(e2) && is.symbol(e1)) {
                    e2 <- label_as_int(e2, luts[[as.character(e1)]])
                } else {
                    stop("== must compare a cube symbol to a literal label")
                }
                as.call(list(as.symbol("=="), e1, e2))
            },
            `!=` = function(e1, e2) {
                if (is.character(e1) && is.symbol(e2)) {
                    e1 <- label_as_int(e1, luts[[as.character(e2)]])
                } else if (is.character(e2) && is.symbol(e1)) {
                    e2 <- label_as_int(e2, luts[[as.character(e1)]])
                } else {
                    stop("!= must compare a cube symbol to a literal label")
                }
                as.call(list(as.symbol("!="), e1, e2))
            },
            `%in%` = function(x, table) {
                if (!is.symbol(x)) {
                    stop("%in% left side must be a cube symbol")
                }
                if (!is.character(table)) {
                    stop("%in% right side must be literal labels")
                }
                table <- label_as_int(table, luts[[as.character(x)]])
                as.call(list(as.symbol("%in%"), x, table))
            },
            `c` = function(...) {
                x <- c(...)
                if (!is.character(x)) {
                    stop("c() must build a vector of literal labels")
                }
                x
            },
            `is.na` = function(x) as.call(list(as.symbol("is.na"), x))
        )
        ns <- lapply(names(luts), as.symbol)
        names(ns) <- names(luts)
        env <- c(env, ns)
        eval(rule, envir = env, enclos = emptyenv())
    }

    rules <- lapply(rules, rule_as_int)

    function(values, aux_values) {
        for (v in aux_values) {
            if (!all(dim(values) == dim(v))) {
                stop("cube and every aux_cubes[[...]] must share the same block shape")
            }
        }
        input_pixels <- nrow(values)
        # A rule built only from `aux_cubes` symbols can fire TRUE over a
        # pixel that is NoData in `cube` itself; no rule here ever means "keep
        # NA" on its own, so `cube`'s own NoData footprint has to be
        # reasserted explicitly at the end, regardless of what any rule did.
        cube_na <- if (preserve_cube_na) is.na(values) else NULL
        env <- c(list(cube = values), aux_values)
        for (label in names(rules)) {
            result <- eval(rules[[label]], envir = env)
            if (!is.logical(result)) {
                stop("a reclassify rule must evaluate to a logical vector")
            }
            values[result] <- labels_code[[label]]
        }
        if (exclude_mask_na && length(aux_values)) {
            na_any <- Reduce(`|`, lapply(aux_values, is.na))
            values[na_any] <- NA
        }
        if (preserve_cube_na) values[cube_na] <- NA
        sits:::.check_processed_values(values, input_pixels)
        values
    }
}

#' @title Stop unless an aux cube is on the grid of the tile
#'
#' @description Used by `resampling = "none"`: same CRS and pixel size, no
#' rotation, an origin on the pixel lattice of the tile, and an extent that
#' covers the tile.
#'
#' @keywords internal
.reclassify_check_aligned <- function(tile_file, aux_files, nm) {
    tg <- .raster_grid(tile_file)
    tol <- 1e-6
    for (f in aux_files) {
        g <- .raster_grid(f)
        gt <- g[["gt"]]
        same_size <- abs(gt[[2]] - tg[["gt"]][[2]]) <= tol * abs(tg[["gt"]][[2]]) &&
            abs(gt[[6]] - tg[["gt"]][[6]]) <= tol * abs(tg[["gt"]][[6]])
        # a rotated raster has no pixel lattice to compare
        not_rotated <- all(c(gt[[3]], gt[[5]], tg[["gt"]][[3]], tg[["gt"]][[5]]) == 0)
        same_crs <- isTRUE(sf::st_crs(g[["wkt"]]) == sf::st_crs(tg[["wkt"]]))
        on_lattice <- FALSE
        covers <- FALSE
        if (same_size && not_rotated) {
            dx <- (gt[[1]] - tg[["gt"]][[1]]) / tg[["gt"]][[2]]
            dy <- (gt[[4]] - tg[["gt"]][[4]]) / tg[["gt"]][[6]]
            on_lattice <- abs(dx - round(dx)) <= tol && abs(dy - round(dy)) <= tol
            # a crop of the tile would read NoData where the tile has data
            pix <- abs(tg[["gt"]][[2]])
            covers <- g[["bounds"]][[1]] <= tg[["bounds"]][[1]] + tol * pix &&
                g[["bounds"]][[2]] <= tg[["bounds"]][[2]] + tol * pix &&
                g[["bounds"]][[3]] >= tg[["bounds"]][[3]] - tol * pix &&
                g[["bounds"]][[4]] >= tg[["bounds"]][[4]] - tol * pix
        }
        if (!(same_crs && same_size && not_rotated && on_lattice && covers)) {
            stop(
                "resampling = \"none\": `", nm, "` is not on the grid of the tile; ",
                "put it there once with align_cerrado_sources()",
                call. = FALSE
            )
        }
    }
    invisible(TRUE)
}

#' @title Reclassify one tile against N named cubes
#' @keywords internal
.reclassify_tile <- function(tile, aux_cubes, band, labels, reclassify_fn,
                             resampling, block, multicores, memsize,
                             output_dir, version, progress) {
    # Parallel workers are separate processes and cannot resolve a lazy
    # promise against the caller's environment, so force every argument now.
    force(resampling); force(aux_cubes)
    out_file <- sits:::.file_derived_name(
        tile = tile, band = band, version = version, output_dir = output_dir
    )
    if (all(sits:::.raster_is_valid(out_file, output_dir = output_dir))) {
        sits:::.check_recovery()
        class_tile <- sits:::.tile_derived_from_file(
            file = out_file, band = band, base_tile = tile,
            derived_class = "class_cube", labels = labels, update_bbox = FALSE
        )
        return(sits:::.tile_update_label(
            tile = class_tile, labels = labels,
            multicores = multicores, memsize = memsize
        ))
    }
    for (nm in names(aux_cubes)) {
        if (identical(resampling[[nm]], "none")) {
            .reclassify_check_aligned(
                sits:::.tile_path(tile),
                purrr::map_chr(aux_cubes[[nm]][["file_info"]], sits:::.fi_paths), nm
            )
        }
    }
    chunks <- sits:::.tile_chunks_create(tile = tile, overlap = 0L, block = block)
    block_files <- sits:::.jobs_map_parallel_chr(chunks, function(chunk) {
        block <- sits:::.block(chunk)
        block_file <- sits:::.file_block_name(
            pattern = sits:::.file_pattern(out_file), block = block,
            output_dir = output_dir
        )
        if (all(sits:::.raster_is_valid(block_file))) {
            return(block_file)
        }
        band_conf <- sits:::.conf_derived_band(derived_class = "class_cube", band = band)

        aux_values <- stats::setNames(vector("list", length(aux_cubes)), names(aux_cubes))
        for (nm in names(aux_cubes)) {
            mask_block_file <- sits:::.file_block_name(
                pattern = sits:::.file_pattern(out_file, suffix = paste0("_", nm)),
                block = block, output_dir = output_dir
            )
            unlink(mask_block_file)
            sits:::.gdal_template_block(
                block = block, bbox = sits:::.bbox(chunk), file = mask_block_file,
                nlayers = 1L, miss_value = sits:::.miss_value(band_conf),
                data_type = sits:::.data_type(band_conf)
            )
            paths <- purrr::map_chr(aux_cubes[[nm]][["file_info"]], sits:::.fi_paths)
            # "none": the aux file is on the tile grid, so near is an identity
            method <- resampling[[nm]]
            if (identical(method, "none")) method <- "near"
            .gdal_warp_into(
                file = mask_block_file, base_files = paths, resampling = method
            )
            mask_tile <- sits:::.tile_derived_from_file(
                file = mask_block_file, band = "class",
                base_tile = sits:::.tile(aux_cubes[[nm]]),
                derived_class = "class_cube", update_bbox = TRUE
            )
            aux_values[[nm]] <- sits:::.tile_read_block(
                tile = mask_tile, band = sits:::.tile_bands(mask_tile), block = NULL
            )
            unlink(mask_block_file)
        }

        values <- sits:::.tile_read_block(
            tile = tile, band = sits:::.tile_bands(tile), block = block
        )
        values <- reclassify_fn(values = values, aux_values = aux_values)
        if (sits:::.has_not(values)) {
            values <- rep(NA, sits:::.block_size(block))
        }
        offset <- sits:::.offset(band_conf)
        if (sits:::.has(offset) && offset != 0.0) values <- values - offset
        scale <- sits:::.scale(band_conf)
        if (sits:::.has(scale) && scale != 1.0) values <- values / scale

        sits:::.raster_write_block(
            files = block_file, block = block, bbox = sits:::.bbox(chunk),
            values = values, data_type = sits:::.data_type(band_conf),
            missing_value = sits:::.miss_value(band_conf), crop_block = NULL
        )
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
}

#' @title Reclassify a class_cube against any number of named cubes
#'
#' @description Extends `sits::sits_reclassify()`'s `cube`/`mask` rule DSL
#' (which only ever accepts two cubes) to `cube` plus every name in
#' `aux_cubes`, so a single rule can combine conditions on several sources
#' directly (`lulcbr == "Água" | prodes == "Hidrografia"`) instead of
#' chaining pairwise `sits_reclassify()` calls by hand.
#'
#' @param cube      The accumulator class_cube (defines the output grid).
#'                  Rules reference it as `cube`.
#' @param aux_cubes Named list of auxiliary class_cubes rules may reference
#'                  by name. Names must be distinct, non-empty, and not
#'                  "cube".
#' @param rules     Named list of rule expressions, as in
#'                  `sits::sits_reclassify()`.
#' @param resampling Passed to the block/mask alignment step, per source:
#'                  a single value applies to every `aux_cubes` entry; a
#'                  named vector/list overrides per name ("near" elsewhere).
#'                  "none" means the cube is already on the grid of `cube`
#'                  (see `align_cerrado_sources()`): it is checked, then read
#'                  with near; an off-grid cube stops.
#' @param exclude_mask_na Blank a pixel to NA when it is NA on any of
#'                  `aux_cubes` (logical, default TRUE).
#' @param preserve_cube_na Keep a pixel NA in the output whenever it is NA
#'                  in `cube` itself, regardless of what any rule assigned
#'                  there (logical, default FALSE). `gdal_pcalc`'s own
#'                  reference masks collapse a source domain gap into
#'                  "Background" (`numpy.where(cond, label, 0)` treats a
#'                  missing input the same as a false condition), so
#'                  FALSE is what reproduces that pipeline; set TRUE only
#'                  where `cube` really carries a domain that must not be
#'                  filled in. Independent of `exclude_mask_na`, which
#'                  governs `aux_cubes` instead.
#' @param multicores,memsize,output_dir,version,progress As in
#'                  `sits::sits_reclassify()`.
#'
#' @keywords internal
.reclassify <- function(cube, aux_cubes = list(), rules, resampling = "near",
                        exclude_mask_na = TRUE, preserve_cube_na = FALSE,
                        multicores = 2L, memsize = 4L, output_dir,
                        version = "v1", progress = TRUE) {
    sits:::.check_raster_cube_files(cube)
    .reclassify_check_aux_cubes(aux_cubes)
    sits:::.check_int_parameter(memsize, min = 1L, max = 16384L)
    sits:::.check_int_parameter(multicores, min = 1L, max = 2048L)
    sits:::.check_output_dir(output_dir)
    version <- sits:::.message_version(version)
    progress <- sits:::.message_progress(progress)

    resampling <- .reclassify_resampling_per_cube(resampling, names(aux_cubes))

    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(sits:::.tile_path(cube)))
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0L),
        npaths = 2L + length(aux_cubes), nbytes = 4L,
        proc_bloat = sits:::.conf("processing_bloat")
    )
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize, memsize = memsize, multicores = multicores
    )
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize, block = block,
        image_size = sits:::.tile_size(sits:::.tile(cube)),
        memsize = memsize, multicores = multicores
    )
    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)

    rules <- as.list(substitute(rules, environment()))[-1L]

    reclassify_fn <- .reclassify_expr_fn(
        rules = rules,
        labels_cube = sits:::.cube_labels(cube),
        labels_aux_cubes = lapply(aux_cubes, sits:::.cube_labels),
        exclude_mask_na = exclude_mask_na,
        preserve_cube_na = preserve_cube_na
    )

    aux_cubes <- lapply(aux_cubes, function(x) sits:::.cube_filter_bands(cube = x, bands = "class"))

    class_cube <- sits:::.cube_foreach_tile(cube, function(tile, aux_cubes) {
        aux_cubes <- lapply(aux_cubes, function(x) {
            sits:::.try(
                sits:::.cube_filter_spatial(cube = x, roi = sits:::.tile_bbox(tile)),
                .msg_error = sits:::.conf("messages", "sits_reclassify_mask_intersect")
            )
        })
        cube_labels <- sits:::.recl_labels_new(cube, rules)
        .reclassify_tile(
            tile = tile, aux_cubes = aux_cubes, band = "class", labels = cube_labels,
            reclassify_fn = reclassify_fn, resampling = resampling,
            block = block, multicores = multicores, memsize = memsize,
            output_dir = output_dir, version = version, progress = progress
        )
    }, aux_cubes = aux_cubes)
    class(class_cube) <- c("class_cube", class(class_cube))
    class_cube
}

# one method table: the resampling and the data type of each source
.cerrado_align_methods <- function() {
    list(
        terraclass = list(resampling = "mode", data_type = "INT1U", miss_value = 255),
        mapbiomas = list(resampling = "mode", data_type = "INT1U", miss_value = 255),
        ghsl = list(resampling = "cubicspline", data_type = "INT2U", miss_value = 65535)
    )
}

#' @title Put one source on the grid of a reference raster
#'
#' @description A template on the whole grid of `reference_file`, then
#' `.gdal_warp_into()` from the source; one function puts a source on a grid.
#'
#' @keywords internal
#' @noRd
.align_source_into <- function(file, reference_file, out_file, resampling,
                               data_type, miss_value) {
    grid <- .raster_grid(reference_file)
    bbox <- list(
        xmin = grid[["bounds"]][[1]], ymin = grid[["bounds"]][[2]],
        xmax = grid[["bounds"]][[3]], ymax = grid[["bounds"]][[4]],
        crs = grid[["wkt"]]
    )
    block <- list(col = 1L, row = 1L, ncols = grid[["ncols"]], nrows = grid[["nrows"]])
    unlink(out_file)
    sits:::.gdal_template_block(
        block = block, bbox = bbox, file = out_file, nlayers = 1L,
        miss_value = miss_value, data_type = data_type
    )
    .gdal_warp_into(file = out_file, base_files = file, resampling = resampling)
}

#' @title Align the SPEC v1.7 sources to the LULCBR grid, once
#'
#' @description Writes each TerraClass, MapBiomas or GHSL file on the grid of
#' `reference_file`, so the rules read it with `resampling = "none"`. The
#' method follows the source: `mode` for TerraClass and MapBiomas (Byte,
#' NoData 255), `cubicspline` for GHSL (UInt16, NoData 65535).
#'
#' @param files Named character vector of source files; each name is
#'   `<source>_<year>`, with source `terraclass`, `mapbiomas` or `ghsl`.
#' @param reference_file Character, a raster on the target grid (LULCBR).
#' @param output_dir Character, where `<name>.tif` is written.
#'
#' @returns Named character vector of the aligned files.
#'
#' @export
align_cerrado_sources <- function(files, reference_file, output_dir) {
    nm <- names(files)
    if (is.null(nm) || any(!nzchar(nm))) {
        stop("`files` must be a fully named character vector", call. = FALSE)
    }
    methods <- .cerrado_align_methods()
    source <- sub("_[^_]*$", "", nm)
    unknown <- setdiff(source, names(methods))
    if (length(unknown)) {
        stop("unknown source: ", paste(unknown, collapse = ", "), call. = FALSE)
    }
    fs::dir_create(output_dir)
    out <- stats::setNames(character(length(files)), nm)
    for (i in seq_along(files)) {
        m <- methods[[source[[i]]]]
        out_file <- as.character(fs::path(output_dir, paste0(nm[[i]], ".tif")))
        tmp_file <- paste0(out_file, ".tmp.tif")
        .align_source_into(
            file = as.character(files[[i]]), reference_file = reference_file,
            out_file = tmp_file, resampling = m[["resampling"]],
            data_type = m[["data_type"]], miss_value = m[["miss_value"]]
        )
        if (!file.rename(tmp_file, out_file)) {
            stop("cannot rename ", tmp_file, " to ", out_file, call. = FALSE)
        }
        out[[i]] <- out_file
    }
    out
}
