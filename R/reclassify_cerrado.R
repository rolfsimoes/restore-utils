#' @export
reclassify_cer_rule0_natveg <- function(cube, mask, multicores, memsize, output_dir, version, exclude_mask_na = FALSE) {

    # Labels that will not be included in mask
    not_included_labels <- c(
        "31 - Área Antropizada",
        "32 - Corpos d'Água",
        "34 - Não Observado"
    )

    # Filter labels to be included in mask
    labels_to_mask <- setdiff(
        unname(sits::sits_labels(mask)), not_included_labels
    )

    # Build rules expression: each label will be a class
    expressions <- lapply(labels_to_mask, function(label) {
        bquote(mask == .(label))
    })

    names(expressions) <- labels_to_mask

    rules_expression <- as.call(c(bquote(list), expressions))

    # reclassify!
    cube <- eval(bquote(
        sits::sits_reclassify(
            cube = cube,
            mask = mask,
            rules = .(rules_expression),
            exclude_mask_na = exclude_mask_na,
            multicores = multicores,
            memsize = memsize,
            output_dir = output_dir,
            version = version
        )
    ))

    .reclassify_save_rds(cube, output_dir, version)
}

#' @export
reclassify_cer_rule1_veg <- function(cube, mask, multicores, memsize, output_dir, version, exclude_mask_na = FALSE) {

    # Cube labels
    cube_labels <- c(
        "Cerrado",
        "Cerradao",
        "Open-Cerrado"
    )

    # Mask labels
    mask_labels <- sits::sits_labels(mask)

    # Build rules expression: each label will be a class
    expressions <- lapply(mask_labels, function(mask_label) {
        lapply(cube_labels, function(cube_label) {
            bquote(mask == .(mask_label) & cube == .(cube_label))
        })
    })

    # Transform to an unique level list
    expressions <- unlist(expressions)

    # Create mask labels
    labels_to_mask <- sapply(mask_labels, function(mask_label) {
        glue::glue("{cube_labels}-{mask_label}")
    }, USE.NAMES = FALSE)

    # Add labels for the output list
    names(expressions) <- c(labels_to_mask)

    # Transform to call
    rules_expression <- as.call(c(bquote(list), expressions))

    # reclassify!
    cube <- eval(bquote(
        sits::sits_reclassify(
            cube = cube,
            mask = mask,
            rules = .(rules_expression),
            exclude_mask_na = exclude_mask_na,
            multicores = multicores,
            memsize = memsize,
            output_dir = output_dir,
            version = version
        )
    ))

    .reclassify_save_rds(cube, output_dir, version)
}

#' @export
reclassify_cer_rule3_agr_anual <- function(cube, mask, multicores, memsize, output_dir, version, rarg_year, exclude_mask_na = FALSE) {

    if (rarg_year < 2018) {
        return(cube)
    }

    cube <- sits::sits_reclassify(
        cube = cube,
        mask = mask,
        rules = list(
            "Agricultura anual" = cube == "Agricultura anual" |
                mask %in% c("CULTURA AGRICOLA TEMPORARIA DE 1 CICLO",
                            "CULTURA AGRICOLA TEMPORARIA DE MAIS DE 1 CICLO")
        ),
        exclude_mask_na = exclude_mask_na,
        multicores = multicores,
        memsize = memsize,
        output_dir = output_dir,
        version = version
    )

    .reclassify_save_rds(cube, output_dir, version)
}

#' @export
reclassify_cer_rule4_semi_perene <- function(cube, mask, multicores, memsize, output_dir, version, rarg_year, exclude_mask_na = FALSE) {

    if (rarg_year < 2018) {
        return(cube)
    }

    cube <- sits::sits_reclassify(
        cube = cube,
        mask = mask,
        rules = list(
            "Cana" = cube == "Cana" | mask == "CULTURA AGRICOLA SEMIPERENE"
        ),
        exclude_mask_na = exclude_mask_na,
        multicores = multicores,
        memsize = memsize,
        output_dir = output_dir,
        version = version
    )

    .reclassify_save_rds(cube, output_dir, version)
}

#' @export
reclassify_cer_rule5_perene <- function(cube, mask, multicores, memsize, output_dir, version, rarg_year, exclude_mask_na = FALSE) {

    if (rarg_year < 2018) {
        return(cube)
    }

    cube <- sits::sits_reclassify(
        cube = cube,
        mask = mask,
        rules = list(
            "Agricultura Perene" = cube == "Agricultura Perene" | mask == "CULTURA AGRICOLA PERENE"
        ),
        exclude_mask_na = exclude_mask_na,
        multicores = multicores,
        memsize = memsize,
        output_dir = output_dir,
        version = version
    )

    .reclassify_save_rds(cube, output_dir, version)
}

#' @export
reclassify_cer_rule6_silviculture <- function(cube, mask, multicores, memsize, output_dir, version, rarg_year, exclude_mask_na = FALSE) {

    if (rarg_year < 2018) {
        return(cube)
    }

    cube <- sits::sits_reclassify(
        cube = cube,
        mask = mask,
        rules = list(
            "Silvicultura" = cube == "Silvicultura" | mask == "SILVICULTURA"
        ),
        exclude_mask_na = exclude_mask_na,
        multicores = multicores,
        memsize = memsize,
        output_dir = output_dir,
        version = version
    )

    .reclassify_save_rds(cube, output_dir, version)
}

#' @title Crop classes of the crop correction
#'
#' @description LULCBR code and harmonized TerraClass code of each crop class
#'              (Cerrado SPEC, section 2.1.1), in the tie order of the map:
#'              Annual crop, Perennial crop, Sugarcane, Silviculture.
#'
#' @returns A data frame with columns `class` and `tc_code`.
#'
#' @keywords internal
#' @noRd
.crop_correction_classes <- function() {
    table <- .terraclass_cerrado_harmonized_table()
    tc_classes <- c("temporary crop", "perennial crop",
                    "semiperennial crop", "silviculture")
    tc_code <- vapply(tc_classes, function(tc_class) {
        code <- unique(table[["code"]][table[["class"]] == tc_class])
        if (length(code) != 1L) {
            stop("TerraClass class '", tc_class, "' must have one code")
        }
        code
    }, integer(1), USE.NAMES = FALSE)
    data.frame(class = c(1L, 8L, 10L, 9L), tc_code = tc_code)
}

#' @title Exp of one crop class in one year
#'
#' @description The mean of `b_file` on blocks of k x k pixels anchored at the
#'              top-left of the grid, refined back to the grid by cubic
#'              B-spline; NoData (-1) is left out of both warps.
#'
#' @keywords internal
#' @noRd
.crop_correction_exp <- function(b_file, exp_file, grid, k, threads = 1L) {
    gt <- grid[["gt"]]
    coarse_res <- gt[[2]] * k
    coarse_ncols <- ceiling(grid[["ncols"]] / k)
    coarse_nrows <- ceiling(grid[["nrows"]] / k)
    coarse_file <- paste0(tools::file_path_sans_ext(exp_file), "-avg.tif")
    on.exit(unlink(coarse_file), add = TRUE)
    # no -t_srs: the target takes the SRS of the source, so no reprojection
    sf::gdal_utils(
        util = "warp",
        source = as.character(b_file),
        destination = as.character(coarse_file),
        options = c(
            "-of", "GTiff",
            "-te", .gdal_num(c(gt[[1]], gt[[4]] - coarse_res * coarse_nrows,
                               gt[[1]] + coarse_res * coarse_ncols, gt[[4]])),
            "-tr", .gdal_num(c(coarse_res, coarse_res)),
            "-r", "average",
            "-multi", "-wo", paste0("NUM_THREADS=", threads),
            "-et", "0",
            "-overwrite"
        ),
        quiet = TRUE
    )
    sf::gdal_utils(
        util = "warp",
        source = as.character(coarse_file),
        destination = as.character(exp_file),
        options = c(
            "-of", "GTiff",
            "-te", .gdal_num(grid[["bounds"]]),
            "-tr", .gdal_num(c(gt[[2]], -gt[[6]])),
            "-r", "cubicspline",
            "-multi", "-wo", paste0("NUM_THREADS=", threads),
            "-et", "0",
            "-overwrite"
        ),
        quiet = TRUE
    )
    exp_file
}

#' @title Exp of the j-th crop class, as a job of a worker process
#'
#' @description A function of the package, so that only its arguments, and not
#'              the frame of the caller, are sent to the worker.
#'
#' @keywords internal
#' @noRd
.crop_correction_exp_job <- function(j, b_files, exp_files, grid, k, threads) {
    .crop_correction_exp(b_files[[j]], exp_files[[j]], grid, k, threads)
}

#' @title Crop correction of LULCBR Cerrado
#'
#' @description Cerrado SPEC section 2.1.1: per crop class c, the backward
#'              cascade S_c(N) = LULCBR_N[c] | (Exp(LULCBR_N[c]) > t &
#'              S_c(N+1)) from S_c(N0) = LULCBR_N0[c] | TC_N0[c], with N0 the
#'              year after the newest of `years`; then the corrected LULCBR of
#'              each year. Exp is the mean on blocks of k x k pixels refined
#'              by cubic B-spline, NoData left out (GDAL warps).
#'
#' @param lulcbr_files Character vector of LULCBR files named by year; it
#'                     holds `years` and the year after the newest.
#' @param tc_harmonized Character, the harmonized TerraClass of that year
#'                      (`prepare_terraclass_cerrado_harmonized()`).
#' @param years Integer vector of consecutive years to correct.
#' @param k Integer, the block side of Exp, in pixels.
#' @param t Double, the threshold of Exp.
#' @param multicores Integer representing the number of cores.
#' @param memsize Integer representing the memory size.
#' @param output_dir Character representing the output directory.
#' @param version Character representing the version of the output.
#'
#' @returns Character vector of the corrected LULCBR files, named by year.
#'          `output_dir/work` keeps S_c of every year as `s_<c>_<N>.tif`.
#'
#' @export
reclassify_cer_crop_correction <- function(lulcbr_files, tc_harmonized,
                                           years, k = 13L, t = 0.24,
                                           multicores, memsize,
                                           output_dir, version = "v1") {
    years <- sort(as.integer(years), decreasing = TRUE)
    start_year <- years[[1]] + 1L
    if (!all(diff(years) == -1L)) {
        stop("years must be consecutive")
    }
    if (is.null(names(lulcbr_files)) ||
        !all(as.character(c(start_year, years)) %in% names(lulcbr_files))) {
        stop("lulcbr_files must be named by year and hold ",
             paste(c(start_year, years), collapse = " "))
    }
    lulcbr_files <- vapply(lulcbr_files, as.character, character(1))
    tc_harmonized <- as.character(tc_harmonized)
    k <- as.integer(k); t <- as.numeric(t)
    output_dir <- fs::path(output_dir)
    work_dir <- output_dir / "work"
    fs::dir_create(work_dir)
    crops <- .crop_correction_classes()
    classes <- crops[["class"]]
    tc_codes <- crops[["tc_code"]]
    s_file <- function(cls, year) {
        as.character(work_dir / sprintf("s_%d_%d.tif", cls, year))
    }
    # S_c of the start year, minus the NoData of its LULCBR
    .reclassify_block_apply(
        files = c(lulcbr_files[[as.character(start_year)]], tc_harmonized),
        out_files = s_file(classes, start_year),
        fn = function(values) {
            raw <- values[, 1]
            tc <- values[, 2]
            s <- vapply(seq_along(classes), function(j) {
                s <- (!is.na(raw) & raw == classes[[j]]) |
                    (!is.na(tc) & tc == tc_codes[[j]])
                as.numeric(s & !is.na(raw))
            }, numeric(length(raw)))
            matrix(s, ncol = length(classes))
        },
        data_type = "INT1U", missing_value = 255,
        multicores = multicores, memsize = memsize, output_dir = work_dir
    )
    grid <- .raster_grid(lulcbr_files[[as.character(start_year)]])
    out_files <- character(0)
    for (year in years) {
        raw_file <- lulcbr_files[[as.character(year)]]
        b_files <- as.character(work_dir / sprintf("b_%d_%d.tif", classes, year))
        exp_files <- as.character(work_dir / sprintf("exp_%d_%d.tif", classes, year))
        # LULCBR_N[c] as 1 or 0, NoData as -1
        .reclassify_block_apply(
            files = raw_file,
            out_files = b_files,
            fn = function(values) {
                b <- vapply(classes, function(cls) {
                    as.numeric(values[, 1] == cls)
                }, numeric(nrow(values)))
                matrix(b, ncol = length(classes))
            },
            data_type = "FLT4S", missing_value = -1,
            multicores = multicores, memsize = memsize, output_dir = work_dir
        )
        # one process per class; the warp threads share the cores left
        procs <- max(1L, min(length(classes), as.integer(multicores)))
        threads <- max(1L, as.integer(multicores) %/% procs)
        # new processes, not forks: a threaded warp never ends in a fork
        started <- sits:::.parallel_start(workers = procs)
        tryCatch(
            sits:::.parallel_map(seq_along(classes), .crop_correction_exp_job,
                                 b_files = b_files, exp_files = exp_files,
                                 grid = grid, k = k, threads = threads),
            finally = sits:::.parallel_stop(started)
        )
        if (!all(file.exists(exp_files))) {
            stop("crop correction warp failed: no ",
                 paste(basename(exp_files)[!file.exists(exp_files)],
                       collapse = " "))
        }
        unlink(b_files)
        out_file <- as.character(output_dir / .reclassify_sits_name(version, year))
        nclass <- length(classes)
        .reclassify_block_apply(
            files = c(raw_file, exp_files, s_file(classes, year + 1L)),
            out_files = c(s_file(classes, year), out_file),
            fn = function(values) {
                raw <- values[, 1]
                e <- values[, 1L + seq_len(nclass), drop = FALSE]
                s_next <- values[, 1L + nclass + seq_len(nclass), drop = FALSE]
                s <- vapply(seq_len(nclass), function(j) {
                    as.numeric(restoreutils:::C_crop_cascade_step(
                        raw = raw, e = e[, j], s_next = s_next[, j],
                        cls = classes[[j]], t = t
                    ))
                }, numeric(length(raw)))
                s <- matrix(s, ncol = nclass)
                map <- restoreutils:::C_crop_correction_map(
                    raw = raw, s = s, e = e, classes = classes
                )
                cbind(s, map)
            },
            data_type = "INT1U", missing_value = 255,
            multicores = multicores, memsize = memsize, output_dir = work_dir
        )
        unlink(exp_files)
        out_files[[as.character(year)]] <- out_file
    }
    out_files
}

#' @title Zero-baseline class_cube on a reference cube's grid
#'
#' @description A rule name in `sits_reclassify()` is a category *name*, not a
#' pixel code. `sits` assigns the on-disk integer for each label itself
#' (confirmed empirically: a rule named `"19"` did not write pixel value 19).
#' Everything a rule does not match keeps `cube`'s *original* label, so to
#' reproduce the SPEC's binary masks (each pixel is either the target
#' class or background, nothing in between) the base `cube` passed to the
#' first fold must already be a single, uniform
#' background category on the reference grid. This builds that once via a
#' tautology rule.
#'
#' @param reference A class_cube on the destination (LULCBR) grid.
#' @param background_label Name for the fill category (default "Background").
#' @param output_dir Directory for the written raster.
#' @param version    Version tag for the written file name.
#'
#' @keywords internal
.cer_mask_zero_cube <- function(reference, output_dir,
                                background_label = "Background",
                                version = "zero",
                                multicores = 2L, memsize = 4L,
                                progress = FALSE) {
    all_labels <- unname(sits::sits_labels(reference))
    # `cube %in% all_labels` alone is not a true tautology: `%in%` reads NA
    # as FALSE, not TRUE, so a NoData pixel in `reference` would never match
    # and would leak through as NA instead of the baseline label. gdal_pcalc
    # has no such gap (`numpy.where(cond, X, 0)` always takes the 0 branch
    # when `cond` is false, NaN included), so match `is.na(cube)` too.
    expr <- list(bquote(is.na(cube) | cube %in% .(all_labels)))
    names(expr) <- background_label
    eval(bquote(.reclassify(
        cube = .(reference),
        rules = .(as.call(c(quote(list), expr))),
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(version),
        progress = .(progress)
    )))
}

#' @title Overwrite `acc` with `mask`'s positive label, skipping empty labels
#'
#' @description Every branch below is "overwrite `acc` wherever `mask`'s
#' positive label holds", and `mask` may legitimately have zero pixels of
#' that label in a given window/year (no mining, no crops of one kind,
#' ...), which `sits` then drops from the mask's own label set entirely.
#' Referencing an absent label errors, so check first and no-op (`acc`
#' unchanged) rather than assume the label survived.
#'
#' @keywords internal
.cer_reclassify_overwrite <- function(acc, mask, label, output_dir, version,
                                      multicores, memsize, progress) {
    if (!(label %in% unname(sits::sits_labels(mask)))) {
        return(acc)
    }
    expr <- list(bquote(mask == .(label)))
    names(expr) <- label
    eval(bquote(.reclassify(
        cube = .(acc), aux_cubes = list(mask = .(mask)),
        rules = .(as.call(c(quote(list), expr))),
        exclude_mask_na = FALSE,
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(version), progress = .(progress)
    )))
}

#' @title 7.1 Mining: MapBiomas(Mining) (<=2017) or TerraClass(MINERACAO) (>=2018)
#'
#' @description Section 7.1: MapBiomas class 30 (Mineração) marks Mining
#' through 2017, since no TerraClass edition exists yet as a reference
#' (section 5). From 2018 on, TerraClass class 16 (MINERACAO) marks it
#' instead. Both sources must already be on the LULCBR grid
#' (`align_cerrado_sources()`, majority vote); they are read as they are.
#'
#' @param year        Target year.
#' @param reference   LULCBR class_cube for the year (defines the grid only).
#' @param mapbiomas   MapBiomas class_cube for the year. Required if
#'                    `year <= 2017`.
#' @param terraclass  TerraClass class_cube for the edition `year` maps to
#'                    (`load_terraclass_cerrado_*()`). Required if
#'                    `year >= 2018`.
#' @param output_dir,version,multicores,memsize,progress As elsewhere.
#'
#' @export
reclassify_cer_mining <- function(year, reference, mapbiomas = NULL,
                                  terraclass = NULL, multicores, memsize,
                                  output_dir, version = "mining",
                                  progress = FALSE) {
    zero <- .cer_mask_zero_cube(
        reference = reference, output_dir = output_dir,
        version = paste0(version, "-zero"),
        multicores = multicores, memsize = memsize, progress = progress
    )
    if (year <= 2017) {
        stopifnot(!is.null(mapbiomas))
        .reclassify(
            cube = zero, aux_cubes = list(mapbiomas = mapbiomas),
            rules = list("Mining" = mapbiomas == "Mining"),
            resampling = "none", exclude_mask_na = FALSE,
            multicores = multicores, memsize = memsize,
            output_dir = output_dir, version = version, progress = progress
        )
    } else {
        stopifnot(!is.null(terraclass))
        .reclassify(
            cube = zero, aux_cubes = list(terraclass = terraclass),
            rules = list("Mining" = terraclass == "MINERACAO"),
            resampling = "none", exclude_mask_na = FALSE,
            multicores = multicores, memsize = memsize,
            output_dir = output_dir, version = version, progress = progress
        )
    }
}

#' @title 7.3 Water: Union(PRODES(Hidrografia), LULCBR(Água))
#'
#' @description Section 7.3: Water is the union of PRODES class 91
#' (Hidrografia) and LULCBR class 11 (Água). Output categories are named
#' "Water"/"Background"; `sits` assigns its own on-disk integers, so the
#' SPEC's own numeric code (19) is not something this reproduces. Compare
#' by category name (`crosstable_named()`), not by raw pixel value.
#'
#' @param lulcbr LULCBR class_cube for the target year (`load_lulcbr_cerrado()`).
#' @param prodes Raw PRODES class_cube (`load_prodes_cerrado()`).
#' @param output_dir Directory for intermediate and final rasters.
#' @param version    Version tag for the written files.
#'
#' @export
reclassify_cer_water <- function(lulcbr, prodes, multicores, memsize,
                                 output_dir, version = "water",
                                 progress = FALSE) {
    zero <- .cer_mask_zero_cube(
        reference = lulcbr, output_dir = output_dir,
        version = paste0(version, "-zero"),
        multicores = multicores, memsize = memsize, progress = progress
    )
    .reclassify(
        cube = zero, aux_cubes = list(lulcbr = lulcbr, prodes = prodes),
        rules = list("Water" = lulcbr == "Água" | prodes == "Hidrografia"),
        exclude_mask_na = FALSE,
        multicores = multicores, memsize = memsize,
        output_dir = output_dir, version = version, progress = progress
    )
}

#' @title Fitofisionomias: majority-vote-with-precedence synthesis (§12)
#'
#' @description Section 12: over 2016-2025, vote for
#' the natural class {2,3,4,5,6} each pixel holds each year; the class with
#' the most votes wins, a tie goes to the 2018 value if it is one of the tied
#' classes, else to fixed precedence (3,6,2,5,4).
#' Genuinely temporal, not expressible as a `sits_reclassify()` cube/mask
#' fold, so this reads raw blocks and calls
#' `C_trajectory_majority_precedence()` directly, following the block/
#' parallel template `.reclassify_temporal_consistency_reference()`
#' (`reclassify_utils.R`) already established for this shape of rule. Returns
#' a raw GeoTIFF path (not a `sits` cube), like that template does. Wrap
#' with `load_fitofisionomias_cerrado()` when a `class_cube` is needed.
#'
#' @param lulcbr_files Character vector of 10 LULCBR file paths, in
#'   ascending year order (2016..2025), e.g. one `load_lulcbr_cerrado(year)`
#'   file per year resolved by the caller.
#' @param output_dir Directory for the output raster.
#' @param version    Suffix for the output file name
#'                    (`fito_<version>.tif`).
#'
#' @export
reclassify_cer_fitofisionomias <- function(lulcbr_files, multicores, memsize,
                                           output_dir, version = "v1",
                                           progress = TRUE) {
    stopifnot(length(lulcbr_files) == 10L)
    natural_classes <- c(2L, 3L, 4L, 5L, 6L)
    precedence <- c(3L, 6L, 2L, 5L, 4L)
    ref_col <- 2L # 2018, 0-based index into the 10-year series
    nodata_value <- 255

    out_dir <- fs::path(output_dir)
    fs::dir_create(out_dir)
    out_file <- out_dir / sprintf("fito_%s.tif", version)
    unlink(out_file)

    rast_template <- sits:::.raster_open_rast(lulcbr_files)
    image_size <- list(
        nrows = sits:::.raster_nrows(rast_template),
        ncols = sits:::.raster_ncols(rast_template)
    )
    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(lulcbr_files))
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0L),
        npaths = length(lulcbr_files), nbytes = 8L,
        proc_bloat = sits:::.conf("processing_bloat")
    )
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize, memsize = memsize, multicores = multicores
    )
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize, block = block,
        image_size = image_size, memsize = memsize, multicores = multicores
    )
    chunks <- sits:::.chunks_create(
        block = block, overlap = 0L, image_size = image_size,
        image_bbox = sits:::.bbox(
            sits:::.raster_bbox(rast_template), default_crs = terra::crs(rast_template)
        )
    )
    chunks[["files"]] <- rep(list(lulcbr_files), nrow(chunks))

    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)

    block_files <- sits:::.jobs_map_parallel_chr(chunks, function(chunk) {
        block <- sits:::.block(chunk)
        files <- chunk[["files"]][[1L]]
        block_file <- sits:::.file_block_name(
            pattern = tools::file_path_sans_ext(basename(out_file)),
            block = block, output_dir = out_dir
        )
        values <- sits:::.raster_read_rast(files = files, block = block)
        result <- restoreutils:::C_trajectory_majority_precedence(
            values, natural_classes, precedence, ref_col, nodata_value
        )
        sits:::.raster_write_block(
            files = block_file, block = block, bbox = sits:::.bbox(chunk),
            values = result, data_type = "INT1U",
            missing_value = nodata_value, crop_block = NULL
        )
        gc()
        block_file
    }, progress = progress)

    sits:::.raster_merge_blocks(
        out_files = out_file, base_file = lulcbr_files, block_files = block_files,
        data_type = "INT1U", missing_value = nodata_value, multicores = multicores
    )
    unlink(block_files)
    out_file
}

#' @title 7.4 Primary: PRODES-primary gate, then Fitofisionomias remap
#'
#' @description Section 7.4: gates Fitofisionomias by PRODES' primary
#' predicate (native vegetation, or a d/r year after `year`), then maps each
#' natural class to its "_Primary" palette entry (Cerradao->Cerradao_Primary,
#' Cerrado->Cerrado_Primary, Mangue->Mangrove_Primary,
#' "Natural Não-Vegetal"->NatNonVeg_Primary, "Open-Cerrado"->
#' OpenCerrado_Primary), falling back to Cerrado_Primary for anything else
#' the gate lets through (0/NoData/invalid Fitofisionomias, per the SPEC).
#'
#' Two stages: (1) gate `fito` down to "Background" wherever `prodes` fails
#' the primary predicate, keeping `fito`'s own class name elsewhere; (2) fold
#' that gated cube's five possible natural-class names into their
#' "_Primary" output names on top of a zero baseline, in one call (only the
#' natural classes actually present on the gated cube are included: `sits`
#' drops empty labels, and referencing an absent one errors).
#'
#' @param fito   Fitofisionomias class_cube (`load_fitofisionomias_cerrado()`).
#' @param prodes Raw PRODES class_cube (`load_prodes_cerrado()`).
#' @param year   Target year (drives `.prodes_primary_labels()`).
#' @param output_dir,version,multicores,memsize,progress As elsewhere.
#'
#' @export
reclassify_cer_primary <- function(fito, prodes, year, multicores, memsize,
                                   output_dir, version = "primary",
                                   progress = FALSE) {
    not_primary_labels <- setdiff(
        unname(sits::sits_labels(prodes)), .prodes_primary_labels(year)
    )
    # `prodes %in% not_primary_labels` alone never matches a NA `prodes`
    # pixel (`%in%` reads NA as FALSE), which would let a PRODES domain gap
    # through as if it passed the primary gate. The reference's own
    # predicates (`prodes_primary()`/`prodes_nonprimary()`) are both false
    # for NaN, so a NaN prodes value falls to Background there too.
    gated_fito <- eval(bquote(.reclassify(
        cube = .(fito), aux_cubes = list(prodes = .(prodes)),
        rules = list("Background" = prodes %in% .(not_primary_labels) | is.na(prodes)),
        exclude_mask_na = FALSE,
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(paste0(version, "-gated")),
        progress = .(progress)
    )))

    fito_to_primary <- c(
        "Cerradao" = "Cerradao_Primary",
        "Cerrado" = "Cerrado_Primary",
        "Mangue" = "Mangrove_Primary",
        "Natural Não-Vegetal" = "NatNonVeg_Primary",
        "Open-Cerrado" = "OpenCerrado_Primary"
    )
    gated_labels <- unname(sits::sits_labels(gated_fito))
    fito_to_primary <- fito_to_primary[names(fito_to_primary) %in% gated_labels]

    acc <- .cer_mask_zero_cube(
        reference = fito, output_dir = output_dir,
        background_label = "Background", version = paste0(version, "-zero"),
        multicores = multicores, memsize = memsize, progress = progress
    )
    if (length(fito_to_primary)) {
        expr <- lapply(names(fito_to_primary), function(fito_label) {
            bquote(gated == .(fito_label))
        })
        names(expr) <- unname(fito_to_primary)
        acc <- eval(bquote(.reclassify(
            cube = .(acc), aux_cubes = list(gated = .(gated_fito)),
            rules = .(as.call(c(quote(list), expr))),
            exclude_mask_na = FALSE,
            multicores = .(multicores), memsize = .(memsize),
            output_dir = .(output_dir), version = .(paste0(version, "-remap")),
            progress = .(progress)
        )))
    }
    # Fallback: anything the gate let through (primary) whose fito value
    # was not one of the five natural classes ("0/NoData/invalid
    # Fitofisionomias" per the SPEC) reads as Cerrado_Primary. `gated` can
    # itself be NA here (a `fito`-side gap distinct from the `prodes` gap
    # the first stage gates on), and `!=` reads NA as NA, not TRUE, so that
    # case needs its own explicit clause or it silently stays Background.
    .reclassify(
        cube = acc, aux_cubes = list(gated = gated_fito),
        rules = list(
            "Cerrado_Primary" = cube == "Background" &
                (gated != "Background" | is.na(gated))
        ),
        exclude_mask_na = FALSE,
        multicores = multicores, memsize = memsize,
        output_dir = output_dir, version = version, progress = progress
    )
}

#' @title 7.2 Urban seed: urban_2025 = TerraClass 2024(Urbanizada|Edificadas)
#'
#' @description Section 7.2's recursion base case: two TerraClass labels
#' count as urban, not one, so this is its own small fold rather than a
#' single-label match.
#'
#' @param terraclass TerraClass class_cube for the edition `tc_file(2025)`
#'   maps to (2024's).
#' @param reference  Cube on the destination grid (grid only).
#' @param output_dir,version,multicores,memsize,progress As elsewhere.
#'
#' @export
reclassify_cer_urban_seed <- function(terraclass, reference, multicores,
                                      memsize, output_dir,
                                      version = "urban-2025",
                                      progress = FALSE) {
    zero <- .cer_mask_zero_cube(
        reference = reference, output_dir = output_dir,
        version = paste0(version, "-zero"),
        multicores = multicores, memsize = memsize, progress = progress
    )
    .reclassify(
        cube = zero, aux_cubes = list(terraclass = terraclass),
        rules = list("Urban" = terraclass %in% c("URBANIZADA", "OUTRAS ÁREAS EDIFICADAS")),
        resampling = "none", exclude_mask_na = FALSE,
        multicores = multicores, memsize = memsize,
        output_dir = output_dir, version = version, progress = progress
    )
}

#' @title 7.2 Urban recursion step (2024..2018): Inter(urban_(y+1), TC_y)
#'
#' @description Section 7.2's recursion step: `urban_next` is the *next*
#' (already computed) year's urban mask, intersected with whether this
#' year's TerraClass edition is itself urban.
#'
#' @param urban_next Previous call's result (the *following* year; the
#'   recursion runs 2025 -> 2018).
#' @param terraclass  TerraClass class_cube for the edition this `year` maps to.
#' @param output_dir,version,multicores,memsize,progress As elsewhere.
#'
#' @export
reclassify_cer_urban_step <- function(urban_next, terraclass, multicores,
                                      memsize, output_dir, version,
                                      progress = FALSE) {
    urban_labels <- c("URBANIZADA", "OUTRAS ÁREAS EDIFICADAS")
    not_urban_labels <- setdiff(unname(sits::sits_labels(terraclass)), urban_labels)
    # `terraclass %in% not_urban_labels` never matches a NA `terraclass`
    # pixel (`%in%` reads NA as FALSE): the aligned TerraClass (mode) can
    # genuinely have no valid source pixel to vote with at a few coordinates
    # (TerraClass's own NoData=0), and gdal_pcalc's `tc_urban()` never matches
    # that input either, so it should also read as not-urban here, not fall
    # through as whatever `urban_next` was.
    eval(bquote(.reclassify(
        cube = .(urban_next), aux_cubes = list(terraclass = .(terraclass)),
        rules = list("Background" = terraclass %in% .(not_urban_labels) | is.na(terraclass)),
        resampling = "none", exclude_mask_na = FALSE,
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(version), progress = .(progress)
    )))
}

#' @title 7.2 Urban 2016/2017: Inter(urban_2018, Union(GHSL>0, MapBiomas(Urban)))
#'
#' @description Section 7.2's last recursion step, no TerraClass edition
#' existing yet for 2016/2017. GHSL is continuous and never becomes a
#' `class_cube` (it is only ever thresholded), so the `Union(...)` half is
#' built with a small block-parallel primitive
#' (`.cer_mask_ghsl_mapbiomas_union()`) that reads the aligned GHSL and
#' MapBiomas, then the recursion's last step intersects it with `urban_2018`.
#'
#' @param urban_2018 `reclassify_cer_urban_step()`'s 2018 result.
#' @param mapbiomas   MapBiomas class_cube for the year (2016 or 2017).
#' @param ghsl_file   Bare GHSL file path, on the LULCBR grid
#'                   (`align_cerrado_sources()`).
#' @param output_dir,version,multicores,memsize,progress As elsewhere.
#'
#' @export
reclassify_cer_urban_1617 <- function(urban_2018, mapbiomas, ghsl_file,
                                      multicores, memsize, output_dir,
                                      version, progress = FALSE) {
    union_cube <- .cer_mask_ghsl_mapbiomas_union(
        reference = urban_2018, mapbiomas = mapbiomas, ghsl_file = ghsl_file,
        output_dir = output_dir, version = paste0(version, "-union"),
        multicores = multicores, memsize = memsize, progress = progress
    )
    .reclassify(
        cube = urban_2018, aux_cubes = list(union = union_cube),
        rules = list("Background" = union == "Background"),
        exclude_mask_na = FALSE,
        multicores = multicores, memsize = memsize,
        output_dir = output_dir, version = version, progress = progress
    )
}

#' @title Union(GHSL(E2015)>0, MapBiomas(Urban)) as a class_cube
#'
#' @description GHSL never becomes a `sits` cube (continuous UInt16, only
#' ever thresholded), so this is not a `sits_reclassify()` fold: it reads
#' MapBiomas through `sits`'s own tile-block machinery and merges GHSL into
#' the same blocks with `.gdal_warp_into(resampling = "near")` (both are
#' aligned once by `align_cerrado_sources()`), mirroring
#' `.prodes_domain_gate()`'s pattern in `R/prodes.R`.
#' GHSL's NoData is 65535 (UInt16); its threshold is a strict `>0`.
#'
#' @keywords internal
.cer_mask_ghsl_mapbiomas_union <- function(reference, mapbiomas, ghsl_file,
                                           output_dir, version,
                                           multicores, memsize, progress) {
    force(reference); force(mapbiomas); force(ghsl_file)
    force(output_dir); force(version)
    band <- "class"
    band_conf <- sits:::.conf_derived_band(derived_class = "class_cube", band = band)
    miss_value <- sits:::.miss_value(band_conf)
    labels <- c("1" = "Background", "2" = "Urban")

    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(sits:::.tile_path(reference)))
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0L),
        npaths = 2L, nbytes = 4L, proc_bloat = sits:::.conf("processing_bloat")
    )
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize, memsize = memsize, multicores = multicores
    )
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize, block = block,
        image_size = sits:::.tile_size(sits:::.tile(reference)),
        memsize = memsize, multicores = multicores
    )

    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)

    out_cube <- sits:::.cube_foreach_tile(reference, function(tile) {
        out_file <- sits:::.file_derived_name(
            tile = tile, band = band, version = version, output_dir = output_dir
        )
        if (all(sits:::.raster_is_valid(out_file, output_dir = output_dir))) {
            return(sits:::.tile_derived_from_file(
                file = out_file, band = band, base_tile = tile,
                derived_class = "class_cube", labels = labels, update_bbox = FALSE
            ))
        }
        # near is an identity only on the grid of the tile
        .reclassify_check_aligned(sits:::.tile_path(tile), ghsl_file, "ghsl")
        .reclassify_check_aligned(
            sits:::.tile_path(tile),
            purrr::map_chr(mapbiomas[["file_info"]], sits:::.fi_paths), "mapbiomas"
        )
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
            # GHSL is aligned once; it is read with near, as a raw surface.
            ghsl_block_file <- sits:::.file_block_name(
                pattern = sits:::.file_pattern(out_file, suffix = "_ghsl"),
                block = block, output_dir = output_dir
            )
            sits:::.gdal_template_block(
                block = block, bbox = sits:::.bbox(chunk), file = ghsl_block_file,
                nlayers = 1L, miss_value = 65535, data_type = "INT2U"
            )
            .gdal_warp_into(
                file = ghsl_block_file, base_files = ghsl_file,
                resampling = "near"
            )
            ghsl_values <- sits:::.raster_get_values(sits:::.raster_open_rast(ghsl_block_file))
            unlink(ghsl_block_file)

            # MapBiomas is aligned once too; near reads it as it is.
            mb_block_file <- sits:::.file_block_name(
                pattern = sits:::.file_pattern(out_file, suffix = "_mb"),
                block = block, output_dir = output_dir
            )
            mb_band_conf <- sits:::.conf_derived_band(derived_class = "class_cube", band = band)
            sits:::.gdal_template_block(
                block = block, bbox = sits:::.bbox(chunk), file = mb_block_file,
                nlayers = 1L, miss_value = sits:::.miss_value(mb_band_conf),
                data_type = sits:::.data_type(mb_band_conf)
            )
            mb_paths <- purrr::map_chr(mapbiomas[["file_info"]], sits:::.fi_paths)
            .gdal_warp_into(
                file = mb_block_file, base_files = mb_paths,
                resampling = "near"
            )
            mb_values <- sits:::.raster_get_values(sits:::.raster_open_rast(mb_block_file))
            unlink(mb_block_file)
            mb_labels <- sits::sits_labels(mapbiomas)
            urban_code <- as.integer(names(mb_labels)[mb_labels == "Urban"])

            # GHSL: NA (65535, or terra's NA read of that tag) never counts.
            is_union <- (!is.na(ghsl_values) & ghsl_values > 0) |
                (!is.na(mb_values) & mb_values == urban_code)
            out_values <- ifelse(is_union, 2L, 1L) # 1-based: 1=Background, 2=Urban

            sits:::.raster_write_block(
                files = block_file, block = block, bbox = sits:::.bbox(chunk),
                values = out_values, data_type = sits:::.data_type(band_conf),
                missing_value = miss_value, crop_block = NULL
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
    })
    class(out_cube) <- c("class_cube", class(out_cube))
    out_cube
}

#' @title A crop-group fold (sections 8.1 to 8.4)
#'
#' @description Overwrites `acc` where LULCBR matches the class of the group,
#' united with TerraClass in the years of `tc_union_years` only.
#'
#' @keywords internal
.cer_crop_fold <- function(acc, year, lulcbr, lulcbr_label, terraclass,
                           tc_labels, positive_label, tc_union_years,
                           output_dir, version, multicores, memsize, progress) {
    if (year %in% tc_union_years) {
        expr <- list(bquote(lulcbr == .(lulcbr_label) | terraclass %in% .(tc_labels)))
        names(expr) <- positive_label
        eval(bquote(.reclassify(
            cube = .(acc), aux_cubes = list(lulcbr = .(lulcbr), terraclass = .(terraclass)),
            rules = .(as.call(c(quote(list), expr))),
            resampling = c(lulcbr = "near", terraclass = "none"),
            exclude_mask_na = FALSE,
            multicores = .(multicores), memsize = .(memsize),
            output_dir = .(output_dir), version = .(version), progress = .(progress)
        )))
    } else {
        expr <- list(bquote(lulcbr == .(lulcbr_label)))
        names(expr) <- positive_label
        eval(bquote(.reclassify(
            cube = .(acc), aux_cubes = list(lulcbr = .(lulcbr)),
            rules = .(as.call(c(quote(list), expr))),
            exclude_mask_na = FALSE,
            multicores = .(multicores), memsize = .(memsize),
            output_dir = .(output_dir), version = .(version), progress = .(progress)
        )))
    }
}

#' @title Annual map (sections 3.3, 6, 8)
#'
#' @description The precedence fold of one year, one `.reclassify()` call per
#' branch, lowest precedence first: Pasture, Secondary, the crops, Veg_Supression,
#' Water, Mining, Urban, Primary. The crops read `lulcbr` and, in the years of
#' `tc_union_years`, the union with TerraClass. LULCBR or PRODES NoData is
#' NoData in the result.
#'
#' @param year Target year.
#' @param lulcbr,fito,prodes,urban,mining,water,primary class_cubes for the
#'   year. `lulcbr` is the corrected LULCBR where the crop correction applies.
#' @param terraclass TerraClass class_cube for the edition `year` maps to.
#'   Required for the years of `tc_union_years`.
#' @param tc_union_years Integer vector of the years where the crops are
#'   united with TerraClass.
#' @param output_dir,version,multicores,memsize,progress As elsewhere.
#'
#' @export
reclassify_cer_annual_map <- function(year, lulcbr, fito, prodes, urban,
                                      mining, water, primary,
                                      terraclass = NULL,
                                      tc_union_years = c(2024L, 2025L),
                                      multicores, memsize, output_dir,
                                      version = NULL, progress = TRUE) {
    if (is.null(version)) version <- as.character(year)
    v <- function(suffix) paste0(version, "-", suffix)

    # --- §8.7 Pasture (lowest precedence): bare LULCBR partition ----
    zero <- .cer_mask_zero_cube(
        reference = lulcbr, output_dir = output_dir, version = v("zero"),
        multicores = multicores, memsize = memsize, progress = progress
    )
    # LULCBR's own label for this partition is "Pasto" (see
    # labels_cerrado_classification(), restore_labels.R) -- "Pasture" is the
    # SPEC's *output* class name (Table 2), which the rule below assigns as
    # this step's result label; the two are not the same string and mixing
    # them up (as an earlier version of this function did) makes the rule
    # reference a label lulcbr never has, so it silently falls through to
    # `else` on every call and every pixel here reads Background instead of
    # Pasture -- no error, because the guard below was checking for the
    # wrong name too, and always found nothing.
    #
    # "Pasto" can still be legitimately absent from lulcbr's own labels this
    # year (sits drops a label with zero pixels) -- e.g. the "real" fixture
    # window's dense, undisturbed cover. A rule referencing an absent label
    # errors ("all provided label(s) is(are) invalid"), so skip rather than
    # assume, same guard `.cer_reclassify_overwrite()` already uses for
    # every other mask.
    acc <- if ("Pasto" %in% unname(sits::sits_labels(lulcbr))) {
        eval(bquote(.reclassify(
            cube = .(zero), aux_cubes = list(lulcbr = .(lulcbr)),
            rules = list("Pasture" = lulcbr == "Pasto"),
            exclude_mask_na = FALSE,
            multicores = .(multicores), memsize = .(memsize),
            output_dir = .(output_dir), version = .(v("pasture")), progress = .(progress)
        )))
    } else {
        zero
    }

    # --- §8.5 Secondary (now above Pasture) --------------------------------
    natural_lulcbr_labels <- c(
        "Cerradao", "Cerrado", "Mangue", "Natural Não-Vegetal", "Open-Cerrado"
    )
    not_primary_labels <- setdiff(
        unname(sits::sits_labels(prodes)), .prodes_primary_labels(year)
    )
    expr <- list(bquote(
        lulcbr %in% .(natural_lulcbr_labels) & prodes %in% .(not_primary_labels)
    ))
    names(expr) <- "NaturalRange"
    gate <- eval(bquote(.reclassify(
        cube = .(acc), aux_cubes = list(lulcbr = .(lulcbr), prodes = .(prodes)),
        rules = .(as.call(c(quote(list), expr))),
        exclude_mask_na = FALSE,
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(v("secondary-gate")),
        progress = .(progress)
    )))
    if ("NaturalRange" %in% unname(sits::sits_labels(gate))) {
        fito_to_secondary <- c(
            "Cerradao" = "Cerradao_Secondary",
            "Cerrado" = "Cerrado_Secondary",
            "Mangue" = "Mangrove_Secondary",
            "Natural Não-Vegetal" = "NatNonVeg_Secondary",
            "Open-Cerrado" = "OpenCerrado_Secondary"
        )
        remap_expr <- lapply(names(fito_to_secondary), function(fito_label) {
            bquote(cube == "NaturalRange" & fito == .(fito_label))
        })
        names(remap_expr) <- unname(fito_to_secondary)
        secondary <- eval(bquote(.reclassify(
            cube = .(gate), aux_cubes = list(fito = .(fito)),
            rules = .(as.call(c(quote(list), remap_expr))),
            exclude_mask_na = FALSE,
            multicores = .(multicores), memsize = .(memsize),
            output_dir = .(output_dir), version = .(v("secondary-remap")),
            progress = .(progress)
        )))
        acc <- if ("NaturalRange" %in% unname(sits::sits_labels(secondary))) {
            .reclassify(
                cube = secondary,
                rules = list("Background" = cube == "NaturalRange"),
                exclude_mask_na = FALSE,
                multicores = multicores, memsize = memsize,
                output_dir = output_dir, version = v("secondary"), progress = progress
            )
        } else {
            secondary
        }
    } else {
        acc <- gate
    }

    # --- §8.1-8.4 crop groups, Perennial > Silviculture > Sugarcane > Annual ---
    acc <- .cer_crop_fold(
        acc, year, lulcbr, "Agricultura anual", terraclass,
        c("CULTURA AGRICOLA TEMPORARIA DE 1 CICLO",
          "CULTURA AGRICOLA TEMPORARIA DE MAIS DE 1 CICLO"),
        "Annual_Crop", tc_union_years, output_dir, v("annual"), multicores, memsize, progress
    )
    acc <- .cer_crop_fold(
        acc, year, lulcbr, "Cana", terraclass, "CULTURA AGRICOLA SEMIPERENE",
        "Sugarcane", tc_union_years, output_dir, v("sugar"), multicores, memsize, progress
    )
    acc <- .cer_crop_fold(
        acc, year, lulcbr, "Silvicultura", terraclass, "SILVICULTURA",
        "Silviculture", tc_union_years, output_dir, v("silvi"), multicores, memsize, progress
    )
    acc <- .cer_crop_fold(
        acc, year, lulcbr, "Agricultura Perene", terraclass,
        "CULTURA AGRICOLA PERENE", "Perennial_Crop", tc_union_years,
        output_dir, v("peren"),
        multicores, memsize, progress
    )

    # --- §8.6 Veg_Supression ------------------------------------------------
    veg_supression_label <- sprintf("d%d", year)
    acc <- eval(bquote(.reclassify(
        cube = .(acc), aux_cubes = list(prodes = .(prodes)),
        rules = list("Veg_Supression" = prodes == .(veg_supression_label)),
        exclude_mask_na = FALSE, multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(v("vegsup")), progress = .(progress)
    )))

    # --- §7.3 Water, §7.1 Mining, §7.2 Urban --------------------------------
    acc <- .cer_reclassify_overwrite(
        acc, water, "Water", output_dir, v("water"), multicores, memsize, progress
    )
    acc <- .cer_reclassify_overwrite(
        acc, mining, "Mining", output_dir, v("mining"), multicores, memsize, progress
    )
    acc <- .cer_reclassify_overwrite(
        acc, urban, "Urban", output_dir, v("urban"), multicores, memsize, progress
    )

    # --- §7.4 Primary (highest precedence): passes through its own value ---
    primary_positive_labels <- setdiff(unname(sits::sits_labels(primary)), "Background")
    if (length(primary_positive_labels) > 0L) {
        primary_expr <- lapply(primary_positive_labels, function(lbl) bquote(primary == .(lbl)))
        names(primary_expr) <- primary_positive_labels
        acc <- eval(bquote(.reclassify(
            cube = .(acc), aux_cubes = list(primary = .(primary)),
            rules = .(as.call(c(quote(list), primary_expr))),
            exclude_mask_na = FALSE,
            multicores = .(multicores), memsize = .(memsize),
            output_dir = .(output_dir), version = .(v("primary")), progress = .(progress)
        )))
    }

    # --- domain gate: LULCBR or PRODES NoData propagates to NoData here ----
    lulcbr_two <- unname(sits::sits_labels(lulcbr))[1:2]
    acc <- eval(bquote(.reclassify(
        cube = .(acc), aux_cubes = list(lulcbr = .(lulcbr)),
        rules = list(
            "Background" = lulcbr == .(lulcbr_two[[1]]) & lulcbr == .(lulcbr_two[[2]])
        ),
        exclude_mask_na = TRUE,
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(v("domain-lulcbr")),
        progress = .(progress)
    )))
    prodes_two <- unname(sits::sits_labels(prodes))[1:2]
    eval(bquote(.reclassify(
        cube = .(acc), aux_cubes = list(prodes = .(prodes)),
        rules = list(
            "Background" = prodes == .(prodes_two[[1]]) & prodes == .(prodes_two[[2]])
        ),
        exclude_mask_na = TRUE,
        multicores = .(multicores), memsize = .(memsize),
        output_dir = .(output_dir), version = .(version), progress = .(progress)
    )))
}

#' @title Temporal filter (section 9.1)
#'
#' @description A 3-year window (N-1, N, N+1) on the raw map of the product
#' codes. 9.1.1: an isolated Secondary pixel becomes what the neighbours agree
#' on, or Pasture if they differ and one is Pasture. 9.1.2 (`crop_gap`): a pixel
#' of Pasture or of another crop between two years of the same crop becomes that
#' crop. At the edges of the series only the Pasture branch of 9.1.1 runs.
#' NoData equals NoData.
#'
#' @param year Target year.
#' @param file_cur Raw map of `year`, in the product codes.
#' @param file_prev Raw map of `year - 1`, or `NULL` at the first year.
#' @param file_next Raw map of `year + 1`, or `NULL` at the last year.
#' @param crop_gap Logical, apply 9.1.2.
#' @param multicores Integer representing the number of cores.
#' @param memsize Integer representing the memory size.
#' @param output_dir Character representing the output directory.
#' @param version Character representing the version of the output.
#'
#' @returns Character, the file of the filtered map.
#'
#' @export
reclassify_cer_temporal_filter <- function(year, file_cur, file_prev = NULL,
                                           file_next = NULL, crop_gap = TRUE,
                                           multicores, memsize, output_dir,
                                           version = "v1") {
    has_prev <- !is.null(file_prev)
    has_next <- !is.null(file_next)
    stopifnot(has_prev || has_next)
    files <- as.character(c(file_prev, file_cur, file_next))
    # Table 6 Secondary, Pasture and the crops of 9.1.2, in the product codes
    secondary_classes <- c(3L, 5L, 7L, 10L, 12L)
    pasture_class <- 13L
    crop_classes <- c(1L, 14L, 15L, 16L)
    fs::dir_create(output_dir)
    out_file <- as.character(fs::path(output_dir) / .reclassify_sits_name(version, year))
    .reclassify_block_apply(
        files = files,
        out_files = out_file,
        fn = function(values) {
            as.matrix(restoreutils:::C_trajectory_temporal_filter(
                data = values, secondary_classes = secondary_classes,
                pasture_class = pasture_class, crop_classes = crop_classes,
                has_prev = has_prev, has_next = has_next, crop_gap = crop_gap
            ))
        },
        data_type = "INT1U", missing_value = 255,
        multicores = multicores, memsize = memsize, output_dir = output_dir
    )
    out_file
}
