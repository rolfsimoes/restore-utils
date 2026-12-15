.prodes_dir <- function(version, year) {
    prodes_base_dir <- "data/derived/masks/base/prodes"
    prodes_base_dir <- .project_env_variable("MASK_PRODES_BASE_DIR", prodes_base_dir)

    fs::path(prodes_base_dir) / version / year
}

.prodes_rds <- function(prodes_dir) {
    fs::path(prodes_dir) / "prodes.rds"
}

.prodes_nonforest_output_file <- function(year, output_dir) {
    # Define output file
    file_output <- sprintf(
        "LANDSAT_TM-ETM-OLI_MOSAIC_%s-01-01_%s-12-31_class_v1.tif", 2000, year
    )

    fs::path(output_dir, file_output)
}

.prodes_nonforest_download <- function(output_dir) {
    # Ensure output directory exists
    fs::dir_create(output_dir)

    # List of dataset URLs
    urls <- c(
        yearly_deforestation_nf           = "https://www.dropbox.com/scl/fi/rstsyx47c8zcr1yx0b2ta/yearly_deforestation_nf_biome_amazonia_v20261016.zip?rlkey=wsl25jfeoqnvjqdmios7yknwm&st=h2rv7smy&dl=1",
        residual_biome                    = "https://www.dropbox.com/scl/fi/or7kf4wt3v7ngvanp98wm/residual_nf_biome_amazonia_v20261016.zip?rlkey=5yi0vu0usy6cznukip6y53aap&st=d2k9wqua&dl=1",
        accumulated_deforestation_2000_nf = "https://www.dropbox.com/scl/fi/2w3yvbto7ua00jmrsb9g6/accumulated_deforestation_2000_nf_biome_amazonia_v20261016.zip?rlkey=xscc3bdilvr672advsdlivdom&st=xb23axpz&dl=1"
    )

    # Iterate over URLs, download, unzip, and collect .shp
    purrr::imap_dfr(urls, function(url, name) {
        # Subdirectory for this dataset
        dataset_dir <- fs::path(output_dir, name)

        # If folder exists, skip download
        if (fs::dir_exists(dataset_dir)) {
            result <- fs::dir_ls(dataset_dir, regexp = "\\.shp$", recurse = TRUE) |>
                sf::st_read(quiet = TRUE) |>
                sf::st_make_valid() |>
                dplyr::filter(!sf::st_is_empty(.data[["geometry"]])) |>
                dplyr::mutate(year = as.numeric(stringr::str_replace_all(.data[["class_name"]], "[rd]", ""))) |>
                dplyr::select(.data[["year"]])

            # Return existing result
            return(result)
        }

        # Temporary file for zip
        tmpfile <- fs::file_temp(ext = ".zip")

        # Download
        download.file(url, tmpfile, mode = "wb")

        # Create dir
        fs::dir_create(dataset_dir)

        # Unzip
        unzip(tmpfile, exdir = dataset_dir)

        # Delete temp file
        fs::file_delete(tmpfile)

        # Find `.shp` files
        shp_files <- fs::dir_ls(dataset_dir, regexp = "\\.shp$", recurse = TRUE)

        if (length(shp_files) == 0) {
            return(NULL)
        }

        suppressWarnings(
            sf::st_read(shp_files, quiet = TRUE) |>
                sf::st_make_valid() |>
                dplyr::filter(!sf::st_is_empty(.data[["geometry"]])) |>
                dplyr::mutate(year = as.numeric(stringr::str_replace_all(.data[["class_name"]], "[rd]", ""))) |>
                dplyr::select(.data[["year"]])
        )
    })
}

.prodes_nonforest_rasterize <- function(prodes, year, output_dir, class_id = 1) {
    # Create output directory
    output_dir <- fs::path(output_dir)
    fs::dir_create(output_dir)

    # Working CRS for rasterization (meters)
    crs_rast <- "EPSG:3857"

    # Remove invalid geometries
    prodes_valid <- sf::st_is_valid(prodes)
    prodes <- prodes[prodes_valid,]

    file_output <- .prodes_nonforest_output_file(year, output_dir)

    # Define file output metadata
    meta <- tibble::tibble(
        file       = file_output,
        start_date = 2000,
        end_date   = year,
        class_id   = class_id
    )

    # If file exist, return it
    if (fs::file_exists(file_output)) {
        return(meta)
    }

    # Transform SF to raster CRS
    prodes_3857 <- sf::st_transform(prodes, crs_rast) |>
        dplyr::mutate(class = class_id)

    # Create temp file to save the current sf object
    tmp_gpkg <- fs::file_temp(pattern = paste0("prodes-", 2000, "-", year), ext = ".gpkg")

    # Write current sf object
    sf::st_write(prodes_3857, dsn = tmp_gpkg, layer = "year", quiet = TRUE)

    # Define raster extent in `gdal rasterize` format
    sf_bbox <- sf::st_bbox(prodes_3857)

    # Rasterize!
    gdalUtilities::gdal_rasterize(
        src_datasource = tmp_gpkg,
        dst_filename   = file_output,
        a              = "class",
        at             = TRUE,
        tr             = c(10, 10),
        te             = sf_bbox,
        ot             = "UInt16",
        init           = 255,
        a_nodata       = 255,
        co             = c("COMPRESS=DEFLATE", "BIGTIFF=YES"),
        a_srs          = sf::st_crs(crs_rast)$wkt
    )

    # Add overviews
    sf::gdal_addo(file_output)

    # Cleanup
    fs::file_delete(tmp_gpkg)

    # Return!
    meta
}

#' @export
prodes_generate_mask <- function(target_year,
                                 version = "v2",
                                 multicores = 32,
                                 memsize = 120,
                                 prodes_loader = NULL,
                                 exclude_mask_na = FALSE,
                                 nonforest_mask = FALSE,
                                 nonforest_complete = FALSE) {

    cli::cli_inform("> Processing {target_year}")

    if (target_year > 2025) {
        cli::cli_abort("PRODES available only until 2025")
    }

    # Define deforestation years (we move from the future to the past).
    # The goal of this function is to "regenerate the forest area".
    # The idea is as follows:
    # If an area is known to be deforested in 2025, by definition, it was forest in 2024.
    # Generalizing: if an area is deforested in year `t`, it was forest in year `t - 1`.
    #
    # Therefore, to generate PRODES with a forest mask, we proceed as follows:
    # Example:
    #   target year = 2016
    #   deforestation years = 2025 – 2017
    # All of these deforestation years correspond to forest in 2016.
    deforestation_years <- paste0("d", (target_year + 1):2025)
    residual_future_years <- paste0("r", (target_year + 1):2025)
    residual_past_years <- paste0("r", 2000:(target_year - 1))

    if (target_year == 2000) {
        deforestation_years <- paste0("d", target_year:2025)
    }

    # Define PRODES loader
    if (is.null(prodes_loader)) {
        prodes_loader <- load_prodes_2025

        if (target_year <= 2007) {
            prodes_loader <- get(paste0("load_prodes_", target_year))
        }
    }

    # Define final cube version
    initial_cube_version <- "v1"

    if (target_year <= 2007) {
        initial_cube_version <- "v1-base"
    }

    # Load PRODES cube
    prodes_cube <- prodes_loader(
        version    = version,
        multicores = multicores,
        memsize    = memsize
    )

    # Define output dir
    output_dir <- .prodes_dir(version = version, year = target_year)

    # Create output dir
    fs::dir_create(output_dir)

    # Reclassify!
    # Build reclassification expression
    rules_expression <- bquote(
        list(
            "Vegetação Nativa" = cube == "Vegetação Nativa" |
                cube %in% c(.(deforestation_years), .(residual_future_years)),
            "Others" = cube %in% .(residual_past_years)
        )
    )

    prodes_forest_mask <- eval(bquote(
        sits::sits_reclassify(
            cube       = prodes_cube,
            mask       = prodes_cube,
            rules      = .(rules_expression),
            multicores = multicores,
            memsize    = memsize,
            output_dir = output_dir,
            exclude_mask_na = exclude_mask_na,
            version    = initial_cube_version
        )
    ))

    if (nonforest_complete) {
        prodes_nf_complete <- load_prodes_nf(
            multicores = multicores,
            memsize = memsize
        )

        prodes_nf_mask <- sits::sits_reclassify(
            cube            = prodes_forest_mask,
            mask            = prodes_nf_complete,
            rules           = list(
                "NAO FLORESTA" = mask == "NAO FLORESTA"
            ),
            multicores      = multicores,
            memsize         = memsize,
            output_dir      = output_dir,
            exclude_mask_na = exclude_mask_na,
            version         = "nonforest-complete"
        )

        # Get files
        file_new <- prodes_nf_mask[["file_info"]][[1]][["path"]]
        file_old <- prodes_forest_mask[["file_info"]][[1]][["path"]]

        # Move files
        fs::file_move(
            path     = file_new,
            new_path = file_old
        )
    }

    # If required, mask non-forest
    if (nonforest_mask) {
        cli::cli_inform("> Processing {target_year} > Applying non-forest mask")

        # Define current deforestation year label
        current_deforestation_year <- paste0("d", target_year)

        # Define output directory
        output_dir_nonforest <- output_dir / "non-forest" / target_year

        # Create output directory
        fs::dir_create(output_dir_nonforest)

        # Check non-forst file
        nonforst_file <- .prodes_nonforest_output_file(
            year       = target_year,
            output_dir = output_dir_nonforest
        )

        if (!fs::file_exists(nonforst_file)) {
            # Download non-forest data
            prodes_nonforest <- .prodes_nonforest_download(output_dir_nonforest)

            # Filter by year
            prodes_nonforest <- prodes_nonforest |>
                dplyr::filter(.data[["year"]] <= !!target_year)

            # Rasterize non-forest
            .prodes_nonforest_rasterize(
                prodes        = prodes_nonforest,
                year          = target_year,
                output_dir    = output_dir_nonforest,
                class_id      = 1 # as this is yearly - it is ok to keep 1
            )
        }

        # Load non-forest as cube
        prodes_nonforest <- sits::sits_cube(
            source     = "MPC",
            collection = "LANDSAT-C2-L2",
            bands      = "class",
            tiles      = "MOSAIC",
            multicores = multicores,
            memsize    = memsize,
            data_dir   = output_dir_nonforest,
            labels     = c(
                "1"   = "CurrentDeforestation",
                "255" = "NoData"
            )
        )

        # Build expression
        rules_expression <- bquote(
            list("DeforestationInNonForest" = mask == "CurrentDeforestation")
        )

        # Apply deforestation in non-forest areas
        prodes_forest_mask_new <- eval(bquote(
            sits::sits_reclassify(
                cube       = prodes_forest_mask,
                mask       = prodes_nonforest,
                rules      = .(rules_expression),
                multicores = multicores,
                memsize    = memsize,
                output_dir = output_dir,
                exclude_mask_na = exclude_mask_na,
                version    = "nonforest-mask"
            )
        ))

        # Get files
        file_new <- prodes_forest_mask_new[["file_info"]][[1]][["path"]]
        file_old <- prodes_forest_mask[["file_info"]][[1]][["path"]]

        # Move files
        fs::file_move(
            path     = file_new,
            new_path = file_old
        )

        # Update cube
        prodes_forest_mask_new[["file_info"]][[1]][["path"]] <- file_old

        # Replace old mask with the new one
        prodes_forest_mask <- prodes_forest_mask_new

        cli::cli_inform("> Processing {target_year} > Finalized non-forest mask")
    }

    # Rename file for 2007 or earlier
    if (target_year <= 2007) {
        # Get files
        file_old <- prodes_forest_mask[["file_info"]][[1]][["path"]]
        file_new <- stringr::str_replace(file_old, initial_cube_version, "v1")

        # Move files
        fs::file_move(
            path     = file_old,
            new_path = file_new
        )
    }

    # Save reference
    saveRDS(prodes_forest_mask, output_dir / "cube.rds")

    # Return result!
    return(prodes_forest_mask)
}

#' @export
load_prodes_nf <- function(version = "nf", year = 2025, multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = year)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("101" = "NAO FLORESTA",
                       "103" = "OUTROS")
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}


#' @export
load_prodes_2000 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2000)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2000
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "Aggregation",
                       "103" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2001 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2001)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2000
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2000",
                       "103" = "d2001",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2002 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2002)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2000
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2001",
                       "103" = "d2002",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2003 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2003)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2000
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2002",
                       "103" = "d2003",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2004 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2004)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2000
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2003",
                       "103" = "d2004",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2005 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2005)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2005
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2004",
                       "103" = "d2005",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2006 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2006)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2005
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2005",
                       "103" = "d2006",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2007 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2007)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2005
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "d2006",
                       "103" = "d2007",
                       "104" = "DeforestationInNonForest"
            )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2008 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2008)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2010
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2009 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2009)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2010
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2010 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2010)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            # We are using labels with `nuvem` while generating PRODES 2010
            # using 2023 data. This is necessary because PRODES 2024 has a
            # bug and does not provide `d2000` and others until `d2007`.
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "50"  = "r2010",
                       "91"  = "Hidrografia",
                       "99"  = "Nuvem",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "102" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2011 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2011)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "51"  = "r2011",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2012 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2012)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "52"  = "r2012",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2013 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2013)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "53"  = "r2013",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2014 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2014)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "54"  = "r2014",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2015 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2015)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "55"  = "r2015",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2016 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2016)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "56"  = "r2016",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2017 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2017)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "57"  = "r2017",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2018 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2018)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "18"  = "d2018",
                       "58"  = "r2018",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2019 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2019)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "18"  = "d2018",
                       "19"  = "d2019",
                       "59"  = "r2019",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2020 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2020)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "18"  = "d2018",
                       "19"  = "d2019",
                       "20"  = "d2020",
                       "60"  = "r2020",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }

    prodes
}

#' @export
load_prodes_2021 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2021)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "18"  = "d2018",
                       "19"  = "d2019",
                       "20"  = "d2020",
                       "21"  = "d2021",
                       "61"  = "r2021",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )
        saveRDS(prodes, prodes_rds)
    }

    prodes
}

#' @export
load_prodes_2022 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2022)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "18"  = "d2018",
                       "19"  = "d2019",
                       "20"  = "d2020",
                       "21"  = "d2021",
                       "22"  = "d2022",
                       "62"  = "r2022",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2023 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2023)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {
        prodes <- readRDS(prodes_rds)
    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0"   = "d2000",
                       "2"   = "d2002",
                       "4"   = "d2004",
                       "6"   = "d2006",
                       "7"   = "d2007",
                       "8"   = "d2008",
                       "9"   = "d2009",
                       "10"  = "d2010",
                       "11"  = "d2011",
                       "12"  = "d2012",
                       "13"  = "d2013",
                       "14"  = "d2014",
                       "15"  = "d2015",
                       "16"  = "d2016",
                       "17"  = "d2017",
                       "18"  = "d2018",
                       "19"  = "d2019",
                       "20"  = "d2020",
                       "21"  = "d2021",
                       "22"  = "d2022",
                       "23"  = "d2023",
                       "63"  = "r2023",
                       "91"  = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }
    prodes
}

#' @export
load_prodes_2024 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2024)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = c("0" = "d2000",
                       "2" = "d2002",
                       "4" = "d2004",
                       "6" = "d2006",
                       "7" = "d2007",
                       "8" = "d2008",
                       "9" = "d2009",
                       "10" = "d2010",
                       "11" = "d2011",
                       "12" = "d2012",
                       "13" = "d2013",
                       "14" = "d2014",
                       "15" = "d2015",
                       "16" = "d2016",
                       "17" = "d2017",
                       "18" = "d2018",
                       "19" = "d2019",
                       "20" = "d2020",
                       "21" = "d2021",
                       "22" = "d2022",
                       "23" = "d2023",
                       "24" = "d2024",
                       "50" = "r2010",
                       "51" = "r2011",
                       "52" = "r2012",
                       "53" = "r2013",
                       "54" = "r2014",
                       "55" = "r2015",
                       "56" = "r2016",
                       "57" = "r2017",
                       "58" = "r2018",
                       "59" = "r2019",
                       "60" = "r2020",
                       "61" = "r2021",
                       "62" = "r2022",
                       "63" = "r2023",
                       "64" = "r2024",
                       "91" = "Hidrografia",
                       "100" = "Vegetação Nativa",
                       "101" = "NAO FLORESTA",
                       "103" = "Others",
                       "104" = "DeforestationInNonForest"
                )
        )

        saveRDS(prodes, prodes_rds)
    }

    prodes
}

#' @export
load_prodes_2025 <- function(version = "v2", multicores = 32, memsize = 120) {
    prodes_dir <- .prodes_dir(version = version, year = 2025)
    prodes_rds <- .prodes_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {

        prodes <- readRDS(prodes_rds)

    } else {
        labels <- c(
            "0"   = "d2000",
            "2"   = "d2002",
            "4"   = "d2004",
            "6"   = "d2006",
            "7"   = "d2007",
            "8"   = "d2008",
            "9"   = "d2009",
            "10"  = "d2010",
            "11"  = "d2011",
            "12"  = "d2012",
            "13"  = "d2013",
            "14"  = "d2014",
            "15"  = "d2015",
            "16"  = "d2016",
            "17"  = "d2017",
            "18"  = "d2018",
            "19"  = "d2019",
            "20"  = "d2020",
            "21"  = "d2021",
            "22"  = "d2022",
            "23"  = "d2023",
            "24"  = "d2024",
            "25"  = "d2025",
            "50"  = "r2010",
            "51"  = "r2011",
            "52"  = "r2012",
            "53"  = "r2013",
            "54"  = "r2014",
            "55"  = "r2015",
            "56"  = "r2016",
            "57"  = "r2017",
            "58"  = "r2018",
            "59"  = "r2019",
            "60"  = "r2020",
            "61"  = "r2021",
            "62"  = "r2022",
            "63"  = "r2023",
            "64"  = "r2024",
            "65"  = "r2025",
            "91"  = "Hidrografia",
            "100" = "Vegetação Nativa",
            "101" = "NAO FLORESTA",
            "103" = "Others",
            "104" = "DeforestationInNonForest"
        )

        if (version == "nf") {
            labels <- labels[!labels %in% c("d2000", "d2002", "d2004", "d2006")]
        }

        # Recover the PRODES classified cube
        prodes <- sits::sits_cube(
            source = "MPC",
            collection = "LANDSAT-C2-L2",
            data_dir = prodes_dir,
            multicores = multicores,
            memsize = memsize,
            parse_info = c("product", "sensor",
                           "tile", "start_date", "end_date",
                           "band", "version"),
            bands = "class",
            labels = labels
        )

        saveRDS(prodes, prodes_rds)
    }

    prodes
}

#' @title Raw PRODES Cerrado legend (accumulated raster)
#'
#' @description Codes per SPEC section 7.4: 100 native vegetation,
#' 91 hydrography, dYYYY = YYYY-2000 (0..25) deforestation year, rYYYY =
#' YYYY-1960 (58, 60..65) residual-class year.
#'
#' @export
labels_prodes_cerrado_raw <- function() {
    d <- 0:25
    r <- c(58L, 60:65)
    labels <- c(
        "100" = "Nativa",
        "91"  = "Hidrografia",
        stats::setNames(sprintf("d%d", d + 2000L), as.character(d)),
        stats::setNames(sprintf("r%d", r + 1960L), as.character(r))
    )
    labels
}

#' @title code -> class name, from a QML's paletteEntry labels
#' @keywords internal
.prodes_read_qml <- function(qml) {
    doc <- paste(readLines(qml, warn = FALSE, encoding = "UTF-8"), collapse = "\n")
    entries <- stringr::str_extract_all(doc, "<paletteEntry\\b[^>]*/>")[[1]]
    codes <- suppressWarnings(as.integer(stringr::str_match(entries, 'value="([^"]*)"')[, 2]))
    labels <- stringr::str_match(entries, 'label="([^"]*)"')[, 2]
    keep <- !is.na(codes) & !is.na(labels)
    codes <- codes[keep]
    labels <- labels[keep]
    # The legend writes the label as "18 d2018": the code, then the name.
    parsed <- stringr::str_match(labels, "^\\s*\\d+\\s+(.*?)\\s*$")[, 2]
    labels <- ifelse(is.na(parsed), stringr::str_trim(labels), parsed)
    stats::setNames(as.list(labels), as.character(codes))
}

#' @title The single constant that turns a year in this family into its code
#'
#' @description Derives the offset from the legend and requires it to hold
#' across every entry of its family (dYYYY or rYYYY), rather than assuming
#' it. If INPE ever renumbers, this fails loudly instead of burning a map
#' that looks fine and means something else.
#'
#' @keywords internal
.prodes_offset_of <- function(family, legend, pattern) {
    codes <- as.integer(names(legend))
    names_v <- unlist(legend, use.names = FALSE)
    m <- stringr::str_match(names_v, pattern)
    matched <- !is.na(m[, 1])
    if (!any(matched)) {
        cli::cli_abort("{family} has no legend entries matching the pattern")
    }
    offsets <- as.integer(m[matched, 2]) - codes[matched]
    uniq <- unique(offsets)
    if (length(uniq) != 1L) {
        cli::cli_abort(
            "{family} does not use one offset in the legend: {paste(uniq, collapse = ', ')}"
        )
    }
    uniq
}

#' @title The code whose class name contains any of these words
#' @keywords internal
.prodes_find_code <- function(legend, keywords) {
    codes <- as.integer(names(legend))
    names_v <- unlist(legend, use.names = FALSE)
    for (i in order(codes)) {
        low <- tolower(names_v[i])
        if (any(vapply(keywords, grepl, logical(1), x = low, fixed = TRUE))) {
            return(list(code = codes[i], name = names_v[i]))
        }
    }
    cli::cli_abort("no legend entry matching {paste(keywords, collapse = ', ')}")
}

#' @title Which family a vector layer belongs to, from the class names it holds
#' @keywords internal
.prodes_layer_arm <- function(vector, layer_name) {
    rows <- sf::st_read(
        vector,
        query = sprintf('SELECT DISTINCT main_class, class_name FROM "%s"', layer_name),
        quiet = TRUE
    )
    classes <- rows[["class_name"]]
    classes <- classes[!is.na(classes) & nzchar(classes)]
    mains <- unique(rows[["main_class"]][!is.na(rows[["main_class"]]) & nzchar(rows[["main_class"]])])

    def_year <- stringr::str_match(classes, "^d(\\d{4})$")[, 2]
    res_year <- stringr::str_match(classes, "^r(\\d{4})$")[, 2]

    if (length(classes) && all(!is.na(def_year))) {
        return(list(arm = "deforestation", first_year = min(as.integer(def_year))))
    }
    if (length(classes) && all(!is.na(res_year))) {
        return(list(arm = "residual", first_year = min(as.integer(res_year))))
    }
    if (identical(mains, "CORPOS_AGUA")) {
        return(list(arm = "water", first_year = 0L))
    }
    cli::cli_abort("cannot place layer {layer_name}: main_class {mains}, class_name {classes[1:8]}")
}

#' @title Work out what each PRODES vector layer burns, from its own legend
#'
#' @description Reads the PRODES vector's own QML legend to find its
#' dYYYY/rYYYY offsets and the codes for water and native vegetation, then
#' works out what each vector layer burns. The vector carries class names
#' (d2018, r2021, hidrografia); the raster INPE publishes alongside it
#' carries numbers, and its QML is the only place the two are written down
#' together.
#'
#' @keywords internal
.prodes_plan <- function(qml, vector) {
    legend <- .prodes_read_qml(qml)
    d_off <- .prodes_offset_of("dYYYY", legend, "^d(\\d{4})$")
    r_off <- .prodes_offset_of("rYYYY", legend, "^r(\\d{4})$")
    water <- .prodes_find_code(legend, c("hidrografia", "hydrography"))
    native <- .prodes_find_code(legend, c("vegeta", "native"))

    layers <- sf::st_layers(vector)[["name"]]
    steps <- lapply(layers, function(name) {
        arm <- .prodes_layer_arm(vector, name)
        if (arm$arm == "deforestation") {
            # MAX(..., 0) folds pre-2000 labels onto the accumulated code;
            # for every other layer it changes nothing.
            expr <- sprintf("MAX(CAST(SUBSTR(class_name,2,4) AS INTEGER) - %d, 0)", d_off)
            list(order = 0L, first_year = arm$first_year, name = name, expr = expr, where = NA_character_)
        } else if (arm$arm == "residual") {
            expr <- sprintf("CAST(SUBSTR(class_name,2,4) AS INTEGER) - %d", r_off)
            list(order = 1L, first_year = arm$first_year, name = name, expr = expr, where = NA_character_)
        } else {
            # Water last, so it wins where polygons overlap; d_-prefixed water
            # classes are water inside a deforestation polygon, already
            # burned by the deforestation layers, so excluded here.
            list(
                order = 2L, first_year = 0L, name = name,
                expr = as.character(water$code),
                where = "class_name NOT LIKE 'd\\_%' ESCAPE '\\'"
            )
        }
    })
    ord <- order(vapply(steps, `[[`, integer(1), "order"), vapply(steps, `[[`, integer(1), "first_year"))

    list(
        steps = steps[ord], native_code = native$code, native_name = native$name,
        water_code = water$code, water_name = water$name
    )
}

#' @title SQL/init code for the PRODES vector, from its own QML legend
#' @keywords internal
.prodes_codes <- function(qml, vector) {
    plan <- .prodes_plan(qml, vector)
    parts <- vapply(plan$steps, function(s) {
        sql <- sprintf('SELECT geom, %s AS code FROM "%s"', s$expr, s$name)
        if (!is.na(s$where)) sql <- paste(sql, "WHERE", s$where)
        sql
    }, character(1))
    list(sql = paste(parts, collapse = "\nUNION ALL\n"), init = plan$native_code)
}

.prodes_cerrado_dir <- function(version) {
    base_dir <- "data/derived/masks/base/prodes_cerrado"
    base_dir <- .project_env_variable("MASK_PRODES_CERRADO_BASE_DIR", base_dir)

    fs::path(base_dir) / version
}

.prodes_cerrado_rds <- function(prodes_dir) {
    fs::path(prodes_dir) / "prodes.rds"
}

#' @title Burn PRODES Cerrado onto a reference grid and cache the result
#'
#' @description Burns PRODES onto the destination grid in two steps, and
#' writes the result to this package's own PRODES Cerrado cache: meant to
#' run once per PRODES edition, not once per classification year, the same
#' way `prepare_terraclass()` downloads and prepares TerraClass once for
#' `load_terraclass_cerrado_*()` to read many times.
#'
#' 1. Burn `prodes.gpkg` directly onto `reference`'s grid, block by block,
#'    using the SQL/init `.prodes_codes()` derives
#'    from `prodes.qml`, not INPE's own raster (independently gridded, and
#'    would disagree at every water body's edge if warped in through the
#'    ordinary `sits_reclassify()` mask-alignment path).
#' 2. Gate the burn to PRODES' own observed domain: the vector has no biome
#'    boundary of its own (native vegetation is its implicit background), so
#'    outside INPE's raster coverage the burn would read as native
#'    vegetation instead of NoData. `.gdal_warp_into(resampling =
#'    "mode")` mode-resamples the raw raster onto the same grid (majority
#'    vote, not a single nearest pixel) to find that domain; pixels outside
#'    it are forced to NoData.
#'
#' @param reference A class_cube on the destination (LULCBR) grid. Only its
#'   geometry is used.
#' @param gpkg,qml,raw_raster Paths to the PRODES vector, its QML legend, and
#'   INPE's own accumulated raster (used only to gate the burn's domain).
#' @param version Version tag for the cached result.
#' @param work_dir Directory for intermediate files (default a temp dir).
#'
#' @export
prepare_prodes_cerrado <- function(reference, gpkg, qml, raw_raster,
                                   version = "v1", work_dir = NULL,
                                   multicores = 2L, memsize = 4L,
                                   progress = FALSE) {
    force(raw_raster)
    if (is.null(work_dir)) {
        work_dir <- fs::file_temp(pattern = "prodes-cerrado-")
    }
    fs::dir_create(work_dir)

    codes <- .prodes_codes(qml, gpkg)
    burned <- .rasterize_cube(
        cube = reference, vector = gpkg, field = "code", sql = codes$sql,
        init = codes$init, labels = labels_prodes_cerrado_raw(),
        multicores = multicores, memsize = memsize,
        output_dir = work_dir, version = "burned", progress = progress
    )

    prodes_dir <- .prodes_cerrado_dir(version)
    fs::dir_create(prodes_dir)
    gated <- .prodes_domain_gate(
        burned = burned, raw_raster = raw_raster,
        multicores = multicores, memsize = memsize,
        output_dir = prodes_dir, version = version, progress = progress
    )
    saveRDS(gated, .prodes_cerrado_rds(prodes_dir))
    invisible(gated)
}

#' @title Load the prepared PRODES Cerrado layer as a class_cube
#'
#' @param version Version tag written by `prepare_prodes_cerrado()`.
#'
#' @export
load_prodes_cerrado <- function(version = "v1", multicores = 2L,
                                memsize = 4L, progress = FALSE) {
    prodes_dir <- .prodes_cerrado_dir(version)
    prodes_rds <- .prodes_cerrado_rds(prodes_dir)

    if (fs::file_exists(prodes_rds)) {
        return(readRDS(prodes_rds))
    }

    sits::sits_cube(
        source = "MPC", collection = "LANDSAT-C2-L2",
        data_dir = prodes_dir,
        multicores = multicores, memsize = memsize,
        parse_info = c(
            "satellite", "sensor", "tile", "start_date", "end_date",
            "band", "version"
        ),
        bands = "class",
        labels = labels_prodes_cerrado_raw(),
        version = version,
        progress = progress
    )
}

#' @title Force NoData outside PRODES' own observed domain
#' @keywords internal
.prodes_domain_gate <- function(burned, raw_raster, multicores, memsize,
                                output_dir, version, progress) {
    # Parallel workers are separate processes and cannot resolve a lazy
    # promise against the caller's environment, so force every argument now.
    force(burned); force(raw_raster); force(output_dir); force(version)
    band <- "class"
    band_conf <- sits:::.conf_derived_band(derived_class = "class_cube", band = band)
    miss_value <- sits:::.miss_value(band_conf)

    block <- sits:::.raster_file_blocksize(sits:::.raster_open_rast(sits:::.tile_path(burned)))
    job_block_memsize <- sits:::.jobs_block_memsize(
        block_size = sits:::.block_size(block = block, overlap = 0L),
        npaths = 2L, nbytes = 4L, proc_bloat = sits:::.conf("processing_bloat")
    )
    multicores <- sits:::.jobs_max_multicores(
        job_block_memsize = job_block_memsize, memsize = memsize, multicores = multicores
    )
    block <- sits:::.jobs_optimal_block(
        job_block_memsize = job_block_memsize, block = block,
        image_size = sits:::.tile_size(sits:::.tile(burned)),
        memsize = memsize, multicores = multicores
    )

    started <- sits:::.parallel_start(workers = multicores)
    on.exit(sits:::.parallel_stop(started), add = TRUE)

    out_cube <- sits:::.cube_foreach_tile(burned, function(tile) {
        labels <- sits:::.tile_labels(tile)
        out_file <- sits:::.file_derived_name(
            tile = tile, band = band, version = version, output_dir = output_dir
        )
        if (all(sits:::.raster_is_valid(out_file, output_dir = output_dir))) {
            return(sits:::.tile_derived_from_file(
                file = out_file, band = band, base_tile = tile,
                derived_class = "class_cube", labels = labels, update_bbox = FALSE
            ))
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
            # Domain: majority-vote (mode) resample of the raw raster onto
            # this block, not nearest.
            domain_file <- sits:::.file_block_name(
                pattern = sits:::.file_pattern(out_file, suffix = "_domain"),
                block = block, output_dir = output_dir
            )
            sits:::.gdal_template_block(
                block = block, bbox = sits:::.bbox(chunk), file = domain_file,
                nlayers = 1L, miss_value = miss_value,
                data_type = sits:::.data_type(band_conf)
            )
            .gdal_warp_into(
                file = domain_file, base_files = raw_raster,
                resampling = "mode"
            )
            domain_values <- sits:::.raster_get_values(sits:::.raster_open_rast(domain_file))
            unlink(domain_file)

            burned_values <- sits:::.tile_read_block(
                tile = tile, band = sits:::.tile_bands(tile), block = block
            )
            # terra reads NoData back as NA, so uncovered pixels surface here
            # as NA. Replace them with NA in the gated output too.
            burned_values[is.na(domain_values)] <- NA

            sits:::.raster_write_block(
                files = block_file, block = block, bbox = sits:::.bbox(chunk),
                values = burned_values, data_type = sits:::.data_type(band_conf),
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

#' @title PRODES labels satisfying the §7.4 "primary" temporal predicate
#'
#' @description Section 7.4's "primary" predicate: native vegetation
#' (`Nativa`), or a deforestation/residual year strictly after `year`, i.e.
#' the pixel was still forest as of `year`. Expressed as the explicit label
#' set `mask %in% c(...)` needs, since `sits_reclassify()` rules can't
#' compare a numeric year embedded in a label string.
#'
#' `(year + 1L):2025L` is empty for `year >= 2025L` in this direction only
#' because `year` never exceeds 2025; R's `a:b` counts down when `a > b`,
#' so this is guarded explicitly rather than relying on the range itself.
#'
#' @keywords internal
.prodes_primary_labels <- function(year) {
    future_years <- if (year < 2025L) (year + 1L):2025L else integer(0)
    r_years <- intersect(future_years, c(2018L, 2020:2025L))
    c("Nativa", sprintf("d%d", future_years), sprintf("r%d", r_years))
}
