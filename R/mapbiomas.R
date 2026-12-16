#' @title MapBiomas Collection 10 legend used by the Cerrado SPEC
#'
#' @description Only codes 24 (Urban) and 30 (Mining) are read by the
#' SPEC (sections 7.1/7.2); the others are named for completeness so
#' `sits_cube()`'s class-cube check (every pixel value must have a label) does
#' not fail on codes the SPEC never inspects. It names every code of the
#' MapBiomas coverage of Brazil, and 0 as "NoData" (the area outside Brazil).
#'
#' @export
labels_mapbiomas_collection10 <- function() {
    c(
        "0"  = "NoData",
        "3"  = "Forest_Formation",
        "4"  = "Savanna_Formation",
        "5"  = "Mangrove",
        "6"  = "Floodable_Forest",
        "9"  = "Forest_Plantation",
        "11" = "Wetland",
        "12" = "Grassland",
        "15" = "Pasture",
        "20" = "Sugar_Cane",
        "21" = "Mosaic_of_Uses",
        "23" = "Beach_Dune_Sand_Spot",
        "24" = "Urban",
        "25" = "Other_Non_Vegetated_Area",
        "29" = "Rocky_Outcrop",
        "30" = "Mining",
        "31" = "Aquaculture",
        "32" = "Hypersaline_Tidal_Flat",
        "33" = "River_Lake_Ocean",
        "35" = "Palm_Oil",
        "39" = "Soybean",
        "40" = "Rice",
        "41" = "Other_Temporary_Crops",
        "46" = "Coffee",
        "47" = "Citrus",
        "48" = "Other_Perennial_Crops",
        "49" = "Wooded_Sandbank_Vegetation",
        "50" = "Herbaceous_Sandbank_Vegetation",
        "62" = "Cotton",
        "75" = "Photovoltaic_Power_Plant"
    )
}

.mapbiomas_cerrado_dir <- function(version, year) {
    base_dir <- "data/derived/masks/base/mapbiomas_cerrado"
    base_dir <- .project_env_variable("MASK_MAPBIOMAS_CERRADO_BASE_DIR", base_dir)

    fs::path(base_dir) / version / year
}

.mapbiomas_cerrado_rds <- function(mapbiomas_dir) {
    fs::path(mapbiomas_dir) / "mapbiomas.rds"
}

#' @title Load one year of MapBiomas Collection 10 Cerrado as a class_cube
#'
#' @param year Integer year (2016 or 2017 are the only years the SPEC reads).
#' @param version Version of the source rasters (character).
#'
#' @export
load_mapbiomas_cerrado <- function(year, version = "v1", multicores = 2L,
                                   memsize = 4L, progress = FALSE) {
    mapbiomas_dir <- .mapbiomas_cerrado_dir(version, year)
    mapbiomas_rds <- .mapbiomas_cerrado_rds(mapbiomas_dir)

    if (fs::file_exists(mapbiomas_rds)) {
        return(readRDS(mapbiomas_rds))
    }

    mapbiomas <- sits::sits_cube(
        source = "MPC", collection = "LANDSAT-C2-L2",
        data_dir = mapbiomas_dir,
        multicores = multicores, memsize = memsize,
        parse_info = c(
            "satellite", "sensor", "tile", "start_date", "end_date",
            "band", "version"
        ),
        bands = "class",
        labels = labels_mapbiomas_collection10(),
        version = version,
        progress = progress
    )
    saveRDS(mapbiomas, mapbiomas_rds)
    mapbiomas
}
