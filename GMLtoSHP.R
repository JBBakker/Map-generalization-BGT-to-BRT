if (!requireNamespace("sf", quietly = TRUE)) {
  install.packages("sf")
}

library(sf)

input_dir <- "./data"
log_file <- file.path(getwd(), "GMLtoSHP.log")

log_message <- function(...) {
  text <- paste0(...)
  message(text)
  cat(format(Sys.time(), "%Y-%m-%d %H:%M:%S"), " - ", text, "\n", file = log_file, append = TRUE)
}

cat("", file = log_file)
log_message("Starting GML to SHP conversion")

clean_layer <- function(layer) {
  layer_names <- names(layer)
  geom_name <- attr(layer, "sf_column")
  keep_cols <- !vapply(layer, is.list, logical(1)) | layer_names == geom_name
  layer <- layer[, keep_cols]

  names(layer) <- make.names(names(layer), unique = TRUE)

  if (is.na(st_crs(layer))) {
    st_crs(layer) <- 28992
  }

  geom_types <- as.character(st_geometry_type(layer))
  geom_types <- geom_types[!is.na(geom_types)]

  family_counts <- c(
    polygon = sum(geom_types %in% c("POLYGON", "MULTIPOLYGON")),
    line = sum(geom_types %in% c("LINESTRING", "MULTILINESTRING")),
    point = sum(geom_types %in% c("POINT", "MULTIPOINT"))
  )

  if (length(geom_types) == 0) {
    return(list(
      layer = layer[0, ],
      geometry_counts = family_counts,
      selected_family = NA_character_
    ))
  }

  target_family <- names(which.max(family_counts))

  if (target_family == "polygon") {
    layer <- layer[geom_types %in% c("POLYGON", "MULTIPOLYGON"), ]
    if (nrow(layer) > 0) {
      layer <- st_cast(layer, "MULTIPOLYGON", warn = FALSE)
    }
  } else if (target_family == "line") {
    layer <- layer[geom_types %in% c("LINESTRING", "MULTILINESTRING"), ]
    if (nrow(layer) > 0) {
      layer <- st_cast(layer, "MULTILINESTRING", warn = FALSE)
    }
  } else if (target_family == "point") {
    layer <- layer[geom_types %in% c("POINT", "MULTIPOINT"), ]
    if (nrow(layer) > 0) {
      layer <- st_cast(layer, "MULTIPOINT", warn = FALSE)
    }
  }

  list(
    layer = layer,
    geometry_counts = family_counts,
    selected_family = target_family
  )
}

read_gml_layer <- function(input_gml) {
  sidecar_gfs <- sub("\\.gml$", ".gfs", input_gml, ignore.case = TRUE)

  if (!file.exists(sidecar_gfs)) {
    return(st_read(input_gml, quiet = TRUE))
  }

  log_message("Using sidecar schema: ", basename(sidecar_gfs))

  temp_dir <- tempfile("gml_sidecar_")
  dir.create(temp_dir, recursive = TRUE, showWarnings = FALSE)
  on.exit(unlink(temp_dir, recursive = TRUE, force = TRUE), add = TRUE)

  temp_gml <- file.path(temp_dir, basename(input_gml))

  if (!all(file.copy(c(input_gml, sidecar_gfs), temp_dir, overwrite = TRUE))) {
    stop("Failed to stage GML sidecar files for reading: ", basename(input_gml))
  }

  st_read(temp_gml, quiet = TRUE)
}

gml_files <- list.files(input_dir, pattern = "\\.gml$", full.names = TRUE, recursive = TRUE, ignore.case = TRUE)

if (length(gml_files) == 0) {
  stop("No .gml files found in: ", input_dir)
}

for (input_gml in gml_files) {
  output_shp <- file.path(dirname(input_gml), sub("\\.gml$", ".shp", basename(input_gml), ignore.case = TRUE))

  if (file.exists(output_shp)) {
    log_message("Overwriting existing: ", basename(output_shp))
  }

  dir.create(dirname(output_shp), recursive = TRUE, showWarnings = FALSE)

  log_message("Reading: ", basename(input_gml))
  tryCatch({
    gdf <- read_gml_layer(input_gml)
    cleaned <- clean_layer(gdf)
    gdf <- cleaned$layer
    geom_counts <- cleaned$geometry_counts
    selected_family <- cleaned$selected_family

    log_message(
      "Geometry counts for ", basename(input_gml),
      " -> polygons=", geom_counts[["polygon"]],
      ", lines=", geom_counts[["line"]],
      ", points=", geom_counts[["point"]],
      "; selected=", selected_family,
      "; kept=", nrow(gdf)
    )

    log_message("Writing: ", basename(output_shp))
    st_write(gdf, output_shp, driver = "ESRI Shapefile", delete_layer = TRUE, quiet = TRUE)
  }, error = function(e) {
    log_message("Failed: ", basename(input_gml), " - ", conditionMessage(e))
  })
}

log_message("Done. Converted ", length(gml_files), " GML file(s).")