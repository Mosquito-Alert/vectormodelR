#' Add high-NDVI proximity metrics to Mosquito Alert model inputs
#'
#' Loads the land-cover enriched model-preparation dataset produced by
#' [add_landcover_features()], measures each report's distance to the
#' nearest cell centre with NDVI at or above the threshold, and saves the
#' results as `model_prep_*_wx_lc_ndvi.Rds`.
#'
#' The search reads tiles at the original resolution and reuses results for
#' repeated coordinates. It skips a tile only when it cannot improve the
#' nearest match. Equidistant cells are resolved in raster cell order.
#'
#' @param dataset Either the in-memory land-cover enriched dataset (output of
#'   [add_landcover_features()]) or a path to the corresponding RDS file. When a
#'   data object is supplied it must carry an `output_path` attribute naming the
#'   most recently saved file; the NDVI-enriched output is written to `data_dir`
#'   with `_ndvi.Rds` appended to that stem when `write_output` is `TRUE`.
#' @param data_dir Directory containing processed rasters and where the output
#'   dataset will be written. Defaults to `"data/proc"`.
#' @param ndvi_threshold Numeric cutoff applied to the NDVI raster. Defaults to
#'   `0.3`.
#' @param decay_alpha Optional exponential decay coefficient used when
#'   deriving proximity; set to `NULL` to skip. Defaults to `0.01`.
#' @param decay_beta Exponent applied to the distance term in the decay
#'   function. Ignored when `decay_alpha` is `NULL`. Defaults to `1`.
#' @param verbose Logical; if `TRUE`, prints progress messages.
#' @param write_output Logical flag; when `TRUE` (default) the enriched dataset
#'   is written to disk. Set to `FALSE` to skip writing while still returning the
#'   augmented object and updating its metadata.
#'
#' @return A tibble/data frame with the augmented variables. Attributes from
#'   the source dataset are preserved and augmented with `ndvi_source`,
#'   `ndvi_threshold`, and `output_path` metadata. ndvi_distance_m – meters from each report to the closest raster cell whose NDVI ≥ threshold.
#'   ndvi_value_nearest – NDVI value at that nearest qualifying cell.
#'   ndvi_ddf_proximity – optional exponential decay score exp(-α · distance^β); higher values mean nearer high-NDVI areas.
#' @export
#' @importFrom terra rast
#' @importFrom sf st_as_sf st_distance
add_ndvi_features <- function(
  dataset,
  data_dir = "data/proc",
  ndvi_threshold = 0.3,
  decay_alpha = 0.01,
  decay_beta = 1,
  verbose = TRUE,
  write_output = TRUE
) {
  infer_slug <- function(path) {
    fname <- basename(path)
    matches <- regexec("^model_prep_(.+?)_base", fname)
    parts <- regmatches(fname, matches)[[1]]
    if (length(parts) >= 2) parts[2] else NA_character_
  }

  dataset_is_path <- is.character(dataset) && length(dataset) == 1L
  if (dataset_is_path) {
    dataset_path <- dataset
    if (!file.exists(dataset_path)) {
      stop("Land-cover enriched dataset not found at ", dataset_path, call. = FALSE)
    }
    enriched <- readRDS(dataset_path)
  } else {
    enriched <- dataset
    dataset_path <- attr(enriched, "output_path", exact = TRUE)
    if (is.null(dataset_path) || !nzchar(dataset_path)) {
      stop(
        "Input dataset must carry an `output_path` attribute or be provided as a file path.",
        call. = FALSE
      )
    }
  }

  location_slug <- attr(enriched, "location_slug", exact = TRUE)
  if (is.null(location_slug) || !nzchar(location_slug)) {
    location_slug <- infer_slug(dataset_path)
  }
  if (is.na(location_slug) || !nzchar(location_slug)) {
    stop("Could not determine location slug from dataset; ensure it carries a `location_slug` attribute.", call. = FALSE)
  }
  attr(enriched, "location_slug") <- location_slug

  ndvi_path <- file.path(data_dir, paste0("spatial_", location_slug, "_ndvi.tif"))
  if (!file.exists(ndvi_path)) {
    stop("NDVI raster not found at ", ndvi_path, call. = FALSE)
  }

  if (isTRUE(verbose)) message("Using land-cover dataset from ", dataset_path)
  base_attrs <- attributes(enriched)

  if (!is.null(decay_alpha)) {
    if (!is.numeric(decay_alpha) || length(decay_alpha) != 1 || is.na(decay_alpha)) {
      stop("`decay_alpha` must be a single numeric value or NULL.", call. = FALSE)
    }
    if (!is.numeric(decay_beta) || length(decay_beta) != 1 || is.na(decay_beta)) {
      stop("`decay_beta` must be a single numeric value.", call. = FALSE)
    }
  }

  if (!all(c("lon", "lat") %in% names(enriched))) {
    stop("Input dataset must contain `lon` and `lat` columns.", call. = FALSE)
  }

  if (!is.numeric(ndvi_threshold) || length(ndvi_threshold) != 1L || is.na(ndvi_threshold)) {
    stop("`ndvi_threshold` must be a single numeric value.", call. = FALSE)
  }

  valid_points <- stats::complete.cases(enriched$lon, enriched$lat)
  if (!any(valid_points)) {
    stop("No valid lon/lat coordinates available to compute NDVI distances.", call. = FALSE)
  }

  if (isTRUE(verbose)) message("Loading NDVI raster from ", ndvi_path)
  ndvi_raster <- terra::rast(ndvi_path)

  locations <- dplyr::group_by(
    data.frame(lon = enriched$lon[valid_points], lat = enriched$lat[valid_points]),
    .data$lon, .data$lat
  )
  point_id <- dplyr::group_indices(locations)
  points_sf <- sf::st_as_sf(
    dplyr::group_keys(locations), coords = c("lon", "lat"), crs = terra::crs(ndvi_raster)
  )

  if (isTRUE(verbose)) {
    message("Searching NDVI tiles for ", nrow(points_sf),
            " unique locations at threshold >= ", ndvi_threshold)
  }
  nearest <- nearest_ndvi_cells(ndvi_raster, points_sf, ndvi_threshold)
  centres <- terra::xyFromCell(ndvi_raster, nearest["cell", ])
  nearest_points <- sf::st_as_sf(
    as.data.frame(centres), coords = c("x", "y"), crs = sf::st_crs(points_sf)
  )
  distances <- sf::st_distance(points_sf, nearest_points, by_element = TRUE)
  distances_numeric <- as.numeric(distances)[point_id]
  ndvi_values <- nearest["value", ][point_id]

  ndvi_distance_full <- rep(NA_real_, nrow(enriched))
  ndvi_distance_full[valid_points] <- distances_numeric

  ndvi_value_full <- rep(NA_real_, nrow(enriched))
  ndvi_value_full[valid_points] <- ndvi_values

  enriched$ndvi_distance_m <- ndvi_distance_full
  enriched$ndvi_value_nearest <- ndvi_value_full

  if (!is.null(decay_alpha)) {
    decay_full <- rep(NA_real_, nrow(enriched))
    decay_full[valid_points] <- exp(-decay_alpha * (distances_numeric ^ decay_beta))
    enriched$ndvi_ddf_proximity <- decay_full
  }

  enriched_out <- enriched

  stem <- tools::file_path_sans_ext(basename(dataset_path))
  output_filename <- paste0(stem, "_ndvi.Rds")
  output_path <- file.path(data_dir, output_filename)

  preserve <- base_attrs[setdiff(names(base_attrs), c("names", "row.names", "class"))]
  for (nm in names(preserve)) {
    attr(enriched_out, nm) <- preserve[[nm]]
  }

  attr(enriched_out, "ndvi_source") <- ndvi_path
  attr(enriched_out, "ndvi_threshold") <- ndvi_threshold
  attr(enriched_out, "output_path") <- output_path
  attr(enriched_out, "location_slug") <- location_slug

  if (isTRUE(write_output)) {
    if (isTRUE(verbose)) message("Saving NDVI-enriched dataset to ", output_path)
    dir.create(dirname(output_path), recursive = TRUE, showWarnings = FALSE)
    saveRDS(enriched_out, output_path)
  } else if (isTRUE(verbose)) {
    message("NDVI features added (not written to disk).")
  }

  enriched_out
}

# Search the nearer half of each raster window first. The best distance found
# there limits which other windows need to be read, even outside the raster.
nearest_ndvi_cells <- function(raster, points, threshold, tile_size = 128L) {
  nr <- nrow(raster)
  nc <- ncol(raster)
  west <- terra::xmin(raster)
  north <- terra::ymax(raster)
  resolution <- terra::res(raster)
  spherical <- isTRUE(sf::st_is_longlat(points)) && sf::sf_use_s2()
  rad <- pi / 180
  xy <- sf::st_coordinates(points)

  terra::readStart(raster)
  on.exit(terra::readStop(raster))

  search_point <- function(i) {
    x <- xy[i, 1]
    y <- xy[i, 2]
    best <- Inf
    best_cell <- Inf
    best_value <- NA_real_

    # The haversine is monotone in great-circle distance. For a window,
    # minimise each non-negative term independently to get a lower bound.
    # With S2 off, st_nearest_feature ranks by planar distance instead.
    score <- function(dx, dy, max_abs_lat) {
      if (!spherical) return(dx^2 + dy^2)
      sin(dy * rad / 2)^2 +
        cos(y * rad) * cos(max_abs_lat * rad) * sin(dx * rad / 2)^2
    }

    lower_bound <- function(row, col, height, width) {
      half_x <- width * resolution[1] / 2
      half_y <- height * resolution[2] / 2
      mid_x <- west + (col - 1) * resolution[1] + half_x
      mid_y <- north - (row - 1) * resolution[2] - half_y
      dx <- abs(x - mid_x)
      if (spherical) dx <- abs((dx + 180) %% 360 - 180)
      score(max(0, dx - half_x), max(0, abs(y - mid_y) - half_y),
            min(90, abs(mid_y) + half_y))
    }

    visit <- function(row, col, height, width) {
      if (max(height, width) > tile_size) {
        if (height >= width) {
          half <- floor(height / 2)
          a <- list(row, col, half, width)
          b <- list(row + half, col, height - half, width)
        } else {
          half <- floor(width / 2)
          a <- list(row, col, height, half)
          b <- list(row, col + half, height, width - half)
        }
        windows <- list(a, b)
        bounds <- vapply(windows, function(w) do.call(lower_bound, w), numeric(1))
        for (j in order(bounds)) {
          if (bounds[j] <= best) do.call(visit, windows[[j]])
        }
        return(invisible(NULL))
      }

      values <- terra::readValues(
        raster, row = row, col = col, nrows = height, ncols = width, mat = TRUE
      )
      # Match as.points(na.rm = TRUE) after thresholding every band.
      keep <- which(rowSums(values >= threshold, na.rm = TRUE) == ncol(values))
      if (!length(keep)) return(invisible(NULL))

      cells <- (row - 1 + (keep - 1) %/% width) * nc + col + (keep - 1) %% width
      centres <- terra::xyFromCell(raster, cells)
      scores <- score(x - centres[, 1], y - centres[, 2], abs(centres[, 2]))
      k <- which.min(scores)
      if (scores[k] < best || (scores[k] == best && cells[k] < best_cell)) {
        best <<- scores[k]
        best_cell <<- cells[k]
        best_value <<- values[keep[k], 1]
      }
    }

    visit(1, 1, nr, nc)
    if (!is.finite(best_cell)) {
      stop("No NDVI pixels met the threshold of ", threshold, ".", call. = FALSE)
    }
    c(cell = best_cell, value = best_value)
  }

  vapply(seq_len(nrow(xy)), search_point, c(cell = 0, value = 0))
}
