#' Build GBIF target-group background data at original locations
#'
#' Loads GBIF target-group records, retains their original coordinates, and
#' aggregates duplicate records by location and time period. Spatial grid IDs
#' are assigned later by the model preparation function.
#'
#' @param iso3 Three-letter ISO3 country code.
#' @param admin_level Administrative level identifier.
#' @param admin_name Administrative unit name.
#' @param vector_dir Directory containing `vector_<slug>_gbif_tgb.Rds` from
#'   [get_gbif_data()] with `purpose = "background"`. If that file is missing
#'   and no exclusions are requested, legacy `vector_<slug>_gbif.Rds` files
#'   are still supported.
#' @param data_dir Directory where the output should be written.
#' @param weight_col Name of the target-group weight column.
#' @param time_bin Daily weights require a complete date. With `"year"`,
#'   year-only records are allowed and dates are set to January 1.
#' @param presence_only Logical. If `TRUE`, retain only records whose
#'   `occurrenceStatus` is `PRESENT` or `DETECTED` (case-insensitive).
#' @param write_output Whether to write the output RDS file.
#' @param overwrite Whether to replace an existing output file.
#' @param exclude_taxon_keys Optional vector of numeric GBIF keys to remove
#'   before counting, e.g. `1651891` for *Aedes aegypti*. Matches `speciesKey`
#'   (including subspecies) and `taxonKey` exactly. Records without an identified
#'   species are dropped when `speciesKey` is available. Exclusions require
#'   the dedicated background file.
#'
#' @return An `sf` point object containing `lon`, `lat`, `date`, `year`, and
#'   the target-group weight column.
#' @export
build_tgb_daily <- function(
    iso3,
    admin_level,
    admin_name,
    vector_dir = "data/proc",
    data_dir = "data/proc",
    weight_col = "tgb_w",
    time_bin = c("day", "year"),
    presence_only = TRUE,
    write_output = TRUE,
    overwrite = FALSE,
    exclude_taxon_keys = NULL
) {
  if (!requireNamespace("dplyr", quietly = TRUE)) {
    stop(
      "Package 'dplyr' is required.",
      call. = FALSE
    )
  }

  if (!requireNamespace("sf", quietly = TRUE)) {
    stop(
      "Package 'sf' is required.",
      call. = FALSE
    )
  }

  if (!is.logical(presence_only) ||
      length(presence_only) != 1L ||
      is.na(presence_only)) {
    stop(
      "`presence_only` must be either TRUE or FALSE.",
      call. = FALSE
    )
  }

  time_bin <- match.arg(time_bin)
  if (!is.null(exclude_taxon_keys)) {
    exclude_taxon_keys <- unique(suppressWarnings(as.numeric(as.character(exclude_taxon_keys))))
    if (!length(exclude_taxon_keys) || any(!is.finite(exclude_taxon_keys)) ||
        any(exclude_taxon_keys <= 0 | exclude_taxon_keys != floor(exclude_taxon_keys))) {
      stop("`exclude_taxon_keys` must contain positive integer GBIF keys.", call. = FALSE)
    }
  }

  ids <- build_location_identifiers(
    iso3,
    admin_level,
    admin_name
  )

  slug <- ids$slug

  gbif_path <- file.path(
    vector_dir,
    sprintf("vector_%s_gbif_tgb.Rds", slug)
  )

  if (!file.exists(gbif_path) && is.null(exclude_taxon_keys)) {
    legacy_path <- file.path(vector_dir, sprintf("vector_%s_gbif.Rds", slug))
    if (file.exists(legacy_path)) {
      message("Using legacy GBIF input. Use purpose = 'background' for separate target-group data.")
      gbif_path <- legacy_path
    }
  }

  if (!file.exists(gbif_path)) {
    stop(
      "GBIF background file not found at ",
      gbif_path,
      ". Run get_gbif_data() with purpose = 'background'.",
      call. = FALSE
    )
  }

  message("Loading GBIF occurrences from: ", gbif_path)

  gbif_data <- readRDS(gbif_path)

  if (!nrow(gbif_data)) {
    stop(
      "The GBIF dataset contains no rows.",
      call. = FALSE
    )
  }

  find_column <- function(data, candidates) {
    column_names <- names(data)

    matches <- match(
      tolower(candidates),
      tolower(column_names),
      nomatch = 0L
    )

    matches <- matches[matches > 0L]

    if (!length(matches)) {
      return(NA_character_)
    }

    column_names[matches[1L]]
  }

  lon_col <- find_column(
    gbif_data,
    c("decimal_longitude", "decimalLongitude", "longitude", "lon")
  )

  lat_col <- find_column(
    gbif_data,
    c("decimal_latitude", "decimalLatitude", "latitude", "lat")
  )

  date_col <- find_column(
    gbif_data,
    c("event_date", "eventDate", "date")
  )

  year_col <- find_column(
    gbif_data,
    "year"
  )

  if (!is.null(exclude_taxon_keys)) {
    species_col <- find_column(gbif_data, c("speciesKey", "species_key"))
    taxon_col <- find_column(gbif_data, c("taxonKey", "taxon_key"))
    if (is.na(species_col) && is.na(taxon_col)) {
      stop("`exclude_taxon_keys` requires speciesKey or taxonKey in the background file.",
           call. = FALSE)
    }

    # Species keys also identify focal records classified below species rank.
    id_col <- if (is.na(species_col)) taxon_col else species_col
    keys <- suppressWarnings(as.numeric(as.character(gbif_data[[id_col]])))
    keep <- is.finite(keys) & keys > 0 & !keys %in% exclude_taxon_keys
    if (!is.na(taxon_col) && !is.na(species_col)) {
      taxon_keys <- suppressWarnings(as.numeric(as.character(gbif_data[[taxon_col]])))
      keep <- keep & !taxon_keys %in% exclude_taxon_keys
    }
    gbif_data <- gbif_data[keep, , drop = FALSE]
    if (!nrow(gbif_data)) {
      stop("No GBIF background records remained after taxon exclusion.", call. = FALSE)
    }
  }

  if (isTRUE(presence_only)) {
    status_col <- find_column(gbif_data, c("occurrenceStatus", "occurrence_status"))
    if (is.na(status_col)) {
      stop(
        "`presence_only = TRUE` requires an occurrenceStatus column.",
        call. = FALSE
      )
    }

    occurrence_status <- toupper(
      trimws(as.character(gbif_data[[status_col]]))
    )

    gbif_data <- gbif_data[
      occurrence_status %in% c("PRESENT", "DETECTED"),
      ,
      drop = FALSE
    ]

    if (!nrow(gbif_data)) {
      stop(
        "No GBIF records with occurrenceStatus PRESENT or DETECTED remained after filtering.",
        call. = FALSE
      )
    }

    message(
      "Presence-only filtering retained ",
      nrow(gbif_data),
      " records."
    )
  }

  if (is.na(lon_col) || is.na(lat_col)) {
    stop(
      "GBIF data must contain longitude and latitude columns.",
      call. = FALSE
    )
  }

  if (is.na(date_col) && is.na(year_col)) {
    stop(
      "GBIF data must contain a date or year column.",
      call. = FALSE
    )
  }

  gbif_data$lon <- suppressWarnings(
    as.numeric(gbif_data[[lon_col]])
  )

  gbif_data$lat <- suppressWarnings(
    as.numeric(gbif_data[[lat_col]])
  )

  if (!is.na(date_col)) {
    if (inherits(gbif_data[[date_col]], "Date")) {
      gbif_data$date <- as.Date(gbif_data[[date_col]])
    } else {
      date_text <- trimws(as.character(gbif_data[[date_col]]))
      # A date range does not identify a single sampling day.
      date_text[grepl("/", date_text, fixed = TRUE)] <- NA_character_

      gbif_data$date <- suppressWarnings(
        as.Date(substr(date_text, 1L, 10L), format = "%Y-%m-%d")
      )
    }
  } else {
    gbif_data$date <- as.Date(NA)
  }

  if (!is.na(year_col)) {
    gbif_data$year <- suppressWarnings(
      as.integer(gbif_data[[year_col]])
    )
  } else {
    gbif_data$year <- NA_integer_
  }

  missing_year <- is.na(gbif_data$year) &
    !is.na(gbif_data$date)

  gbif_data$year[missing_year] <- as.integer(
    format(gbif_data$date[missing_year], "%Y")
  )

  if (time_bin == "year") {
    gbif_data$date <- suppressWarnings(
      as.Date(
        paste0(gbif_data$year, "-01-01"),
        format = "%Y-%m-%d"
      )
    )
  } else {
    # GBIF may supply a placeholder date for a partial observation.
    for (part in c("month", "day")) {
      column <- find_column(gbif_data, part)
      if (!is.na(column)) {
        component <- suppressWarnings(as.integer(as.character(gbif_data[[column]])))
        expected <- as.integer(format(gbif_data$date, if (part == "month") "%m" else "%d"))
        gbif_data$date[is.na(component) | component != expected] <- as.Date(NA)
      }
    }
  }

  gbif_data <- gbif_data[
    !is.na(gbif_data$lon) &
      !is.na(gbif_data$lat) &
      !is.na(gbif_data$date) &
      !is.na(gbif_data$year),
    ,
    drop = FALSE
  ]

  if (!nrow(gbif_data)) {
    stop(
      "No complete GBIF records remained after preparation.",
      call. = FALSE
    )
  }

  tgb_data <- dplyr::count(
    gbif_data,
    lon,
    lat,
    date,
    year,
    name = weight_col
  )

  tgb_data <- sf::st_as_sf(
    tgb_data,
    coords = c("lon", "lat"),
    crs = 4326,
    remove = FALSE
  )

  output_path <- file.path(
    data_dir,
    sprintf("model_prep_%s_tgb_daily.Rds", slug)
  )

  attr(tgb_data, "output_path") <- output_path
  attr(tgb_data, "gbif_source") <- gbif_path
  attr(tgb_data, "presence_only") <- presence_only
  attr(tgb_data, "exclude_taxon_keys") <- exclude_taxon_keys

  if (isTRUE(write_output)) {
    if (file.exists(output_path) && !isTRUE(overwrite)) {
      stop(
        "Output already exists at ",
        output_path,
        ". Set `overwrite = TRUE` to replace it.",
        call. = FALSE
      )
    }

    dir.create(
      dirname(output_path),
      recursive = TRUE,
      showWarnings = FALSE
    )

    saveRDS(tgb_data, output_path)
    message("Target-group background saved to: ", output_path)
  }

  tgb_data
}
