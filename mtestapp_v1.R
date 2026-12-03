# app.R
# RSMP sediment assessment using OneBenthic training data (M-test)

library(shiny)
library(bslib)
library(DBI)
library(RPostgres)
library(config)
library(pool)
library(dplyr)
library(tidyr)
library(readr)
library(readxl)
library(DT)
library(leaflet)
library(sf)


# -----------------------------------------------------------------------------
# Configuration
# -----------------------------------------------------------------------------

# ORDER MATTERS: mahalanobis() matches by position, so the monitoring vector,
# the training means and the covariance matrix must all use this order
# (coarse gravel -> silt/clay).
sediment_cols <- c("cG", "mG", "fG", "cS", "mS", "fS", "SC")

# The seven fractions always sum to 100%, so only six carry independent
# information. One fraction is dropped from the test (the result is the same
# whichever one is dropped) to avoid a singular covariance matrix.
drop_col <- "SC"
test_cols <- setdiff(sediment_cols, drop_col)
required_upload_cols <- c("RSMP station code", sediment_cols)
optional_cluster_col <- "phyfaunalcluster"  # optional override in the upload
alpha <- 0.05

# Allowed difference of a sample's fractions from 100% (percentage points).
total_tolerance <- 1

# Zones shown in the summary boxes (in display order).
zone_names <- c("PIZ", "SIZ", "CONTEXT", "REF")

# Dredging footprint API. Adjust the year range to match the data available.
API_BASE <- "https://rconnect.cefas.co.uk/namaap_api_1/dredging"
footprint_year_min <- 2000L
footprint_year_max <- as.integer(format(Sys.Date(), "%Y"))

db_config <- config::get(
  value = NULL,
  config = "default",
  file = "config.yml"
)

db_pool <- pool::dbPool(
  drv = RPostgres::Postgres(),
  host = db_config$server,
  port = as.integer(db_config$port),
  dbname = db_config$database,
  user = db_config$uid,
  password = db_config$pwd
)

onStop(function() {
  pool::poolClose(db_pool)
})

# -----------------------------------------------------------------------------
# SQL
# -----------------------------------------------------------------------------

station_cluster_sql <- "
SELECT
    station_stationcode,
    phyfaunalcluster
FROM (
    SELECT
        ss.station_stationcode,
        ss.sample_samplecode,
        s.date,
        c.phyfaunalcluster,
        ROW_NUMBER() OVER (
            PARTITION BY ss.station_stationcode
            ORDER BY s.date ASC, ss.sample_samplecode ASC
        ) AS rn
    FROM samples.sample AS s
    JOIN associations.samplestation AS ss
        ON ss.sample_samplecode = s.samplecode
    JOIN derived_data.cluster AS c
        ON c.sample_samplecode = s.samplecode
    WHERE c.phyfaunalcluster IS NOT NULL
      AND c.phyfaunalcluster NOT LIKE '%none%'
) x
WHERE rn = 1
ORDER BY station_stationcode;
"

# RSMP survey arrays and station codes for manual entry.
station_choices_sql <- "
SELECT
    stationsubgroup1,
    stationcode
FROM associations.station
WHERE stationgroup = 'RSMP';
"

# Spatial layers for the map.
ref_sql <- "
SELECT region, box AS area, geom
FROM spatial.ref_box_all;
"

siz_sql <- "
SELECT DISTINCT area_numbe AS area, region, company, geom
FROM ap_marine_aggregate.extraction_areas_siz
WHERE droped = FALSE;
"

piz_sql <- "
SELECT DISTINCT area_numbe AS area, region, company, geom
FROM ap_marine_aggregate.extraction_areas
WHERE droped = FALSE;
"

# Station positions (WGS84) used to place uploaded stations on the map.
station_position_sql <- "
SELECT
    stationcode,
    stationlong,
    stationlat
FROM associations.station;
"

# Identical selection criteria (B1-B6) to the standalone script.
training_sediment_sql <- "
SELECT
    s.samplecode AS sample_samplecode,
    c.phyfaunalcluster,
    svs.sedvar_sievesize,
    w.wwacr,
    svs.percentage
FROM samples.sample AS s
JOIN sediment_data.sedvarsample AS svs
    ON s.samplecode = svs.sample_samplecode
JOIN sediment_data.sedvar AS sedv
    ON sedv.sievesize = svs.sedvar_sievesize
JOIN sediment_data.wentworth AS w
    ON w.wwid = sedv.wentworth_id
JOIN derived_data.cluster AS c
    ON c.sample_samplecode = s.samplecode
WHERE c.phyfaunalcluster NOT LIKE '%none%'
  AND s.psasubsample IS TRUE
  AND s.inccol IS TRUE
  AND (s.treatment = 'R' OR s.treatment IS NULL)
  AND s.gear_gearcode IN ('MHN', 'DG', 'VV')
ORDER BY s.samplecode ASC;
"

# -----------------------------------------------------------------------------
# Functions
# -----------------------------------------------------------------------------

read_uploaded_samples <- function(file_info) {
  extension <- tolower(tools::file_ext(file_info$name))

  dat <- switch(
    extension,
    csv = readr::read_csv(
      file_info$datapath,
      show_col_types = FALSE,
      name_repair = "minimal",
      trim_ws = TRUE
    ),
    xlsx = readxl::read_excel(file_info$datapath, .name_repair = "minimal"),
    xls = readxl::read_excel(file_info$datapath, .name_repair = "minimal"),
    stop("Upload a CSV, XLSX or XLS file.")
  )

  dat <- as.data.frame(dat, check.names = FALSE)

  missing_cols <- setdiff(required_upload_cols, names(dat))

  if (length(missing_cols) > 0) {
    stop(
      paste0(
        "Missing required column(s): ",
        paste(missing_cols, collapse = ", "),
        ". Columns found: ",
        paste(names(dat), collapse = ", ")
      )
    )
  }

  # Keep required columns plus the optional cluster override. Any other column
  # (including a blank one caused by a trailing comma) is ignored.
  has_override <- optional_cluster_col %in% names(dat)
  dat <- dat[, c(required_upload_cols, if (has_override) optional_cluster_col),
             drop = FALSE]

  dat[["RSMP station code"]] <- trimws(as.character(dat[["RSMP station code"]]))

  if (any(is.na(dat[["RSMP station code"]]) | dat[["RSMP station code"]] == "")) {
    bad_rows <- which(is.na(dat[["RSMP station code"]]) |
                        dat[["RSMP station code"]] == "") + 1L
    stop(
      paste0(
        "RSMP station code is missing on uploaded row(s): ",
        paste(bad_rows, collapse = ", "),
        "."
      )
    )
  }

  for (column in sediment_cols) {
    original <- dat[[column]]
    converted <- suppressWarnings(as.numeric(original))

    bad <- is.na(converted) & !is.na(original) & trimws(as.character(original)) != ""
    if (any(bad)) {
      stop(
        paste0(
          "Column ", column,
          " contains a non-numeric value on uploaded row(s): ",
          paste(which(bad) + 1L, collapse = ", "),
          "."
        )
      )
    }

    dat[[column]] <- converted
  }

  # Optional cluster override, stored under an internal name so it cannot clash
  # with the cluster looked up from the database.
  dat$cluster_override <- if (has_override) {
    trimws(as.character(dat[[optional_cluster_col]]))
  } else {
    rep(NA_character_, nrow(dat))
  }
  if (has_override) dat[[optional_cluster_col]] <- NULL

  dat
}

# Tidy the station position query result: one row per station code.
prepare_station_positions <- function(positions_raw) {
  positions_raw %>%
    transmute(
      `RSMP station code` = trimws(as.character(stationcode)),
      latitude = suppressWarnings(as.numeric(stationlat)),
      longitude = suppressWarnings(as.numeric(stationlong))
    ) %>%
    filter(
      !is.na(`RSMP station code`), `RSMP station code` != "",
      !is.na(latitude), !is.na(longitude),
      latitude >= -90, latitude <= 90,
      longitude >= -180, longitude <= 180
    ) %>%
    distinct(`RSMP station code`, .keep_all = TRUE)
}

# Look up coordinates for submitted stations by station code.
attach_positions <- function(df, positions) {
  if (is.null(positions)) {
    df$latitude <- NA_real_
    df$longitude <- NA_real_
    return(df)
  }
  dplyr::left_join(df, positions, by = "RSMP station code")
}

# Read dredging footprints for a vector of years from the API (NULL if none).
read_dredging_footprints <- function(years) {
  url <- httr::modify_url(
    API_BASE,
    query = list(
      country = "United Kingdom",
      year = paste(years, collapse = ",")
    )
  )

  footprints <- sf::st_read(url, quiet = TRUE)
  if (nrow(footprints) == 0) return(NULL)

  if (is.na(sf::st_crs(footprints))) {
    sf::st_crs(footprints) <- 4326
  } else {
    footprints <- sf::st_transform(footprints, 4326)
  }

  footprints <- footprints[
    sf::st_geometry_type(footprints) %in% c("POLYGON", "MULTIPOLYGON"),
  ]
  if (nrow(footprints) == 0) return(NULL)

  sf::st_zm(footprints)
}

footprint_popup <- function(footprints) {
  country <- if ("country_countryname" %in% names(footprints)) {
    footprints$country_countryname
  } else {
    NA
  }
  year <- if ("year" %in% names(footprints)) footprints$year else NA

  paste0(
    "<strong>Country:</strong> ", country,
    "<br><strong>Year:</strong> ", year
  )
}

# Footprints are drawn in their own pane beneath the station markers.
add_footprint_layer <- function(map, footprints) {
  addPolygons(
    map,
    data = footprints,
    group = "Dredging footprints",
    color = "grey",
    fillColor = "grey",
    fillOpacity = 0.5,
    weight = 0.5,
    popup = footprint_popup(footprints),
    options = pathOptions(pane = "footprints")
  )
}

# Read a polygon layer from the database as an sf object in WGS84 (NULL if empty).
# A real connection is checked out of the pool because st_read() needs one.
read_spatial_layer <- function(sql) {
  conn <- pool::poolCheckout(db_pool)
  on.exit(pool::poolReturn(conn), add = TRUE)

  layer <- sf::st_read(conn, query = sql, quiet = TRUE)

  if (is.na(sf::st_crs(layer))) {
    sf::st_crs(layer) <- 4326   # layers are stored as WGS84
  } else {
    layer <- sf::st_transform(layer, 4326)
  }

  layer <- sf::st_make_valid(layer)
  layer <- layer[!sf::st_is_empty(layer), ]
  layer <- layer[
    sf::st_geometry_type(layer) %in% c("POLYGON", "MULTIPOLYGON"),
  ]
  if (nrow(layer) == 0) return(NULL)

  sf::st_zm(layer)
}

# Assign each assessed sample to a zone from its station position.
# Precedence if polygons overlap: PIZ, then SIZ, then REF. Positions that fall
# in none of them are CONTEXT. Zone is NA if the sample has no station position
# or the polygon layers are unavailable (so it can't be placed reliably).
assign_zones <- function(results, positions, piz, siz, ref) {
  results <- attach_positions(results, positions)
  zone <- rep(NA_character_, nrow(results))

  layers_ok <- !is.null(positions) && !is.null(piz) && !is.null(siz) && !is.null(ref)
  has_position <- !is.na(results$latitude) & !is.na(results$longitude)

  if (layers_ok && any(has_position)) {
    points <- sf::st_as_sf(
      data.frame(
        longitude = results$longitude[has_position],
        latitude = results$latitude[has_position]
      ),
      coords = c("longitude", "latitude"),
      crs = 4326
    )

    inside <- function(layer) lengths(sf::st_intersects(points, layer)) > 0

    zone[has_position] <- dplyr::case_when(
      inside(piz) ~ "PIZ",
      inside(siz) ~ "SIZ",
      inside(ref) ~ "REF",
      TRUE ~ "CONTEXT"
    )
  }

  results$zone <- zone

  results %>%
    select(-latitude, -longitude) %>%
    relocate(zone, .after = cluster_source)
}

area_popup <- function(layer, label) {
  field <- function(name, title) {
    if (name %in% names(layer)) {
      paste0("<br><b>", title, ": </b>",
             htmltools::htmlEscape(as.character(layer[[name]])))
    } else {
      ""
    }
  }

  paste0(
    "<b>", label, ": </b>", htmltools::htmlEscape(as.character(layer$area)),
    field("region", "Region"),
    field("company", "Company")
  )
}

add_area_layer <- function(map, layer, group, label, weight, dash = NULL) {
  if (is.null(layer)) return(map)

  addPolygons(
    map,
    data = layer,
    group = group,
    color = "#444444",
    fillOpacity = 0,
    weight = weight,
    dashArray = dash,
    smoothFactor = 0.5,
    popup = area_popup(layer, label)
  )
}

# Compact summary box for one zone; filled in by the server.
zone_value_box <- function(zone) {
  card(
    fill = FALSE,
    card_body(
      class = "py-2",
      fillable = FALSE,
      uiOutput(paste0("zone_box_", zone))
    )
  )
}

# One labelled numeric box for the manual-entry sidebar.
manual_fraction_input <- function(column) {
  input_id <- paste0("manual_", column)

  div(
    class = "manual-fraction",
    style = "display:flex; align-items:center; gap:10px;",
    tags$label(
      paste0(column, ":"),
      `for` = input_id,
      style = "width:2.5rem; font-weight:bold; margin-bottom:0.2rem;"
    ),
    numericInput(
      input_id,
      label = NULL,
      value = 0,
      min = 0,
      max = 100,
      step = 0.1,
      width = "100%"
    )
  )
}

result_icons <- function(result) {
  awesomeIcons(
    icon = ifelse(result == "Pass", "check",
                  ifelse(result == "Flag", "question-circle", "minus")),
    library = "fa",
    markerColor = ifelse(result == "Pass", "green",
                         ifelse(result == "Flag", "red", "lightgray")),
    iconColor = "white"
  )
}

result_popup <- function(res) {
  p_text <- ifelse(
    is.na(res$p_value), "n/a", formatC(res$p_value, format = "f", digits = 4)
  )
  cluster_text <- ifelse(is.na(res$phyfaunalcluster), "n/a", res$phyfaunalcluster)
  issue_text <- ifelse(
    nzchar(res$issue),
    paste0("<br><i>", htmltools::htmlEscape(res$issue), "</i>"),
    ""
  )

  paste0(
    "<b>", htmltools::htmlEscape(res[["RSMP station code"]]), "</b>",
    "<br>Cluster: ", htmltools::htmlEscape(cluster_text),
    "<br>Result: ", res$result,
    "<br>p-value: ", p_text,
    issue_text
  )
}

prepare_training_data <- function(training_long) {

  required_columns <- c(
    "sample_samplecode",
    "phyfaunalcluster",
    "sedvar_sievesize",
    "wwacr",
    "percentage"
  )

  missing_columns <- setdiff(required_columns, names(training_long))

  if (length(missing_columns) > 0) {
    stop(
      "Training data is missing required column(s): ",
      paste(missing_columns, collapse = ", "),
      call. = FALSE
    )
  }

  raw <- training_long %>%
    ungroup() %>%
    transmute(
      sample_samplecode = trimws(as.character(sample_samplecode)),
      phyfaunalcluster = trimws(as.character(phyfaunalcluster)),
      sedvar_sievesize = suppressWarnings(as.numeric(sedvar_sievesize)),
      wwacr = trimws(as.character(wwacr)),
      percentage = suppressWarnings(as.numeric(percentage))
    ) %>%
    filter(
      !is.na(sample_samplecode),
      sample_samplecode != "",
      !is.na(phyfaunalcluster),
      phyfaunalcluster != "",
      !is.na(sedvar_sievesize)
    )

  # B7 (script data_b to data_d): drop samples whose largest sieve is not empty.
  samples_to_remove <- raw %>%
    group_by(sample_samplecode) %>%
    slice_max(order_by = sedvar_sievesize, n = 1, with_ties = TRUE) %>%
    ungroup() %>%
    filter(!is.na(percentage) & percentage != 0) %>%
    distinct(sample_samplecode) %>%
    pull(sample_samplecode)

  data_d <- raw %>%
    filter(!sample_samplecode %in% samples_to_remove)

  # B8 (script data_e / data_f): total over ALL sieves (including any
  # fraction not used in the test, e.g. Co) strictly between 99 and 101.
  data_f <- data_d %>%
    group_by(sample_samplecode) %>%
    mutate(total_perc = sum(percentage, na.rm = FALSE)) %>%
    ungroup() %>%
    filter(total_perc > 99 & total_perc < 101)

  # Script data_g / data_h: sum by fraction, then wide format.
  data_wide <- data_f %>%
    group_by(sample_samplecode, phyfaunalcluster, wwacr) %>%
    summarise(percentage = sum(percentage), .groups = "drop") %>%
    tidyr::pivot_wider(
      id_cols = c(sample_samplecode, phyfaunalcluster),
      names_from = wwacr,
      values_from = percentage
    )

  # Script data_i: any missing fraction becomes zero.
  for (column in setdiff(sediment_cols, names(data_wide))) {
    data_wide[[column]] <- 0
  }

  data_wide %>%
    mutate(
      across(all_of(sediment_cols), ~ tidyr::replace_na(as.numeric(.x), 0)),
      total_perc = rowSums(across(all_of(sediment_cols)), na.rm = TRUE)
    ) %>%
    arrange(phyfaunalcluster, total_perc, sample_samplecode) %>%
    select(
      sample_samplecode,
      phyfaunalcluster,
      total_perc,
      all_of(sediment_cols)
    )
}

# Rescale each row to sum to exactly 100, so rounding of the inputs cannot
# leave a small error that the test would amplify.
renormalise_to_100 <- function(x) {
  x <- as.matrix(x)
  x / rowSums(x) * 100
}

# Training n and mean of each fraction per cluster. Compare with nrow(mdata2)
# and mu in the standalone script.
summarise_baseline <- function(training_wide, clusters) {
  subset <- training_wide %>%
    filter(phyfaunalcluster %in% clusters) %>%
    filter(rowSums(across(all_of(sediment_cols))) > 0)

  subset[sediment_cols] <- as.data.frame(
    renormalise_to_100(subset[, sediment_cols])
  )

  subset %>%
    group_by(phyfaunalcluster) %>%
    summarise(
      training_n = n(),
      across(all_of(sediment_cols), mean),
      .groups = "drop"
    )
}

# For samples flagged by the M-test: monitoring value minus the training mean
# of the sample's cluster, for each sediment fraction (percentage points).
build_flagged_differences <- function(results, baseline) {
  if (is.null(results) || is.null(baseline)) return(NULL)

  flagged <- results %>%
    filter(result == "Flag") %>%
    select(
      `RSMP station code`, phyfaunalcluster, zone, p_value, training_n,
      all_of(sediment_cols)
    )

  if (nrow(flagged) == 0) return(flagged)

  joined <- flagged %>%
    left_join(
      baseline %>% select(phyfaunalcluster, all_of(sediment_cols)),
      by = "phyfaunalcluster",
      suffix = c("", ".mean")
    )

  out <- joined %>%
    select(`RSMP station code`, phyfaunalcluster, zone, p_value, training_n)

  # Monitoring values are rescaled to 100%, as in the test itself.
  monitoring <- renormalise_to_100(joined[, sediment_cols])
  for (column in sediment_cols) {
    out[[column]] <- unname(monitoring[, column]) -
      joined[[paste0(column, ".mean")]]
  }

  # The fraction with the biggest difference (by size, either direction).
  diffs <- as.matrix(out[, sediment_cols])
  biggest <- apply(abs(diffs), 1, which.max)
  out$largest_difference <- paste0(
    sediment_cols[biggest], " (",
    sprintf("%+.2f", diffs[cbind(seq_len(nrow(diffs)), biggest)]), ")"
  )

  out
}

# For the results download: add the monitoring-minus-baseline differences
# (as on the Flagged samples tab) to the results table. The diff_* columns and
# largest_difference are filled for flagged samples only and are blank otherwise.
add_flagged_differences <- function(results, baseline) {
  diff_cols <- paste0("diff_", sediment_cols)
  
  for (column in diff_cols) results[[column]] <- NA_real_
  results$largest_difference <- NA_character_
  
  flagged_rows <- which(results$result == "Flag")
  if (is.null(baseline) || length(flagged_rows) == 0) {
    return(relocate(results, all_of(diff_cols), largest_difference, .before = issue))
  }
  
  flagged <- results[flagged_rows, ]
  
  # Baseline mean (rescaled to 100%) for each flagged sample's cluster
  means <- as.matrix(
    baseline[match(flagged$phyfaunalcluster, baseline$phyfaunalcluster),
             sediment_cols]
  )
  
  # Monitoring values rescaled to 100%, as in the test itself
  diffs <- renormalise_to_100(flagged[, sediment_cols]) - means
  
  for (k in seq_along(sediment_cols)) {
    results[[diff_cols[k]]][flagged_rows] <- unname(diffs[, k])
  }
  
  # The fraction with the biggest difference (by size, either direction)
  biggest <- apply(abs(diffs), 1, function(row) {
    if (all(is.na(row))) NA_integer_ else which.max(row)
  })
  has_biggest <- !is.na(biggest)
  
  results$largest_difference[flagged_rows[has_biggest]] <- paste0(
    sediment_cols[biggest[has_biggest]], " (",
    sprintf("%+.2f", diffs[cbind(which(has_biggest), biggest[has_biggest])]), ")"
  )
  
  results %>%
    relocate(all_of(diff_cols), largest_difference, .before = issue)
}

not_assessed <- function(issue, training_n = NA_integer_) {
  tibble(
    training_n = as.integer(training_n),
    mahalanobis_distance = NA_real_,
    p_value = NA_real_,
    result = "Not assessed",
    issue = issue
  )
}

assess_samples <- function(samples, station_lookup, training_wide, tolerance) {
  samples <- samples %>%
    mutate(
      row_total = rowSums(across(all_of(sediment_cols))),
      total_ok = !is.na(row_total) & abs(row_total - 100) <= tolerance
    ) %>%
    left_join(
      station_lookup %>%
        transmute(
          `RSMP station code` = trimws(as.character(station_stationcode)),
          lookup_cluster = as.character(phyfaunalcluster)
        ),
      by = "RSMP station code"
    ) %>%
    mutate(
      override = dplyr::na_if(cluster_override, ""),
      phyfaunalcluster = dplyr::coalesce(override, lookup_cluster),
      cluster_source = case_when(
        !is.na(override) ~ "Upload",
        !is.na(lookup_cluster) ~ "Station lookup",
        TRUE ~ NA_character_
      )
    )

  results <- lapply(seq_len(nrow(samples)), function(i) {
    cluster <- samples$phyfaunalcluster[i]

    monitoring_vector <- setNames(
      as.numeric(unlist(samples[i, sediment_cols, drop = FALSE], use.names = FALSE)),
      sediment_cols
    )

    if (any(is.na(monitoring_vector))) {
      return(not_assessed("One or more sediment fractions are missing."))
    }

    if (!samples$total_ok[i]) {
      return(not_assessed(paste0(
        "Sediment fractions total ",
        round(samples$row_total[i], 4),
        "%, outside the permitted range."
      )))
    }

    if (is.na(cluster) || !nzchar(cluster)) {
      return(not_assessed(
        "No baseline phyfaunalcluster was found for this station code."
      ))
    }

    training_group <- training_wide %>%
      filter(phyfaunalcluster == cluster) %>%
      select(all_of(sediment_cols)) %>%
      filter(if_all(everything(), ~ !is.na(.x))) %>%
      filter(rowSums(across(everything())) > 0)

    n_training <- nrow(training_group)

    # The covariance of the six test fractions needs more than six samples.
    if (n_training <= length(test_cols)) {
      return(not_assessed(
        "Too few complete training samples for this phyfaunalcluster.",
        n_training
      ))
    }

    # 1. Rescale every baseline row to sum to exactly 100.
    # 2. Keep only the six test fractions (drop one to remove the closure
    #    singularity).
    training_matrix <- renormalise_to_100(training_group)[, test_cols, drop = FALSE]
    centre <- colMeans(training_matrix)
    covariance <- stats::cov(training_matrix)

    # Same treatment for the monitoring sample.
    monitoring_test <- (monitoring_vector / sum(monitoring_vector) * 100)[test_cols]

    # Guard: mahalanobis() matches by position, so names must line up.
    stopifnot(identical(names(centre), names(monitoring_test)))

    tryCatch({
      # Default tolerance: a genuine matrix inverse (no tol override).
      distance <- stats::mahalanobis(
        matrix(monitoring_test, nrow = 1, dimnames = list(NULL, test_cols)),
        center = centre,
        cov = covariance
      )

      p <- stats::pchisq(
        distance,
        df = length(test_cols),
        lower.tail = FALSE
      )

      tibble(
        training_n = n_training,
        mahalanobis_distance = unname(distance),
        p_value = unname(p),
        result = if (p < alpha) "Flag" else "Pass",
        issue = ""
      )
    }, error = function(e) {
      not_assessed(
        paste0("Mahalanobis calculation failed: ", conditionMessage(e)),
        n_training
      )
    })
  })

  bind_cols(samples, bind_rows(results)) %>%
    select(
      `RSMP station code`,
      phyfaunalcluster,
      cluster_source,
      result,
      p_value,
      mahalanobis_distance,
      training_n,
      row_total,
      all_of(sediment_cols),
      issue
    )
}

# -----------------------------------------------------------------------------
# User interface
# -----------------------------------------------------------------------------

ui <- page_sidebar(
  title = tags$span(
    style = "font-size:1.9rem; font-weight:600;",
    "OneBenthic M-Test Tool"
  ),
  window_title = "OneBenthic M-Test Tool",
  theme = bs_theme(version = 5, bootswatch = "flatly"),
  sidebar = sidebar(
    width = 330,
    tags$style(HTML("
      .bslib-sidebar-layout > .sidebar > .sidebar-content {
        gap: 0.4rem; display: flex; flex-direction: column; min-height: 100%;
      }
      #input_mode .form-check-inline, #input_mode .radio-inline { margin-right: 1.75rem; }
      .manual-panel .shiny-input-container { margin-bottom: 0.35rem; }
      .manual-panel label { margin-bottom: 0.15rem; }
      .manual-fraction .shiny-input-container { margin-bottom: 0.2rem; }
      .manual-fraction input.form-control { height: 1.85rem; padding: 0.1rem 0.5rem; }
    ")),
    h3("Input method"),
    radioButtons(
      "input_mode",
      NULL,
      choices = c("Upload file" = "upload", "Enter manually" = "manual"),
      inline = TRUE
    ),
    conditionalPanel(
      "input.input_mode == 'upload'",
      fileInput(
        "sample_file",
        "CSV or Excel file",
        accept = c(".csv", ".xlsx", ".xls")
      )
    ),
    conditionalPanel(
      "input.input_mode == 'manual'",
      div(
        class = "manual-panel",
        selectInput("manual_array", "Select 'Survey Array'", choices = character(0)),
        selectInput("manual_station", "RSMP station:", choices = character(0)),
        div(class = "text-muted mb-1", textOutput("manual_cluster")),
        lapply(sediment_cols, manual_fraction_input),
        div(class = "text-muted", textOutput("manual_total"))
      )
    ),
    actionButton(
      "run_assessment",
      "Run assessment",
      class = "btn-primary w-100"
    ),
    conditionalPanel(
      "input.input_mode == 'upload'",
      div(
        class = "mt-2",
        downloadButton(
          "download_template",
          "Download upload template",
          class = "btn-secondary w-100"
        )
      )
    ),
    div(
      class = "mt-2",
      downloadButton(
        "download_results",
        "Download results",
        class = "btn-secondary w-100"
      )
    ),
    div(
      class = "text-center pt-3",
      style = "margin-top:auto;",
      tags$img(
        src = "NEWLOGOCROPPED.png",
        alt = "OneBenthic",
        style = paste(
          "width:100%; max-width:170px; height:auto;",
          "filter:drop-shadow(0 2px 4px rgba(0,0,0,0.35));"
        )
      )
    )
  ),
  layout_column_wrap(
    width = 1/4,
    fill = FALSE,
    zone_value_box("PIZ"),
    zone_value_box("SIZ"),
    zone_value_box("CONTEXT"),
    zone_value_box("REF")
  ),
  div(class = "text-muted small", textOutput("zone_note")),
  navset_card_tab(
    nav_panel(
      "Map",
      sliderInput(
        "year_range",
        "Dredging footprint years",
        min = footprint_year_min,
        max = footprint_year_max,
        value = c(max(footprint_year_min, footprint_year_max - 4L),
                  footprint_year_max),
        step = 1,
        sep = "",
        width = "100%"
      ),
      textOutput("map_note"),
      leafletOutput("map", height = 650)
    ),
    nav_panel("Results", DTOutput("results_table")),
    nav_panel(
      "Flagged samples",
      helpText(
        "Samples flagged by the M-test. Each fraction shows the monitoring",
        "value (rescaled to total 100%) minus the training mean for the sample's cluster (percentage",
        "points): + means higher than the baseline, - means lower. Darker",
        "orange means a larger difference, whichever direction."
      ),
      DTOutput("flagged_table")
    ),
    nav_panel("Input preview", DTOutput("upload_preview")),
    nav_panel("Baseline check", DTOutput("baseline_table")),
    nav_panel("Issues", DTOutput("issues_table")),
    nav_panel(
      "About",
      div(
        class = "p-3",
        h4("About the M-test"),
        p(
          "The OneBenthic M-test assesses whether the sediment composition of a",
          "sample remains within the range of conditions associated with a",
          "specified benthic assemblage. Using Mahalanobis distance, the tool",
          "compares the particle-size composition of a sample with the sediment",
          "envelope derived from reference samples assigned to that assemblage",
          "in OneBenthic. The method was developed to help distinguish sediment",
          "change that is unlikely to affect recovery potential from change that",
          "may be ecologically significant. It forms part of the Regional Seabed",
          "Monitoring Programme (RSMP) decision-support framework and is based on",
          "the approach described by Cooper and Barry (2017). Guidance on",
          "interpreting M-test results is provided in the",
          tags$a(
            "RSMP storyboard",
            href = "https://rconnect.cefas.co.uk/RSMPstoryboardnew/RSMP_story_v17.html",
            target = "_blank",
            .noWS = "after"
          ),
          "."
        ),
        p(
          tags$strong("Method update (October 2026):"),
          "To prevent rounding of the input values from affecting results,",
          "samples and reference data are now rescaled to sum to exactly 100%,",
          "and one fraction (silt/clay) is omitted from the calculation because",
          "it is fully determined by the other six. This may change the outcome",
          "for samples that were close to the p = 0.05 threshold in earlier",
          "versions of the tool."
        ),
        p(
          tags$strong("Method update (December 2026):"),
          "A station's baseline phyfaunalcluster is now taken from its oldest sample",
          "that has a cluster association. Samples with none_none are skipped, so",
          "stations previously not assessed for this reason are now tested. Stations",
          "with no cluster on any sample are still listed as not assessed."
        ),
        h4("Reference"),
        p(
          "Cooper, K.M. & Barry, J. (2017). A big data approach to macrofaunal",
          "baseline assessment, monitoring and sustainable exploitation of the",
          "seabed. Scientific Reports, 7, 12431.",
          tags$a(
            "https://doi.org/10.1038/s41598-017-11377-9",
            href = "https://doi.org/10.1038/s41598-017-11377-9",
            target = "_blank"
          )
        )
      )
    )
  )
)

# -----------------------------------------------------------------------------
# Server
# -----------------------------------------------------------------------------

server <- function(input, output, session) {
  results_store <- reactiveVal(NULL)
  baseline_store <- reactiveVal(NULL)

  # PIZ, SIZ and REF polygons from OneBenthic, fetched once per session.
  load_area_layer <- function(sql, label) {
    tryCatch(
      read_spatial_layer(sql),
      error = function(e) {
        showNotification(
          paste0("Could not load ", label, " polygons: ", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
        NULL
      }
    )
  }

  piz_layer <- reactive(load_area_layer(piz_sql, "PIZ"))
  siz_layer <- reactive(load_area_layer(siz_sql, "SIZ"))
  ref_layer <- reactive(load_area_layer(ref_sql, "REF"))

  # Dredging footprints for the selected years. Debounced so the API is only
  # called once the slider has stopped moving.
  year_range <- debounce(reactive(input$year_range), 600)

  dredging_sf <- reactive({
    yrs <- year_range()
    if (is.null(yrs)) return(NULL)

    tryCatch({
      footprints <- read_dredging_footprints(seq(yrs[1], yrs[2]))
      if (is.null(footprints)) {
        showNotification("No dredging data for the selected years.",
                         type = "warning")
      }
      footprints
    }, error = function(e) {
      showNotification(
        paste0("Could not retrieve dredging footprints: ", conditionMessage(e)),
        type = "error",
        duration = NULL
      )
      NULL
    })
  })

  # Station positions from OneBenthic, fetched once per session on first use.
  station_positions <- reactive({
    tryCatch(
      prepare_station_positions(DBI::dbGetQuery(db_pool, station_position_sql)),
      error = function(e) {
        showNotification(
          paste0("Could not retrieve station positions: ", conditionMessage(e)),
          type = "error",
          duration = NULL
        )
        NULL
      }
    )
  })

  # Cached per session: station -> baseline cluster lookup.
  station_lookup_data <- reactive({
    DBI::dbGetQuery(db_pool, station_cluster_sql)
  })

  # RSMP survey arrays (stationsubgroup1) and their station codes.
  rsmp_stations <- reactive({
    tryCatch({
      DBI::dbGetQuery(db_pool, station_choices_sql) %>%
        transmute(
          array = trimws(as.character(stationsubgroup1)),
          code = trimws(as.character(stationcode))
        ) %>%
        mutate(array = if_else(is.na(array) | array == "", "Unassigned", array)) %>%
        filter(!is.na(code), code != "") %>%
        distinct()
    }, error = function(e) {
      showNotification(
        paste0("Could not retrieve RSMP stations: ", conditionMessage(e)),
        type = "error",
        duration = NULL
      )
      NULL
    })
  })

  observeEvent(input$input_mode, {
    req(input$input_mode == "manual")
    stations <- rsmp_stations()
    req(stations)

    updateSelectInput(
      session,
      "manual_array",
      choices = sort(unique(stations$array)),
      selected = if (isTruthy(input$manual_array)) input$manual_array else NULL
    )
  })

  observeEvent(input$manual_array, {
    stations <- rsmp_stations()
    req(stations, input$manual_array)

    updateSelectInput(
      session,
      "manual_station",
      choices = sort(stations$code[stations$array == input$manual_array])
    )
  })

  output$manual_cluster <- renderText({
    req(input$manual_station)
    lookup <- station_lookup_data()

    cluster <- lookup$phyfaunalcluster[
      trimws(as.character(lookup$station_stationcode)) == input$manual_station
    ]

    if (length(cluster) == 0 || is.na(cluster[1]) || !nzchar(cluster[1])) {
      "Cluster: not found"
    } else {
      paste0("Cluster: ", cluster[1])
    }
  })

  manual_values <- reactive({
    vapply(sediment_cols, function(column) {
      value <- input[[paste0("manual_", column)]]
      if (is.null(value) || is.na(value)) NA_real_ else as.numeric(value)
    }, numeric(1))
  })

  output$manual_total <- renderText({
    values <- manual_values()
    if (any(is.na(values))) {
      "Total: enter a value for every fraction"
    } else {
      paste0("Total: ", round(sum(values), 2), "%")
    }
  })

  # One-row sample built from the manual entry boxes (same shape as an upload).
  manual_sample <- reactive({
    req(input$manual_station)

    dat <- data.frame(
      `RSMP station code` = input$manual_station,
      check.names = FALSE,
      stringsAsFactors = FALSE
    )
    values <- manual_values()
    for (column in sediment_cols) dat[[column]] <- unname(values[[column]])
    dat$cluster_override <- NA_character_
    dat
  })

  has_samples <- reactive({
    if (identical(input$input_mode, "manual")) {
      isTruthy(input$manual_station)
    } else {
      !is.null(input$sample_file)
    }
  })

  # The samples to assess: the manual entry, or the uploaded file.
  uploaded_samples <- reactive({
    if (identical(input$input_mode, "manual")) {
      manual_sample()
    } else {
      req(input$sample_file)
      read_uploaded_samples(input$sample_file)
    }
  })

  observeEvent(list(input$sample_file, input$input_mode), {
    results_store(NULL)
    baseline_store(NULL)

    if (identical(input$input_mode, "upload") && !is.null(input$sample_file)) {
      tryCatch(
        uploaded_samples(),
        error = function(e) {
          showNotification(conditionMessage(e), type = "error", duration = NULL)
        }
      )
    }
  })

  # Editing the manual entry clears results from the previous run.
  observeEvent(
    list(
      input$manual_station,
      lapply(paste0("manual_", sediment_cols), function(id) input[[id]])
    ),
    {
      results_store(NULL)
      baseline_store(NULL)
    },
    ignoreInit = TRUE
  )

  observeEvent(input$run_assessment, {
    out <- tryCatch({
      samples <- uploaded_samples()

      withProgress(message = "Running sediment assessment", value = 0, {
        incProgress(0.2, detail = "Finding baseline clusters")
        station_lookup <- station_lookup_data()

        incProgress(0.4, detail = "Retrieving training sediment data")
        training_long <- DBI::dbGetQuery(db_pool, training_sediment_sql)

        incProgress(0.2, detail = "Preparing training data")
        training_wide <- prepare_training_data(training_long)

        incProgress(0.2, detail = "Calculating M-test results")
        results <- assess_samples(
          samples,
          station_lookup,
          training_wide,
          tolerance = total_tolerance
        )

        results <- assign_zones(
          results,
          station_positions(),
          piz_layer(),
          siz_layer(),
          ref_layer()
        )

        list(
          results = results,
          baseline = summarise_baseline(
            training_wide,
            unique(stats::na.omit(results$phyfaunalcluster))
          )
        )
      })
    }, error = function(e) {
      showNotification(conditionMessage(e), type = "error", duration = NULL)
      NULL
    })

    results_store(if (is.null(out)) NULL else out$results)
    baseline_store(if (is.null(out)) NULL else out$baseline)
  })

  # Pass / flagged counts for each zone.
  zone_summary <- reactive({
    results <- results_store()
    if (is.null(results)) return(NULL)

    lapply(setNames(zone_names, zone_names), function(zone) {
      in_zone <- !is.na(results$zone) & results$zone == zone
      list(
        passed = sum(in_zone & results$result == "Pass"),
        flagged = sum(in_zone & results$result == "Flag"),
        not_assessed = sum(in_zone & results$result == "Not assessed")
      )
    })
  })

  for (zone_name in zone_names) {
    local({
      z <- zone_name

      output[[paste0("zone_box_", z)]] <- renderUI({
        summary <- zone_summary()

        # One large percentage with a small caption beneath it.
        stat <- function(value, label, colour) {
          tags$div(
            style = "flex:1; text-align:center;",
            tags$div(
              style = paste0(
                "font-size:2.2rem; font-weight:700; line-height:1.05; color:",
                colour, ";"
              ),
              value
            ),
            tags$div(class = "small text-muted", label)
          )
        }

        if (is.null(summary)) {
          header_note <- "Run the assessment"
          passed_value <- "-"
          flagged_value <- "-"
          passed_label <- "Passed"
          flagged_label <- "Flagged"
        } else {
          counts <- summary[[z]]
          total <- counts$passed + counts$flagged

          percent <- function(n) {
            if (total == 0) "-" else sprintf("%.0f%%", 100 * n / total)
          }

          header_note <- paste0(
            total, " assessed",
            if (counts$not_assessed > 0) {
              paste0(", ", counts$not_assessed, " not assessed")
            } else {
              ""
            }
          )
          passed_value <- percent(counts$passed)
          flagged_value <- percent(counts$flagged)
          passed_label <- paste0("Passed (", counts$passed, ")")
          flagged_label <- paste0("Flagged (", counts$flagged, ")")
        }

        tags$div(
          tags$div(
            style = "display:flex; justify-content:space-between; align-items:baseline;",
            tags$span(style = "font-weight:700;", z),
            tags$span(class = "text-muted small", header_note)
          ),
          tags$div(
            style = "display:flex; gap:1rem; margin-top:0.25rem;",
            stat(passed_value, passed_label, "#2e7d32"),
            stat(flagged_value, flagged_label, "#c0392b")
          )
        )
      })
    })
  }

  # Only shown if some samples could not be placed in a zone.
  output$zone_note <- renderText({
    results <- results_store()
    if (is.null(results)) return("")

    n_unplaced <- sum(is.na(results$zone))
    if (n_unplaced == 0) return("")

    paste0(
      n_unplaced, " sample(s) could not be placed in a zone (no station",
      " position, or the PIZ/SIZ/REF polygons are unavailable) and are not",
      " counted."
    )
  })

  output$map_note <- renderText({
    if (!has_samples()) {
      return("Upload a file or select a station to see it on the map.")
    }

    samples <- tryCatch(uploaded_samples(), error = function(e) NULL)
    if (is.null(samples)) return("")

    positions <- station_positions()
    if (is.null(positions)) {
      return("Station positions could not be retrieved from the database.")
    }

    n_missing <- sum(
      !samples[["RSMP station code"]] %in% positions[["RSMP station code"]]
    )

    if (n_missing == nrow(samples)) {
      "None of the uploaded station codes were found in the database, so no stations can be plotted."
    } else if (n_missing > 0) {
      paste0(n_missing, " station code(s) were not found in the database and are not shown on the map.")
    } else {
      ""
    }
  })

  output$map <- renderLeaflet({
    samples <- if (!has_samples()) {
      NULL
    } else {
      tryCatch(uploaded_samples(), error = function(e) NULL)
    }
    results <- results_store()
    positions <- if (is.null(samples)) NULL else station_positions()

    m <- leaflet() %>%
      addProviderTiles(providers$Esri.OceanBasemap) %>%
      leaflet.extras::addFullscreenControl() %>%
      addMapPane("footprints", zIndex = 380)

    # Current footprints; isolated so slider changes update via leafletProxy
    # below instead of redrawing the whole map.
    footprints <- isolate(dredging_sf())
    if (!is.null(footprints)) {
      m <- m %>% add_footprint_layer(footprints)
    }

    xs <- numeric(0)
    ys <- numeric(0)

    # Area polygons from the database (outline only, as in the other app)
    m <- m %>%
      add_area_layer(ref_layer(), "REF", "Name", weight = 1) %>%
      add_area_layer(siz_layer(), "SIZ", "SIZ Area", weight = 1, dash = "6, 4") %>%
      add_area_layer(piz_layer(), "PIZ", "PIZ Area", weight = 2)

    # Uploaded stations (plain circles)
    if (!is.null(samples)) {
      pts <- samples %>%
        attach_positions(positions) %>%
        filter(!is.na(latitude), !is.na(longitude))

      if (nrow(pts) > 0) {
        m <- m %>%
          addCircleMarkers(
            lng = pts$longitude,
            lat = pts$latitude,
            radius = 4,
            weight = 1,
            color = "#222222",
            fillColor = "#ffffff",
            fillOpacity = 0.9,
            label = pts[["RSMP station code"]],
            group = "Stations"
          )
        xs <- c(xs, pts$longitude)
        ys <- c(ys, pts$latitude)
      }
    }

    # M-test results: green tick = pass, red question mark = flag
    if (!is.null(results)) {
      res <- results %>%
        attach_positions(positions) %>%
        filter(!is.na(latitude), !is.na(longitude))

      if (nrow(res) > 0) {
        m <- m %>%
          addAwesomeMarkers(
            lng = res$longitude,
            lat = res$latitude,
            icon = result_icons(res$result),
            label = res[["RSMP station code"]],
            popup = result_popup(res),
            group = "M-test result"
          ) %>%
          addControl(
            html = paste0(
              "<div style='background:white;padding:6px 8px;border-radius:4px;",
              "font-size:12px;'>",
              "<span style='color:#72a830;font-weight:bold;'>&#10003;</span> Pass &nbsp; ",
              "<span style='color:#d33d2a;font-weight:bold;'>?</span> Flag &nbsp; ",
              "<span style='color:#999;font-weight:bold;'>&ndash;</span> Not assessed",
              "</div>"
            ),
            position = "bottomleft"
          )
      }
    }

    m <- m %>%
      addLayersControl(
        overlayGroups = c("Stations", "PIZ", "SIZ", "REF", "Dredging footprints",
                          "M-test result"),
        options = layersControlOptions(collapsed = FALSE)
      )

    if (length(xs) > 0) {
      if (min(xs) == max(xs) && min(ys) == max(ys)) {
        m <- m %>% setView(xs[1], ys[1], zoom = 10)
      } else {
        m <- m %>% fitBounds(min(xs), min(ys), max(xs), max(ys))
      }
    } else {
      m <- m %>% setView(lng = 1.5, lat = 52, zoom = 6)
    }

    m
  })

  # Swap the footprint polygons when the year range changes.
  observeEvent(dredging_sf(), {
    footprints <- dredging_sf()

    proxy <- leafletProxy("map") %>%
      clearGroup("Dredging footprints")

    if (!is.null(footprints)) {
      proxy %>% add_footprint_layer(footprints)
    }
  }, ignoreNULL = FALSE)

  output$upload_preview <- renderDT({
    validate(need(has_samples(),
                  "Upload a file or select a station to preview the input."))

    datatable(
      uploaded_samples(),
      rownames = FALSE,
      options = list(pageLength = 15, scrollX = TRUE)
    )
  })

  output$results_table <- renderDT({
    results <- results_store()
    validate(need(!is.null(results), "Run the assessment to see results."))

    datatable(
      results,
      rownames = FALSE,
      filter = "top",
      options = list(pageLength = 20, scrollX = TRUE)
    ) %>%
      formatRound(
        c("p_value", "mahalanobis_distance", "row_total"),
        digits = 4
      ) %>%
      formatStyle(
        "result",
        backgroundColor = styleEqual(
          c("Pass", "Flag", "Not assessed"),
          c("#e8f5e9", "#ffebee", "#eeeeee")
        ),
        fontWeight = "bold"
      )
  })

  output$flagged_table <- renderDT({
    validate(need(!is.null(results_store()),
                  "Run the assessment to see flagged samples."))

    flagged <- build_flagged_differences(results_store(), baseline_store())
    validate(need(!is.null(flagged) && nrow(flagged) > 0,
                  "No samples were flagged by the M-test."))

    # Hidden absolute-value columns drive the shading, so + and - differences
    # of the same size get the same colour.
    abs_cols <- paste0("abs_", sediment_cols)
    for (column in sediment_cols) {
      flagged[[paste0("abs_", column)]] <- abs(flagged[[column]])
    }

    max_abs <- suppressWarnings(max(unlist(flagged[abs_cols]), na.rm = TRUE))
    if (!is.finite(max_abs) || max_abs == 0) max_abs <- 1

    cuts <- max_abs * c(0.1, 0.25, 0.5, 0.75)
    fills <- c("#ffffff", "#fff1de", "#ffd699", "#ffad4d", "#f57c00")
    text_colours <- c("black", "black", "black", "black", "white")

    # 0-based column positions (rownames = FALSE)
    diff_targets <- match(sediment_cols, names(flagged)) - 1L
    abs_targets <- match(abs_cols, names(flagged)) - 1L

    show_sign <- DT::JS(
      "function(data, type, row) {",
      "  if (type !== 'display' || data === null || data === '') return data;",
      "  var v = parseFloat(data);",
      "  if (isNaN(v)) return data;",
      "  return (v > 0 ? '+' : '') + v.toFixed(2);",
      "}"
    )

    datatable(
      flagged,
      rownames = FALSE,
      options = list(
        pageLength = 20,
        scrollX = TRUE,
        order = list(list(3, "asc")),   # most significant (lowest p) first
        columnDefs = list(
          list(targets = abs_targets, visible = FALSE),
          list(targets = diff_targets, render = show_sign)
        )
      )
    ) %>%
      formatRound("p_value", digits = 4) %>%
      formatStyle(
        columns = sediment_cols,
        valueColumns = abs_cols,
        backgroundColor = styleInterval(cuts, fills),
        color = styleInterval(cuts, text_colours)
      )
  })

  output$baseline_table <- renderDT({
    baseline <- baseline_store()
    validate(need(!is.null(baseline), "Run the assessment to see the baseline."))

    datatable(
      baseline,
      rownames = FALSE,
      options = list(pageLength = 20, scrollX = TRUE)
    ) %>%
      formatRound(sediment_cols, digits = 4)
  })

  output$issues_table <- renderDT({
    results <- results_store()
    validate(need(!is.null(results), "Run the assessment to see any issues."))

    issues <- results %>%
      filter(nzchar(issue)) %>%
      select(`RSMP station code`, phyfaunalcluster, row_total, result, issue)

    datatable(
      issues,
      rownames = FALSE,
      options = list(pageLength = 20, scrollX = TRUE)
    ) %>%
      formatRound("row_total", digits = 4)
  })

  output$download_template <- downloadHandler(
    filename = "RSMP_M_test_upload_template.csv",
    content = function(file) {
      template <- data.frame(
        `RSMP station code` = "T_0001",
        cG = 0,
        mG = 0,
        fG = 0,
        cS = 0,
        mS = 0,
        fS = 0,
        SC = 0,
        phyfaunalcluster = "",
        check.names = FALSE
      )
      readr::write_csv(template, file, na = "")
    }
  )

  output$download_results <- downloadHandler(
    filename = function() {
      paste0("RSMP_M_test_results_", Sys.Date(), ".csv")
    },
    content = function(file) {
      results <- results_store()
      req(results)
      results <- add_flagged_differences(results, baseline_store())   # <- ADD THIS LINE
      readr::write_csv(results, file, na = "")
    }
  )
}

shinyApp(ui, server)
