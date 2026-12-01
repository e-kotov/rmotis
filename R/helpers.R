# R/helpers.R optimized for memory

#' @importFrom rlang %||%
NULL

# minimal internal %||% (no extra deps)
`%||%` <- function(x, y) if (!is.null(x)) x else y

# Internal quiet helper
.is_quiet <- function(quiet = FALSE) {
  isTRUE(quiet) || isTRUE(getOption("rmotis.quiet", FALSE))
}

# Internal force helper
.is_forced <- function(force = FALSE) {
  isTRUE(force) || isTRUE(getOption("rmotis.force", FALSE))
}

# Internal debug helper
debug_msg <- function(...) {
  if (isTRUE(getOption("rmotis.debug", FALSE))) {
    message("DEBUG: ", ...)
  }
}

# Internal helper to get the server URL from options
.get_server_url <- function() {
  getOption("rmotis.url")
}

# Helper to identify if current server is local and get its config
.get_local_server_config <- function() {
  url <- .get_server_url()
  if (is.null(url)) return(NULL)
  
  # Check if it's localhost or 127.0.0.1
  is_local <- grepl("localhost|127\\.0\\.0\\.1", url)
  if (!is_local) return(NULL)
  
  # Extract port
  port_match <- regexpr(":[0-9]+", url)
  if (port_match == -1) return(NULL)
  port <- as.integer(substr(url, port_match + 1, port_match + attr(port_match, "match.length") - 1))
  
  # Find in registry
  reg <- motis_servers(include_all = TRUE)
  # Exact port match and must have a config_path
  found <- reg[reg$port == port & !is.na(reg$config_path) & reg$alive, ]
  if (nrow(found) == 0) return(NULL)
  
  # Take the first one (usually unique per port)
  config_path <- found$config_path[1]
  
  # Read config
  tryCatch(read_motis_config(config_path), error = function(e) NULL)
}

#' Internal hook to validate API arguments against server configuration
#' @param n_many Number of many locations (for one-to-many)
#' @param max_travel_time Max travel time in minutes (for one-to-all)
#' @param num_itineraries Number of itineraries (for plan)
#' @param search_window Search window in minutes (for plan)
#' @noRd
.motis_validate_args <- function(n_many = NULL, 
                                 max_travel_time = NULL, 
                                 num_itineraries = NULL, 
                                 search_window = NULL) {
  url <- .get_server_url()
  if (is.null(url)) return(invisible(NULL))
  
  conf <- .get_local_server_config()
  
  # If not local or no config found, issue a session warning for remote
  if (is.null(conf)) {
    # Check if we already warned for this URL in this session
    warned_urls <- getOption("rmotis.warned_urls", character(0))
    if (!url %in% warned_urls) {
      warning("Remote server detected (", url, "). Configuration limits cannot be verified. 
Please ensure the server is configured to handle your request volume.", call. = FALSE)
      options(rmotis.warned_urls = c(warned_urls, url))
    }
    return(invisible(NULL))
  }
  
  # Local server validation
  limits <- conf$limits
  if (is.null(limits)) return(invisible(NULL))
  
  errors <- list()
  
  check_limit <- function(val, limit_name, label) {
    limit_val <- limits[[limit_name]]
    if (!is.null(val) && !is.null(limit_val) && val > limit_val) {
      errors[[limit_name]] <<- sprintf(
        "Value '%s' (%s) exceeds the server limit '%s' (%s).",
        label, val, limit_name, limit_val
      )
    }
  }
  
  check_limit(n_many, "onetomany_max_many", "number of many locations")
  check_limit(max_travel_time, "onetoall_max_travel_minutes", "max travel time")
  check_limit(num_itineraries, "plan_max_results", "number of itineraries")
  check_limit(search_window, "plan_max_search_window_minutes", "search window")
  
  if (length(errors) > 0) {
    # Construct actionable error message
    reconf_cmds <- vapply(names(errors), function(nm) {
      val <- if (nm == "onetomany_max_many") n_many else 
             if (nm == "onetoall_max_travel_minutes") max_travel_time else
             if (nm == "plan_max_results") num_itineraries else
             if (nm == "plan_max_search_window_minutes") search_window else NULL
      sprintf("%s = %s", nm, val)
    }, character(1))
    
    # Get the work_dir from registry to suggest the correct path
    reg <- motis_servers(include_all = TRUE)
    port_match <- regexpr(":[0-9]+", url)
    port <- as.integer(substr(url, port_match + 1, port_match + attr(port_match, "match.length") - 1))
    found <- reg[reg$port == port & !is.na(reg$work_dir), ]
    work_dir_msg <- if (nrow(found) > 0) sprintf('work_dir = "%s"', found$work_dir[1]) else 'work_dir = "YOUR_WORK_DIR"'
    
    msg <- paste0(
      "MOTIS server limit exceeded:
",
      paste("- ", errors, collapse = "
"),
      "

To fix this, reconfigure your local server with higher limits:
",
      "1. motis_stop_server()
",
      sprintf("2. motis_config(%s, limits = list(%s))
", work_dir_msg, paste(reconf_cmds, collapse = ", ")),
      "3. motis_start_server(work_dir = ...)
"
    )
    stop(msg, call. = FALSE)
  }
  
  invisible(NULL)
}

# get leg polyline points + precision from either 'legGeometry' or legacy 'polyline'
.leg_polyline <- function(leg) {
  if (!is.list(leg)) return(NULL)
  
  # Try legGeometry first
  lg <- leg[["legGeometry"]]
  if (is.list(lg)) {
    p <- lg[["points"]]
    if (is.character(p) && length(p) == 1L && nzchar(p)) {
      return(list(points = p, precision = as.integer(lg[["precision"]] %||% 5L)))
    }
  }
  
  # Try legacy polyline
  p <- leg[["polyline"]]
  if (is.character(p) && length(p) == 1L && nzchar(p)) {
    return(list(points = p, precision = 5L))
  }
  
  NULL
}

# Parse httr2_response | raw | JSON string | already-parsed list
.as_plan_list <- function(x) {
  if (inherits(x, "httr2_response")) {
    body <- httr2::resp_body_raw(x)
    if (length(body) == 0) return(list(itineraries = list()))
    
    return(tryCatch({
      RcppSimdJson::fparse(body, max_simplify_lvl = "list", type_policy = "numbers", int64_policy = "double")
    }, error = function(e) {
      stop("Failed to parse MOTIS response as JSON: ", e$message, call. = FALSE)
    }))
  }
  if (is.raw(x) || (is.character(x) && length(x) == 1L)) {
    if (length(x) == 0 || (is.character(x) && !nzchar(x))) return(list(itineraries = list()))
    return(tryCatch({
      RcppSimdJson::fparse(x, max_simplify_lvl = "list", type_policy = "numbers", int64_policy = "double")
    }, error = function(e) {
      stop("Failed to parse input as JSON: ", e$message, call. = FALSE)
    }))
  }
  if (is.list(x)) return(x)
  stop("Unsupported input to .as_plan_list()")
}

.itins_template <- function() {
  dplyr::tibble(
    kind = character(), itin_id = integer(), duration = numeric(), distance = numeric(),
    startTime = character(), endTime = character(), transfers = integer(), geom = list()
  )
}

.legs_template <- function() {
  dplyr::tibble(
    kind = character(), itin_id = integer(), leg_index = integer(), mode = character(),
    from_name = character(), from_lat = numeric(), from_lon = numeric(),
    to_name = character(), to_lat = numeric(), to_lon = numeric(),
    startTime = character(), endTime = character(), duration = numeric(), distance = numeric(), geom = list()
  )
}

#' @keywords internal
.flatten_itineraries <- function(x, include_direct = FALSE, decode_geom = FALSE) {
  res <- tryCatch(.as_plan_list(x), error = function(e) {
    warning("Error parsing response: ", e$message)
    return(NULL)
  })
  
  if (is.null(res)) {
    debug_msg(".flatten_itineraries: parsed response is NULL")
    return(.itins_template())
  }
  
  # Ensure we have lists even if keys are missing
  itins <- res$itineraries
  if (is.null(itins)) itins <- list()
  directs <- if (include_direct) res$direct else NULL
  if (is.null(directs)) directs <- list()

  process <- function(itins_list, kind_label) {
    if (is.null(itins_list) || length(itins_list) == 0) {
      return(.itins_template())
    }
    if (!is.list(itins_list)) {
      warning("Itineraries field is not a list for kind: ", kind_label)
      return(.itins_template())
    }
    
    n <- length(itins_list)
    debug_msg(".flatten_itineraries: processing ", n, " ", kind_label, "(s)")
    
    duration <- numeric(n); distance <- numeric(n); startTime <- character(n)
    endTime <- character(n); transfers <- integer(n); geom_info <- vector("list", n)
    
    for (i in seq_len(n)) {
      it <- itins_list[[i]]
      if (!is.list(it)) {
        duration[i] <- NA_real_; distance[i] <- NA_real_; startTime[i] <- NA_character_
        endTime[i] <- NA_character_; transfers[i] <- NA_integer_; geom_info[[i]] <- NULL
        next
      }
      
      duration[i] <- as.numeric(it[["duration"]] %||% NA_real_)
      startTime[i] <- as.character(it[["startTime"]] %||% NA_character_)
      endTime[i] <- as.character(it[["endTime"]] %||% NA_character_)
      transfers[i] <- as.integer(it[["transfers"]] %||% 0L)
      
      dist_sum <- 0
      legs <- it[["legs"]]
      
      if (is.list(legs) && length(legs) > 0) {
        n_legs <- length(legs)
        it_polys <- if (decode_geom) vector("list", n_legs) else NULL
        
        for (j in seq_len(n_legs)) {
          l <- legs[[j]]
          if (!is.list(l)) next
          dist_sum <- dist_sum + as.numeric(l[["distance"]] %||% 0)
          if (decode_geom) {
            lp <- .leg_polyline(l)
            if (!is.null(lp)) it_polys[[j]] <- lp
          }
        }
        if (decode_geom) {
          geom_info[[i]] <- if (all(vapply(it_polys, is.null, logical(1)))) NULL else it_polys
        }
      } else {
        if (decode_geom) geom_info[[i]] <- NULL
      }
      distance[i] <- dist_sum
    }
    
    dplyr::tibble(
      kind = kind_label, itin_id = seq_len(n), duration, distance, startTime, endTime, transfers, geom = geom_info
    )
  }
  
  it_df <- process(itins, "itinerary")
  dir_df <- process(directs, "direct")
  
  combined <- dplyr::bind_rows(it_df, dir_df)
  debug_msg(".flatten_itineraries: returning ", nrow(combined), " total rows")
  combined
}

#' @keywords internal
.flatten_legs <- function(x, include_direct = FALSE, decode_geom = FALSE) {
  res <- tryCatch(.as_plan_list(x), error = function(e) {
    warning("Error parsing response: ", e$message)
    return(NULL)
  })
  
  if (is.null(res)) return(.legs_template())
  
  itins <- res$itineraries
  if (!is.list(itins)) itins <- list()
  
  directs <- if (include_direct) res$direct else NULL
  if (is.null(directs)) directs <- list()

  all_itins <- c(itins, directs)
  kinds_label <- c(rep("itinerary", length(itins)), rep("direct", length(directs)))
  
  if (length(all_itins) == 0) return(.legs_template())
  
  # Pre-calculate total legs to avoid dynamic growth
  total_legs <- 0
  for (it in all_itins) {
    if (is.list(it) && is.list(it[["legs"]])) {
      total_legs <- total_legs + length(it[["legs"]])
    }
  }
  
  if (total_legs == 0) return(.legs_template())
  
  kind <- character(total_legs); itin_id <- integer(total_legs); leg_index <- integer(total_legs)
  mode <- character(total_legs); from_name <- character(total_legs); from_lat <- numeric(total_legs); from_lon <- numeric(total_legs)
  to_name <- character(total_legs); to_lat <- numeric(total_legs); to_lon <- numeric(total_legs)
  startTime <- character(total_legs); endTime <- character(total_legs); duration <- numeric(total_legs); distance <- numeric(total_legs)
  geom_info <- vector("list", total_legs)
  
  curr <- 1
  for (i in seq_along(all_itins)) {
    it <- all_itins[[i]]; k <- kinds_label[i]
    if (!is.list(it) || !is.list(it[["legs"]])) next
    
    legs <- it[["legs"]]
    for (j in seq_along(legs)) {
      l <- legs[[j]]
      if (!is.list(l)) next
      
      kind[curr] <- k; itin_id[curr] <- i; leg_index[curr] <- j
      mode[curr] <- as.character(l[["mode"]] %||% NA_character_)
      
      f <- l[["from"]]
      if (is.list(f)) {
        from_name[curr] <- as.character(f[["name"]] %||% NA_character_)
        from_lat[curr] <- as.numeric(f[["lat"]] %||% NA_real_)
        from_lon[curr] <- as.numeric(f[["lon"]] %||% NA_real_)
      } else {
        from_name[curr] <- NA_character_; from_lat[curr] <- NA_real_; from_lon[curr] <- NA_real_
      }
      
      t <- l[["to"]]
      if (is.list(t)) {
        to_name[curr] <- as.character(t[["name"]] %||% NA_character_)
        to_lat[curr] <- as.numeric(t[["lat"]] %||% NA_real_)
        to_lon[curr] <- as.numeric(t[["lon"]] %||% NA_real_)
      } else {
        to_name[curr] <- NA_character_; to_lat[curr] <- NA_real_; to_lon[curr] <- NA_real_
      }
      
      startTime[curr] <- as.character(l[["startTime"]] %||% f[["departure"]] %||% f[["scheduledDeparture"]] %||% NA_character_)
      endTime[curr] <- as.character(l[["endTime"]] %||% t[["arrival"]] %||% t[["scheduledArrival"]] %||% NA_character_)
      duration[curr] <- as.numeric(l[["duration"]] %||% NA_real_)
      distance[curr] <- as.numeric(l[["distance"]] %||% NA_real_)
      
      if (decode_geom) geom_info[[curr]] <- .leg_polyline(l)
      curr <- curr + 1
    }
  }
  
  # Trim if we skipped any non-list legs
  if (curr <= total_legs) {
    idx <- seq_len(curr - 1)
    kind <- kind[idx]; itin_id <- itin_id[idx]; leg_index <- leg_index[idx]
    mode <- mode[idx]; from_name <- from_name[idx]; from_lat <- from_lat[idx]; from_lon <- from_lon[idx]
    to_name <- to_name[idx]; to_lat <- to_lat[idx]; to_lon <- to_lon[idx]
    startTime <- startTime[idx]; endTime <- endTime[idx]; duration <- duration[idx]; distance <- distance[idx]
    geom_info <- geom_info[idx]
  }
  
  dplyr::tibble(
    kind, itin_id, leg_index, mode, from_name, from_lat, from_lon, to_name, to_lat, to_lon,
    startTime, endTime, duration, distance, geom = geom_info
  )
}

#' Internal helper to convert plan tibble to sf
#' @param df A tibble from .flatten_itineraries or .flatten_legs
#' @return An sf object if possible, otherwise the original tibble
#' @noRd
.st_as_sf_plan <- function(df) {
  if (!requireNamespace("sf", quietly = TRUE) || !"geom" %in% names(df)) return(df)
  if (inherits(df[["geom"]], "sfc")) return(sf::st_as_sf(df))
  
  if (!is.list(df[["geom"]])) return(df)
  n <- nrow(df)
  if (n == 0) {
    df[["geom"]] <- sf::st_sfc(crs = 4326)
    return(sf::st_as_sf(df))
  }

  has_google <- requireNamespace("googlePolylines", quietly = TRUE)
  decoded_list <- vector("list", n)
  
  for (i in seq_len(n)) {
    item <- df[["geom"]][[i]]
    if (is.null(item)) next
    
    # Itineraries: list of leg info
    if (is.list(item) && length(item) > 0 && is.list(item[[1]]) && !is.null(item[[1]][["points"]])) {
      if (!has_google) next
      it_coords <- lapply(item, function(lp) {
        if (!is.list(lp) || is.null(lp$points)) return(NULL)
        d <- tryCatch(googlePolylines::decode(lp$points, precision = lp$precision %||% 5L)[[1]], error = function(e) NULL)
        if (!is.null(d) && is.data.frame(d) && ncol(d) >= 2) {
          names(d)[1:2] <- c("lat", "lon")
          return(d)
        }
        NULL
      })
      valid_coords <- it_coords[!vapply(it_coords, is.null, logical(1))]
      if (length(valid_coords) > 0) {
        decoded_list[[i]] <- dplyr::bind_rows(valid_coords)
      }
    }
    # Legs: single leg info
    else if (is.list(item) && !is.null(item[["points"]])) {
      if (!has_google) next
      d <- tryCatch(googlePolylines::decode(item$points, precision = item$precision %||% 5L)[[1]], error = function(e) NULL)
      if (!is.null(d) && is.data.frame(d) && ncol(d) >= 2) {
        names(d)[1:2] <- c("lat", "lon")
        decoded_list[[i]] <- d
      }
    }
    # Data frame or matrix
    else if (is.data.frame(item) || is.matrix(item)) {
      decoded_list[[i]] <- item
    }
  }

  valid_idx <- which(vapply(decoded_list, function(x) !is.null(x) && is.data.frame(x) && nrow(x) >= 2, logical(1)))
  
  if (length(valid_idx) == 0) {
    df[["geom"]] <- sf::st_sfc(replicate(n, sf::st_linestring(), simplify = FALSE), crs = 4326)
    return(sf::st_as_sf(df))
  }

  if (requireNamespace("sfheaders", quietly = TRUE)) {
    geom_dfs <- decoded_list[valid_idx]
    names(geom_dfs) <- as.character(valid_idx)
    long_geoms <- dplyr::bind_rows(geom_dfs, .id = "id")
    
    sfc <- tryCatch({
      sfheaders::sfc_linestring(long_geoms, x = "lon", y = "lat", linestring_id = "id")
    }, error = function(e) {
      # Fallback to manual creation
      lapply(geom_dfs, function(x) sf::st_linestring(as.matrix(x[, c("lon", "lat")]))) |> sf::st_sfc(crs = 4326)
    })
    sfc <- sf::st_set_crs(sfc, 4326)
    
    full_sfc <- sf::st_sfc(replicate(n, sf::st_linestring(), simplify = FALSE), crs = 4326)
    full_sfc[valid_idx] <- sfc
    df[["geom"]] <- full_sfc
  } else {
    df[["geom"]] <- purrr::map(decoded_list, function(x) {
      if (is.null(x) || !is.data.frame(x) || nrow(x) < 2) return(sf::st_linestring())
      mat <- if (all(c("lon", "lat") %in% names(x))) as.matrix(x[, c("lon", "lat")]) else as.matrix(x[, 2:1, drop = FALSE])
      sf::st_linestring(mat)
    }) |> sf::st_sfc(crs = 4326)
  }
  
  sf::st_as_sf(df)
}

.get_ids <- function(place, id_col = "id") {
  if (inherits(place, "sf")) {
    if (id_col %in% names(place)) {
      return(unname(as.character(sf::st_drop_geometry(place)[[id_col]])))
    } else {
      return(as.character(seq_len(nrow(place))))
    }
  }
  if (is.data.frame(place)) {
    if (id_col %in% names(place)) {
      return(unname(as.character(place[[id_col]])))
    } else {
      return(as.character(seq_len(nrow(place))))
    }
  }
  if (is.matrix(place)) {
    return(as.character(seq_len(nrow(place))))
  }
  if (is.character(place)) {
    return(unname(place))
  }
  return("1")
}

.format_place <- function(place, id_col = "id") {
  if (inherits(place, "sf")) {
    coords <- sf::st_coordinates(place)
    lat <- round(coords[, "Y"], 6)
    lon <- round(coords[, "X"], 6)
    return(unname(paste(lat, lon, sep = ",")))
  }
  if (is.data.frame(place)) {
    p_names <- tolower(names(place))
    lat_col <- which(p_names %in% c("lat", "latitude"))
    lon_col <- which(p_names %in% c("lon", "lng", "longitude"))
    if (length(lat_col) == 1 && length(lon_col) == 1) {
      lat <- round(place[[lat_col]], 6)
      lon <- round(place[[lon_col]], 6)
      return(unname(paste(lat, lon, sep = ",")))
    }
    id_col_lower <- tolower(id_col)
    if (id_col_lower %in% p_names) {
      id_col_idx <- function(x) which(p_names == id_col_lower)
      return(unname(as.character(place[[id_col_idx(p_names)]])))
    }
    stop("Data frame must contain coordinate columns ('lat', 'lon') or an '", id_col, "' column.", call. = FALSE)
  }
  if (is.matrix(place) && is.numeric(place)) {
    if (ncol(place) != 2) stop("Matrix must have 2 columns.", call. = FALSE)
    cnames <- tolower(colnames(place))
    if (all(c("lon", "lat") %in% cnames)) {
      lat <- round(place[, "lat"], 10); lon <- round(place[, "lon"], 10)
      return(unname(paste(lat, lon, sep = ",")))
    }
    return(unname(paste(place[, 2], place[, 1], sep = ",")))
  }
  if (is.character(place)) return(unname(place))
  stop("Unsupported input type.", call. = FALSE)
}

#' Internal helper to collapse vector arguments in dots to comma-separated strings
#' @param dots List of arguments
#' @return Modified list of arguments
#' @noRd
.collapse_dots <- function(dots) {
  lapply(dots, function(x) {
    if (length(x) > 1 && is.atomic(x)) {
      paste(unname(x), collapse = ",")
    } else if (is.atomic(x)) {
      unname(x)
    } else {
      x
    }
  })
}

#' Internal helper to format time as ISO 8601 UTC string (with Z)
#' @param time POSIXct or character
#' @return Character vector in format %Y-%m-%dT%H:%M:%SZ
#' @noRd
# R's default character conversion can parse just the date of an ISO timestamp.
.is_zoned_iso_time <- function(time) {
  !is.na(time) & grepl(
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}T[0-9]{2}:[0-9]{2}(:[0-9]{2}(\\.[0-9]+)?)?(Z|[+-][0-9]{2}:?[0-9]{2})$",
    time
  )
}

.format_time_utc <- function(time) {
  if (is.character(time) && any(zoned <- .is_zoned_iso_time(time))) {
    values <- sub("Z$", "+0000", time[zoned])
    values <- sub("([+-][0-9]{2}):([0-9]{2})$", "\\1\\2", values)
    values <- sub("(T[0-9]{2}:[0-9]{2})([+-])", "\\1:00\\2", values)
    parsed <- as.POSIXct(values, format = "%Y-%m-%dT%H:%M:%OS%z", tz = "UTC")
    if (anyNA(parsed)) stop("Invalid ISO 8601 date-time.", call. = FALSE)
    utc <- as.POSIXct(rep(NA_real_, length(time)), origin = "1970-01-01", tz = "UTC")
    utc[zoned] <- parsed
    if (any(!zoned)) utc[!zoned] <- as.POSIXct(time[!zoned])
    time <- utc
  }
  fmt <- format(as.POSIXct(time), "%Y-%m-%dT%H:%M:%S", tz = "UTC")
  paste0(fmt, "Z")
}

# Recursive list update helper
.deep_update <- function(base, updates) {
  if (!is.list(updates)) return(updates)
  for (name in names(updates)) {
    if (is.list(updates[[name]]) && is.list(base[[name]])) {
      base[[name]] <- .deep_update(base[[name]], updates[[name]])
    } else {
      base[[name]] <- updates[[name]]
    }
  }
  base
}

#' Recursively cast numeric values to integer where appropriate
#' @param x A list (the configuration structure)
#' @return The list with modified types
#' @noRd
.cast_config_types <- function(x) {
  # 1. Known integer fields that MUST be integers
  strict_int_fields <- c(
    "n_threads", "port", "db_size", "flush_threshold",
    "num_days", "update_interval", "http_timeout",
    "stoptimes_max_results", "plan_max_results", "onetomany_max_many",
    "onetoall_max_results",
    "onetoall_max_travel_minutes", "routing_max_timeout_seconds",
    "gtfsrt_expose_max_trip_updates", "link_stop_distance", "max_footpath_length"
  )

  if (is.list(x)) {
    nms <- names(x)
    for (i in seq_along(x)) {
      name <- if (!is.null(nms)) nms[i] else ""
      
      # Recursive call for nested lists
      if (is.list(x[[i]])) {
        x[[i]] <- .cast_config_types(x[[i]])
      } else if (is.numeric(x[[i]]) && !is.integer(x[[i]])) {
        # 2. Heuristic: if it's numeric but looks like a whole number, cast it
        # 3. OR if it's in our strict list, cast it
        # BUT only if it fits in a 32-bit integer range to avoid NAs
        is_whole <- all(x[[i]] == floor(x[[i]]), na.rm = TRUE)
        is_strict <- name %in% strict_int_fields
        fits_int <- all(x[[i]] <= .Machine$integer.max && x[[i]] >= -.Machine$integer.max, na.rm = TRUE)
        
        if ((is_whole || is_strict) && fits_int) {
          x[[i]] <- as.integer(x[[i]])
        }
      }
    }
  }
  x
}

#' Resolve path to config.yml with smart detection
#' @param path Character. Path to file or directory.
#' @param type Character. Either "import" (root) or "server" (data).
#' @return Character path to config.yml or stops with error.
#' @noRd
.resolve_config_path <- function(path, type = c("import", "server")) {
  type <- match.arg(type)
  path <- normalizePath(path, mustWork = TRUE)
  
  # 1. Path is already config.yml
  if (!dir.exists(path) && basename(path) == "config.yml") {
    return(path)
  }
  
  if (!dir.exists(path)) {
    stop("Path must be a directory or a 'config.yml' file.", call. = FALSE)
  }
  
  # 2. Check for "server" (data) directory
  is_data_dir <- function(d) {
    has_osr <- dir.exists(file.path(d, "osr"))
    has_meta <- any(file.exists(file.path(d, "meta", c("tt.json", "tiles.json", "adr.json"))))
    has_config <- file.exists(file.path(d, "config.yml"))
    has_osr && (has_meta || has_config) # At minimum osr + config or osr + meta
  }
  
  # 3. Check for "import" (root) directory
  is_root_dir <- function(d) {
    pbfs <- list.files(d, pattern = "\\.osm\\.pbf$", full.names = TRUE)
    has_config <- file.exists(file.path(d, "config.yml"))
    length(pbfs) == 1 && has_config
  }
  
  if (type == "server") {
    # Is the current path a data dir?
    if (is_data_dir(path)) return(file.path(path, "config.yml"))
    
    # Is there a data/ subfolder that is a data dir?
    data_sub <- file.path(path, "data")
    if (dir.exists(data_sub) && is_data_dir(data_sub)) {
      return(file.path(data_sub, "config.yml"))
    }
    
    stop("Could not identify a MOTIS data directory at: ", path, 
         "\nA data directory should contain an 'osr/' folder and 'config.yml'.", call. = FALSE)
  } else {
    # type == "import"
    if (is_root_dir(path)) return(file.path(path, "config.yml"))
    
    # If we are inside 'data', the root is one level up
    parent <- dirname(path)
    if (basename(path) == "data" && is_root_dir(parent)) {
      return(file.path(parent, "config.yml"))
    }
    
    stop("Could not identify a MOTIS root (import) directory at: ", path,
         "\nA root directory should contain exactly one .osm.pbf file and 'config.yml'.", call. = FALSE)
  }
}

# --- Batch Query Generation Helpers ---

#' Internal helper to build URL parameters string from a list
#' @param params List of parameters
#' @return String starting with '&'
#' @noRd
.build_static_suffix <- function(params) {
  params <- Filter(Negate(is.null), params)
  if (length(params) == 0) return("")

  keys <- names(params)
  # Vectorised processing of values
  vals <- vapply(params, function(v) {
    if (is.logical(v)) return(tolower(as.character(v)))
    if (length(v) > 1) return(paste(v, collapse = ","))
    as.character(v)
  }, character(1))

  paste0("&", paste(curl::curl_escape(keys), curl::curl_escape(vals), sep = "=", collapse = "&"))
}

#' Internal helper to strictly validate key parameter types
#' @param params List of parameters to check
#' @noRd
.validate_batch_params <- function(params) {
  # Direct check for known boolean parameters
  bool_params <- c(
    "arriveBy", "wheelchair", "detailedTransfers", "useRoutedTransfers", 
    "requireBikeTransport", "requireCarTransport", "withFares", 
    "withScheduledSkippedStops", "slowDirect"
  )
  for (p in bool_params) {
    if (!is.null(params[[p]]) && !is.logical(params[[p]])) {
      stop("Parameter '", p, "' must be logical (TRUE/FALSE), not ", typeof(params[[p]]), ".", call. = FALSE)
    }
  }

  # Direct check for known integer/numeric parameters
  int_params <- c(
    "maxTransfers", "maxTravelTime", "minTransferTime", "additionalTransferTime",
    "maxMatchingDistance", "passengers", "numItineraries", "maxItineraries"
  )
  for (p in int_params) {
    if (!is.null(params[[p]]) && !is.numeric(params[[p]])) {
      stop("Parameter '", p, "' must be numeric/integer, not ", typeof(params[[p]]), ".", call. = FALSE)
    }
  }
}

#' Extract coordinate matrix from various input types
#' @param place Input object (sf, data.frame, matrix, character)
#' @return Numeric matrix with 2 columns (lat, lon) and n rows
#' @noRd
.extract_coords <- function(place) {
  # sf: use st_coordinates and swap X/Y to lat/lon
  if (inherits(place, "sf")) {
    rlang::check_installed("sf")
    coords <- sf::st_coordinates(place)
    
    # Handle potential multipoint/complex geometries by taking centroids
    if (nrow(coords) != nrow(place)) {
      coords <- sf::st_coordinates(sf::st_centroid(place))
    }
    
    # X = lon, Y = lat
    return(cbind(lat = coords[, "Y"], lon = coords[, "X"]))
  }
  
  # data.frame: find lat/lon columns
  if (is.data.frame(place)) {
    p_names <- tolower(names(place))
    lat_col <- which(p_names %in% c("lat", "latitude"))
    lon_col <- which(p_names %in% c("lon", "lng", "longitude"))
    
    if (length(lat_col) == 1 && length(lon_col) == 1) {
      lat <- as.numeric(place[[lat_col]])
      lon <- as.numeric(place[[lon_col]])
      return(cbind(lat = lat, lon = lon))
    }
    
    stop("Data frame must contain coordinate columns ('lat', 'lon').", call. = FALSE)
  }
  
  # matrix: assume 2 columns, detect if named
  if (is.matrix(place) && is.numeric(place)) {
    if (ncol(place) != 2) {
      stop("Matrix must have 2 columns for coordinates.", call. = FALSE)
    }
    
    cnames <- tolower(colnames(place))
    if (!is.null(cnames) && all(c("lon", "lat") %in% cnames)) {
      return(cbind(lat = place[, "lat"], lon = place[, "lon"]))
    }
    
    # Assume column order is (lon, lat) or (lat, lon) based on values
    # Latitude is typically -90 to 90, longitude -180 to 180
    col1_range <- range(place[, 1], na.rm = TRUE)
    if (all(col1_range >= -90 & col1_range <= 90)) {
      # col1 is latitude
      return(cbind(lat = place[, 1], lon = place[, 2]))
    } else {
      # col1 is longitude
      return(cbind(lat = place[, 2], lon = place[, 1]))
    }
  }
  
  # character: parse "lat;lon" or "lat,lon" strings
  if (is.character(place)) {
    # Replace comma with semicolon for uniform splitting
    place_norm <- gsub(",", ";", place, fixed = TRUE)
    parts <- strsplit(place_norm, ";", fixed = TRUE)
    lats <- vapply(parts, function(p) as.numeric(p[1]), numeric(1))
    lons <- vapply(parts, function(p) as.numeric(p[2]), numeric(1))
    return(cbind(lat = lats, lon = lons))
  }
  
  stop("Unsupported input type for coordinate extraction.", call. = FALSE)
}

#' Internal helper to sort points spatially
#' @param pts A coordinate matrix (lat, lon)
#' @param method Sort method: "z-order" or "lat"
#' @return Integer vector of indices
#' @noRd
.spatial_sort_points <- function(pts, method = c("z-order", "lat")) {
  method <- match.arg(method)
  if (nrow(pts) <= 1) return(seq_len(nrow(pts)))
  
  if (method == "lat") {
    return(order(pts[, "lat"]))
  }
  
  # Z-order (Morton curve) using bit-interleaving
  # Quantize to 1024x1024 grid (10 bits each)
  lat_range <- range(pts[, "lat"], na.rm = TRUE)
  lon_range <- range(pts[, "lon"], na.rm = TRUE)
  
  lat_q <- as.integer((pts[, "lat"] - lat_range[1]) / (max(diff(lat_range), 1e-7)) * 1023)
  lon_q <- as.integer((pts[, "lon"] - lon_range[1]) / (max(diff(lon_range), 1e-7)) * 1023)
  
  # Interleave bits (simplified version: (lat_q << 10) | lon_q)
  # This provides good spatial locality for MOTIS graph cache
  z_order <- bitwOr(bitwShiftL(lat_q, 10), lon_q)
  order(z_order)
}

#' Smart chunking dispatcher for one-to-many routing
#' @param n_origins Total number of origins
#' @param n_dests Total number of destinations
#' @param engine Engine type ("api" or "batch")
#' @param batch_size User-requested batch size (origins per request)
#' @param max_destinations_per_batch User-requested max destinations per batch
#' @return A list with calculated `batch_size` and `dest_chunks` (list of indices)
#' @noRd
.smart_chunk_dispatch <- function(n_origins, n_dests, engine = c("api", "batch"), 
                                  batch_size = NULL, max_destinations_per_batch = NULL) {
  engine <- match.arg(engine)
  
  # 1. Origins per request (batch_size)
  if (is.null(batch_size)) {
    # API defaults to 16 for parallel robustness
    # Batch defaults to 1000 to keep query file size reasonable
    batch_size <- if (engine == "api") 16L else 1000L 
  }
  
  # 2. Destinations per request (splitting)
  # Heuristic: Priority is origin-first. Only split destinations if count is very high.
  if (is.null(max_destinations_per_batch)) {
    # 50k dests is a safe default for memory/JSON limits
    max_destinations_per_batch <- if (engine == "api") 10000L else 50000L
  }
  
  # Ensure max_destinations_per_batch is at least 1
  max_destinations_per_batch <- max(1L, as.integer(max_destinations_per_batch))
  
  # Create destination chunks
  n_chunks <- ceiling(n_dests / max_destinations_per_batch)
  if (n_chunks <= 1) {
    dest_chunks <- list(seq_len(n_dests))
  } else {
    # Split indices as evenly as possible
    dest_chunks <- base::split(seq_len(n_dests), cut(seq_len(n_dests), n_chunks, labels = FALSE))
  }
  
  list(
    batch_size = as.integer(batch_size),
    dest_chunks = dest_chunks
  )
}

#' Unified output handler for routing results
#' @param results A data.frame of results
#' @param output_path Path to write to
#' @param format Output format: "data.frame", "parquet", "csv", "duckdb"
#' @param append Logical, whether to append
#' @param ... Additional args (e.g., table name for duckdb)
#' @return The output_path invisibly, or the results if format is "data.frame"
#' @noRd
.unified_output_handler <- function(results, output_path, format = c("data.frame", "parquet", "csv", "duckdb"), append = TRUE, ...) {
  format <- match.arg(format)
  if (is.null(output_path) || format == "data.frame") return(results)
  if (nrow(results) == 0) return(invisible(output_path))
  
  dots <- list(...)
  
  if (format == "parquet") {
    rlang::check_installed("arrow")
    # If output_path ends in .parquet and is NOT a directory, treat as single file
    # UNLESS it already exists as a directory
    is_dir <- dir.exists(output_path) || !grepl("\\.parquet$", output_path, ignore.case = TRUE)
    
    if (is_dir) {
       if (!dir.exists(output_path)) dir.create(output_path, recursive = TRUE)
       # Count existing parts to avoid collision
       batch_num <- length(list.files(output_path, pattern = "\\.parquet$")) + 1
       file_path <- file.path(output_path, sprintf("part_%04d.parquet", batch_num))
       arrow::write_parquet(results, file_path)
    } else {
       # Single file. Note: arrow::write_parquet doesn't support append.
       # If file exists and append=TRUE, we should ideally handle it, but for now 
       # we'll just write (which overwrites).
       arrow::write_parquet(results, output_path)
    }
  } else if (format == "csv") {
    if (rlang::is_installed("data.table") && requireNamespace("data.table", quietly = TRUE)) {
      data.table::fwrite(results, file = output_path, append = append, col.names = !append || !file.exists(output_path))
    } else {
      utils::write.table(results, file = output_path, append = append, col.names = !append || !file.exists(output_path),
                         row.names = FALSE, sep = ",", quote = TRUE)
    }
  } else if (format == "duckdb") {
    rlang::check_installed(c("duckdb", "DBI"))
    table_name <- dots$table_name %||% "routing_results"
    
    con <- getNamespace("DBI")$dbConnect(getNamespace("duckdb")$duckdb(), output_path)
    on.exit(getNamespace("DBI")$dbDisconnect(con, shutdown = TRUE))
    
    getNamespace("DBI")$dbWriteTable(con, table_name, results, append = append)
  }
  
  invisible(output_path)
}

#' Temporary file manager for routing engines
#' @param temp_dir Path to temp directory
#' @param prefix Prefix for file names
#' @return A list of file paths (query, meta, response, checkpoint)
#' @noRd
.temp_file_manager <- function(temp_dir = tempdir(), prefix = "motis_") {
  if (!dir.exists(temp_dir)) dir.create(temp_dir, recursive = TRUE)
  
  # Generate a reasonably unique ID for this session/run
  # Use old-style prefixing to keep tests happy
  unique_id <- paste0(prefix, format(Sys.time(), "%Y%m%d_%H%M%S"), "_", 
                      sprintf("%06d", floor(stats::runif(1, 0, 1e6))))
  
  list(
    query = file.path(temp_dir, paste0("motis_query_", unique_id, ".txt")),
    meta = file.path(temp_dir, paste0("motis_query_", unique_id, ".txt.meta")),
    response = file.path(temp_dir, paste0("motis_response_", unique_id, ".txt")),
    checkpoint = file.path(temp_dir, paste0("motis_checkpoint_", unique_id, ".txt")),
    dir = temp_dir
  )
}


#' Convert Kilometers to Latitude/Longitude Degrees (WGS84 Ellipsoid)
#'
#' This uses the WGS84 ellipsoidal model for high accuracy across different 
#' latitudes without requiring heavy spatial packages.
#'
#' @param radius_km Numeric. The search radius in kilometers.
#' @param lat Numeric. The latitude of the origin point.
#' @return A list with `lat` and `lon` degree offsets, and `deg_lat_km`, `deg_lon_km` scaling factors.
#' @noRd
.km_to_deg <- function(radius_km, lat) {
  # WGS84 Ellipsoid Constants
  a <- 6378.137    # Semi-major axis (Equatorial radius)
  b <- 6356.752314 # Semi-minor axis (Polar radius)
  
  # Latitude degree length is slightly variable
  lat_rad <- lat * (pi / 180)
  
  # Eccentricity squared
  e2 <- (a^2 - b^2) / a^2
  
  # Radius of curvature in the prime vertical (longitude direction)
  # N = a / sqrt(1 - e^2 * sin^2(lat))
  N <- a / sqrt(1 - e2 * (sin(lat_rad)^2))
  
  # Precise degree lengths in km
  deg_lat_km <- (pi / 180) * (a * (1 - e2)) / ((1 - e2 * (sin(lat_rad)^2))^(1.5))
  deg_lon_km <- (pi / 180) * N * cos(lat_rad)
  
  # Add a 1% safety buffer to offsets only to account for ellipsoidal chord distortion
  # This ensures the box always contains the circle.
  r_buf <- radius_km * 1.01
  
  # Degrees for the given radius
  lat_deg <- r_buf / deg_lat_km
  
  # Handle longitude near poles
  if (abs(lat) > 89.9) {
    lon_deg <- 360 # Include everything at the pole
  } else {
    lon_deg <- r_buf / deg_lon_km
  }
  
  list(
    lat = lat_deg, 
    lon = lon_deg, 
    deg_lat_km = deg_lat_km, 
    deg_lon_km = deg_lon_km
  )
}
