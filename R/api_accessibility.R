# Accessibility against a prepared destination set (experimental MOTIS fork
# endpoints /api/experimental/destination-sets and
# /api/experimental/accessibility). The requests are built with httr2 directly;
# the generated motis.client does not know these endpoints.

.acc_server <- function(.server = NULL) {
  url <- .server %||% .get_server_url() %||% "http://localhost:8080"
  sub("/+$", "", url)
}

.acc_points <- function(x, id_col) {
  coords <- .extract_coords(x)
  ids <- .get_ids(x, id_col)
  if (nrow(coords) == 0L) stop("No points given.", call. = FALSE)
  if (anyNA(coords)) stop("Coordinates must not be missing.", call. = FALSE)
  list(lat = unname(as.numeric(coords[, "lat"])),
       lon = unname(as.numeric(coords[, "lon"])),
       id = ids)
}

.acc_request <- function(server, path, body = NULL, timeout = 300) {
  req <- httr2::request(paste0(server, path))
  req <- httr2::req_timeout(req, timeout)
  # Overload (429) is transient: retry after the server's Retry-After. Other
  # HTTP errors are returned as conditions carrying the response (.acc_resp).
  req <- httr2::req_retry(req, max_tries = 30,
                          is_transient = function(resp) httr2::resp_status(resp) == 429L)
  if (!is.null(body)) {
    req <- httr2::req_body_json(req, body, auto_unbox = TRUE, digits = NA,
                                null = "null")
  }
  req
}

# The response of a performed request, also when httr2 signalled an HTTP error.
.acc_resp <- function(x) {
  if (inherits(x, "httr2_response")) return(x)
  if (inherits(x, "httr2_http") && !is.null(x$resp)) return(x$resp)
  stop("MOTIS request failed: ", conditionMessage(x), call. = FALSE)
}

.acc_perform <- function(req) {
  .acc_resp(tryCatch(httr2::req_perform(req), httr2_http = function(e) e))
}

.acc_stop_for_status <- function(resp, what) {
  status <- httr2::resp_status(resp)
  if (status == 200L) return(invisible(resp))
  msg <- tryCatch(httr2::resp_body_json(resp)$error,
                  error = function(e) httr2::resp_body_string(resp))
  stop(sprintf("MOTIS %s failed (HTTP %d): %s", what, status, msg %||% ""),
       call. = FALSE)
}

# POSIXct, or an ISO 8601 date-time string with `Z` or an offset (sent as is;
# `as.POSIXct()` would silently drop the time of day of such a string).
.acc_time <- function(time) {
  if (is.character(time)) {
    if (length(time) == 1L && .is_zoned_iso_time(time)) return(time)
    stop("`time` must be POSIXct or an ISO 8601 date-time with Z or an offset, ",
         "e.g. \"2026-11-26T06:00:00Z\".", call. = FALSE)
  }
  if (!inherits(time, "POSIXt") || length(time) != 1L || is.na(time)) {
    stop("`time` must be one POSIXct value.", call. = FALSE)
  }
  .format_time_utc(time)
}

.acc_opportunities <- function(opportunities, n) {
  if (is.null(opportunities)) return(NULL)
  if (is.numeric(opportunities)) opportunities <- list(opportunities = opportunities)
  if (is.data.frame(opportunities)) opportunities <- as.list(opportunities)
  if (!is.list(opportunities) || is.null(names(opportunities)) ||
      any(names(opportunities) == "")) {
    stop("`opportunities` must be a named list or data frame of numeric columns.",
         call. = FALSE)
  }
  lapply(names(opportunities), function(nm) {
    v <- as.numeric(opportunities[[nm]])
    if (length(v) != n) {
      stop(sprintf("Opportunity '%s' has %d values for %d destinations.",
                   nm, length(v), n), call. = FALSE)
    }
    list(name = nm, values = I(v))
  })
}

#' Prepare an ordered destination set on a MOTIS server
#'
#' Sends the destinations once; the server computes and keeps their walking
#' connections to public transport. Use the returned set with
#' [motis_accessibility()] for any number of origins. The set's id is
#' deterministic: identical destinations (same order), walking settings and
#' weights always give the same id, so a set evicted from server memory or
#' lost in a restart is re-created transparently.
#'
#' @param destinations Destinations: a data frame with `lat`/`lon` columns, an
#'   `sf` point object, a coordinate matrix or `"lat,lon"` strings. The order
#'   defines the destination index.
#' @param id_col Column holding destination ids (default `"id"`; row numbers if
#'   absent).
#' @param opportunities Optional weights: a named list or data frame of numeric
#'   columns, one value per destination (for `product = "accessibility"`).
#' @param pedestrian_speed Walking speed in m/s for all walks of requests that
#'   use this set.
#' @param max_matching_distance Maximum distance in meters to match points to
#'   the street network (capped by the server).
#' @param max_post_transit_time Maximum egress walk in seconds (capped by the
#'   server's `street_routing_max_prepost_transit_seconds`).
#' @param .server Server URL; defaults to `getOption("rmotis.url")`.
#' @return An object of class `motis_destination_set`.
#' @export
motis_accessibility_destinations <- function(destinations,
                                             id_col = "id",
                                             opportunities = NULL,
                                             pedestrian_speed = 1.2,
                                             max_matching_distance = 25,
                                             max_post_transit_time = 900,
                                             .server = NULL) {
  p <- .acc_points(destinations, id_col)
  set <- structure(list(
    id = NA_character_,
    ids = p$id,
    lat = p$lat,
    lon = p$lon,
    opportunities = opportunities,
    pedestrian_speed = pedestrian_speed,
    max_matching_distance = max_matching_distance,
    max_post_transit_time = max_post_transit_time,
    server = .acc_server(.server),
    info = NULL
  ), class = "motis_destination_set")
  .acc_prepare(set)
}

.acc_prepare <- function(set) {
  body <- list(lat = I(set$lat), lon = I(set$lon),
               pedestrianSpeed = set$pedestrian_speed,
               maxMatchingDistance = set$max_matching_distance,
               maxPostTransitTime = as.integer(set$max_post_transit_time))
  opp <- .acc_opportunities(set$opportunities, length(set$lat))
  if (!is.null(opp)) body$opportunities <- opp
  resp <- .acc_perform(
    .acc_request(set$server, "/api/experimental/destination-sets", body))
  .acc_stop_for_status(resp, "destination set preparation")
  set$info <- httr2::resp_body_json(resp)
  set$id <- set$info$id
  set
}

#' @export
print.motis_destination_set <- function(x, ...) {
  cat(sprintf("<motis_destination_set %s: %d destinations, %d egress stops, server %s>\n",
              x$id, length(x$lat), as.integer(x$info$egressStops %||% NA),
              x$server))
  invisible(x)
}

.acc_decode_matrix <- function(raw, origin_ids, dest_ids, keep_unreachable) {
  con <- rawConnection(raw, "rb")
  on.exit(close(con))
  # The 56-byte header: magic, six u32, u16 cap, u8 flags, u8 target, 20 reserved.
  if (length(raw) < 56L) stop("Truncated matrix response.", call. = FALSE)
  magic <- rawToChar(readBin(con, "raw", 8L))
  if (magic != "VRTTMATX") stop("Unexpected matrix response.", call. = FALSE)
  h <- readBin(con, "integer", 6L, size = 4L, endian = "little")
  version <- h[1]; n_dests <- h[3]; n_deps <- h[4]
  if (version != 1L) stop("Unsupported matrix stream version.", call. = FALSE)
  readBin(con, "integer", 1L, size = 2L, signed = FALSE, endian = "little")
  flags <- readBin(con, "integer", 1L, size = 1L, signed = FALSE)
  readBin(con, "raw", 21L)  # target, reserved
  dep_words <- readBin(con, "integer", 2L * n_deps, size = 4L, endian = "little")
  if (length(dep_words) != 2L * n_deps) stop("Truncated matrix response.", call. = FALSE)
  lo <- dep_words[c(TRUE, FALSE)]
  lo <- ifelse(lo < 0, lo + 2^32, lo)
  deps <- lo + dep_words[c(FALSE, TRUE)] * 2^32
  with_tr <- bitwAnd(flags, 1L) != 0L
  with_via <- bitwAnd(flags, 2L) != 0L
  tt16 <- bitwAnd(flags, 4L) != 0L
  cells <- n_deps * n_dests
  unreachable <- if (tt16) 65535L else 255L
  out <- vector("list", length(origin_ids))
  for (k in seq_along(origin_ids)) {
    o <- readBin(con, "integer", 1L, size = 4L, endian = "little")
    if (length(o) == 0L) break
    tt <- readBin(con, "integer", cells, size = if (tt16) 2L else 1L,
                  signed = FALSE, endian = "little")
    tr <- if (with_tr) readBin(con, "integer", cells, size = 1L, signed = FALSE)
    via <- if (with_via) readBin(con, "integer", cells, size = 4L, endian = "little")
    if (length(tt) != cells || (with_tr && length(tr) != cells) ||
        (with_via && length(via) != cells)) {
      stop("Truncated matrix response.", call. = FALSE)
    }
    keep <- if (keep_unreachable) rep(TRUE, cells) else tt != unreachable
    idx <- which(keep) - 1L
    d <- idx %% n_dests
    di <- idx %/% n_dests
    time <- tt[keep]
    time[time == unreachable] <- NA_integer_
    df <- data.frame(
      from_id = rep(origin_ids[o + 1L], length(idx)),
      to_id = dest_ids[d + 1L],
      departure = as.POSIXct(deps[di + 1L] * 60, origin = "1970-01-01", tz = "UTC"),
      travel_time = time,
      stringsAsFactors = FALSE)
    if (with_tr) {
      code <- tr[keep]
      df$transfers <- ifelse(code <= 14L, code, NA_integer_)
      storage.mode(df$transfers) <- "integer"  # also with no cells kept
      mode <- rep("transit", length(code))
      mode[code == 254L] <- "walk"
      mode[code == 253L] <- "walk_via_stop"
      mode[code == 255L] <- NA_character_
      df$mode <- mode
    }
    if (with_via) {
      v <- via[keep]
      v[v == -1L] <- NA_integer_
      df$egress_stop <- v
    }
    out[[k]] <- df
  }
  if (length(readBin(con, "raw", 1L)) != 0L) {
    stop("Trailing bytes in matrix response.", call. = FALSE)
  }
  if (any(vapply(out, is.null, logical(1)))) {
    stop("Matrix response holds fewer origins than requested.", call. = FALSE)
  }
  dplyr::bind_rows(out)
}

.acc_decode_percentiles <- function(raw, origin_ids, dest_ids, keep_unreachable) {
  con <- rawConnection(raw, "rb")
  on.exit(close(con))
  if (length(raw) < 24L) stop("Truncated percentile response.", call. = FALSE)
  if (rawToChar(readBin(con, "raw", 8L)) != "VRR5TTM1") {
    stop("Unexpected percentile response.", call. = FALSE)
  }
  h <- readBin(con, "integer", 4L, size = 4L, endian = "little")
  n_dests <- h[2]; n_p <- h[3]
  pct <- readBin(con, "double", n_p, size = 8L, endian = "little")
  if (length(pct) != n_p) stop("Truncated percentile response.", call. = FALSE)
  out <- vector("list", length(origin_ids))
  for (k in seq_along(origin_ids)) {
    o <- readBin(con, "integer", 1L, size = 4L, endian = "little")
    if (length(o) == 0L) break
    v <- readBin(con, "integer", n_dests * n_p, size = 2L, signed = FALSE,
                 endian = "little")
    if (length(v) != n_dests * n_p) stop("Truncated percentile response.", call. = FALSE)
    keep <- if (keep_unreachable) rep(TRUE, length(v)) else v != 65535L
    idx <- which(keep) - 1L
    time <- v[keep]
    time[time == 65535L] <- NA_integer_
    out[[k]] <- data.frame(from_id = rep(origin_ids[o + 1L], length(idx)),
                           to_id = dest_ids[idx %/% n_p + 1L],
                           percentile = as.integer(pct[idx %% n_p + 1L]),
                           travel_time = time,
                           stringsAsFactors = FALSE)
  }
  if (length(readBin(con, "raw", 1L)) != 0L || any(vapply(out, is.null, logical(1)))) {
    stop("Percentile response does not match the request.", call. = FALSE)
  }
  dplyr::bind_rows(out)
}

# Origins per request: as given, else 50; journeys at most 200,000 pairs (the
# server's default max_journeys) per request.
.acc_batch_size <- function(batch_size, product, n_dests) {
  if (!is.null(batch_size)) return(batch_size)
  if (product != "journeys") return(50L)
  max(1L, min(50L, as.integer(200000 %/% max(1L, n_dests))))
}

# Accessibility rows of one response; the same columns and types with no rows.
.acc_parse_accessibility <- function(rows, origin_ids) {
  col <- function(key, cast) cast(if (length(rows) == 0L) NULL else rows[[key]])
  data.frame(from_id = origin_ids[col("origin", as.integer) + 1L],
             opportunity = col("opportunity", as.character),
             percentile = col("percentile", as.integer),
             cutoff = col("cutoff", as.integer),
             accessibility = col("accessibility", as.numeric),
             stringsAsFactors = FALSE)
}

.acc_parse_journeys <- function(value, origin_ids, dest_ids) {
  js <- value$journeys
  to_time <- function(m) as.POSIXct(m * 60, origin = "1970-01-01", tz = "UTC")
  n_legs <- vapply(js, function(j) length(j$legs), integer(1))
  legs <- unlist(lapply(js, function(j) j$legs), recursive = FALSE)
  jx <- rep(seq_along(js), n_legs)
  jnum <- function(key) vapply(js, function(j) {
    v <- j[[key]]
    if (is.null(v)) NA_real_ else as.numeric(v)
  }, numeric(1))[jx]
  lchr <- function(f) vapply(legs, function(l) {
    v <- f(l)
    if (is.null(v)) NA_character_ else as.character(v)
  }, character(1))
  lnum <- function(key) vapply(legs, function(l) {
    v <- l[[key]]
    if (is.null(v)) NA_real_ else as.numeric(v)
  }, numeric(1))
  type <- lchr(function(l) l$type)
  data.frame(
    from_id = origin_ids[jnum("origin") + 1],
    to_id = dest_ids[jnum("destination") + 1],
    departure = to_time(jnum("departure")),
    travel_time = as.integer(jnum("travelTime")),
    transfers = as.integer(jnum("transfers")),
    leg = as.integer(unlist(lapply(n_legs, seq_len), use.names = FALSE)),
    type = type,
    from_stop_id = lchr(function(l) (l$from %||% l$at)$id),
    to_stop_id = lchr(function(l) if (identical(l$type, "egress")) NULL else (l$to %||% l$at)$id),
    leg_departure = to_time(lnum("departure")),
    leg_arrival = to_time(lnum("arrival")),
    minutes = as.integer(lnum("minutes")),
    trip_id = lchr(function(l) l$tripId),
    route = lchr(function(l) l$route),
    stringsAsFactors = FALSE)
}

# Fetch one complete journey file. Keep a previous output until the server has
# returned a complete file and its size agrees with the binary end record.
.acc_download_journeys <- function(request, reprepare, path) {
  path <- path.expand(path)
  temp <- tempfile(pattern = ".motis-journeys-", tmpdir = dirname(path))
  on.exit(unlink(temp), add = TRUE)
  fetch <- function() {
    req <- httr2::req_error(request(), is_error = function(resp) FALSE)
    httr2::req_perform(req, path = temp)
  }
  response <- fetch()
  if (httr2::resp_status(response) == 404L) {
    reprepare()
    response <- fetch()
  }
  .acc_stop_for_status(response, "journey download")
  size <- file.size(temp)
  if (is.na(size) || size < 33) stop("Incomplete MOTIS journey file.", call. = FALSE)
  con <- file(temp, "rb")
  valid <- tryCatch({
    header <- readBin(con, "raw", 16L)
    seek(con, where = size - 17, origin = "start")
    end <- readBin(con, "raw", 17L)
    identical(header, c(charToRaw("VRJOURNY"), as.raw(c(1L, rep(0L, 7L))))) &&
      identical(end[1L], charToRaw("Z")) &&
      sum(as.numeric(end[10:17]) * 256^(0:7)) == size - 33
  }, finally = close(con))
  if (!valid) stop("Invalid MOTIS journey file.", call. = FALSE)
  if (!file.rename(temp, path)) stop("Could not save the journey file.", call. = FALSE)
  invisible(path)
}

#' Many-origin accessibility, travel times and journeys with MOTIS
#'
#' Computes, for every origin, the fastest public transport or walking trip to
#' every destination of a prepared set (see
#' [motis_accessibility_destinations()]), with the same calculation as the
#' offline `motis-accessibility route` tool. Origins are sent in batches; the
#' batches run in parallel and each is answered by one server thread.
#'
#' Semantics: per destination the fastest of the direct walk and transit
#' (arrival at a stop plus its egress walk). The cap `max_travel_time` is
#' inclusive. Ties: the direct walk wins; between transit options fewer
#' transfers win. Unreachable destinations are dropped (or `NA` with
#' `keep_unreachable = TRUE`).
#'
#' @param origins Origins (same formats as destinations).
#' @param destinations A `motis_destination_set`, or destinations to prepare.
#' @param time First departure: POSIXct, or an ISO 8601 date-time string with
#'   `Z` or an offset (e.g. `"2026-11-26T06:00:00Z"`).
#' @param product `"accessibility"` (opportunities reached per cutoff),
#'   `"matrix"` (travel time per departure), `"percentiles"` (r5r-style travel
#'   time percentiles over the departures) or `"journeys"` (one itinerary per
#'   reachable pair; one departure only).
#' @param cutoffs Cutoffs in minutes for `"accessibility"`.
#' @param percentiles Integer percentiles (1-100) over the departures.
#' @param decay Decay function: `"step"`, `"linear:W"`, `"exponential"`,
#'   `"fixed-exponential:K"` or `"logistic:SD"`.
#' @param opportunities Optional weights replacing those of the set.
#' @param departures,departure_step Number of departure minutes and the step
#'   between them.
#' @param range Use Range-RAPTOR over the departure window.
#' @param max_travel_time Maximum travel time in minutes.
#' @param max_transfers Maximum number of transfers (0-14).
#' @param max_pre_transit_time Maximum access walk in seconds.
#' @param max_direct_time Maximum direct walk in seconds (`0`: none; default
#'   `max_pre_transit_time`).
#' @param egress_rounds `"transit"` or `"all"` (also walk origin - stop -
#'   destination).
#' @param with_transfers,with_egress_stop Matrix extras.
#' @param keep_unreachable Keep unreachable pairs as `NA` rows.
#' @param origin_id_col Column with origin ids.
#' @param batch_size Origins per request. The default (`NULL`) is 50, and for
#'   `"journeys"` at most `200000 / number of destinations` (at least 1), so
#'   that a request stays within the server's default `max_journeys` limit of
#'   200,000 origin-destination pairs. An explicit value is used as given.
#' @param max_active Concurrent requests.
#' @param progress Show a progress bar.
#' @param .server Server URL (defaults to the set's server).
#' @param journey_tree Optional method for journeys. `"native"` records the
#'   boarding stop and vehicle during the Nigiri search. `"scan"` reconstructs
#'   the legs in a second pass. NULL uses the server default.
#' @param journey_file Optional file path for the journeys product. Write one
#'   lossless binary file in a single request. The server's per-request limits
#'   apply. Origin and destination indices follow the input order, starting at
#'   zero. Decode it with `motis-accessibility journeys-decode`.
#' @return A data frame, or the file path invisibly when `journey_file` is set.
#' @export
motis_accessibility <- function(origins,
                                destinations,
                                time = Sys.time(),
                                product = c("accessibility", "matrix",
                                            "percentiles", "journeys"),
                                cutoffs = c(15, 30, 45, 60),
                                percentiles = 50L,
                                decay = "step",
                                opportunities = NULL,
                                departures = 1L,
                                departure_step = 1L,
                                range = FALSE,
                                max_travel_time = 60L,
                                max_transfers = 14L,
                                max_pre_transit_time = 900L,
                                max_direct_time = NULL,
                                egress_rounds = c("transit", "all"),
                                with_transfers = FALSE,
                                with_egress_stop = FALSE,
                                keep_unreachable = FALSE,
                                origin_id_col = "id",
                                batch_size = NULL,
                                max_active = 4L,
                                progress = FALSE,
                                .server = NULL,
                                journey_file = NULL,
                                journey_tree = NULL) {
  product <- match.arg(product)
  download <- !is.null(journey_file)
  if (!is.null(journey_tree)) {
    if (product != "journeys") stop("journey_tree requires the journeys product.", call. = FALSE)
    journey_tree <- match.arg(journey_tree, c("scan", "native"))
  }
  if (download && (product != "journeys" || !is.character(journey_file) ||
                   length(journey_file) != 1L || is.na(journey_file) || !nzchar(journey_file))) {
    stop("journey_file requires the journeys product and one file path.", call. = FALSE)
  }
  egress_rounds <- match.arg(egress_rounds)
  set <- destinations
  if (!inherits(set, "motis_destination_set")) {
    set <- motis_accessibility_destinations(destinations, .server = .server)
  } else if (!is.null(.server)) {
    set$server <- .acc_server(.server)
  }
  o <- .acc_points(origins, origin_id_col)
  n <- length(o$lat)
  batch_size <- .acc_batch_size(batch_size, product, length(set$lat))
  batches <- if (download) list(seq_len(n)) else split(seq_len(n), ceiling(seq_len(n) / batch_size))
  format <- if (download || product %in% c("matrix", "percentiles")) "binary" else "json"
  base <- list(time = .acc_time(time),
               departures = as.integer(departures),
               departureStep = as.integer(departure_step),
               range = isTRUE(range),
               maxTravelTime = as.integer(max_travel_time),
               maxTransfers = as.integer(max_transfers),
               maxPreTransitTime = as.integer(max_pre_transit_time),
               egressRounds = egress_rounds,
               product = product,
               format = format)
  if (!is.null(journey_tree)) base$journeyTree <- journey_tree
  if (!is.null(max_direct_time)) base$maxDirectTime <- as.integer(max_direct_time)
  if (product == "matrix") {
    base$withTransfers <- isTRUE(with_transfers)
    base$withEgressStop <- isTRUE(with_egress_stop)
  }
  if (product %in% c("percentiles", "accessibility")) {
    base$percentiles <- I(as.integer(percentiles))
  }
  if (product == "accessibility") {
    base$cutoffs <- I(as.integer(cutoffs))
    base$decay <- decay
    opp <- .acc_opportunities(opportunities, length(set$lat))
    if (!is.null(opp)) base$opportunities <- opp
    if (is.null(opp) && is.null(set$opportunities)) {
      stop("product = 'accessibility' needs opportunities (here or in the destination set).",
           call. = FALSE)
    }
  }
  make_reqs <- function(idx) {
    lapply(batches[idx], function(b) {
      body <- c(base, list(destinationSet = set$id, lat = I(o$lat[b]),
                           lon = I(o$lon[b])))
      .acc_request(set$server, "/api/experimental/accessibility", body)
    })
  }
  if (download) {
    return(.acc_download_journeys(
      function() make_reqs(1L)[[1L]],
      function() { set <<- .acc_prepare(set) },
      journey_file))
  }
  perform <- function(idx) {
    httr2::req_perform_parallel(make_reqs(idx), on_error = "continue",
                                progress = progress, max_active = max_active)
  }
  resps <- lapply(perform(seq_along(batches)), .acc_resp)
  status <- vapply(resps, httr2::resp_status, integer(1))
  busy <- which(status == 429L)
  if (length(busy) > 0L) {
    # Still overloaded after the parallel attempt: repeat those batches one by
    # one (each with its own retries).
    resps[busy] <- lapply(make_reqs(busy), .acc_perform)
    status[busy] <- vapply(resps[busy], httr2::resp_status, integer(1))
  }
  if (any(status == 404L, na.rm = TRUE)) {
    # The set was evicted or the server restarted: prepare it again (same id)
    # and repeat the affected batches once.
    set <- .acc_prepare(set)
    again <- which(status == 404L)
    resps[again] <- lapply(perform(again), .acc_resp)
  }
  results <- lapply(seq_along(batches), function(k) {
    r <- resps[[k]]
    .acc_stop_for_status(r, "accessibility request")
    ids <- o$id[batches[[k]]]
    switch(product,
      matrix = .acc_decode_matrix(httr2::resp_body_raw(r), ids, set$ids,
                                  keep_unreachable),
      percentiles = .acc_decode_percentiles(httr2::resp_body_raw(r), ids,
                                            set$ids, keep_unreachable),
      accessibility = {
        .acc_parse_accessibility(
          RcppSimdJson::fparse(httr2::resp_body_string(r))$rows, ids)
      },
      journeys = .acc_parse_journeys(
        RcppSimdJson::fparse(httr2::resp_body_string(r), max_simplify_lvl = "list"),
        ids, set$ids))
  })
  out <- dplyr::bind_rows(results)
  attr(out, "destination_set") <- set$id
  out
}

#' @rdname motis_accessibility
#' @param ... Passed to `motis_accessibility()`.
#' @export
motis_travel_time_matrix <- function(origins, destinations, time = Sys.time(), ...) {
  motis_accessibility(origins, destinations, time = time, product = "matrix", ...)
}

#' @rdname motis_accessibility
#' @export
motis_journeys <- function(origins, destinations, time = Sys.time(), ...) {
  motis_accessibility(origins, destinations, time = time, product = "journeys", ...)
}
