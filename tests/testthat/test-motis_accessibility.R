# Offline tests of the accessibility client helpers (no server needed).

stream_bytes <- function(n_dests, deps, records, flags = 3L, cap = 60L) {
  con <- rawConnection(raw(0), "wb")
  on.exit(close(con))
  writeBin(charToRaw("VRTTMATX"), con)
  writeBin(c(1L, length(records), n_dests, length(deps), 0L, length(records)), con,
           size = 4L, endian = "little")
  writeBin(as.integer(cap), con, size = 2L, endian = "little")
  writeBin(as.raw(c(flags, 0L)), con)
  writeBin(raw(20), con)
  for (d in deps) writeBin(c(as.integer(d), 0L), con,
                           size = 4L, endian = "little")
  for (r in records) {
    writeBin(as.integer(r$origin), con, size = 4L, endian = "little")
    writeBin(as.raw(r$tt), con)
    if (bitwAnd(flags, 1L)) writeBin(as.raw(r$tr), con)
    if (bitwAnd(flags, 2L)) writeBin(as.integer(r$via), con, size = 4L, endian = "little")
  }
  rawConnectionValue(con)
}

test_that("matrix streams decode with codes, unreachable cells and ids", {
  raw <- stream_bytes(3L, 29927820, list(
    list(origin = 1L, tt = c(5, 255, 0), tr = c(254, 255, 2), via = c(-1L, -1L, 7L)),
    list(origin = 0L, tt = c(12, 30, 255), tr = c(0, 253, 255), via = c(4L, 9L, -1L))))
  m <- rmotis:::.acc_decode_matrix(raw, c("a", "b"), c("x", "y", "z"), FALSE)
  expect_equal(nrow(m), 4L)
  expect_equal(m$from_id, c("b", "b", "a", "a"))
  expect_equal(m$to_id, c("x", "z", "x", "y"))
  expect_equal(m$travel_time, c(5L, 0L, 12L, 30L))
  expect_equal(m$mode, c("walk", "transit", "transit", "walk_via_stop"))
  expect_equal(m$transfers, c(NA, 2L, 0L, NA))
  expect_equal(m$egress_stop, c(NA, 7L, 4L, 9L))
  expect_equal(as.numeric(m$departure[1]), 29927820 * 60)
  all <- rmotis:::.acc_decode_matrix(raw, c("a", "b"), c("x", "y", "z"), TRUE)
  expect_equal(nrow(all), 6L)
  expect_equal(sum(is.na(all$travel_time)), 2L)
  expect_true(is.character(all$mode))
})

test_that("a matrix with only unreachable cells keeps the column types", {
  raw <- stream_bytes(2L, 29927820, list(list(origin = 0L, tt = c(255, 255), tr = c(255, 255),
                                              via = c(-1L, -1L))))
  m <- rmotis:::.acc_decode_matrix(raw, "a", c("x", "y"), TRUE)
  expect_true(is.character(m$mode))
  expect_true(all(is.na(m$travel_time)))
})

test_that("truncated matrix responses are rejected", {
  raw <- stream_bytes(3L, 29927820, list(list(origin = 0L, tt = c(1, 2, 3), tr = c(0, 0, 0),
                                              via = c(1L, 2L, 3L))))
  expect_error(rmotis:::.acc_decode_matrix(raw[-length(raw)], "a", c("x", "y", "z"), FALSE))
})

test_that("times keep the time of day", {
  expect_equal(rmotis:::.acc_time("2026-11-26T06:00:00Z"), "2026-11-26T06:00:00Z")
  expect_equal(rmotis:::.acc_time("2026-11-26T08:00:00+02:00"), "2026-11-26T08:00:00+02:00")
  expect_equal(rmotis:::.acc_time(as.POSIXct("2026-11-26 06:00:00", tz = "UTC")),
               "2026-11-26T06:00:00Z")
  expect_error(rmotis:::.acc_time("2026-11-26"))
  expect_error(rmotis:::.acc_time("2026-11-26 06:00"))
})

test_that("opportunities are validated", {
  o <- rmotis:::.acc_opportunities(list(pop = c(1, 2, 3)), 3L)
  expect_equal(o[[1]]$name, "pop")
  expect_equal(as.numeric(o[[1]]$values), c(1, 2, 3))
  expect_equal(rmotis:::.acc_opportunities(c(4, 5), 2L)[[1]]$name, "opportunities")
  expect_error(rmotis:::.acc_opportunities(list(pop = 1:2), 3L))
  expect_error(rmotis:::.acc_opportunities(list(1, 2, 3), 3L))
})

test_that("missing origins are rejected", {
  raw <- stream_bytes(1L, 29927820, list(list(origin = 0L, tt = 1, tr = 0, via = 1L)))
  expect_error(rmotis:::.acc_decode_matrix(raw, c("a", "b"), "x", FALSE), "fewer origins")
})

test_that("journeys flatten to one row per leg", {
  stop <- function(i) list(index = i, id = paste0("s", i), name = "n")
  v <- list(journeys = list(
    list(origin = 0, destination = 1, departure = 29927820, travelTime = 5, transfers = NULL,
         legs = list(list(type = "direct", minutes = 5))),
    list(origin = 1, destination = 0, departure = 29927820, travelTime = 20, transfers = 0,
         legs = list(list(type = "access", to = stop(3), arrival = 29927822, minutes = 2),
                     list(type = "ride", from = stop(3), to = stop(4), departure = 29927825,
                          arrival = 29927835, tripId = "t1", route = "R1"),
                     list(type = "transfer", at = stop(4), minutes = 2),
                     list(type = "egress", from = stop(4), minutes = 3)))))
  j <- rmotis:::.acc_parse_journeys(v, c("o1", "o2"), c("d1", "d2"))
  expect_equal(nrow(j), 5L)
  expect_equal(j$from_id, c("o1", rep("o2", 4)))
  expect_equal(j$leg, c(1L, 1:4))
  expect_equal(j$type, c("direct", "access", "ride", "transfer", "egress"))
  expect_equal(j$from_stop_id, c(NA, NA, "s3", "s4", "s4"))
  expect_equal(j$to_stop_id, c(NA, "s3", "s4", "s4", NA))
  expect_equal(j$transfers, c(NA, 0L, 0L, 0L, 0L))
  expect_equal(j$trip_id[3], "t1")
  expect_equal(as.numeric(j$leg_arrival[3]), 29927835 * 60)
  empty <- rmotis:::.acc_parse_journeys(list(journeys = list()), "a", "b")
  expect_equal(nrow(empty), 0L)
})


test_that("the shared UTC formatter preserves ISO departure times", {
  expect_equal(rmotis:::.format_time_utc(c("2026-11-26T06:00:00Z",
    "2026-11-26T08:00:00+02:00", "2026-11-25T23:30-0730")),
    c("2026-11-26T06:00:00Z", "2026-11-26T06:00:00Z", "2026-11-26T07:00:00Z"))
  expect_equal(rmotis:::.format_time_utc(as.Date("2026-11-26")), "2026-11-26T00:00:00Z")
})

test_that("an empty journey response has the full column set and types", {
  stop <- function(i) list(index = i, id = paste0("s", i), name = "n")
  full <- rmotis:::.acc_parse_journeys(list(journeys = list(
    list(origin = 0, destination = 0, departure = 1, travelTime = 5, transfers = 0,
         legs = list(list(type = "access", to = stop(1), arrival = 2, minutes = 1),
                     list(type = "egress", from = stop(1), minutes = 4))))), "a", "b")
  empty <- rmotis:::.acc_parse_journeys(list(journeys = list()), "a", "b")
  expect_equal(nrow(empty), 0L)
  expect_equal(ncol(empty), 14L)
  expect_identical(names(empty), names(full))
  expect_identical(lapply(empty, class), lapply(full, class))
  expect_identical(class(empty$leg), "integer")
})

test_that("accessibility rows keep their columns and types without rows", {
  rows <- data.frame(origin = c(0L, 1L), opportunity = c("pop", "pop"), percentile = 50L,
                     cutoff = 30L, accessibility = c(1.5, 0))
  full <- rmotis:::.acc_parse_accessibility(rows, c("a", "b"))
  empty <- rmotis:::.acc_parse_accessibility(list(), c("a", "b"))
  expect_equal(full$from_id, c("a", "b"))
  expect_equal(nrow(empty), 0L)
  expect_identical(names(empty), names(full))
  expect_identical(lapply(empty, class), lapply(full, class))
})

test_that("short matrix and percentile headers are reported as truncated", {
  raw <- stream_bytes(2L, 29927820, list(list(origin = 0L, tt = c(1, 2), tr = c(0, 0),
                                              via = c(1L, 2L))))
  for (n in c(8L, 20L, 31L, 55L, 60L)) {
    expect_error(rmotis:::.acc_decode_matrix(raw[seq_len(n)], "a", c("x", "y"), FALSE),
                 "Truncated matrix response", info = n)
  }
  ttm <- c(charToRaw("VRR5TTM1"), writeBin(c(1L, 2L, 1L, 1L), raw(), size = 4L, endian = "little"),
           writeBin(50, raw(), size = 8L, endian = "little"))
  for (n in c(8L, 20L, 30L)) {
    expect_error(rmotis:::.acc_decode_percentiles(ttm[seq_len(n)], "a", c("x", "y"), FALSE),
                 "Truncated percentile response", info = n)
  }
})

test_that("transfers stay integer when no cell is kept", {
  raw <- stream_bytes(2L, 29927820, list(list(origin = 0L, tt = c(255, 255), tr = c(255, 255),
                                              via = c(-1L, -1L))))
  m <- rmotis:::.acc_decode_matrix(raw, "a", c("x", "y"), FALSE)
  expect_equal(nrow(m), 0L)
  expect_identical(class(m$transfers), "integer")
  expect_identical(class(m$travel_time), "integer")
})

test_that("journey batches stay within the server's default pair limit", {
  expect_equal(rmotis:::.acc_batch_size(NULL, "journeys", 16630L), 12L)
  expect_equal(rmotis:::.acc_batch_size(NULL, "journeys", 1000L), 50L)
  expect_equal(rmotis:::.acc_batch_size(NULL, "journeys", 500000L), 1L)
  expect_equal(rmotis:::.acc_batch_size(NULL, "matrix", 500000L), 50L)
  expect_equal(rmotis:::.acc_batch_size(7L, "journeys", 500000L), 7L)
  expect_true(12L * 16630L <= 200000L)
})
