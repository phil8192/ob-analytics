context("event matching")

asTime <- function(s) as.POSIXct(s, tz="UTC")

test_that("simple event matching works", {
  events <- data.frame(timestamp=c(asTime("2015-10-10 21:32:00.000"),
                                   asTime("2015-10-10 21:32:00.010"),
                                   asTime("2015-10-10 21:32:10.000"),
                                   asTime("2015-10-10 21:32:10.010")),
                       direction=c("bid", "ask", "bid", "ask"),
                       event.id=c(1, 2, 3, 4),
                       fill=rep(1234, 4))
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(matched$matching.event, equals(c(2, 1, 4, 3)))
})

test_that("left over event matching works", {
  events <- data.frame(timestamp=c(asTime("2015-10-10 21:32:00.000"), 
                                   asTime("2015-10-10 21:32:00.010"),
                                   asTime("2015-10-10 21:32:10.000"),
                                   asTime("2015-10-10 21:32:10.010"),
                                   asTime("2015-10-10 21:33:00.000")), 
                       direction=c("bid", "ask", "bid", "ask", "ask"),
                       event.id=c(1, 2, 3, 4, 5),
                       fill=rep(1234, 5))
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(matched$matching.event, equals(c(2, 1, 4, 3, NA)))
})

test_that("conflicting event matching works", {
  events <- data.frame(timestamp=c(asTime("2015-10-10 21:32:00.000"), 
                                   asTime("2015-10-10 21:32:00.010"),
                                   asTime("2015-10-10 21:32:10.000"),
                                   asTime("2015-10-10 21:32:10.080"),
                                   asTime("2015-10-10 21:32:10.090")), 
                       direction=c("bid", "ask", "bid", "bid", "ask"),
                       event.id=c(1, 2, 3, 4, 5),
                       fill=rep(1234, 5))
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(matched$matching.event, equals(c(2, 1, NA, 5, 4)))

  events <- data.frame(timestamp=c(asTime("2015-10-10 21:32:00.000"), 
                                   asTime("2015-10-10 21:32:00.010"),
                                   asTime("2015-10-10 21:32:01.000"),
                                   asTime("2015-10-10 21:32:01.010"),
                                   asTime("2015-10-10 21:32:01.090")), 
                       direction=c("bid", "ask", "ask", "bid", "bid"),
                       event.id=c(1, 2, 3, 4, 5),
                       fill=rep(1234, 5))
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(matched$matching.event, equals(c(2, 1, 4, 3, NA)))
})

test_that("event matching tolerates small fill rounding differences", {
  events <- data.frame(
    timestamp=c(asTime("2015-10-10 21:32:00.000"),
                asTime("2015-10-10 21:32:00.002"),
                asTime("2015-10-10 21:32:01.000"),
                asTime("2015-10-10 21:32:01.002"),
                asTime("2015-10-10 21:32:02.000"),
                asTime("2015-10-10 21:32:02.002")),
    direction=c("bid", "ask", "bid", "ask", "bid", "ask"),
    event.id=1:6,
    fill=c(65224890, 65224892, 100000000, 99999999, 1234, 1235)
  )
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(matched$matching.event, equals(c(2, 1, 4, 3, NA, NA)))
})

test_that("closer rounded fill matches before distant exact fill", {
  events <- data.frame(
    timestamp=c(asTime("2015-10-10 21:32:00.362"),
                asTime("2015-10-10 21:32:00.368"),
                asTime("2015-10-10 21:32:00.521")),
    direction=c("bid", "ask", "bid"),
    event.id=c(1, 2, 3),
    fill=c(99999999, 100000000, 100000000)
  )
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(matched$matching.event, equals(c(2, 1, NA)))
})

test_that("sequence alignment skips out-of-bounds pairs", {
  events <- data.frame(
    timestamp=c(asTime("2015-10-10 21:32:00.000"),
                asTime("2015-10-10 21:32:05.000"),
                asTime("2015-10-10 21:32:09.500"),
                asTime("2015-10-10 21:32:18.000")),
    direction=c("bid", "ask", "bid", "ask"),
    event.id=1:4,
    fill=rep(100000000, 4)
  )
  matched <- eventMatch(events, cut.off.ms=5000)
  expect_that(matched$matching.event, equals(c(NA, 3, 2, NA)))
})

test_that("event matching preserves integer storage mode and handles empty input", {
  empty <- data.frame(
    timestamp=as.POSIXct(character(0), tz="UTC"),
    direction=character(0),
    event.id=integer(0),
    fill=numeric(0)
  )
  matched.empty <- eventMatch(empty)
  expect_that(nrow(matched.empty), equals(0))
  expect_that(typeof(matched.empty$matching.event), equals("integer"))

  events <- data.frame(
    timestamp=c(asTime("2015-10-10 21:32:00.000"),
                asTime("2015-10-10 21:32:00.002")),
    direction=c("bid", "ask"),
    event.id=1:2,
    fill=c(100000000, 99999999)
  )
  matched <- eventMatch(events, cut.off.ms=1000)
  expect_that(typeof(matched$matching.event), equals("integer"))
  expect_that(matched$matching.event, equals(c(2L, 1L)))
})

test_that("processData matches market orders with 2-unit rounded limit fill difference", {
  csv <- tempfile(fileext=".csv")
  on.exit(unlink(csv), add=TRUE)
  rows <- data.frame(
    id=c(1, 2, 3, 3, 1),
    timestamp=c(1430438528837, 1430438530000, 1430438576050, 1430438576199, 1430438576197),
    exchange.timestamp=c(1430438528000, 1430438530000, 1430438575000, 1430438575000, 1430438528000),
    price=c(235.91, 236.00, 235.67, 235.67, 235.91),
    volume=c(65224890, 100000000, 96580000, 31355108, 0),
    action=c("created", "created", "created", "changed", "deleted"),
    direction=c("bid", "ask", "ask", "ask", "bid")
  )
  write.csv(rows, csv, row.names=FALSE, quote=FALSE)
  res <- processData(csv)
  expect_that(nrow(res$trades), equals(1))
  expect_that(typeof(res$events$matching.event), equals("integer"))
  expect_that(all(!is.na(res$events$matching.event[res$events$fill > 0])), equals(TRUE))
})
