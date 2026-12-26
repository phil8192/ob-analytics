## Copyright (C) 2015,2016 Philip Stubbings <phil@parasec.net>
## Licensed under the GPL v2 license. See LICENSE.md for full terms.

##' Match Market Orders (takers) to Limit Orders (makers). 
##'
##' Matches corresponding Bid(s) and Ask(s) for each trade event.
##'
##' A trade event (a market impact) will generate a list of volume change events.
##' This function will line up 2 time ordered event lists for each side of the
##' book and attempt to align them by matching volume. If the result contains 
##' duplicate matches, then the matching is treated as a sequence alignment 
##' problem, and the Needleman-Wunsch algorithm is applied. As such, the
##' function acts as a type of "one shot" matching engine, simulating an order
##' book matching engine without the need to reconstruct the whole book.
##' 
##' @param events data frame of order book events. 
##' @param cut.off.ms events occuring outside of this time (in milliseconds) 
##'        will be considered as candidate matches.  
##' @param vol.tol maximum relative difference between bid and ask fill volumes
##'        to consider a match (handles small rounding discrepancies).
##' @author phil
##' @examples
##'
##' asTime <- function(s) as.POSIXct(s, tz="UTC")
##' events <- data.frame(timestamp=c(asTime("2015-10-10 21:32:00.000"),
##'                                  asTime("2015-10-10 21:32:00.010"),
##'                                  asTime("2015-10-10 21:32:10.000"),
##'                                  asTime("2015-10-10 21:32:10.010")),
##'                       direction=c("bid", "ask", "bid", "ask"),
##'                       event.id=c(1, 2, 3, 4),
##'                       fill=rep(1234, 4))
##' matched <- obAnalytics:::eventMatch(events, cut.off.ms=1000)
##' 
##' @keywords internal
eventMatch <- function(events, cut.off.ms=5000, vol.tol=1e-6) {
  assignVolumeGroups <- function(bid.fills, ask.fills) {
    all.vols <- sort(unique(c(bid.fills$fill, ask.fills$fill)))
    if(length(all.vols) == 1) {
      vol.group <- 1L
    } else {
      diffs <- diff(all.vols) / all.vols[-1]
      vol.group <- cumsum(c(1L, diffs > vol.tol))
    }
    bid.fills$group <- vol.group[match(bid.fills$fill, all.vols)]
    ask.fills$group <- vol.group[match(ask.fills$fill, all.vols)]

    common.groups <- intersect(unique(bid.fills$group), unique(ask.fills$group))
    bid.fills <- bid.fills[bid.fills$group %in% common.groups, ]
    ask.fills <- ask.fills[ask.fills$group %in% common.groups, ]
    list(
      bids=bid.fills[order(-bid.fills$group, bid.fills$timestamp, bid.fills$fill), ],
      asks=ask.fills[order(-ask.fills$group, ask.fills$timestamp, ask.fills$fill), ]
    )
  }

  matchGroup <- function(bids, asks) {
    n.asks <- nrow(asks)
    n.bids <- nrow(bids)
    dt.ms <- abs(as.numeric(difftime(
        rep(bids$timestamp, each=n.asks),
        rep(asks$timestamp, times=n.bids),
        units="secs") * 1000))
    distance.matrix.ms <- matrix(dt.ms, nrow=n.asks, ncol=n.bids)

    b.fill <- rep(bids$fill, each=n.asks)
    a.fill <- rep(asks$fill, times=n.bids)
    rel.vol.diff <- matrix(abs(b.fill - a.fill) / pmax(b.fill, a.fill),
        nrow=n.asks, ncol=n.bids)

    # Invalidate pairs outside volume tolerance before choosing closest ask.
    distance.matrix.ms[rel.vol.diff > vol.tol] <- Inf

    # First try simple matching: for each bid, return index of closest compatible ask.
    ask.idx <- vapply(seq_len(n.bids), function(j) {
      col <- distance.matrix.ms[, j]
      min.dist <- min(col)
      if(!is.finite(min.dist) || min.dist > cut.off.ms) return(NA_integer_)
      tied <- which(col == min.dist)
      tied[which.min(rel.vol.diff[tied, j])]
    }, integer(1))

    valid <- !is.na(ask.idx)
    if(all(!duplicated(ask.idx[valid]))) {
      return(cbind(bids$event.id[valid], asks$event.id[ask.idx[valid]]))
    }

    # Multiple bids matched the same ask: align sequences via Needleman-Wunsch.
    # Penalise out-of-bounds pairs below 2*gap (-2) so gaps are preferred over
    # invalid matches.
    dt.mat <- t(distance.matrix.ms)
    rv.mat <- t(rel.vol.diff)
    vol.penalty <- if(vol.tol > 0) 0.01 * (rv.mat / vol.tol) else 0
    base.score <- ifelse(dt.mat == 0, max(cut.off.ms, 1), cut.off.ms / dt.mat)
    sm <- ifelse(dt.mat <= cut.off.ms & rv.mat <= vol.tol,
        base.score - vol.penalty, -max(cut.off.ms, 3))

    aligned.idx <- alignS(s.matrix=sm, gap=-1)
    if(is.null(aligned.idx) || nrow(aligned.idx) == 0) return(integer())

    matched.bids <- bids[aligned.idx[, 1], ]
    matched.asks <- asks[aligned.idx[, 2], ]
    in.bounds <- abs(difftime(matched.bids$timestamp,
        matched.asks$timestamp, units="secs")*1000) <= cut.off.ms &
        (abs(matched.bids$fill - matched.asks$fill) /
         pmax(matched.bids$fill, matched.asks$fill)) <= vol.tol
    if(!any(in.bounds)) return(integer())

    cbind(matched.bids[in.bounds, ]$event.id,
        matched.asks[in.bounds, ]$event.id)
  }

  matcher <- function() {
    res <- integer()
    cols <- c("event.id", "fill", "timestamp")

    bid.fills <- events[events$direction=="bid" & !is.na(events$fill) & events$fill != 0, cols]
    ask.fills <- events[events$direction=="ask" & !is.na(events$fill) & events$fill != 0, cols]
    if(nrow(bid.fills) == 0 || nrow(ask.fills) == 0) return(res)

    grouped <- assignVolumeGroups(bid.fills, ask.fills)
    for(grp in unique(grouped$bids$group)) {
      bids <- grouped$bids[grouped$bids$group == grp, ]
      asks <- grouped$asks[grouped$asks$group == grp, ]
      matches <- matchGroup(bids, asks)
      if(length(matches) > 0) res <- rbind(res, matches)
    }
    res
  }

  matched <- matcher()
  if(length(matched) > 0) {
    stopifnot(all(!duplicated(matched[, 1])))
    stopifnot(all(!duplicated(matched[, 2])))
  }

  matching <- rep(NA, nrow(events))
  storage.mode(matching) <- storage.mode(events$event.id)
  events$matching.event <- matching
  if(length(matched) > 0) {
    bid.matches <- match(matched[, 1], events$event.id)
    ask.matches <- match(matched[, 2], events$event.id)
    events[bid.matches, ]$matching.event <- matched[, 2]
    events[ask.matches, ]$matching.event <- matched[, 1]
  }

  events
}

