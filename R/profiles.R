# What makes each FPZ different ---------------------------------------------

#' Median of each numeric variable within each FPZ, as a z-score against the
#' whole classified network.
fpz_zscores <- function(X, fpz, labels) {
  num <- names(X)[vapply(X, is.numeric, logical(1))]
  out <- lapply(num, function(v) {
    x <- X[[v]]
    med <- tapply(x, factor(fpz, levels = seq_along(labels)), stats::median, na.rm = TRUE)
    s <- stats::sd(x, na.rm = TRUE)
    z <- if (is.na(s) || s == 0) rep(0, length(med)) else (med - mean(x, na.rm = TRUE)) / s
    data.frame(FPZ = seq_along(labels), name = labels, variable = v,
               median = as.numeric(med), z = as.numeric(z), stringsAsFactors = FALSE)
  })
  do.call(rbind, out)
}

#' Share of each category (e.g. geology class) within each FPZ.
fpz_composition <- function(category, fpz, labels) {
  category <- as.character(category)
  category[is.na(category)] <- "Missing"
  tab <- table(factor(fpz, levels = seq_along(labels)), category)
  prop <- prop.table(tab, 1)
  df <- as.data.frame(prop, stringsAsFactors = FALSE)
  names(df) <- c("FPZ", "category", "share")
  df$FPZ <- as.integer(df$FPZ)
  df$name <- labels[df$FPZ]
  df$share[is.nan(df$share)] <- 0
  df
}

# Longitudinal profiles ------------------------------------------------------

#' Rivers that can be drawn as a longitudinal profile.
#'
#' Rivers are defined by an optional ID field and/or name field chosen by the
#' user (e.g. NHDPlus GNIS_ID / GNIS_Name, HydroRIVERS MAIN_RIV). With an ID
#' field, segments are grouped by ID and labelled by name; with only a name
#' field, they are grouped by name.
#'
#' @return Named character vector (label -> group value), or NULL.
river_choices <- function(x, id_field = "", name_field = "", min_segments = 3) {
  df <- sf::st_drop_geometry(x)
  has_id <- nzchar(id_field %||% "") && id_field %in% names(df)
  has_name <- nzchar(name_field %||% "") && name_field %in% names(df)
  if (!has_id && !has_name) return(NULL)

  key <- as.character(if (has_id) df[[id_field]] else df[[name_field]])
  name <- if (has_name) as.character(df[[name_field]]) else key
  ok <- !is.na(key)
  if (!any(ok)) return(NULL)
  name[is.na(name)] <- paste("Unnamed", key[is.na(name)])

  counts <- stats::aggregate(list(n = rep(1L, sum(ok))),
                             by = list(id = key[ok], name = name[ok]), FUN = sum)
  # An ID can carry several names; keep the most common one.
  counts <- counts[order(counts$id, -counts$n), ]
  n_by_id <- tapply(counts$n, counts$id, sum)
  counts <- counts[!duplicated(counts$id), ]
  counts$n <- as.integer(n_by_id[counts$id])

  counts <- counts[counts$n >= min_segments, , drop = FALSE]
  if (nrow(counts) == 0) return(NULL)
  counts <- counts[order(-counts$n, counts$name), ]
  # Several streams can share a name ("Dry Creek"), so show the ID when needed.
  dup <- duplicated(counts$name) | duplicated(counts$name, fromLast = TRUE)
  label <- ifelse(dup & has_id,
                  sprintf("%s [%s] (%d segments)", counts$name, counts$id, counts$n),
                  sprintf("%s (%d segments)", counts$name, counts$n))
  stats::setNames(as.character(counts$id), label)
}

#' Which features belong to river `value` (see [river_choices()]).
river_members <- function(x, id_field = "", name_field = "", value) {
  field <- if (nzchar(id_field %||% "") && id_field %in% names(x)) id_field else name_field
  v <- as.character(sf::st_drop_geometry(x)[[field]])
  !is.na(v) & v == value
}

#' Reproject to metres: geographic or non-metric layers go to a local
#' equidistant projection centred on the data.
to_metres <- function(x) {
  if (isTRUE(sf::st_is_longlat(x)) || !identical(sf::st_crs(x)$units_gdal, "metre")) {
    ll <- sf::st_transform(sf::st_geometry(x), 4326)
    bb <- sf::st_bbox(ll)
    x <- sf::st_transform(x, sprintf("+proj=aeqd +lat_0=%f +lon_0=%f +units=m",
                                     mean(bb[c("ymin", "ymax")]), mean(bb[c("xmin", "xmax")])))
  }
  x
}

#' Coordinates of every line feature, prepared once for downstream tracing.
network_geometry <- function(x) {
  x <- to_metres(sf::st_cast(x, "MULTILINESTRING"))
  co <- sf::st_coordinates(x)
  # MULTILINESTRING coordinates: L1 = part, L2 = feature. The part is kept so
  # the jump between two parts is never treated as a piece of line.
  co <- unname(co[, c("X", "Y", "L1", "L2")])
  coords <- split.data.frame(co[, 1:3, drop = FALSE], factor(co[, 4], levels = seq_len(nrow(x))))
  list(
    ids = x$.fpz_id,
    coords = coords,
    xmin = vapply(coords, function(m) min(m[, 1]), numeric(1)),
    xmax = vapply(coords, function(m) max(m[, 1]), numeric(1)),
    ymin = vapply(coords, function(m) min(m[, 2]), numeric(1)),
    ymax = vapply(coords, function(m) max(m[, 2]), numeric(1)),
    len = as.numeric(sf::st_length(x))
  )
}

#' Nearest point on a polyline: distance to it and distance along the line.
#'
#' @param m Matrix of X, Y and part number (from [network_geometry()]).
nearest_on_line <- function(m, pt) {
  a <- m[-nrow(m), 1:2, drop = FALSE]
  d <- m[-1, 1:2, drop = FALSE] - a
  same_part <- m[-1, 3] == m[-nrow(m), 3]
  seg2 <- rowSums(d^2)
  seg2[!same_part] <- 0          # the jump between parts has no length
  seg2[seg2 == 0] <- 1e-12
  t <- pmin(1, pmax(0, ((pt[1] - a[, 1]) * d[, 1] + (pt[2] - a[, 2]) * d[, 2]) / seg2))
  px <- a[, 1] + t * d[, 1]
  py <- a[, 2] + t * d[, 2]
  dist <- sqrt((px - pt[1])^2 + (py - pt[2])^2)
  dist[!same_part] <- Inf
  k <- which.min(dist)
  along <- c(0, cumsum(sqrt(ifelse(same_part, seg2, 0))))[k] + t[k] * sqrt(seg2[k])
  c(dist = unname(dist[k]), along = unname(along))
}

#' Follow the network downstream from one segment.
#'
#' Needs only the line geometry: from the end of the current segment, the
#' walk continues onto the nearest segment within `tol` metres (joining it
#' part-way along, as at a confluence), until no segment is close enough.
#' Assumes lines are digitised in the direction of flow, as in NHDPlus,
#' HydroRIVERS and most stream networks.
#'
#' @param net Output of [network_geometry()].
#' @param start_id `.fpz_id` of the starting segment.
#' @return Data frame with `.fpz_id`, `from_km`, `to_km`, `mid_km`, `piece`.
trace_downstream <- function(net, start_id, tol = 100) {
  cur <- match(start_id, net$ids)
  if (is.na(cur)) stop("The starting segment is not part of the network.", call. = FALSE)
  n <- length(net$ids)
  visited <- logical(n)
  ids <- integer()
  from <- numeric()
  to <- numeric()
  pos <- 0
  entry <- 0
  repeat {
    visited[cur] <- TRUE
    run <- max(0, net$len[cur] - entry)
    ids <- c(ids, net$ids[cur])
    from <- c(from, pos)
    to <- c(to, pos + run)
    pos <- pos + run

    m <- net$coords[[cur]]
    end <- m[nrow(m), 1:2]
    cand <- which(!visited &
                    net$xmin - tol <= end[1] & net$xmax + tol >= end[1] &
                    net$ymin - tol <= end[2] & net$ymax + tol >= end[2])
    if (length(cand) == 0) break
    hits <- vapply(cand, function(j) nearest_on_line(net$coords[[j]], end),
                   c(dist = 0, along = 0))
    # Ignore lines that end here too (the other tributary at a confluence).
    ends_here <- hits["along", ] >= net$len[cand] - 1
    hits["dist", ends_here] <- Inf
    best <- which.min(hits["dist", ])
    if (!is.finite(hits["dist", best]) || hits["dist", best] > tol) break
    cur <- cand[best]
    entry <- hits["along", best]
  }
  out <- data.frame(.fpz_id = ids, from_km = from / 1000, to_km = to / 1000, piece = 1L)
  out$mid_km <- (out$from_km + out$to_km) / 2
  out
}

#' Order the segments of one river from source to outlet.
#'
#' Segments are chained where one segment's end point meets the next one's
#' start point (within `tol` metres). Pieces that do not touch are placed in
#' order of decreasing elevation, and the straight-line gap between them is
#' added to the distance.
#'
#' @param x sf lines for a single river, with `.fpz_id` and (ideally) `ELE`.
#' @return Data frame with `.fpz_id`, `from_km`, `to_km`, `mid_km`, `piece`.
river_profile <- function(x, tol = 250) {
  x <- to_metres(x)
  # One geometry type, so st_coordinates() always has the same columns.
  x <- sf::st_cast(x, "MULTILINESTRING")
  n <- nrow(x)
  len <- as.numeric(sf::st_length(x))

  ends <- line_endpoints(x)
  start <- ends$start
  end <- ends$end

  # For each segment, the segment whose start is closest to its end.
  nxt <- rep(NA_integer_, n)
  for (i in seq_len(n)) {
    dd <- sqrt((start[, 1] - end[i, 1])^2 + (start[, 2] - end[i, 2])^2)
    dd[i] <- Inf
    j <- which.min(dd)
    if (length(j) && dd[j] <= tol) nxt[i] <- j
  }
  # A segment can follow only one other segment.
  nxt[duplicated(nxt) & !is.na(nxt)] <- NA_integer_

  heads <- setdiff(seq_len(n), nxt)
  used <- logical(n)
  pieces <- list()
  walk <- function(h) {
    path <- h
    used[h] <<- TRUE
    while (!is.na(nxt[path[length(path)]]) && !used[nxt[path[length(path)]]]) {
      path <- c(path, nxt[path[length(path)]])
      used[path[length(path)]] <<- TRUE
    }
    path
  }
  for (h in heads) pieces[[length(pieces) + 1]] <- walk(h)
  while (any(!used)) pieces[[length(pieces) + 1]] <- walk(which(!used)[1])

  # Order pieces from highest to lowest.
  ele <- if ("ELE" %in% names(x)) x$ELE else rep(NA_real_, n)
  top <- vapply(pieces, function(p) {
    e <- ele[p[1]]
    if (is.na(e)) -Inf else e
  }, numeric(1))
  pieces <- pieces[order(-top)]

  rows <- vector("list", length(pieces))
  pos <- 0
  prev_end <- NULL
  for (pi in seq_along(pieces)) {
    p <- pieces[[pi]]
    if (!is.null(prev_end)) {
      pos <- pos + sqrt(sum((start[p[1], ] - prev_end)^2))
    }
    from <- pos + c(0, cumsum(len[p]))[seq_along(p)]
    to <- from + len[p]
    pos <- to[length(to)]
    prev_end <- end[p[length(p)], ]
    rows[[pi]] <- data.frame(.fpz_id = x$.fpz_id[p], from_km = from / 1000,
                             to_km = to / 1000, piece = pi)
  }
  out <- do.call(rbind, rows)
  out$mid_km <- (out$from_km + out$to_km) / 2
  out
}

#' First and last coordinate of each line feature.
line_endpoints <- function(x) {
  co <- sf::st_coordinates(x)
  feat_col <- utils::tail(grep("^L[0-9]$", colnames(co), value = TRUE), 1)
  feat <- co[, feat_col]
  first <- !duplicated(feat)
  last <- !duplicated(feat, fromLast = TRUE)
  list(
    start = co[first, c("X", "Y"), drop = FALSE][order(feat[first]), , drop = FALSE],
    end = co[last, c("X", "Y"), drop = FALSE][order(feat[last]), , drop = FALSE]
  )
}
