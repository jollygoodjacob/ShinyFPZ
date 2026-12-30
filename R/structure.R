# How FPZs are arranged along the network -----------------------------------

# Column headings of the structure table, with their hover text.
STRUCTURE_COLUMNS <- c(
  "Total length (km)" = "Length of all segments in this FPZ.",
  "Share of network" = "This FPZ's length as a percentage of the classified network.",
  "Patches" = "Number of patches: groups of touching segments with the same FPZ. A patch can branch up tributaries.",
  "Mean patch (km)" = "Average patch length: total length divided by the number of patches.",
  "Longest patch (km)" = "Length of the largest patch, adding up all its branches. It is not the length of a single flow path.",
  "Patch diversity (H')" = "Shannon diversity of patch lengths. Higher with more patches and more equal lengths; 0 for a single patch.",
  "Patch evenness" = "H' divided by its maximum, ln(patches). 1 = all patches are the same length; low = a few long patches hold most of the length. Undefined for a single patch."
)
STRUCTURE_NETWORK_TIP <- paste(
  "How evenly the network's length is divided among the FPZs.",
  "H' is Shannon diversity of the FPZs' total lengths; evenness is H' divided by ln(number of FPZs).")

#' Lengths of the segments and which of them touch.
#'
#' @return A list with `ids`, `km` (NULL for points) and `pairs` (two-column
#'   matrix of row numbers of touching segments).
network_links <- function(x, geom = "line") {
  if (geom != "line") return(list(ids = x$.fpz_id, km = NULL, pairs = matrix(integer(), ncol = 2)))
  m <- to_metres(x)
  hits <- sf::st_intersects(m)
  i <- rep(seq_along(hits), lengths(hits))
  j <- unlist(hits)
  keep <- i < j
  list(ids = x$.fpz_id, km = as.numeric(sf::st_length(m)) / 1000,
       pairs = cbind(i[keep], j[keep]))
}

#' Connected groups of rows (union-find).
connected_groups <- function(n, pairs) {
  parent <- seq_len(n)
  root <- function(i) {
    while (parent[i] != i) {
      parent[i] <<- parent[parent[i]]
      i <- parent[i]
    }
    i
  }
  for (r in seq_len(nrow(pairs))) {
    a <- root(pairs[r, 1])
    b <- root(pairs[r, 2])
    if (a != b) parent[max(a, b)] <- min(a, b)
  }
  vapply(seq_len(n), root, numeric(1))
}

#' Shannon diversity and its evenness (H' / ln S).
shannon <- function(x) {
  p <- x[x > 0] / sum(x)
  h <- -sum(p * log(p))
  c(H = h, evenness = if (length(p) > 1) h / log(length(p)) else NA_real_)
}

#' Patches, lengths and neighbours of each FPZ.
#'
#' A patch is a set of touching segments of the same FPZ.
#'
#' @param links Output of [network_links()].
#' @param ids,fpz `.fpz_id` and FPZ of the classified segments.
#' @return A list with `table` (one row per FPZ), `patches` (one row per
#'   patch), `contacts` (k x k matrix of touching segment pairs) and `network`
#'   (diversity of FPZs by length).
fpz_structure <- function(links, ids, fpz, labels) {
  k <- length(labels)
  g <- fpz[match(links$ids, ids)]
  if (is.null(links$km)) return(NULL)

  p <- links$pairs
  p <- p[!is.na(g[p[, 1]]) & !is.na(g[p[, 2]]), , drop = FALSE]
  same <- g[p[, 1]] == g[p[, 2]]
  group <- connected_groups(length(g), p[same, , drop = FALSE])

  on <- !is.na(g)
  patches <- stats::aggregate(list(km = links$km[on], segments = rep(1L, sum(on))),
                              by = list(patch = group[on], FPZ = g[on]), FUN = sum)
  by_fpz <- split(patches$km, factor(patches$FPZ, levels = seq_len(k)))
  len <- vapply(by_fpz, sum, numeric(1))
  div <- vapply(by_fpz, shannon, numeric(2))

  contacts <- matrix(0L, k, k)
  if (any(!same)) {
    a <- pmin(g[p[!same, 1]], g[p[!same, 2]])
    b <- pmax(g[p[!same, 1]], g[p[!same, 2]])
    contacts <- unclass(table(factor(a, levels = seq_len(k)), factor(b, levels = seq_len(k))))
    contacts <- contacts + t(contacts)
  }
  dimnames(contacts) <- NULL

  list(
    table = data.frame(
      FPZ = seq_len(k), name = labels, length_km = unname(len), length_share = unname(len / sum(len)),
      patches = unname(lengths(by_fpz)),
      mean_patch_km = unname(vapply(by_fpz, mean, numeric(1))),
      longest_patch_km = unname(vapply(by_fpz, max, numeric(1))),
      patch_diversity = unname(div["H", ]), patch_evenness = unname(div["evenness", ]),
      stringsAsFactors = FALSE),
    patches = patches[order(patches$FPZ, -patches$km), c("FPZ", "km", "segments")],
    contacts = contacts,
    network = c(richness = k, shannon(len), patches = nrow(patches), km = sum(len),
                contacts = sum(contacts) / 2)
  )
}

# Suggested names ---------------------------------------------------------------

# Mean VW / VBW (RAT) of the named FPZs in the Kanawha River basin (Collins
# et al. 2018, doi:10.1002/ecs2.2481): 2.3 lowland alluvial, 5.9 open-valley
# upland, 7.4 to 8.5 constrained and high-energy zones. The cuts sit midway
# between these groups. They come from one basin, so treat them as a guide.
RAT_FLOODPLAIN  <- 4.1  # at or below: the valley bottom fills much of the valley
RAT_CONSTRAINED <- 6.6  # above: the valley bottom is a narrow strip

#' Starting names from landscape position and valley form.
#'
#' Position: "Upland" if the FPZ's median elevation is above the network
#' median, otherwise "Lowland".
#' Valley form, from the median ratio of valley width to valley bottom width:
#' "floodplain", "open valley" or "constrained".
#' FPZs that still share a name are told apart by width: valley width (VW) for
#' constrained FPZs, valley bottom width (VBW) for the others.
suggest_names <- function(X, fpz, k) {
  med <- function(v) as.numeric(tapply(v, factor(fpz, levels = seq_len(k)), stats::median, na.rm = TRUE))
  has <- function(...) all(c(...) %in% names(X))

  position <- if (has("ELE")) {
    ifelse(med(X$ELE) > stats::median(X$ELE, na.rm = TRUE), "Upland", "Lowland")
  } else rep("", k)

  ratio <- if (has("RAT")) med(X$RAT) else if (has("VW", "VBW")) med(X$VW / X$VBW)
  form <- if (is.null(ratio)) rep("", k) else
    ifelse(ratio > RAT_CONSTRAINED, "constrained",
           ifelse(ratio > RAT_FLOODPLAIN, "open valley", "floodplain"))

  out <- trimws(paste(position, form))
  out[out == ""] <- paste("FPZ", which(out == ""))
  substr(out, 1, 1) <- toupper(substr(out, 1, 1))

  for (nm in unique(out[duplicated(out)])) {
    i <- which(out == nm)
    width <- if (grepl("constrained", nm, ignore.case = TRUE)) c(VW = "valley") else c(VBW = "bottom")
    if (length(i) > 3 || !has(names(width))) next  # numbered below
    level <- if (length(i) == 2) c("narrow", "wide") else c("narrow", "mid-width", "wide")
    w <- med(X[[names(width)]])[i]
    out[i] <- sprintf("%s, %s %s", nm, level[rank(w, ties.method = "first")], width)
  }
  # More than three alike: number them from high to low elevation (FPZ order).
  for (nm in unique(out[duplicated(out)])) out[out == nm] <- paste(nm, seq_len(sum(out == nm)))
  out
}
