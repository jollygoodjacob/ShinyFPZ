# How well supported are the FPZs? -------------------------------------------

#' Share of the total dissimilarity explained by k groups.
#'
#' 1 - (within-group / total sum of squared Gower distances), the same
#' quantity as R2 in PERMANOVA. Ward's merge heights already hold it: each
#' merge adds height^2 / 2 to the within-group sum of squares. Other linkages
#' need the distances.
explained_by_k <- function(hc, ks, d = NULL, linkage = "ward") {
  if (!identical(linkage, "ward")) return(explained_from_distances(hc, ks, d))
  h2 <- sort(hc$height^2)
  if (sum(h2) == 0) return(rep(NA_real_, length(ks)))
  n <- length(h2) + 1
  vapply(ks, function(k) 1 - sum(h2[seq_len(n - k)]) / sum(h2), numeric(1))
}

explained_from_distances <- function(hc, ks, d) {
  # Sums of squared distances between the groups of the finest cut; coarser
  # cuts only join these groups.
  finest <- stats::cutree(hc, k = max(ks))
  n <- length(finest)
  g <- max(finest)
  sums <- matrix(0, g, g)
  d <- as.numeric(d)  # subsetting a "dist" object is slow
  end <- 0
  for (j in seq_len(n - 1)) {
    part <- rowsum(d[end + seq_len(n - j)]^2, finest[(j + 1):n])
    rows <- as.integer(rownames(part))
    sums[rows, finest[j]] <- sums[rows, finest[j]] + part[, 1]
    end <- end + n - j
  }
  total <- sum(sums) / n
  if (total == 0) return(rep(NA_real_, length(ks)))
  first <- match(seq_len(g), finest)
  vapply(ks, function(k) {
    cl <- stats::cutree(hc, k = k)
    joined <- cl[first]
    within <- vapply(seq_len(k), function(q) sum(sums[joined == q, joined == q]), numeric(1))
    1 - sum(within / tabulate(cl, k)) / total
  }, numeric(1))
}

#' Ranked distances for ANOSIM.
#'
#' Large networks use an even sample along the dendrogram order (so every
#' branch is represented), because ranking every pair needs too much memory.
distance_ranks <- function(d, tree_order, max_n = 2000) {
  n <- attr(d, "Size")
  idx <- if (n > max_n) {
    sort(tree_order[unique(round(seq(1, n, length.out = max_n)))])
  } else seq_len(n)
  m <- length(idx)
  a <- rep(seq_len(m - 1), times = (m - 1):1)
  b <- sequence((m - 1):1) + a
  i <- as.numeric(idx[a])
  j <- as.numeric(idx[b])
  r <- rank(as.numeric(d)[n * (i - 1) - i * (i - 1) / 2 + j - i])
  list(i = idx[a], j = idx[b], rank = r, sampled = n > max_n)
}

#' ANOSIM R: 1 when every within-FPZ distance is smaller than every distance
#' between FPZs, about 0 when FPZs are no more alike than random groups.
#'
#' No p-value is given: the FPZs come from the same distances, so a
#' permutation test would always look significant.
anosim_r <- function(ranks, fpz) {
  within <- fpz[ranks$i] == fpz[ranks$j]
  if (!any(within) || all(within)) return(NA_real_)
  (mean(ranks$rank[!within]) - mean(ranks$rank[within])) / (length(ranks$rank) / 2)
}

#' Average Gower difference of each variable between and within FPZs.
#'
#' As in SIMPER, the overall dissimilarity is split into one part per
#' variable. `between` and `within` are on Gower's 0-1 scale before
#' weighting; `share` is the variable's percentage of the average weighted
#' dissimilarity between FPZs.
variable_separation <- function(X, fpz, weights = rep(1, ncol(X))) {
  pair_sum <- function(v) {
    v <- v[!is.na(v)]
    n <- length(v)
    if (n < 2) return(c(0, 0))
    s <- if (is.numeric(v)) sum((2 * seq_len(n) - n - 1) * sort(v)) else
      (n^2 - sum(as.numeric(table(v))^2)) / 2
    c(s, n * (n - 1) / 2)
  }
  rows <- lapply(names(X), function(col) {
    v <- X[[col]]
    if (is.numeric(v)) v <- v / diff(range(v, na.rm = TRUE))
    all_pairs <- pair_sum(v)
    in_groups <- rowSums(vapply(split(v, fpz), pair_sum, numeric(2)))
    data.frame(variable = col,
               between = (all_pairs[1] - in_groups[1]) / max(1, all_pairs[2] - in_groups[2]),
               within = in_groups[1] / max(1, in_groups[2]), stringsAsFactors = FALSE)
  })
  out <- do.call(rbind, rows)
  part <- out$between * weights
  out$share <- 100 * part / sum(part)
  out[order(-(out$between - out$within)), ]
}

# Stability -------------------------------------------------------------------

MAX_STABILITY_SEGMENTS <- 5000

#' Classify repeated subsamples of the network.
#'
#' Each round keeps a random 90% of the segments and repeats the whole
#' classification (range scaling, distances and tree).
#'
#' @return A list with the rows used in each round and their FPZs for each k.
run_stability <- function(X, weights, ks, reps = 30, share = 0.9, seed = 1, progress = NULL,
                          linkage = "ward") {
  had_seed <- exists(".Random.seed", envir = globalenv(), inherits = FALSE)
  if (had_seed) old_seed <- get(".Random.seed", envir = globalenv())
  on.exit(if (had_seed) assign(".Random.seed", old_seed, envir = globalenv()))
  set.seed(seed)
  n <- nrow(X)
  size <- max(3, round(share * n))
  ks <- ks[ks < size]
  rounds <- lapply(seq_len(reps), function(b) {
    if (is.function(progress)) progress(b / reps, sprintf("Subsample %d of %d", b, reps))
    rows <- sort(sample.int(n, size))
    sub <- droplevels(X[rows, , drop = FALSE])
    # A variable can lose all its variation in a subsample.
    ok <- vapply(sub, function(v) length(unique(stats::na.omit(v))) > 1, logical(1))
    cl <- stats::cutree(build_tree(gower_dist(sub[, ok, drop = FALSE], weights[ok]), linkage), k = ks)
    list(rows = rows, cl = matrix(cl, ncol = length(ks)))
  })
  list(ks = ks, rounds = rounds, reps = reps, share = share)
}

#' Agreement between two classifications: 1 = identical, about 0 = chance.
adjusted_rand <- function(a, b) {
  tab <- table(a, b)
  pairs <- function(x) sum(choose(x, 2))
  expected <- pairs(rowSums(tab)) * pairs(colSums(tab)) / choose(sum(tab), 2)
  highest <- (pairs(rowSums(tab)) + pairs(colSums(tab))) / 2
  if (highest == expected) return(1)
  (pairs(tab) - expected) / (highest - expected)
}

#' Median (and quartiles) of the adjusted Rand index for each k.
stability_by_k <- function(stab, hc) {
  full <- matrix(stats::cutree(hc, k = stab$ks), ncol = length(stab$ks))
  do.call(rbind, lapply(seq_along(stab$ks), function(i) {
    a <- vapply(stab$rounds, function(r) adjusted_rand(full[r$rows, i], r$cl[, i]), numeric(1))
    q <- stats::quantile(a, c(0.25, 0.5, 0.75), names = FALSE)
    data.frame(k = stab$ks[i], low = q[1], median = q[2], high = q[3])
  }))
}

#' Mean Jaccard similarity between each FPZ and its best match in each round.
stability_by_fpz <- function(stab, fpz, k) {
  i <- match(k, stab$ks)
  if (is.na(i)) return(NULL)
  jac <- vapply(stab$rounds, function(r) {
    tab <- table(factor(fpz[r$rows], levels = seq_len(k)), r$cl[, i])
    union <- outer(rowSums(tab), colSums(tab), "+") - tab
    ifelse(rowSums(tab) == 0, NA_real_, apply(tab / union, 1, max))
  }, numeric(k))
  rowMeans(matrix(jac, nrow = k), na.rm = TRUE)
}
