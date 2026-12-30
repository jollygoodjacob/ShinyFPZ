# FPZ classification: Gower distance + hierarchical clustering -------------

# Linkage methods offered in step 3 (value = label).
LINKAGES <- c(ward = "Ward", flexible = "Flexible UPGMA")

# Beta of flexible UPGMA. Small negative values recover groups best (Belbin,
# Faith & Milligan 1992, doi:10.1207/s15327906mbr2703_6).
FLEXIBLE_BETA <- -0.1

linkage_detail <- function(linkage) {
  switch(linkage,
         ward = "Ward (ward.D2)",
         flexible = sprintf("Flexible UPGMA (beta = %s)", FLEXIBLE_BETA),
         stop("Unknown linkage: ", linkage, call. = FALSE))
}

#' Build the table of variables to cluster.
#'
#' @param x sf object from [read_openres()].
#' @param vars Numeric variables to use.
#' @param geo_var Categorical (geology) variable, or "" / NULL for none.
#' @param drop_na Drop segments with any missing value in the chosen variables.
#' @param exclude_field,exclude_values Leave out segments whose `exclude_field`
#'   is one of `exclude_values` (e.g. NHD "Artificial Path" flowlines).
#' @return A list with `X` (data frame used for clustering), `ids` (`.fpz_id`
#'   of the rows kept) and counts of rows left out.
prepare_fpz_data <- function(x, vars, geo_var = NULL, drop_na = TRUE,
                             exclude_field = NULL, exclude_values = NULL) {
  df <- sf::st_drop_geometry(x)
  has_geo <- !is.null(geo_var) && nzchar(geo_var) && geo_var %in% names(df)

  vars <- intersect(vars, names(df))
  if (has_geo) vars <- setdiff(vars, geo_var)
  if (length(vars) + has_geo < 2) {
    stop("Choose at least two variables.", call. = FALSE)
  }

  keep <- rep(TRUE, nrow(df))
  n_excluded <- 0L
  if (!is.null(exclude_field) && nzchar(exclude_field) && exclude_field %in% names(df) &&
      length(exclude_values) > 0) {
    out <- as.character(df[[exclude_field]]) %in% exclude_values
    n_excluded <- sum(out & keep)
    keep <- keep & !out
  }

  X <- df[, c(vars, if (has_geo) geo_var), drop = FALSE]
  if (has_geo) X[[geo_var]] <- factor(X[[geo_var]])

  n_missing <- 0L
  if (isTRUE(drop_na)) {
    incomplete <- !stats::complete.cases(X)
    n_missing <- sum(incomplete & keep)
    keep <- keep & !incomplete
  }

  X <- X[keep, , drop = FALSE]
  if (has_geo) X[[geo_var]] <- droplevels(X[[geo_var]])
  rownames(X) <- NULL

  # Variables with no spread carry no information (and break Gower scaling).
  constant <- vapply(X, function(v) length(unique(stats::na.omit(v))) < 2, logical(1))
  dropped_constant <- names(X)[constant]
  X <- X[, !constant, drop = FALSE]

  if (ncol(X) < 2) stop("Fewer than two variables vary across the segments.", call. = FALSE)
  if (nrow(X) < 3) stop("Fewer than three segments are left after filtering.", call. = FALSE)
  if (nrow(X) > MAX_SEGMENTS) {
    stop(sprintf(paste(
      "%s segments is more than ShinyFPZ can cluster in memory (limit %s).",
      "Try a coarser segment spacing in OpenRES, or split the network."),
      format(nrow(X), big.mark = ","), format(MAX_SEGMENTS, big.mark = ",")), call. = FALSE)
  }

  list(
    X = X,
    ids = df$.fpz_id[keep],
    geo_var = if (has_geo && geo_var %in% names(X)) geo_var else NULL,
    n_total = nrow(df),
    n_missing = n_missing,
    n_excluded = n_excluded,
    exclude_field = exclude_field,
    dropped_constant = dropped_constant
  )
}

#' Wording for the mean silhouette width.
#'
#' These limits are ShinyFPZ's own. They are lower than the general rule of
#' thumb of Kaufman & Rousseeuw (1990: 0.70, 0.50, 0.25).
separation_label <- function(s) {
  if (s > 0.5) "Strong separation" else
    if (s > 0.25) "Reasonable separation" else
      if (s > 0.1) "Weak separation" else "No substantial clusters"
}

#' Distance matrix, tree and silhouette curve.
#'
#' Gower distance already rescales each numeric variable by its range, so no
#' separate min-max scaling is applied.
#'
#' @param prep Output of [prepare_fpz_data()].
#' @param k_range Range of k for the silhouette curve.
#' @param progress Optional function(value, detail) for progress updates.
#' @param geo_weight Weight of the categorical variable (numeric variables
#'   have weight 1). 1 is Gower's unweighted coefficient.
#' @param linkage "ward" or "flexible" (see `LINKAGES`).
run_fpz_base <- function(prep, k_range = c(2, 12), progress = NULL, geo_weight = 1,
                         linkage = "ward") {
  step <- function(v, d) if (is.function(progress)) progress(v, d)
  if (identical(linkage, "flexible") && nrow(prep$X) > MAX_SEGMENTS_FLEXIBLE) {
    stop(sprintf("Flexible UPGMA runs on up to %s segments. Use Ward for larger networks.",
                 format(MAX_SEGMENTS_FLEXIBLE, big.mark = ",")), call. = FALSE)
  }

  step(0.05, "Computing Gower distances")
  weights <- variable_weights(prep, geo_weight)
  d <- gower_dist(prep$X, weights)

  step(0.35, sprintf("Building %s tree", LINKAGES[[linkage]]))
  hc <- build_tree(d, linkage)

  n <- nrow(prep$X)
  ks <- seq(max(2, k_range[1]), min(k_range[2], n - 1))
  sil_avg <- numeric(length(ks))
  for (i in seq_along(ks)) {
    step(0.45 + 0.5 * i / length(ks), sprintf("Silhouette for k = %d", ks[i]))
    cl <- stats::cutree(hc, k = ks[i])
    sil_avg[i] <- mean(cluster::silhouette(cl, d)[, "sil_width"])
  }
  sil_df <- data.frame(k = ks, avg_sil = sil_avg, explained = explained_by_k(hc, ks, d, linkage))

  list(
    d = d,
    hc = hc,
    sil_df = sil_df,
    best_k = ks[which.max(sil_avg)],
    n = n,
    weights = weights,
    linkage = linkage,
    ranks = distance_ranks(d, hc$order)
  )
}

gower_dist <- function(X, weights = rep(1, ncol(X))) {
  # daisy() warns about 0/1 variables, which Gower handles as intended here.
  suppressWarnings(cluster::daisy(X, metric = "gower", weights = weights))
}

build_tree <- function(d, linkage = "ward") {
  switch(linkage, ward = ward_tree(d), flexible = flexible_tree(d),
         stop("Unknown linkage: ", linkage, call. = FALSE))
}

ward_tree <- function(d) {
  if (requireNamespace("fastcluster", quietly = TRUE)) {
    fastcluster::hclust(d, method = "ward.D2")
  } else {
    stats::hclust(d, method = "ward.D2")
  }
}

#' Flexible UPGMA tree (Belbin, Faith & Milligan 1992).
#'
#' When clusters i and j merge, the distance from their union to cluster k is
#' (1 - beta) * (n_i * d_ik + n_j * d_jk) / (n_i + n_j) + beta * d_ij.
#'
#' The closest pair is merged at every step, as in
#' cluster::agnes(method = "gaverage"), which gives the same tree but takes
#' minutes at 5,000 segments. This version remembers each cluster's nearest
#' neighbour: with beta <= 0 a merge never brings the union closer to k than
#' its nearer part was, so only clusters that pointed at i or j need a new
#' search. (Nearest-neighbour chains would be faster still but are not exact
#' here, because with beta != 0 the result depends on the order of merges.)
flexible_tree <- function(d, beta = FLEXIBLE_BETA) {
  stopifnot(beta <= 0)
  labels <- attr(d, "Labels")
  D <- as.matrix(d)
  dimnames(D) <- NULL
  n <- nrow(D)
  diag(D) <- Inf
  size <- rep(1, n)
  nearest <- integer(n)
  nearest_d <- numeric(n)
  for (r in seq_len(n)) {
    nearest[r] <- which.min(D[, r])
    nearest_d[r] <- D[nearest[r], r]
  }
  a <- b <- integer(n - 1)
  height <- numeric(n - 1)

  for (m in seq_len(n - 1)) {
    i <- which.min(nearest_d)
    j <- nearest[i]
    dij <- D[j, i]
    new <- (1 - beta) * (size[i] * D[, i] + size[j] * D[, j]) / (size[i] + size[j]) + beta * dij
    new[c(i, j)] <- Inf
    D[, j] <- new
    D[j, ] <- new
    D[, i] <- Inf
    D[i, ] <- Inf
    size[j] <- size[i] + size[j]
    a[m] <- i
    b[m] <- j
    height[m] <- dij

    # `i` is merged away; its row is all Inf from now on.
    nearest[i] <- 0L
    nearest_d[i] <- Inf
    for (r in unique(c(j, which(nearest == i | nearest == j)))) {
      nearest[r] <- which.min(D[, r])[1]
      nearest_d[r] <- D[nearest[r], r]
    }
  }
  # Heights never fall, except by rounding error on ties.
  as_hclust(a, b, cummax(height), labels)
}

#' Turn a list of merges (by row number) into an "hclust" object.
as_hclust <- function(a, b, height, labels = NULL) {
  n <- length(a) + 1
  o <- order(height, seq_along(height))
  merge <- matrix(0L, n - 1, 2)
  current <- -seq_len(n)     # hclust code of the cluster now held in each row
  members <- vector("list", n - 1)
  get <- function(code) if (code < 0) -code else members[[code]]
  for (s in seq_len(n - 1)) {
    m <- o[s]
    pair <- sort(c(current[a[m]], current[b[m]]))
    merge[s, ] <- as.integer(pair)
    members[[s]] <- c(get(pair[1]), get(pair[2]))
    if (pair[1] > 0) members[pair[1]] <- list(NULL)
    if (pair[2] > 0) members[pair[2]] <- list(NULL)
    current[b[m]] <- s
  }
  structure(list(merge = merge, height = height[o], order = as.integer(members[[n - 1]]),
                 labels = labels, method = "flexible UPGMA", dist.method = "gower"),
            class = "hclust")
}

variable_weights <- function(prep, geo_weight = 1) {
  w <- rep(1, ncol(prep$X))
  if (!is.null(prep$geo_var)) w[names(prep$X) == prep$geo_var] <- geo_weight
  if (sum(w > 0) < 2) stop("Choose at least two variables with a weight above 0.", call. = FALSE)
  stats::setNames(w, names(prep$X))
}

#' Cut the tree into FPZs.
#'
#' FPZs are numbered from highest to lowest median elevation when ELE is
#' available (so FPZ 1 sits highest in the network), otherwise by size.
#'
#' @param base Output of [run_fpz_base()].
#' @param method "k" (fixed number of FPZs) or "height" (cut the tree).
#' @param k Number of FPZs when method = "k".
#' @param cut_prop Proportion of the maximum tree height when method = "height".
#' @param order_by Optional numeric vector (same rows as the clustered data).
cut_fpz <- function(base, method = "k", k = 5, cut_prop = 0.2, order_by = NULL) {
  hc <- base$hc
  cl <- if (identical(method, "height")) {
    stats::cutree(hc, h = cut_prop * max(hc$height))
  } else {
    stats::cutree(hc, k = k)
  }
  k_out <- length(unique(cl))
  if (k_out < 2) {
    stop("This cut gives a single FPZ. Lower the cut height.", call. = FALSE)
  }

  # Renumber the clusters in a meaningful order.
  score <- if (!is.null(order_by) && any(!is.na(order_by))) {
    -tapply(order_by, cl, stats::median, na.rm = TRUE)
  } else {
    stats::setNames(-tabulate(cl), seq_len(max(cl)))
  }
  new_id <- rank(score, ties.method = "first")
  fpz <- as.integer(new_id[as.character(cl)])

  sil <- cluster::silhouette(fpz, base$d)

  list(
    fpz = fpz,
    k = k_out,
    sil_width = as.numeric(sil[, "sil_width"]),
    avg_sil = mean(sil[, "sil_width"]),
    height = if (identical(method, "height")) cut_prop * max(hc$height) else NULL
  )
}

#' Per-FPZ summary table.
fpz_summary <- function(fpz, sil_width, labels) {
  k <- length(labels)
  n <- tabulate(fpz, nbins = k)
  data.frame(
    FPZ = seq_len(k),
    name = labels,
    segments = n,
    share = n / sum(n),
    mean_silhouette = as.numeric(tapply(sil_width, factor(fpz, levels = seq_len(k)), mean)),
    borderline = as.integer(tapply(sil_width < 0, factor(fpz, levels = seq_len(k)), sum)),
    stringsAsFactors = FALSE
  )
}
