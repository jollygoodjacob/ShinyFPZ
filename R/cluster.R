# FPZ classification: Gower distance + Ward hierarchical clustering --------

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

#' Distance matrix, Ward tree and silhouette curve.
#'
#' Gower distance already rescales each numeric variable by its range, so no
#' separate min-max scaling is applied.
#'
#' @param prep Output of [prepare_fpz_data()].
#' @param k_range Range of k for the silhouette curve.
#' @param progress Optional function(value, detail) for progress updates.
run_fpz_base <- function(prep, k_range = c(2, 12), progress = NULL) {
  step <- function(v, d) if (is.function(progress)) progress(v, d)

  step(0.05, "Computing Gower distances")
  d <- cluster::daisy(prep$X, metric = "gower")

  step(0.35, "Building Ward tree")
  hc <- if (requireNamespace("fastcluster", quietly = TRUE)) {
    fastcluster::hclust(d, method = "ward.D2")
  } else {
    stats::hclust(d, method = "ward.D2")
  }

  n <- nrow(prep$X)
  ks <- seq(max(2, k_range[1]), min(k_range[2], n - 1))
  sil_avg <- numeric(length(ks))
  for (i in seq_along(ks)) {
    step(0.45 + 0.5 * i / length(ks), sprintf("Silhouette for k = %d", ks[i]))
    cl <- stats::cutree(hc, k = ks[i])
    sil_avg[i] <- mean(cluster::silhouette(cl, d)[, "sil_width"])
  }
  sil_df <- data.frame(k = ks, avg_sil = sil_avg)

  list(
    d = d,
    hc = hc,
    sil_df = sil_df,
    best_k = ks[which.max(sil_avg)],
    n = n
  )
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
    poorly_fit = as.integer(tapply(sil_width < 0, factor(fpz, levels = seq_len(k)), sum)),
    stringsAsFactors = FALSE
  )
}
