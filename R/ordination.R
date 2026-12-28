# Ordination for the biplot ------------------------------------------------

#' FAMD (numeric + categorical) or PCA (numeric only) of the clustered data.
#'
#' FAMD treats geology as categories instead of turning the classes into
#' arbitrary numeric codes.
#'
#' @param X Data frame from [prepare_fpz_data()].
#' @return A list with `ind` (segment coordinates), `arrows` (numeric variables,
#'   scaled to the segment cloud), `cats` (category points), `pct` (variance
#'   shown by the two axes) and `method`.
run_ordination <- function(X) {
  X <- impute_for_ordination(X)
  is_cat <- vapply(X, is.factor, logical(1))
  use_famd <- any(is_cat) && sum(!is_cat) >= 1

  if (use_famd) {
    res <- FactoMineR::FAMD(X, ncp = 5, graph = FALSE)
    var_coord <- res$quanti.var$coord
    cats <- as.data.frame(res$quali.var$coord[, 1:2, drop = FALSE])
    cats$label <- rownames(res$quali.var$coord)
  } else {
    res <- FactoMineR::PCA(X[, !is_cat, drop = FALSE], ncp = 5, scale.unit = TRUE, graph = FALSE)
    var_coord <- res$var$coord
    cats <- data.frame(Dim.1 = numeric(), Dim.2 = numeric(), label = character())
  }

  ind <- as.data.frame(res$ind$coord[, 1:2, drop = FALSE])
  names(ind) <- c("Dim.1", "Dim.2")
  names(cats)[1:2] <- c("Dim.1", "Dim.2")

  arrows <- as.data.frame(var_coord[, 1:2, drop = FALSE])
  names(arrows) <- c("Dim.1", "Dim.2")
  arrows$label <- rownames(var_coord)

  # Scale the arrows so they reach most of the way across the segment cloud.
  reach <- function(v) max(abs(v), na.rm = TRUE)
  ratios <- c(reach(ind$Dim.1) / reach(arrows$Dim.1), reach(ind$Dim.2) / reach(arrows$Dim.2))
  ratios <- ratios[is.finite(ratios) & ratios > 0]
  s <- if (length(ratios)) 0.8 * min(ratios) else 1
  arrows$Dim.1 <- arrows$Dim.1 * s
  arrows$Dim.2 <- arrows$Dim.2 * s

  pct <- res$eig[1:2, 2]

  list(ind = ind, arrows = arrows, cats = cats, pct = round(pct, 1),
       method = if (use_famd) "FAMD" else "PCA")
}

impute_for_ordination <- function(X) {
  for (col in names(X)) {
    v <- X[[col]]
    if (is.numeric(v) && anyNA(v)) {
      v[is.na(v)] <- stats::median(v, na.rm = TRUE)
    } else if (is.factor(v) && anyNA(v)) {
      levels(v) <- c(levels(v), "Missing")
      v[is.na(v)] <- "Missing"
    }
    X[[col]] <- v
  }
  X
}
