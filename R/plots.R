# Plots ----------------------------------------------------------------------
# Every plot takes `labels` (FPZ names in FPZ order) and `colors` (same order).

fpz_factor <- function(fpz, labels) factor(labels[fpz], levels = labels)
named_colors <- function(labels, colors) stats::setNames(colors, labels)

plot_silhouette_curve <- function(sil_df, k_sel = NULL) {
  p <- ggplot2::ggplot(sil_df, ggplot2::aes(k, avg_sil)) +
    ggplot2::geom_line(colour = "#2C5C9A", linewidth = 1) +
    ggplot2::geom_point(colour = "#2C5C9A", fill = "white", shape = 21, size = 2.8, stroke = 1.2)
  if (!is.null(k_sel) && k_sel %in% sil_df$k) {
    sel <- sil_df[sil_df$k == k_sel, ]
    p <- p +
      ggplot2::geom_vline(xintercept = k_sel, linetype = "dashed", colour = APP_COLORS$navy) +
      ggplot2::geom_point(data = sel, colour = APP_COLORS$navy, size = 4.5) +
      ggplot2::geom_text(data = sel, ggplot2::aes(label = sprintf("k = %d  ·  %.2f", k, avg_sil)),
                         hjust = -0.1, vjust = -0.8, colour = APP_COLORS$navy,
                         fontface = "bold", size = 3.8)
  }
  p +
    ggplot2::scale_x_continuous(breaks = sil_df$k, expand = ggplot2::expansion(add = c(0.3, 1))) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.2))) +
    ggplot2::labs(x = "Number of FPZs (k)", y = "Mean silhouette width") +
    theme_fpz()
}

plot_silhouette_by_fpz <- function(summary, colors) {
  nm <- summary$name
  summary$name <- factor(nm, levels = rev(nm))
  ggplot2::ggplot(summary, ggplot2::aes(mean_silhouette, name, fill = name)) +
    ggplot2::geom_col(width = 0.6) +
    ggplot2::geom_vline(xintercept = 0, colour = APP_COLORS$muted) +
    ggplot2::geom_text(ggplot2::aes(label = sprintf("%.2f", mean_silhouette)),
                       hjust = ifelse(summary$mean_silhouette >= 0, -0.15, 1.15),
                       size = 3.6, colour = APP_COLORS$ink) +
    ggplot2::scale_fill_manual(values = named_colors(nm, colors), guide = "none") +
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = c(0.05, 0.3))) +
    ggplot2::labs(x = "Mean silhouette width", y = NULL) +
    theme_fpz() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

plot_silhouette_detail <- function(fpz, sil_width, labels, colors) {
  df <- data.frame(fpz = fpz, s = sil_width)
  df <- df[order(df$fpz, -df$s), ]
  df$x <- seq_len(nrow(df))
  df$name <- fpz_factor(df$fpz, labels)
  ggplot2::ggplot(df, ggplot2::aes(x, s, fill = name)) +
    ggplot2::geom_col(width = 1) +
    ggplot2::geom_hline(yintercept = 0, colour = APP_COLORS$muted) +
    ggplot2::scale_fill_manual(values = named_colors(labels, colors)) +
    ggplot2::labs(x = "Segments, grouped by FPZ", y = "Silhouette width") +
    theme_fpz() +
    ggplot2::theme(axis.text.x = ggplot2::element_blank(),
                   panel.grid.major.x = ggplot2::element_blank())
}

plot_biplot <- function(ord, fpz, labels, colors, selected = NULL) {
  pts <- ord$ind
  pts$name <- fpz_factor(fpz, labels)
  alpha <- if (nrow(pts) > 3000) 0.35 else 0.75
  p <- ggplot2::ggplot(pts, ggplot2::aes(Dim.1, Dim.2)) +
    ggplot2::geom_hline(yintercept = 0, colour = "#C9D2DE", linetype = "dashed") +
    ggplot2::geom_vline(xintercept = 0, colour = "#C9D2DE", linetype = "dashed") +
    ggplot2::geom_point(ggplot2::aes(colour = name), size = 2.2, alpha = alpha) +
    ggplot2::geom_segment(data = ord$arrows,
                          ggplot2::aes(x = 0, y = 0, xend = Dim.1, yend = Dim.2),
                          colour = APP_COLORS$ink, linewidth = 0.6,
                          arrow = ggplot2::arrow(length = grid::unit(0.18, "cm"))) +
    # Keeps labels apart when arrows point the same way (ggrepel comes with
    # FactoMineR).
    ggrepel::geom_text_repel(data = ord$arrows, ggplot2::aes(label = label),
                              size = 3.7, bg.color = "white", bg.r = 0.18,
                              colour = APP_COLORS$ink, fontface = "bold",
                              nudge_x = 0.05 * diff(range(pts$Dim.1)) * sign(ord$arrows$Dim.1),
                              box.padding = 0.1, point.size = NA, min.segment.length = Inf,
                              max.overlaps = Inf, seed = 1)
  if (nrow(ord$cats) > 0) {
    p <- p +
      ggplot2::geom_point(data = ord$cats, shape = 23, size = 3.4,
                          fill = APP_COLORS$ink, colour = "white") +
      ggplot2::geom_text(data = ord$cats, ggplot2::aes(label = label), size = 3.3,
                         colour = APP_COLORS$ink, vjust = -1.1)
  }
  if (!is.null(selected) && !is.na(selected)) {
    p <- p + ggplot2::geom_point(data = pts[selected, , drop = FALSE], shape = 21, size = 5.5,
                                 stroke = 1.6, fill = "white", colour = APP_COLORS$navy)
  }
  p +
    ggplot2::scale_colour_manual(values = named_colors(labels, colors)) +
    # Room for the variable names at the arrow tips.
    ggplot2::scale_x_continuous(expand = ggplot2::expansion(mult = 0.09)) +
    ggplot2::scale_y_continuous(expand = ggplot2::expansion(mult = 0.09)) +
    ggplot2::guides(colour = ggplot2::guide_legend(override.aes = list(size = 3.5, alpha = 1))) +
    ggplot2::labs(x = sprintf("%s dimension 1 (%.0f%%)", ord$method, ord$pct[1]),
                  y = sprintf("%s dimension 2 (%.0f%%)", ord$method, ord$pct[2])) +
    theme_fpz()
}

#' Dendrogram with a coloured box around each FPZ (base graphics).
draw_dendrogram <- function(hc, fpz, colors, height = NULL) {
  op <- graphics::par(mar = c(1, 4.5, 1, 1), cex.axis = 0.95, col.axis = APP_COLORS$muted,
                      col.lab = APP_COLORS$muted, lwd = 1)
  on.exit(graphics::par(op))
  plot(hc, labels = FALSE, hang = -1, main = "", sub = "", xlab = "", ylab = "Height")
  # rect.hclust colours the boxes left to right, so match FPZs to that order.
  left_to_right <- unique(fpz[hc$order])
  stats::rect.hclust(hc, k = length(unique(fpz)), border = colors[left_to_right])
  if (!is.null(height)) {
    graphics::abline(h = height, col = "#B5523B", lty = 2, lwd = 2)
  }
}

plot_heatmap <- function(z_df, labels, text_size = 3.8) {
  z_df$name <- factor(z_df$name, levels = rev(labels))
  z_df$variable <- factor(z_df$variable, levels = unique(z_df$variable))
  lim <- max(1, ceiling(max(abs(z_df$z), na.rm = TRUE) * 2) / 2)
  z_df$text_col <- ifelse(abs(z_df$z) > 0.6 * lim, "white", APP_COLORS$ink)
  ggplot2::ggplot(z_df, ggplot2::aes(variable, name, fill = z)) +
    ggplot2::geom_tile(colour = "white", linewidth = 1.2) +
    ggplot2::geom_text(ggplot2::aes(label = sub("^[+-]0\\.0$", "0.0", sprintf("%+.1f", z)), colour = text_col),
                       size = text_size, family = "mono") +
    ggplot2::scale_colour_identity() +
    ggplot2::scale_fill_gradient2(low = "#3B5B92", mid = "#F7F7F7", high = "#B5523B",
                                  midpoint = 0, limits = c(-lim, lim),
                                  name = "z-score") +
    ggplot2::scale_x_discrete(position = "top") +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_fpz() +
    ggplot2::theme(panel.grid = ggplot2::element_blank(),
                   axis.text.x = ggplot2::element_text(face = "bold", colour = APP_COLORS$ink),
                   axis.text.y = ggplot2::element_text(colour = APP_COLORS$ink),
                   legend.title = ggplot2::element_text(size = 10, colour = APP_COLORS$muted),
                   legend.key.width = grid::unit(1.6, "cm"),
                   legend.key.height = grid::unit(0.3, "cm"))
}

plot_composition <- function(comp_df, labels) {
  comp_df$name <- factor(comp_df$name, levels = rev(labels))
  cats <- sort(unique(comp_df$category))
  greys <- grDevices::colorRampPalette(c("#2E3A4E", "#D3D9E2"))(max(2, length(cats)))[seq_along(cats)]
  ggplot2::ggplot(comp_df, ggplot2::aes(share, name, fill = category)) +
    ggplot2::geom_col(width = 0.65, colour = "white", linewidth = 0.4) +
    ggplot2::scale_fill_manual(values = stats::setNames(greys, cats)) +
    ggplot2::scale_x_continuous(labels = function(v) paste0(round(v * 100), "%"),
                                expand = ggplot2::expansion(mult = c(0, 0.02))) +
    ggplot2::labs(x = NULL, y = NULL) +
    theme_fpz() +
    ggplot2::theme(panel.grid.major.y = ggplot2::element_blank())
}

plot_longitudinal <- function(prof, labels, colors, river = NULL) {
  all_labels <- c(labels, "Not classified")
  all_colors <- c(colors, APP_COLORS$unclassified)
  prof$name <- factor(ifelse(is.na(prof$fpz), "Not classified", labels[prof$fpz]), levels = all_labels)
  labels <- all_labels
  colors <- all_colors
  ggplot2::ggplot(prof) +
    ggplot2::geom_line(ggplot2::aes(mid_km, ELE, group = piece), colour = "#C9D2DE", linewidth = 0.6) +
    ggplot2::geom_segment(ggplot2::aes(x = from_km, xend = to_km, y = ELE, yend = ELE, colour = name),
                          linewidth = 2.6, lineend = "butt") +
    ggplot2::scale_colour_manual(values = named_colors(labels, colors), drop = TRUE) +
    ggplot2::labs(x = "Distance from source (km)", y = "Elevation (m)", title = river) +
    theme_fpz()
}

plot_distributions <- function(X, fpz, labels, colors, vars, type = "box",
                               ncol = min(length(vars), 3)) {
  vars <- intersect(vars, names(X))
  long <- do.call(rbind, lapply(vars, function(v) {
    data.frame(variable = v, value = X[[v]], name = fpz_factor(fpz, labels))
  }))
  long$variable <- factor(long$variable, levels = vars)
  p <- ggplot2::ggplot(long, ggplot2::aes(name, value, colour = name, fill = name))
  p <- switch(
    type,
    violin = p + ggplot2::geom_violin(alpha = 0.25, scale = "width", trim = TRUE) +
      ggplot2::stat_summary(fun = stats::median, geom = "point", size = 2.4),
    points = p + ggplot2::geom_jitter(width = 0.2, height = 0, alpha = 0.45, size = 1.3),
    p + ggplot2::geom_boxplot(alpha = 0.25, outlier.size = 0.8, width = 0.6)
  )
  p +
    ggplot2::facet_wrap(~variable, scales = "free_y", ncol = ncol) +
    ggplot2::scale_colour_manual(values = named_colors(labels, colors), guide = "none") +
    ggplot2::scale_fill_manual(values = named_colors(labels, colors), guide = "none") +
    ggplot2::scale_x_discrete(labels = function(l) match(l, labels),
                              guide = ggplot2::guide_axis(check.overlap = TRUE)) +
    ggplot2::scale_y_continuous(n.breaks = 4, guide = ggplot2::guide_axis(check.overlap = TRUE)) +
    ggplot2::labs(x = "FPZ", y = NULL) +
    theme_fpz()
}

#' Tighter text and margins for plots shown in the app, scaled to the height
#' of the plot. Exported figures keep the full-size theme.
theme_screen <- function(height) {
  s <- min(12.5, max(9, 6 + height / 55))
  ggplot2::theme(
    text = ggplot2::element_text(size = s),
    axis.text = ggplot2::element_text(size = s - 1.5),
    axis.title = ggplot2::element_text(size = s - 1),
    strip.text = ggplot2::element_text(size = s - 0.5, margin = ggplot2::margin(1, 0, 2, 0)),
    legend.text = ggplot2::element_text(size = s - 1),
    plot.title = ggplot2::element_text(size = s),
    legend.margin = ggplot2::margin(0, 0, 0, 0),
    legend.box.spacing = grid::unit(3, "pt"),
    legend.key.height = grid::unit(if (height < 280) 8 else 12, "pt"),
    plot.margin = ggplot2::margin(4, 14, 2, 4)
  )
}
