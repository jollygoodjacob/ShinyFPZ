# Exports ----------------------------------------------------------------------

#' The input layer with FPZ results attached.
#'
#' Segments that were not classified (missing values, excluded) keep NA.
fpz_output_layer <- function(x, ids, fpz, sil_width, labels, colors) {
  i <- match(x$.fpz_id, ids)
  x$FPZ <- fpz[i]
  x$FPZ_name <- labels[x$FPZ]
  x$FPZ_color <- colors[x$FPZ]
  x$sil_width <- round(sil_width[i], 4)
  x$.fpz_id <- NULL
  x
}

write_gpkg <- function(layer, file) {
  sf::st_write(layer, file, layer = "fpz", driver = "GPKG", delete_dsn = TRUE, quiet = TRUE)
}

#' Zipped shapefile. Field names are cut to 10 characters by the format.
write_shp_zip <- function(layer, file) {
  dir <- tempfile("shp_")
  dir.create(dir)
  names(layer)[names(layer) == "FPZ_color"] <- "FPZ_col"
  suppressWarnings(
    sf::st_write(layer, file.path(dir, "FPZ_network.shp"), delete_dsn = TRUE, quiet = TRUE)
  )
  zip::zipr(file, list.files(dir, full.names = TRUE))
}

#' Summary per FPZ with the median of each numeric variable.
fpz_summary_table <- function(summary, z_df) {
  med <- stats::reshape(z_df[, c("FPZ", "variable", "median")], idvar = "FPZ",
                        timevar = "variable", direction = "wide")
  names(med) <- sub("^median\\.", "median_", names(med))
  out <- merge(summary, med, by = "FPZ", sort = TRUE)
  out$share <- round(out$share, 4)
  out$mean_silhouette <- round(out$mean_silhouette, 4)
  out
}

#' Write a multi-page PDF of the figures.
#'
#' @param plots Named list of ggplot objects.
#' @param dendrogram Function that draws the dendrogram (base graphics), or NULL.
save_figures_pdf <- function(file, plots, dendrogram = NULL) {
  grDevices::pdf(file, width = 10, height = 7)
  on.exit(grDevices::dev.off())
  for (nm in names(plots)) {
    if (is.null(plots[[nm]])) next
    print(plots[[nm]] + ggplot2::ggtitle(nm))
  }
  if (is.function(dendrogram)) dendrogram()
  invisible(file)
}

save_figures_png <- function(dir, plots, dendrogram = NULL) {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  files <- character()
  for (nm in names(plots)) {
    if (is.null(plots[[nm]])) next
    f <- file.path(dir, paste0(gsub("[^A-Za-z0-9]+", "_", tolower(nm)), ".png"))
    ggplot2::ggsave(f, plots[[nm]], width = 9, height = 6, dpi = 300, bg = "white")
    files <- c(files, f)
  }
  if (is.function(dendrogram)) {
    f <- file.path(dir, "dendrogram.png")
    grDevices::png(f, width = 9, height = 5, units = "in", res = 300)
    dendrogram()
    grDevices::dev.off()
    files <- c(files, f)
  }
  files
}

write_settings_json <- function(settings, file) {
  jsonlite::write_json(settings, file, auto_unbox = TRUE, pretty = TRUE, null = "null", digits = NA)
}

#' Everything in one zip.
write_bundle <- function(file, layer, segments_csv, summary_csv, zscores_csv,
                         structure_csv = NULL, separation_csv = NULL,
                         plots, dendrogram, settings) {
  dir <- tempfile("fpz_bundle_")
  dir.create(dir)
  write_gpkg(layer, file.path(dir, "FPZ_network.gpkg"))
  write_shp_zip(layer, file.path(dir, "FPZ_network_shapefile.zip"))
  utils::write.csv(segments_csv, file.path(dir, "FPZ_segments.csv"), row.names = FALSE)
  utils::write.csv(summary_csv, file.path(dir, "FPZ_summary.csv"), row.names = FALSE)
  utils::write.csv(zscores_csv, file.path(dir, "FPZ_profiles_zscores.csv"), row.names = FALSE)
  if (!is.null(structure_csv)) {
    utils::write.csv(structure_csv, file.path(dir, "FPZ_network_structure.csv"), row.names = FALSE)
  }
  if (!is.null(separation_csv)) {
    utils::write.csv(separation_csv, file.path(dir, "FPZ_variable_separation.csv"), row.names = FALSE)
  }
  save_figures_pdf(file.path(dir, "FPZ_figures.pdf"), plots, dendrogram)
  save_figures_png(file.path(dir, "figures"), plots, dendrogram)
  write_settings_json(settings, file.path(dir, "run_settings.json"))
  zip::zipr(file, list.files(dir, full.names = TRUE))
}
