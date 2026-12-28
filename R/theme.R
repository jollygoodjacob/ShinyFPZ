# Colours, app theme and plot theme -----------------------------------------

# The first five colours are the branches of the ShinyFPZ logo.
FPZ_BASE_COLORS <- c(
  "#1B9E77", "#2C7FB8", "#D95F02", "#7570B3", "#E6AB02",
  "#66A61E", "#E7298A", "#A6761D", "#17BECF", "#666666",
  "#BCBD22", "#8C564B"
)

APP_COLORS <- list(
  navy = "#0B1F45",
  ink = "#15233A",
  muted = "#586579",
  line = "#DCE2EA",
  ground = "#F2F4F7",
  unclassified = "#9AA5B4"
)

#' Default colour for each of k FPZs.
fpz_palette <- function(k) {
  if (k <= length(FPZ_BASE_COLORS)) {
    FPZ_BASE_COLORS[seq_len(k)]
  } else {
    grDevices::hcl.colors(k, "Dark 3")
  }
}

app_theme <- function() {
  bslib::bs_theme(
    version = 5,
    bg = "#FFFFFF",
    fg = APP_COLORS$ink,
    primary = APP_COLORS$navy,
    secondary = APP_COLORS$muted,
    success = "#1B9E77",
    warning = "#E6AB02",
    base_font = bslib::font_google("IBM Plex Sans", local = FALSE),
    code_font = bslib::font_google("IBM Plex Mono", local = FALSE),
    "border-radius" = "0.5rem",
    "card-border-color" = APP_COLORS$line
  )
}

theme_fpz <- function(base_size = 13) {
  ggplot2::theme_minimal(base_size = base_size) +
    ggplot2::theme(
      text = ggplot2::element_text(colour = APP_COLORS$ink),
      axis.text = ggplot2::element_text(colour = APP_COLORS$muted),
      axis.title = ggplot2::element_text(colour = APP_COLORS$muted, size = base_size - 1),
      panel.grid.minor = ggplot2::element_blank(),
      panel.grid.major = ggplot2::element_line(colour = "#EEF1F5"),
      plot.title = ggplot2::element_text(face = "bold", size = base_size + 1),
      plot.title.position = "plot",
      legend.position = "bottom",
      legend.title = ggplot2::element_blank(),
      strip.text = ggplot2::element_text(face = "bold", hjust = 0, size = base_size - 1),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
}
