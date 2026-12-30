# ShinyFPZ: Functional Process Zone classification for OpenRES outputs.
#
# Run with:  shiny::runApp("path/to/ShinyFPZ")
# Helper functions live in R/ and are loaded automatically by Shiny.

required_packages <- c(
  "shiny", "bslib", "sf", "cluster", "FactoMineR", "ggplot2",
  "ggrepel", "leaflet", "DT", "colourpicker", "zip", "jsonlite"
)
missing_packages <- required_packages[
  !vapply(required_packages, requireNamespace, logical(1), quietly = TRUE)
]
if (length(missing_packages) > 0) {
  stop("ShinyFPZ needs these packages: install.packages(c(",
       paste0('"', missing_packages, '"', collapse = ", "), "))", call. = FALSE)
}

if (utils::packageVersion("bslib") < "0.6.0") {
  stop("ShinyFPZ needs bslib 0.6.0 or later: install.packages(\"bslib\")", call. = FALSE)
}

library(shiny)
library(bslib)
library(leaflet)

APP_VERSION <- "2.0.0"
EXAMPLE_FILE <- "example_data/RR_FPZs_5km_v1.5.0.zip"

# Starting number of FPZs and range of k to compare.
DEFAULT_K         <- 5L
DEFAULT_K_RANGE   <- c(2L, 12L)
EXAMPLE_K         <- 3L          # for the Russian River example
EXAMPLE_K_RANGE   <- c(2L, 7L)

# Allow large OpenRES networks to be uploaded (default limit is 5 MB).
options(shiny.maxRequestSize = 1024^3)


ui <- app_ui()

server <- function(input, output, session) {

  rv <- reactiveValues(
    data = NULL,      # list from read_openres()
    results = NULL,   # list(prep, base, ord, settings, run_id, time)
    selected = NULL,  # .fpz_id of the segment selected on the map or biplot
    run_id = 0L
  )

  # Data ---------------------------------------------------------------------

  default_settings <- function(x) {
    num <- numeric_columns(x)
    cats <- categorical_columns(x)
    vars <- intersect(DEFAULT_VARS, num)
    if (length(vars) < 2) vars <- utils::head(num, 6)
    list(
      vars = sort(vars),
      geo_var = if ("GEO" %in% cats) "GEO" else "",
      geo_weight = 1,
      linkage = "ward",
      drop_na = TRUE,
      exclude_field = "",
      exclude_values = character(),
      k_range = DEFAULT_K_RANGE
    )
  }

  load_data <- function(path, name, run_now = FALSE, k = DEFAULT_K, k_range = DEFAULT_K_RANGE) {
    res <- tryCatch(
      read_openres(path, name),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 12)
        NULL
      }
    )
    if (is.null(res)) return(invisible(NULL))

    rv$data <- res
    rv$results <- NULL
    rv$selected <- NULL

    num <- numeric_columns(res$sf)
    cats <- categorical_columns(res$sf)
    s <- default_settings(res$sf)
    s$k_range <- k_range
    updateSelectizeInput(session, "vars", choices = num, selected = s$vars)
    updateSelectInput(session, "geo_var", choices = c("None" = "", cats), selected = s$geo_var)
    updateSliderInput(session, "geo_weight", value = 1)
    updateCheckboxInput(session, "drop_na", value = TRUE)
    updateRadioButtons(session, "linkage", selected = "ward")
    updateSliderInput(session, "k_range", value = s$k_range)
    updateRadioButtons(session, "method", selected = "k")
    updateNumericInput(session, "k", value = k)

    # Optional stream network fields: pre-filled with a guess, always editable.
    net_fields <- network_field_choices(res$sf)
    updateSelectInput(session, "river_id_field", choices = c("None" = "", net_fields),
                      selected = guess_field(res$sf, RIVER_ID_GUESSES))
    updateSelectInput(session, "river_name_field", choices = c("None" = "", net_fields),
                      selected = guess_field(res$sf, RIVER_NAME_GUESSES))
    updateSelectInput(session, "exclude_field",
                      choices = c("Nothing" = "", exclude_field_choices(res$sf)),
                      selected = guess_exclude_field(res$sf))
    updateSelectizeInput(session, "exclude_values",
                         choices = exclude_value_choices(res$sf, guess_exclude_field(res$sf)),
                         selected = character())

    if (run_now) run_classification(s)
    invisible(res)
  }

  observeEvent(input$file, {
    load_data(input$file$datapath, input$file$name)
  })

  load_example <- function() {
    if (!file.exists(EXAMPLE_FILE)) {
      showNotification("The example dataset is missing from example_data/.", type = "error")
      return()
    }
    load_data(EXAMPLE_FILE, basename(EXAMPLE_FILE), run_now = TRUE,
              k = EXAMPLE_K, k_range = EXAMPLE_K_RANGE)
  }
  observeEvent(input$load_example, load_example())
  observeEvent(input$load_example2, load_example())

  observeEvent(input$help, showModal(help_modal()))

  output$dataset_chip <- renderUI({
    d <- rv$data
    req(d)
    crs_name <- sf::st_crs(d$sf)$Name %||% ""
    span(class = "fpz-chip",
         span(class = "fpz-chip-file", d$name),
         span(class = "fpz-chip-meta",
              sprintf("· %s %s · %s", format(nrow(d$sf), big.mark = ","),
                      if (d$geom == "line") "line segments" else "points", crs_name)))
  })

  output$data_summary <- renderUI({
    d <- rv$data
    if (is.null(d)) {
      return(p(class = "fpz-help",
               "OpenRES line segments or points. ",
               actionLink("load_example3", "Or load the Russian River example.")))
    }
    tagList(
      p(class = "fpz-help", sprintf("%s %s loaded.", format(nrow(d$sf), big.mark = ","),
                                    if (d$geom == "line") "line segments" else "points")),
      if (length(d$issues)) tags$ul(class = "fpz-issues", lapply(d$issues, tags$li))
    )
  })
  observeEvent(input$load_example3, load_example())

  # Settings ------------------------------------------------------------------

  current_settings <- reactive({
    list(
      vars = sort(input$vars %||% character()),
      geo_var = input$geo_var %||% "",
      geo_weight = if (nzchar(input$geo_var %||% "")) as.numeric(input$geo_weight %||% 1) else 1,
      linkage = input$linkage %||% "ward",
      drop_na = isTRUE(input$drop_na),
      exclude_field = if (length(input$exclude_values) && nzchar(input$exclude_field %||% "")) {
        input$exclude_field
      } else "",
      exclude_values = if (nzchar(input$exclude_field %||% "")) {
        sort(input$exclude_values %||% character())
      } else character(),
      k_range = as.integer(input$k_range %||% c(2, 12))
    )
  })

  output$has_data <- reactive(!is.null(rv$data))
  outputOptions(output, "has_data", suspendWhenHidden = FALSE)

  output$vars_note <- renderUI({
    v <- input$vars
    if ("MVS" %in% v && any(c("LVS", "RVS") %in% v)) {
      div(class = "fpz-note fpz-note-warn",
          "MVS is the mean of LVS and RVS, so using them together counts valley slope twice.")
    } else if ("CBS" %in% v && any(c("LCS", "RCS") %in% v)) {
      div(class = "fpz-note fpz-note-warn",
          "CBS is the mean of LCS and RCS, so using them together counts belt sinuosity twice.")
    }
  })

  output$na_note <- renderUI({
    d <- rv$data
    req(d)
    s <- current_settings()
    cols <- intersect(c(s$vars, if (nzchar(s$geo_var)) s$geo_var), names(d$sf))
    req(length(cols) > 0)
    n <- sum(!stats::complete.cases(sf::st_drop_geometry(d$sf)[, cols, drop = FALSE]))
    if (n > 0) {
      p(class = "fpz-help", style = "margin:-8px 0 12px 24px",
        sprintf("%d segment%s ha%s missing values in these variables.", n, plural(n),
                if (n == 1) "s" else "ve"))
    }
  })

  exclude_value_choices <- function(x, field) {
    if (!nzchar(field %||% "") || !field %in% names(x)) return(character())
    tab <- sort(table(as.character(x[[field]])), decreasing = TRUE)
    stats::setNames(names(tab), sprintf("%s (%d)", names(tab), as.integer(tab)))
  }

  observeEvent(input$exclude_field, {
    d <- rv$data
    req(d)
    updateSelectizeInput(session, "exclude_values",
                         choices = exclude_value_choices(d$sf, input$exclude_field),
                         selected = character())
  }, ignoreInit = TRUE)

  output$exclude_note <- renderUI({
    d <- rv$data
    req(d, length(input$exclude_values) > 0, input$exclude_field %in% names(d$sf))
    n <- sum(as.character(d$sf[[input$exclude_field]]) %in% input$exclude_values)
    p(class = "fpz-help", style = "margin:-8px 0 12px",
      sprintf("%d segment%s will be left out.", n, plural(n)))
  })

  # When settings no longer match the results, the Run button says so (and
  # turns gold, see .fpz-stale in www/fpz.css).
  stale <- reactive({
    r <- rv$results
    !is.null(r) && !identical(current_settings(), r$settings)
  })
  observeEvent(stale(), {
    updateActionButton(session, "run",
                       label = if (stale()) "Settings changed: run again" else "Run classification")
    session$sendCustomMessage("fpz-stale", stale())
  })

  # Classification -------------------------------------------------------------

  run_classification <- function(s) {
    d <- rv$data
    if (is.null(d)) {
      showNotification("Load a dataset first.", type = "warning")
      return(invisible(NULL))
    }
    out <- withProgress(message = "Classifying", value = 0, {
      tryCatch({
        prep <- prepare_fpz_data(d$sf, s$vars, s$geo_var, s$drop_na,
                                 s$exclude_field, s$exclude_values)
        base <- run_fpz_base(prep, s$k_range,
                             progress = function(v, detail) setProgress(v, detail = detail),
                             geo_weight = s$geo_weight, linkage = s$linkage)
        setProgress(0.97, detail = "Ordination")
        ord <- run_ordination(prep$X)
        list(prep = prep, base = base, ord = ord, settings = s, time = Sys.time())
      }, error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 12)
        NULL
      })
    })
    if (is.null(out)) return(invisible(NULL))
    if (length(out$prep$dropped_constant)) {
      showNotification(sprintf("Left out (no variation): %s",
                               paste(out$prep$dropped_constant, collapse = ", ")),
                       type = "warning", duration = 8)
    }
    rv$run_id <- rv$run_id + 1L
    out$run_id <- rv$run_id
    rv$results <- out
    bslib::accordion_panel_open("steps", "classify")
    rv$selected <- NULL
    invisible(out)
  }

  observeEvent(input$run, run_classification(current_settings()))

  output$has_results <- reactive(!is.null(rv$results))
  outputOptions(output, "has_results", suspendWhenHidden = FALSE)

  fpz_cut <- reactive({
    r <- rv$results
    req(r)
    method <- input$method %||% "k"
    k <- input$k
    max_k <- min(30L, r$base$n - 1L)
    if (method == "k") {
      validate(need(is.numeric(k) && !is.na(k) && k >= 2 && k <= max_k,
                    sprintf("Choose a number of FPZs between 2 and %d.", max_k)))
    }
    ele <- if ("ELE" %in% names(r$prep$X)) r$prep$X$ELE else NULL
    cu <- tryCatch(
      cut_fpz(r$base, method, as.integer(k %||% 5), input$cut_prop %||% 0.2, ele),
      error = function(e) validate(need(FALSE, conditionMessage(e)))
    )
    validate(need(cu$k <= 30, sprintf(
      "This cut gives %d FPZs. Raise the cut height (ShinyFPZ shows up to 30).", cu$k)))
    cu
  })

  output$k_hint <- renderUI({
    r <- rv$results
    req(r)
    best <- r$base$best_k
    p(class = "fpz-help", style = "margin:-8px 0 12px",
      sprintf("Highest mean silhouette in k %d–%d: k = %d. ", min(r$base$sil_df$k),
              max(r$base$sil_df$k), best),
      if (!identical(as.integer(input$k), as.integer(best))) actionLink("use_best_k", "Use it"))
  })
  observeEvent(input$use_best_k, {
    updateNumericInput(session, "k", value = rv$results$base$best_k)
  })

  pick_k <- function(click) {
    r <- rv$results
    req(r, click$x)
    k <- round(click$x)
    if (k %in% r$base$sil_df$k) {
      updateRadioButtons(session, "method", selected = "k")
      updateNumericInput(session, "k", value = k)
    }
  }
  observeEvent(input$sil_click, pick_k(input$sil_click))
  observeEvent(input$stab_click, pick_k(input$stab_click))

  observeEvent(input$suggest_names, {
    r <- rv$results
    req(r)
    cu <- fpz_cut()
    nm <- suggest_names(r$prep$X, cu$fpz, cu$k)
    for (i in seq_len(cu$k)) {
      updateTextInput(session, paste0(key_prefix(), "name_", i), value = nm[i])
    }
  })

  # Stability: run once per classification, the first time its tab is opened.
  stab_run <- reactiveVal(NULL)
  observe({
    r <- rv$results
    req(r, identical(input$side_tabs, "Stability"), identical(input$tabs, "Overview"))
    done <- isolate(stab_run())
    if (identical(done$run_id, r$run_id) || r$base$n > MAX_STABILITY_SEGMENTS) return()
    s <- withProgress(message = "Checking stability", value = 0, tryCatch(
      run_stability(r$prep$X, r$base$weights, r$base$sil_df$k,
                    progress = function(v, d) setProgress(v, detail = d),
                    linkage = r$base$linkage),
      error = function(e) {
        showNotification(conditionMessage(e), type = "error", duration = 12)
        NULL
      }))
    stab_run(list(run_id = r$run_id, stab = s, by_k = if (!is.null(s)) stability_by_k(s, r$base$hc)))
  })
  stability <- reactive({
    r <- rv$results
    req(r)
    validate(need(r$base$n <= MAX_STABILITY_SEGMENTS, sprintf(
      "The stability check runs on networks of up to %s segments.",
      format(MAX_STABILITY_SEGMENTS, big.mark = ","))))
    s <- stab_run()
    req(s, identical(s$run_id, r$run_id), s$stab)
    s
  })
  stab_k_obj <- reactive(plot_stability_by_k(stability()$by_k, fpz_cut()$k))
  output$stab_k <- renderPlot(on_screen(stab_k_obj(), "stab_k"), res = 96)
  fpz_jaccard <- reactive(stability_by_fpz(stability()$stab, fpz_cut()$fpz, fpz_cut()$k))
  stab_fpz_obj <- reactive({
    j <- fpz_jaccard()
    validate(need(!is.null(j), "This k is outside the range compared in step 3."))
    plot_stability_by_fpz(j, fpz_style()$labels, fpz_style()$colors)
  })
  output$stab_fpz <- renderPlot(on_screen(number_long_names(stab_fpz_obj(), fpz_style()$labels), "stab_fpz"), res = 96)
  # For exports and settings: NULL until the check has been run.
  stability_or_null <- function() {
    s <- stab_run()
    if (is.null(s) || !identical(s$run_id, rv$results$run_id) || is.null(s$stab)) return(NULL)
    j <- fpz_jaccard()
    i <- match(fpz_cut()$k, s$by_k$k)
    list(subsamples = s$stab$reps, share_of_segments = s$stab$share,
         adjusted_rand_median = if (is.na(i)) NULL else round(s$by_k$median[i], 4),
         jaccard_by_fpz = if (is.null(j)) NULL else round(j, 4))
  }

  # Plot size on screen -------------------------------------------------------

  plot_size <- function(id) {
    w <- session$clientData[[paste0("output_", id, "_width")]]
    h <- session$clientData[[paste0("output_", id, "_height")]]
    list(w = if (is.null(w) || w <= 0) 600 else w, h = if (is.null(h) || h <= 0) 400 else h)
  }
  on_screen <- function(plot, id) plot + theme_screen(plot_size(id)$h)

  # FPZ names and colours -------------------------------------------------------

  key_prefix <- reactive({
    sprintf("fpz_%d_%d_", rv$results$run_id, fpz_cut()$k)
  })

  fpz_labels_now <- reactive({
    k <- fpz_cut()$k
    pre <- key_prefix()
    labs <- vapply(seq_len(k), function(i) {
      v <- input[[paste0(pre, "name_", i)]]
      if (is.null(v) || !nzchar(trimws(v))) paste("FPZ", i) else trimws(v)
    }, character(1))
    # "Not classified" is reserved for segments left out of the classification.
    labs[labs == "Not classified"] <- paste("Not classified", which(labs == "Not classified"))
    make.unique(labs, sep = " ")
  })
  fpz_labels <- debounce(fpz_labels_now, 600)

  fpz_colors <- reactive({
    k <- fpz_cut()$k
    pre <- key_prefix()
    pal <- fpz_palette(k)
    vapply(seq_len(k), function(i) {
      v <- input[[paste0(pre, "col_", i)]]
      if (is.null(v) || !nzchar(v)) pal[i] else v
    }, character(1))
  })

  # Labels and colours always have one entry per FPZ (the debounced labels can
  # briefly lag behind a change of k).
  fpz_style <- reactive({
    k <- fpz_cut()$k
    labs <- fpz_labels()
    if (length(labs) != k) labs <- paste("FPZ", seq_len(k))
    list(labels = labs, colors = fpz_colors())
  })

  # Only changes when a name or colour really changes, so the map is not
  # redrawn when the debounced names settle on the same values.
  fpz_style_stable <- reactiveVal(NULL)
  observe(fpz_style_stable(fpz_style()), priority = 10)

  summary_df <- reactive({
    cu <- fpz_cut()
    fpz_summary(cu$fpz, cu$sil_width, fpz_style()$labels)
  })

  output$fpz_key <- renderUI({
    cu <- fpz_cut()
    pre <- key_prefix()
    k <- cu$k
    pal <- fpz_palette(k)
    sm <- isolate(fpz_summary(cu$fpz, cu$sil_width, paste("FPZ", seq_len(k))))
    geo <- rv$results$prep$geo_var
    X <- rv$results$prep$X
    main_cat <- if (!is.null(geo) && geo %in% names(X)) {
      vapply(seq_len(k), function(i) {
        t <- table(X[[geo]][cu$fpz == i])
        if (length(t) == 0) "" else names(t)[which.max(t)]
      }, character(1))
    } else NULL

    rows <- lapply(seq_len(k), function(i) {
      tags$tr(
        tags$td(style = "width:44px",
                colourpicker::colourInput(paste0(pre, "col_", i), NULL, value = pal[i],
                                          showColour = "background", closeOnClick = TRUE)),
        tags$td(textInput(paste0(pre, "name_", i), NULL, value = paste("FPZ", i),
                          placeholder = paste("FPZ", i))),
        tags$td(class = "num", format(sm$segments[i], big.mark = ",")),
        tags$td(class = "num", sprintf("%.1f%%", 100 * sm$share[i])),
        tags$td(class = "num", sprintf("%.2f", sm$mean_silhouette[i])),
        tags$td(class = "num", sm$borderline[i]),
        if (!is.null(main_cat)) tags$td(main_cat[i])
      )
    })
    div(class = "fpz-key-wrap",
        tags$table(
          class = "fpz-key",
          tags$thead(tags$tr(
            tags$th(""), tags$th("Name"), tags$th(class = "num", "Segments"),
            tags$th(class = "num", "Share"), tags$th(class = "num", title = "Mean silhouette width", "Silhouette"),
            tags$th(class = "num", title = "Segments with a silhouette below 0: on average closer to another FPZ than to their own", "Borderline"),
            if (!is.null(main_cat)) tags$th(paste("Main", geo))
          )),
          tags$tbody(rows)
        ))
  })

  # KPI tiles -----------------------------------------------------------------

  output$vb_n <- renderText(format(length(fpz_cut()$fpz), big.mark = ","))
  output$vb_n_note <- renderText({
    req(rv$results)
    prep <- rv$results$prep
    parts <- c(
      if (prep$n_missing > 0) sprintf("%d missing values", prep$n_missing),
      if (prep$n_excluded > 0) sprintf("%d by %s", prep$n_excluded, prep$exclude_field)
    )
    if (length(parts)) paste("Left out:", paste(parts, collapse = ", ")) else
      sprintf("All %s segments", format(prep$n_total, big.mark = ","))
  })
  output$vb_k <- renderText(fpz_cut()$k)
  output$vb_k_bar <- renderUI({
    sm <- summary_df()
    cols <- fpz_style()$colors
    div(class = "fpz-kbar",
        lapply(seq_len(nrow(sm)), function(i) {
          span(style = sprintf("flex:%f;background:%s", sm$share[i], cols[i]),
               title = sprintf("%s: %d", sm$name[i], sm$segments[i]))
        }))
  })
  output$vb_sil <- renderText(sprintf("%.2f", fpz_cut()$avg_sil))
  output$vb_sil_note <- renderText({
    cu <- fpz_cut()
    # The tile is narrow, and its title already says what is measured.
    sprintf("%s · %d borderline", sub(" separation", "", separation_label(cu$avg_sil)),
            sum(cu$sil_width < 0))
  })
  output$vb_var <- renderText({
    req(rv$results)
    o <- rv$results$ord
    sprintf("%.0f%%", sum(o$pct))
  })
  output$vb_var_note <- renderText({
    req(rv$results)
    sprintf("%s dimensions 1 + 2", rv$results$ord$method)
  })

  # Map -------------------------------------------------------------------------

  map_base <- reactive({
    d <- rv$data
    req(d)
    sf::st_transform(d$sf, 4326)
  })

  map_layer <- reactive({
    r <- rv$results
    cu <- fpz_cut()
    st <- fpz_style_stable()
    req(st, length(st$labels) == cu$k)
    x <- map_base()
    i <- match(x$.fpz_id, r$prep$ids)
    x$fpz <- cu$fpz[i]
    x$fpz_name <- st$labels[x$fpz]
    x$color <- ifelse(is.na(x$fpz), APP_COLORS$unclassified, st$colors[x$fpz])
    x$sil <- cu$sil_width[i]
    x$popup <- make_popups(x, r$settings)
    x
  })

  make_popups <- function(x, s) {
    df <- sf::st_drop_geometry(x)
    show <- utils::head(s$vars, 8)
    nf <- input$river_name_field %||% ""
    name <- if (nzchar(nf) && nf %in% names(df)) as.character(df[[nf]]) else rep(NA_character_, nrow(df))
    vapply(seq_len(nrow(df)), function(j) {
      vals <- vapply(show, function(v) {
        val <- df[[v]][j]
        sprintf("<span>%s %s</span>", v, if (is.na(val)) "–" else format(signif(val, 3), big.mark = ","))
      }, character(1))
      if (nzchar(s$geo_var) && s$geo_var %in% names(df)) {
        g <- df[[s$geo_var]][j]
        vals <- c(vals, sprintf("<span>%s %s</span>", s$geo_var,
                                if (is.na(g)) "–" else htmltools::htmlEscape(g)))
      }
      if (!is.na(df$sil[j])) vals <- c(vals, sprintf("<span>sil. %.2f</span>", df$sil[j]))
      title <- if (is.na(df$fpz[j])) "Not classified" else htmltools::htmlEscape(df$fpz_name[j])
      foot <- paste(c(if (!is.na(name[j])) htmltools::htmlEscape(name[j]),
                      sprintf("row %d", df$.fpz_id[j])), collapse = " · ")
      sprintf(paste0('<div class="fpz-pop-title"><span class="fpz-pop-swatch" style="background:%s"></span>%s</div>',
                     '<div class="fpz-pop-grid">%s</div><div class="fpz-pop-foot">%s</div>'),
              df$color[j], title, paste(vals, collapse = ""), foot)
    }, character(1))
  }

  map_drawn_run <- NULL
  map_drawn_overlays <- character()

  output$map <- renderLeaflet({
    x <- map_layer()
    st <- fpz_style_stable()
    r <- rv$results
    geom <- rv$data$geom

    m <- leaflet(options = leafletOptions(preferCanvas = TRUE)) |>
      addProviderTiles(providers$Esri.WorldTopoMap, group = "Topo") |>
      addProviderTiles(providers$Esri.WorldImagery, group = "Imagery") |>
      addProviderTiles(providers$CartoDB.Positron, group = "Light") |>
      addScaleBar(position = "bottomright")

    done <- x[!is.na(x$fpz), ]
    todo <- x[is.na(x$fpz), ]
    bad <- done[!is.na(done$sil) & done$sil < 0, ]

    if (geom == "line") {
      if (nrow(todo)) m <- m |> addPolylines(data = todo, color = APP_COLORS$unclassified, weight = 2,
                                              opacity = 0.9, popup = ~popup, group = "Not classified")
      m <- m |> addPolylines(data = done, color = ~color, weight = 3.5, opacity = 0.95,
                             layerId = ~as.character(.fpz_id), popup = ~popup, group = "FPZs",
                             highlightOptions = highlightOptions(weight = 7, bringToFront = TRUE))
      if (nrow(bad)) m <- m |> addPolylines(data = bad, color = APP_COLORS$ink, weight = 1.6,
                                             opacity = 1, dashArray = "4 6", group = "Borderline (silhouette < 0)",
                                             options = pathOptions(interactive = FALSE))
    } else {
      if (nrow(todo)) m <- m |> addCircleMarkers(data = todo, radius = 4, color = "white", weight = 1,
                                                  fillColor = APP_COLORS$unclassified, fillOpacity = 0.9,
                                                  popup = ~popup, group = "Not classified")
      m <- m |> addCircleMarkers(data = done, radius = 5.5, color = "white", weight = 1,
                                 fillColor = ~color, fillOpacity = 0.95,
                                 layerId = ~as.character(.fpz_id), popup = ~popup, group = "FPZs")
      if (nrow(bad)) m <- m |> addCircleMarkers(data = bad, radius = 9, color = APP_COLORS$ink, weight = 1.6,
                                                 dashArray = "3 3", fill = FALSE,
                                                 group = "Borderline (silhouette < 0)",
                                                 options = pathOptions(interactive = FALSE))
    }

    overlays <- c("FPZs", if (nrow(bad)) "Borderline (silhouette < 0)", if (nrow(todo)) "Not classified")
    # The first base group is the one shown, so keep the basemap the user picked.
    basemaps <- c("Topo", "Imagery", "Light")
    current <- intersect(isolate(input$map_groups), basemaps)
    if (length(current)) basemaps <- c(current[1], setdiff(basemaps, current[1]))
    m <- m |>
      addLayersControl(baseGroups = basemaps, overlayGroups = overlays,
                       options = layersControlOptions(collapsed = TRUE)) |>
      addLegend(position = "bottomleft", colors = c(st$colors, if (nrow(todo)) APP_COLORS$unclassified),
                labels = c(st$labels, if (nrow(todo)) "Not classified"), opacity = 1, title = "FPZ")

    # Keep the current view, hidden layers and selection when only names or
    # colours change.
    # (Centre and zoom, not bounds: while another tab is open the hidden map
    # reports empty bounds, which would leave it blank.)
    ctr <- isolate(input$map_center)
    zoom <- isolate(input$map_zoom)
    if (identical(map_drawn_run, r$run_id) && !is.null(ctr) && !is.null(zoom)) {
      m <- m |> setView(ctr$lng, ctr$lat, zoom)
      shown <- isolate(input$map_groups)
      if (!is.null(shown)) {
        for (g in setdiff(intersect(overlays, map_drawn_overlays), shown)) m <- m |> hideGroup(g)
      }
      sel <- isolate(rv$selected)
      s <- if (!is.null(sel)) x[x$.fpz_id == sel, ] else x[0, ]
      if (nrow(s) == 1 && geom == "line") {
        m <- m |> addPolylines(data = s, color = APP_COLORS$navy, weight = 9, opacity = 0.45,
                               group = "selected", options = pathOptions(interactive = FALSE))
      } else if (nrow(s) == 1) {
        m <- m |> addCircleMarkers(data = s, radius = 11, color = APP_COLORS$navy, weight = 3,
                                   fill = FALSE, group = "selected",
                                   options = pathOptions(interactive = FALSE))
      }
    } else {
      bb <- as.numeric(sf::st_bbox(x))
      m <- m |> fitBounds(bb[1], bb[2], bb[3], bb[4])
    }
    map_drawn_run <<- r$run_id
    map_drawn_overlays <<- overlays
    m
  })

  observeEvent(input$map_shape_click, {
    id <- suppressWarnings(as.integer(input$map_shape_click$id))
    if (length(id) && !is.na(id)) rv$selected <- id
  })
  observeEvent(input$map_marker_click, {
    id <- suppressWarnings(as.integer(input$map_marker_click$id))
    if (length(id) && !is.na(id)) rv$selected <- id
  })

  # Highlight the selected segment.
  observe({
    sel <- rv$selected
    proxy <- leafletProxy("map") |> clearGroup("selected")
    req(sel)
    x <- isolate(map_layer())
    s <- x[x$.fpz_id == sel, ]
    req(nrow(s) == 1)
    if (rv$data$geom == "line") {
      proxy |> addPolylines(data = s, color = APP_COLORS$navy, weight = 9, opacity = 0.45,
                            group = "selected", options = pathOptions(interactive = FALSE))
    } else {
      proxy |> addCircleMarkers(data = s, radius = 11, color = APP_COLORS$navy, weight = 3,
                                fill = FALSE, group = "selected",
                                options = pathOptions(interactive = FALSE))
    }
  })

  # Biplot -----------------------------------------------------------------------

  biplot_obj <- reactive({
    r <- rv$results
    st <- fpz_style()
    plot_biplot(r$ord, fpz_cut()$fpz, st$labels, st$colors)
  })

  output$biplot <- renderPlot({
    r <- rv$results
    st <- fpz_style()
    sel <- if (!is.null(rv$selected)) match(rv$selected, r$prep$ids) else NULL
    on_screen(plot_biplot(r$ord, fpz_cut()$fpz, st$labels, st$colors, selected = sel), "biplot") +
      ggplot2::theme(legend.position = "none")   # colours are in the FPZ key below
  }, res = 96)

  output$side_hint <- renderText({
    if (identical(input$side_tabs, "How many FPZs?")) "Click a point to set k." else
      if (identical(input$side_tabs, "Stability")) "Same FPZs in random 90% subsamples?" else
      "Click a point to find it on the map."
  })

  observeEvent(input$biplot_click, {
    r <- rv$results
    req(r)
    pts <- r$ord$ind
    pts$.fpz_id <- r$prep$ids
    hit <- nearPoints(pts, input$biplot_click, xvar = "Dim.1", yvar = "Dim.2",
                      maxpoints = 1, threshold = 12)
    req(nrow(hit) == 1)
    rv$selected <- hit$.fpz_id
    x <- map_base()
    s <- x[x$.fpz_id == hit$.fpz_id, ]
    bb <- as.numeric(sf::st_bbox(s))
    leafletProxy("map") |> flyToBounds(bb[1], bb[2], bb[3], bb[4], options = list(maxZoom = 12))
  })

  # Silhouette -------------------------------------------------------------------

  sil_curve_obj <- reactive({
    req(rv$results)
    k_sel <- if ((input$method %||% "k") == "k") input$k else fpz_cut()$k
    plot_silhouette_curve(rv$results$base$sil_df, k_sel)
  })
  output$sil_curve <- renderPlot(on_screen(sil_curve_obj(), "sil_curve"), res = 96)

  sil_by_fpz_obj <- reactive(plot_silhouette_by_fpz(summary_df(), fpz_style()$colors))
  output$sil_by_fpz <- renderPlot(on_screen(number_long_names(sil_by_fpz_obj(), fpz_style()$labels), "sil_by_fpz"), res = 96)

  sil_detail_obj <- reactive({
    cu <- fpz_cut()
    st <- fpz_style()
    plot_silhouette_detail(cu$fpz, cu$sil_width, st$labels, st$colors)
  })
  output$sil_detail <- renderPlot(on_screen(sil_detail_obj(), "sil_detail"), res = 96)

  # FPZ profiles ----------------------------------------------------------------

  zscores <- reactive({
    fpz_zscores(rv$results$prep$X, fpz_cut()$fpz, fpz_style()$labels)
  })

  heatmap_obj <- reactive(plot_heatmap(zscores(), fpz_style()$labels))
  output$heatmap <- renderPlot({
    # Numbers shrink with the row height, and are dropped once unreadable.
    row_px <- (plot_size("heatmap")$h - 70) / fpz_cut()$k
    size <- min(3.8, row_px / 5.5)
    p <- plot_heatmap(zscores(), fpz_style()$labels, text_size = if (size < 1.8) 0 else size)
    on_screen(p, "heatmap") +
      ggplot2::theme(legend.key.height = grid::unit(6, "pt"),
                     legend.title = ggplot2::element_text(size = 8.5),
                     legend.key.width = grid::unit(1.2, "cm"),
                     axis.ticks = ggplot2::element_blank())
  }, res = 96)

  output$composition_title <- renderText({
    req(rv$results)
    geo <- rv$results$prep$geo_var
    if (!is.null(geo)) paste(geo, "by FPZ") else "Categories by FPZ"
  })

  composition_obj <- reactive({
    req(rv$results)
    geo <- rv$results$prep$geo_var
    X <- rv$results$prep$X
    req(!is.null(geo), geo %in% names(X))
    st <- fpz_style()
    plot_composition(fpz_composition(X[[geo]], fpz_cut()$fpz, st$labels), st$labels)
  })
  output$composition <- renderPlot({
    req(rv$results)
    validate(need(!is.null(rv$results$prep$geo_var), "No categorical variable was used in this run."))
    on_screen(composition_obj(), "composition")
  }, res = 96)

  # Rivers defined by the optional river ID / name fields.
  rivers <- reactive({
    d <- rv$data
    req(d)
    if (d$geom != "line") return(NULL)
    river_choices(d$sf, input$river_id_field %||% "", input$river_name_field %||% "")
  })

  observe({
    rl <- tryCatch(rivers(), error = function(e) NULL)
    cur <- isolate(input$river)
    updateSelectInput(session, "river", choices = rl %||% character(),
                      selected = if (!is.null(cur) && cur %in% rl) cur else
                        if (length(rl)) rl[[1]] else character())
  })

  # Line coordinates in metres, prepared once per dataset.
  net_geom <- reactive({
    d <- rv$data
    req(d, d$geom == "line")
    network_geometry(d$sf)
  })

  # The segment to trace from: the one selected on the map or biplot, or the
  # highest segment in the network.
  trace_start <- reactive({
    d <- rv$data
    req(d)
    sel <- rv$selected
    if (!is.null(sel) && sel %in% d$sf$.fpz_id) return(sel)
    ele <- if ("ELE" %in% names(d$sf)) d$sf$ELE else rep(NA_real_, nrow(d$sf))
    d$sf$.fpz_id[if (all(is.na(ele))) 1L else which.max(ele)]
  })

  segment_label <- function(id) {
    d <- rv$data
    nf <- input$river_name_field %||% ""
    nm <- if (nzchar(nf) && nf %in% names(d$sf)) as.character(d$sf[[nf]][match(id, d$sf$.fpz_id)]) else NA
    if (is.na(nm)) sprintf("row %d", id) else sprintf("%s (row %d)", nm, id)
  }

  profile_df <- reactive({
    d <- rv$data
    r <- rv$results
    req(d, r)
    validate(need(d$geom == "line", "Longitudinal profiles need line segments."),
             need("ELE" %in% names(d$sf), "Longitudinal profiles need the ELE variable."))
    if ((input$profile_mode %||% "trace") == "river") {
      validate(need(!is.null(rivers()), paste(
        "To draw profiles along named rivers, choose a river ID or name field",
        "under Stream network fields in step 1.")))
      req(input$river)
      sub <- d$sf[river_members(d$sf, input$river_id_field %||% "", input$river_name_field %||% "",
                                input$river), ]
      validate(need(nrow(sub) >= 2, "Not enough segments on this river."))
      prof <- river_profile(sub)
    } else {
      tol <- input$trace_tol
      if (!is.numeric(tol) || is.na(tol) || tol < 0) tol <- 100
      prof <- trace_downstream(net_geom(), trace_start(), tol)
      validate(need(nrow(prof) >= 2, paste(
        "Nothing downstream of this segment within the gap distance.",
        "Click another segment on the map, or join larger gaps.")))
    }
    prof$ELE <- d$sf$ELE[match(prof$.fpz_id, d$sf$.fpz_id)]
    prof$fpz <- fpz_cut()$fpz[match(prof$.fpz_id, r$prep$ids)]
    prof
  })

  profile_title <- reactive({
    if ((input$profile_mode %||% "trace") == "river") {
      rl <- rivers()
      sub(" \\(.*$", "", names(rl)[match(input$river, rl)])
    } else {
      paste("Downstream from", segment_label(trace_start()))
    }
  })

  profile_obj <- reactive({
    st <- fpz_style()
    plot_longitudinal(profile_df(), st$labels, st$colors, river = profile_title())
  })
  output$profile <- renderPlot(on_screen(profile_obj(), "profile"), res = 96)

  observeEvent(rv$results, {
    r <- rv$results
    req(r)
    num <- names(r$prep$X)[vapply(r$prep$X, is.numeric, logical(1))]
    keep <- intersect(isolate(input$dist_vars), num)
    if (length(keep) == 0) keep <- utils::head(intersect(c("VW", "SIN", "ELE", "RVS", "LVS", "RAT"), num), 4)
    if (length(keep) == 0) keep <- utils::head(num, 4)
    updateSelectizeInput(session, "dist_vars", choices = num, selected = keep)
  })

  dist_obj <- reactive({
    req(length(input$dist_vars) > 0)
    st <- fpz_style()
    plot_distributions(rv$results$prep$X, fpz_cut()$fpz, st$labels, st$colors,
                       input$dist_vars, input$dist_type %||% "box")
  })
  output$distributions <- renderPlot({
    req(length(input$dist_vars) > 0)
    st <- fpz_style()
    size <- plot_size("distributions")
    # As many facets side by side as fit, so rows stay as tall as possible.
    n <- length(input$dist_vars)
    ncol <- min(n, max(1, floor(size$w / 105)))
    if (n > ncol) ncol <- ceiling(n / ceiling(n / ncol))
    p <- plot_distributions(rv$results$prep$X, fpz_cut()$fpz, st$labels, st$colors,
                            input$dist_vars, input$dist_type %||% "box", ncol = ncol)
    on_screen(p, "distributions")
  }, res = 96)

  # Network structure -----------------------------------------------------------

  links <- reactive({
    d <- rv$data
    req(d)
    network_links(d$sf, d$geom)
  })
  structure_now <- reactive({
    r <- rv$results
    req(r)
    fpz_structure(links(), r$prep$ids, fpz_cut()$fpz, fpz_style()$labels)
  })
  need_lines <- function() {
    validate(need(!is.null(structure_now()), paste(
      "This needs line segments. Join the FPZs to the OpenRES stream output by t_ID,",
      "or upload the line layer.")))
  }

  output$structure_table <- renderUI({
    need_lines()
    s <- structure_now()
    st <- fpz_style()
    num <- function(v, digits = 1) ifelse(is.na(v), "–", format(round(v, digits), nsmall = digits, big.mark = ",", trim = TRUE))
    t <- s$table
    n <- s$network
    div(class = "fpz-key-wrap",
        tags$table(
          class = "fpz-key fpz-structure",
          tags$thead(tags$tr(
            tags$th("FPZ"),
            Map(function(h, tip) tags$th(class = "num", span(class = "fpz-tip", title = tip, h)),
                names(STRUCTURE_COLUMNS), STRUCTURE_COLUMNS, USE.NAMES = FALSE))),
          tags$tbody(
            lapply(seq_len(nrow(t)), function(i) tags$tr(
              tags$td(span(class = "fpz-pop-swatch", style = paste0("background:", st$colors[i])), t$name[i]),
              tags$td(class = "num", num(t$length_km[i])),
              tags$td(class = "num", paste0(num(100 * t$length_share[i]), "%")),
              tags$td(class = "num", t$patches[i]),
              tags$td(class = "num", num(t$mean_patch_km[i])),
              tags$td(class = "num", num(t$longest_patch_km[i])),
              tags$td(class = "num", num(t$patch_diversity[i], 2)),
              tags$td(class = "num", num(t$patch_evenness[i], 2)))))),
        p(class = "fpz-help", style = "padding:6px 10px;margin:0", sprintf(
          "Whole network: %s km in %s patches. ",
          num(n[["km"]], 0), format(n[["patches"]], big.mark = ",")),
          span(class = "fpz-tip", title = STRUCTURE_NETWORK_TIP, sprintf(
            "FPZ diversity (H') %.2f, evenness %.2f", n[["H"]], n[["evenness"]]))))
  })

  patch_obj <- reactive({
    need_lines()
    plot_patch_lengths(structure_now()$patches, fpz_style()$labels, fpz_style()$colors)
  })
  output$patch_lengths <- renderPlot(on_screen(patch_obj(), "patch_lengths"), res = 96)
  contacts_obj <- reactive({
    need_lines()
    plot_contacts(structure_now()$contacts, fpz_style()$labels,
                  text_size = if (fpz_cut()$k > 12) 2.2 else 3.6)
  })
  output$contacts <- renderPlot(on_screen(contacts_obj(), "contacts"), res = 96)

  separation <- reactive({
    r <- rv$results
    req(r)
    variable_separation(r$prep$X, fpz_cut()$fpz, r$base$weights)
  })
  separation_obj <- reactive(plot_separation(separation()))
  output$separation <- renderPlot(on_screen(separation_obj(), "separation"), res = 96)

  anosim_now <- reactive({
    req(rv$results)
    anosim_r(rv$results$base$ranks, fpz_cut()$fpz)
  })
  explained_now <- reactive({
    req(rv$results)
    with(rv$results$base, {
      k <- fpz_cut()$k
      i <- match(k, sil_df$k)
      if (is.na(i)) explained_by_k(hc, k, d, linkage) else sil_df$explained[i]
    })
  })

  # Diagnostics ------------------------------------------------------------------

  dendrogram_fun <- reactive({
    r <- rv$results
    cu <- fpz_cut()
    cols <- fpz_style()$colors
    function() draw_dendrogram(r$base$hc, cu$fpz, cols, height = cu$height)
  })
  output$dendrogram <- renderPlot(dendrogram_fun()(), res = 96, pointsize = 9)

  output$data_checks <- renderUI({
    req(rv$results)
    d <- rv$data
    prep <- rv$results$prep
    items <- c(
      d$issues,
      if (prep$n_missing > 0) sprintf("%d segment%s left out for missing values.",
                                      prep$n_missing, plural(prep$n_missing)),
      if (prep$n_excluded > 0) sprintf("%d segment%s left out by %s.", prep$n_excluded,
                                       plural(prep$n_excluded), prep$exclude_field),
      if (length(prep$dropped_constant)) sprintf("Left out for having no variation: %s.",
                                                 paste(prep$dropped_constant, collapse = ", "))
    )
    if (length(items) == 0) return(p(class = "fpz-help", style = "padding:8px 14px", "No problems found."))
    tags$ul(class = "fpz-issues", style = "padding:6px 14px 6px 28px", lapply(items, tags$li))
  })

  run_settings <- reactive({
    r <- rv$results
    cu <- fpz_cut()
    st <- fpz_style()
    sm <- summary_df()
    list(
      app = "ShinyFPZ",
      app_version = APP_VERSION,
      created = format(Sys.time(), "%Y-%m-%dT%H:%M:%S%z"),
      input_file = rv$data$name,
      features = nrow(rv$data$sf),
      classified = length(cu$fpz),
      crs = sf::st_crs(rv$data$sf)$Name %||% NA,
      variables = r$settings$vars,
      categorical_variable = if (nzchar(r$settings$geo_var)) r$settings$geo_var else NULL,
      categorical_weight = if (nzchar(r$settings$geo_var)) r$settings$geo_weight else NULL,
      drop_missing = r$settings$drop_na,
      leave_out = if (length(r$settings$exclude_values)) {
        list(field = r$settings$exclude_field, values = r$settings$exclude_values)
      } else NULL,
      river_id_field = if (nzchar(input$river_id_field %||% "")) input$river_id_field else NULL,
      river_name_field = if (nzchar(input$river_name_field %||% "")) input$river_name_field else NULL,
      distance = "Gower (cluster::daisy)",
      linkage = linkage_detail(r$base$linkage),
      fpz_method = if ((input$method %||% "k") == "k") "number of FPZs (k)" else "tree height cut",
      k = cu$k,
      cut_height_proportion = if (!is.null(cu$height)) input$cut_prop else NULL,
      silhouette_k_range = r$settings$k_range,
      mean_silhouette = round(cu$avg_sil, 4),
      dissimilarity_explained = round(explained_now(), 4),
      anosim_r = round(anosim_now(), 4),
      stability = stability_or_null(),
      fpz = lapply(seq_len(cu$k), function(i) list(
        FPZ = i, name = st$labels[i], color = st$colors[i], segments = sm$segments[i],
        mean_silhouette = round(sm$mean_silhouette[i], 4))),
      R = R.version.string,
      packages = lapply(stats::setNames(required_packages, required_packages),
                        function(p) as.character(utils::packageVersion(p)))
    )
  })

  output$settings_table <- renderTable({
    s <- run_settings()
    data.frame(
      Setting = c("Variables", "Categorical", "Missing values", "Left out",
                  "Distance", "Linkage", "FPZs", "Explained", "ANOSIM R", "Run at"),
      Value = c(paste(s$variables, collapse = ", "),
                if (is.null(s$categorical_variable)) "None" else
                  sprintf("%s (weight %s)", s$categorical_variable, format(s$categorical_weight)),
                if (s$drop_missing) "Dropped" else "Kept",
                if (is.null(s$leave_out)) "None" else
                  sprintf("%s: %s", s$leave_out$field, paste(s$leave_out$values, collapse = ", ")),
                s$distance, s$linkage, s$k,
                sprintf("%.0f%% of dissimilarity", 100 * s$dissimilarity_explained),
                sprintf("%.2f", s$anosim_r),
                format(rv$results$time, "%Y-%m-%d %H:%M"))
    )
  }, striped = FALSE, spacing = "xs", width = "100%", colnames = FALSE)

  # Data table -------------------------------------------------------------------

  output_layer <- reactive({
    r <- rv$results
    cu <- fpz_cut()
    st <- fpz_style()
    fpz_output_layer(rv$data$sf, r$prep$ids, cu$fpz, cu$sil_width, st$labels, st$colors)
  })

  segments_df <- reactive({
    df <- sf::st_drop_geometry(output_layer())
    front <- c("FPZ", "FPZ_name", "sil_width")
    df[, c(front, setdiff(names(df), c(front, "FPZ_color"))), drop = FALSE]
  })

  output$table <- DT::renderDT({
    st <- fpz_style()
    df <- segments_df()
    # Long ID numbers (e.g. NHDPlusID) are shown in full, without separators.
    long_id <- vapply(df, function(v) is.double(v) && any(abs(v) > 1e9, na.rm = TRUE), logical(1))
    df[long_id] <- lapply(df[long_id], function(v) ifelse(is.na(v), NA, sprintf("%.0f", v)))
    num <- vapply(df, is.double, logical(1))
    # As many rows per page as fit the panel (its height comes from www/fpz.js).
    rows <- max(5, floor(((input$table_height %||% 600) - 200) / 27))
    DT::datatable(
      df, rownames = FALSE, filter = "top",
      options = list(scrollX = TRUE, pageLength = rows, autoWidth = FALSE,
                     lengthChange = FALSE),
      fillContainer = FALSE,
      class = "compact hover nowrap"
    ) |>
      DT::formatRound(names(df)[num], digits = 3) |>
      DT::formatStyle("FPZ_name",
                      borderLeft = DT::styleEqual(st$labels, paste0("6px solid ", st$colors)))
  })

  # Exports ----------------------------------------------------------------------

  export_plots <- reactive({
    plots <- list(
      "Biplot" = biplot_obj(),
      "Choosing the number of FPZs" = sil_curve_obj(),
      "Mean silhouette by FPZ" = sil_by_fpz_obj(),
      "Silhouette widths" = sil_detail_obj(),
      "FPZ profiles" = heatmap_obj(),
      "Variable distributions" = tryCatch(dist_obj(), error = function(e) NULL)
    )
    plots[["What separates the FPZs"]] <- separation_obj()
    if (!is.null(structure_now())) {
      plots[["Patch lengths"]] <- patch_obj()
      plots[["Which FPZs meet"]] <- contacts_obj()
    }
    if (!is.null(stability_or_null())) {
      plots[["Stability by number of FPZs"]] <- stab_k_obj()
      plots[["Stability of each FPZ"]] <- tryCatch(stab_fpz_obj(), error = function(e) NULL)
    }
    geo <- rv$results$prep$geo_var
    if (!is.null(geo)) {
      plots[[paste(geo, "by FPZ")]] <- tryCatch(composition_obj(), error = function(e) NULL)
    }
    prof <- tryCatch(profile_obj(), error = function(e) NULL)
    if (!is.null(prof)) {
      plots[[paste("Longitudinal profile:", tryCatch(profile_title(), error = function(e) ""))]] <- prof
    }
    plots
  })

  stamp <- function() format(Sys.time(), "%Y%m%d_%H%M")
  base_name <- function() tools::file_path_sans_ext(rv$data$name %||% "FPZ")

  output$dl_gpkg <- downloadHandler(
    filename = function() sprintf("%s_FPZ_%s.gpkg", base_name(), stamp()),
    content = function(file) write_gpkg(output_layer(), file)
  )
  output$dl_shp <- downloadHandler(
    filename = function() sprintf("%s_FPZ_%s_shapefile.zip", base_name(), stamp()),
    content = function(file) write_shp_zip(output_layer(), file)
  )
  output$dl_segments <- downloadHandler(
    filename = function() sprintf("%s_FPZ_segments_%s.csv", base_name(), stamp()),
    content = function(file) utils::write.csv(segments_df(), file, row.names = FALSE)
  )
  output$dl_summary <- downloadHandler(
    filename = function() sprintf("%s_FPZ_summary_%s.csv", base_name(), stamp()),
    content = function(file) {
      utils::write.csv(fpz_summary_table(summary_df(), zscores()), file, row.names = FALSE)
    }
  )
  output$dl_pdf <- downloadHandler(
    filename = function() sprintf("%s_FPZ_figures_%s.pdf", base_name(), stamp()),
    content = function(file) save_figures_pdf(file, export_plots(), dendrogram_fun())
  )
  output$dl_settings <- downloadHandler(
    filename = function() sprintf("%s_FPZ_settings_%s.json", base_name(), stamp()),
    content = function(file) write_settings_json(run_settings(), file)
  )
  output$dl_bundle <- downloadHandler(
    filename = function() sprintf("%s_FPZ_results_%s.zip", base_name(), stamp()),
    content = function(file) {
      withProgress(message = "Preparing downloads", value = 0.3, {
        write_bundle(
          file,
          layer = output_layer(),
          segments_csv = segments_df(),
          summary_csv = fpz_summary_table(summary_df(), zscores()),
          zscores_csv = zscores(),
          structure_csv = if (!is.null(structure_now())) structure_now()$table,
          separation_csv = separation(),
          plots = export_plots(),
          dendrogram = dendrogram_fun(),
          settings = run_settings()
        )
      })
    }
  )
}

shinyApp(ui, server)
