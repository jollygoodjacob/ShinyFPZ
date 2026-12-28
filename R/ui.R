# User interface ---------------------------------------------------------------

app_ui <- function() {
  bslib::page_fluid(
    theme = app_theme(),
    title = "ShinyFPZ",
    shiny::tags$head(
      shiny::tags$link(rel = "stylesheet", href = asset("fpz.css")),
      shiny::tags$link(rel = "icon", href = "ShinyFPZ_hex_horizontal.png"),
      shiny::tags$script(src = asset("fpz.js"))
    ),
    app_header(),
    shiny::div(
      class = "fpz-body",
      bslib::layout_sidebar(
        fillable = FALSE,
        border = FALSE,
        sidebar = app_sidebar(),
        shiny::conditionalPanel("!output.has_results", empty_state()),
        # The layout goes on an inner div: Shiny controls the panel's own display.
        shiny::conditionalPanel("output.has_results", shiny::div(class = "fpz-results", results_panel()))
      )
    )
  )
}

# File name plus its modification time, so browsers never reuse an old copy.
asset <- function(name) {
  sprintf("%s?v=%s", name, format(as.numeric(file.mtime(file.path("www", name))), digits = 12))
}

app_header <- function() {
  shiny::tags$header(
    class = "fpz-header",
    shiny::div(
      class = "fpz-brand",
      shiny::img(src = "ShinyFPZ_hex_horizontal.png", alt = "ShinyFPZ logo", height = "40"),
      shiny::div(
        shiny::div(class = "fpz-title", "ShinyFPZ"),
        shiny::div(class = "fpz-subtitle", "Functional Process Zone classification for OpenRES outputs")
      )
    ),
    shiny::uiOutput("dataset_chip", inline = TRUE),
    shiny::div(
      class = "fpz-header-actions",
      shiny::actionLink("load_example", "Load example data", class = "fpz-header-link"),
      shiny::conditionalPanel(
        "output.has_results",
        shiny::downloadButton("dl_bundle", "Download all results", class = "btn-fpz-gold")
      ),
      shiny::actionButton("help", NULL, icon = shiny::icon("circle-question"),
                          class = "btn-fpz-icon", `aria-label` = "Help and methods")
    )
  )
}

app_sidebar <- function() {
  bslib::sidebar(
    width = 340,
    class = "fpz-sidebar",
    bslib::accordion(
      id = "steps",
      multiple = FALSE,   # one step open at a time, so the panel fits the screen
      open = "data",
      bslib::accordion_panel(
        title = step_title(1, "Data"),
        value = "data",
        shiny::fileInput("file", NULL, accept = c(".zip", ".gpkg", ".geojson", ".json"),
                         buttonLabel = "Browse…",
                         placeholder = "Zipped shapefile, .gpkg or .geojson"),
        shiny::uiOutput("data_summary"),
        shiny::conditionalPanel(
          "output.has_data",
          shiny::div(class = "fpz-subhead fpz-subhead-side", "Stream network fields (optional)"),
          shiny::p(class = "fpz-help", style = "margin-bottom:6px",
                   "For river names in popups and profiles along named rivers."),
          shiny::div(
            class = "fpz-pair",
            shiny::selectInput("river_id_field", "River ID", choices = c("None" = ""),
                               selectize = FALSE),
            shiny::selectInput("river_name_field", "River name", choices = c("None" = ""),
                               selectize = FALSE)
          )
        )
      ),
      bslib::accordion_panel(
        title = step_title(2, "Variables"),
        value = "vars",
        shiny::selectizeInput("vars", "Numeric variables", choices = NULL, multiple = TRUE,
                              options = list(plugins = list("remove_button"))),
        shiny::uiOutput("vars_note"),
        shiny::selectInput("geo_var", "Categorical variable (geology)", choices = c("None" = ""),
                           selectize = FALSE),
        shiny::checkboxInput("drop_na", "Drop segments with missing values", value = TRUE),
        shiny::uiOutput("na_note"),
        shiny::selectInput("exclude_field", "Leave out segments where", choices = c("Nothing" = ""),
                           selectize = FALSE),
        shiny::conditionalPanel(
          "input.exclude_field != ''",
          shiny::selectizeInput("exclude_values", NULL, choices = NULL, multiple = TRUE,
                                options = list(plugins = list("remove_button"),
                                               placeholder = "…is one of these values")),
          shiny::uiOutput("exclude_note")
        )
      ),
      bslib::accordion_panel(
        title = step_title(3, "Classification"),
        value = "classify",
        shiny::p(class = "fpz-help", "Ward clustering on Gower distance."),
        shiny::radioButtons("method", "Choose the number of FPZs by",
                            c("Setting k" = "k", "Cutting the tree" = "height"), inline = TRUE),
        shiny::conditionalPanel(
          "input.method == 'k'",
          shiny::numericInput("k", "Number of FPZs (k)", value = 5, min = 2, max = 30, step = 1),
          shiny::uiOutput("k_hint")
        ),
        shiny::conditionalPanel(
          "input.method == 'height'",
          shiny::sliderInput("cut_prop", "Cut at proportion of tree height",
                             min = 0.01, max = 1, value = 0.2, step = 0.01)
        ),
        shiny::sliderInput("k_range", "Range of k for the silhouette curve",
                           min = 2, max = 30, value = c(2, 12), step = 1, ticks = FALSE)
      ),
      bslib::accordion_panel(
        title = step_title(4, "Export"),
        value = "export",
        shiny::conditionalPanel(
          "!output.has_results",
          shiny::p(class = "fpz-help", "Run a classification to enable exports.")
        ),
        shiny::conditionalPanel(
          "output.has_results",
          shiny::div(
            class = "fpz-exports",
            export_link("dl_gpkg", ".gpkg", "Network with FPZ attributes"),
            export_link("dl_shp", ".shp", "Shapefile (zipped)"),
            export_link("dl_segments", ".csv", "Segment table"),
            export_link("dl_summary", ".csv", "FPZ summary with medians"),
            export_link("dl_pdf", ".pdf", "All figures"),
            export_link("dl_settings", ".json", "Run settings (reproducible)")
          )
        )
      )
    ),
    # Always visible, whichever step is open.
    shiny::div(
      class = "fpz-run-box",
      shiny::actionButton("run", "Run classification", icon = shiny::icon("play"),
                          class = "btn-primary w-100 fpz-run")
    )
  )
}

step_title <- function(n, label) {
  shiny::span(class = "fpz-step", shiny::span(class = "fpz-step-num", n), label)
}

export_link <- function(id, ext, label) {
  shiny::downloadLink(id, class = "fpz-export",
                      label = shiny::tagList(shiny::span(class = "fpz-ext", ext), shiny::span(label)))
}

empty_state <- function() {
  bslib::card(
    class = "fpz-empty",
    bslib::card_body(
      shiny::h2("Classify a river network into Functional Process Zones"),
      shiny::p("Upload an OpenRES output (a zipped shapefile, GeoPackage or GeoJSON of line segments or points),",
               "choose the hydrogeomorphic variables, and run the classification."),
      shiny::tags$ol(
        shiny::tags$li("Upload your data in step 1, or try the Russian River example."),
        shiny::tags$li("Pick variables in step 2. Geology is treated as categories."),
        shiny::tags$li("Run the classification, then choose the number of FPZs from the silhouette curve."),
        shiny::tags$li("Name your FPZs, explore their profiles, and export everything in one zip.")
      ),
      shiny::div(
        shiny::actionButton("load_example2", "Try the Russian River example", class = "btn-primary",
                            icon = shiny::icon("water"))
      )
    )
  )
}

# Summary tile: big number on the left, label and note on the right.
kpi <- function(value, title, note) {
  shiny::div(
    class = "fpz-kpi",
    shiny::div(class = "fpz-kpi-value", shiny::textOutput(value, inline = TRUE)),
    shiny::div(class = "fpz-kpi-text", shiny::div(class = "fpz-kpi-title", title), note)
  )
}
kpi_note <- function(id) shiny::div(class = "fpz-kpi-note", shiny::textOutput(id, inline = TRUE))

# Card with a title, a short hint and optional controls in the header.
fpz_card <- function(title, hint = NULL, ..., controls = NULL, class = NULL) {
  bslib::card(
    full_screen = TRUE,
    class = class,
    bslib::card_header(
      class = "fpz-card-header",
      shiny::span(class = "fpz-card-title", title),
      if (!is.null(hint)) shiny::span(class = "fpz-help fpz-hint", title = hint, hint),
      if (!is.null(controls)) shiny::div(class = "fpz-header-control", controls)
    ),
    ...
  )
}

fill_plot <- function(id, ...) {
  bslib::card_body(padding = 6, shiny::plotOutput(id, height = "100%", ...))
}

results_panel <- function() {
  shiny::tagList(
    shiny::div(
      class = "fpz-kpis",
      kpi("vb_n", "Segments classified", kpi_note("vb_n_note")),
      kpi("vb_k", "Functional process zones", shiny::uiOutput("vb_k_bar")),
      kpi("vb_sil", "Mean silhouette", kpi_note("vb_sil_note")),
      kpi("vb_var", "Variance in biplot", kpi_note("vb_var_note"))
    ),
    bslib::navset_underline(
      id = "tabs",
      bslib::nav_panel("Overview", overview_tab()),
      bslib::nav_panel("FPZ profiles", profiles_tab()),
      bslib::nav_panel("Diagnostics", diagnostics_tab()),
      bslib::nav_panel("Data table", data_tab())
    )
  )
}

# Square map on the left; plots and the FPZ key on the right. www/fpz.js sets
# the size of the square from the space available.
overview_tab <- function() {
  shiny::div(
    class = "fpz-tab fpz-overview",
    fpz_card(
      "FPZ map", "Click a segment for its values.",
      bslib::card_body(padding = 0, leaflet::leafletOutput("map", height = "100%")),
      class = "fpz-map-card"
    ),
    shiny::div(
      class = "fpz-side",
      bslib::navset_card_underline(
        id = "side_tabs",
        full_screen = TRUE,
        bslib::nav_panel(
          "Biplot",
          shiny::plotOutput("biplot", height = "100%", click = "biplot_click")
        ),
        bslib::nav_panel(
          "How many FPZs?",
          shiny::div(
            class = "fpz-k-plots",
            shiny::plotOutput("sil_curve", height = "100%", click = "sil_click"),
            shiny::plotOutput("sil_by_fpz", height = "100%")
          )
        ),
        bslib::nav_spacer(),
        bslib::nav_item(shiny::span(class = "fpz-help fpz-hint", shiny::textOutput("side_hint", inline = TRUE)))
      ),
      fpz_card(
        "FPZ key", "Names and colours carry into the map, plots and exports.",
        bslib::card_body(padding = 0, class = "fpz-key-body", shiny::uiOutput("fpz_key")),
        class = "fpz-key-card"
      )
    )
  )
}

profiles_tab <- function() {
  shiny::div(
    class = "fpz-tab fpz-grid-2x2",
    fpz_card("What defines each FPZ",
             "Median of each variable in the FPZ, as a z-score against the whole network.",
             fill_plot("heatmap")),
    fpz_card(shiny::textOutput("composition_title", inline = TRUE),
             "Share of segments in each class.",
             fill_plot("composition")),
    fpz_card(
      "Longitudinal profile", NULL,
      fill_plot("profile"),
      controls = shiny::div(
        class = "fpz-profile-controls",
        shiny::selectInput("profile_mode", NULL,
                           c("From a segment" = "trace", "Named river" = "river"),
                           width = "10.5rem", selectize = FALSE),
        shiny::conditionalPanel(
          "input.profile_mode == 'river'",
          shiny::selectInput("river", NULL, choices = NULL, width = "165px", selectize = FALSE)
        ),
        shiny::conditionalPanel(
          "input.profile_mode == 'trace'",
          title = paste("Click a segment on the map, or a point in the biplot, to trace downstream",
                        "from it. Gaps in the network up to this many metres are joined."),
          shiny::numericInput("trace_tol", "Join gaps (m)", value = 100, min = 0,
                              max = 5000, step = 50, width = "170px")
        )
      )
    ),
    fpz_card(
      "Variable distributions", NULL,
      bslib::card_body(
        padding = 6, gap = 4,
        shiny::div(
          class = "fpz-dist-vars",
          shiny::selectizeInput("dist_vars", NULL, choices = NULL, multiple = TRUE, width = "100%",
                                options = list(plugins = list("remove_button"), maxItems = 9,
                                               placeholder = "Variables to show"))
        ),
        shiny::plotOutput("distributions", height = "100%")
      ),
      controls = shiny::radioButtons("dist_type", NULL,
                                     c("Box" = "box", "Violin" = "violin", "Points" = "points"),
                                     inline = TRUE)
    )
  )
}

diagnostics_tab <- function() {
  shiny::div(
    class = "fpz-tab fpz-diagnostics",
    shiny::div(
      class = "fpz-stack",
      fpz_card("Dendrogram", "Boxes show the FPZs; the dashed line is the cut height.",
               fill_plot("dendrogram")),
      fpz_card("Silhouette width of every segment",
               "Below zero, a segment sits closer to another FPZ than to its own.",
               fill_plot("sil_detail"))
    ),
    shiny::div(
      class = "fpz-stack fpz-stack-text",
      fpz_card("Data checks", NULL, bslib::card_body(padding = 0, shiny::uiOutput("data_checks"))),
      fpz_card("Run settings", NULL, bslib::card_body(padding = 0, shiny::tableOutput("settings_table")))
    )
  )
}

data_tab <- function() {
  shiny::div(
    class = "fpz-tab fpz-data",
    bslib::card(full_screen = TRUE, bslib::card_body(padding = 10, DT::DTOutput("table", fill = FALSE)))
  )
}

help_modal <- function() {
  shiny::modalDialog(
    title = "About ShinyFPZ",
    easyClose = TRUE,
    footer = shiny::modalButton("Close"),
    size = "l",
    shiny::p("ShinyFPZ classifies river segments into Functional Process Zones (FPZs) using the",
             "hydrogeomorphic variables written by the",
             shiny::a("OpenRES QGIS plugin", href = "https://github.com/jollygoodjacob/OpenRES", target = "_blank"), "."),
    shiny::h5("Method"),
    shiny::tags$ul(
      shiny::tags$li("Distances between segments use Gower's coefficient, which handles numeric",
                     "and categorical variables together and rescales each numeric variable by its range."),
      shiny::tags$li("Segments are grouped with Ward's hierarchical clustering (ward.D2)."),
      shiny::tags$li("The silhouette curve shows how well separated the FPZs are for each k.",
                     "Values above 0.5 indicate reasonable structure, below 0.25 little structure.",
                     "A strong categorical variable such as geology can dominate the first split,",
                     "so look for a plateau or elbow as well as the maximum."),
      shiny::tags$li("FPZs are numbered from the highest to the lowest median elevation (ELE)."),
      shiny::tags$li("The biplot uses FAMD when a categorical variable is included (PCA otherwise),",
                     "so geology classes appear as points rather than numeric codes.")
    ),
    shiny::h5("OpenRES variables"),
    shiny::p("ELE elevation · PRE precipitation · GEO geology · VW valley width · VFW valley floor width ·",
             "RAT valley width ratio · LVS / RVS left and right valley slope · MVS mean valley slope ·",
             "DVS down-valley slope · SIN sinuosity."),
    shiny::h5("Stream network fields"),
    shiny::p("Only the OpenRES variables are required. River ID and name fields depend on the stream",
             "network used in OpenRES (for example GNIS_ID and GNIS_Name in NHDPlus) and are optional:",
             "they add river names to map popups and allow profiles along named rivers. The downstream",
             "trace works from line geometry alone.")
  )
}
