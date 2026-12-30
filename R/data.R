# Reading and checking OpenRES outputs ------------------------------------

`%||%` <- function(a, b) if (is.null(a)) b else a

# Variables written by the OpenRES QGIS plugin.
OPENRES_VARS <- c("ELE", "PRE", "GEO", "VW", "VBW", "RAT", "LVS", "RVS", "MVS", "DVS", "SIN",
                  "CBW", "LCS", "RCS", "CBS")

# Written only by the optional channel belt tools ([6] and [7]) in OpenRES.
OPTIONAL_VARS <- c("CBW", "LCS", "RCS", "CBS")

# Names used by earlier OpenRES versions (old name = current name).
RENAMED_VARS <- c(VFW = "VBW")

# Numeric variables selected by default for clustering (MVS is the mean of
# LVS and RVS, so it is left out to avoid counting valley slope twice). The
# channel belt variables are used when present; CBS is the mean of LCS and RCS.
DEFAULT_VARS <- c("ELE", "PRE", "VW", "VBW", "RAT", "RVS", "LVS", "DVS", "SIN", "CBW", "CBS")

# Category labels that the shapefile format cuts to 10 characters.
TRUNCATED_LABELS <- c("Non-Alluvi" = "Non-alluvial")

# Above this many segments the Gower distance matrix becomes very large.
WARN_SEGMENTS <- 10000
MAX_SEGMENTS  <- 30000
MAX_SEGMENTS_FLEXIBLE <- 10000  # flexible UPGMA needs the full square matrix

#' Read an OpenRES layer from a zipped shapefile, GeoPackage or GeoJSON.
#'
#' @param path Path to the file on disk.
#' @param name Original file name (used for the extension and for display).
#' @return A list with `sf` (cleaned sf object), `issues` (character vector of
#'   notes about the data), `geom` ("line" or "point") and `name`.
read_openres <- function(path, name = basename(path)) {
  ext <- tolower(tools::file_ext(name))

  layer_path <- switch(
    ext,
    zip = {
      exdir <- tempfile("openres_")
      dir.create(exdir)
      utils::unzip(path, exdir = exdir)
      found <- list.files(exdir, pattern = "\\.(shp|gpkg|geojson)$",
                          recursive = TRUE, full.names = TRUE, ignore.case = TRUE)
      found <- found[!grepl("__MACOSX", found, fixed = TRUE)]
      if (length(found) == 0) {
        stop("No .shp, .gpkg or .geojson file was found inside the zip.", call. = FALSE)
      }
      found[1]
    },
    shp = stop("Please zip the .shp together with its .shx, .dbf and .prj files.", call. = FALSE),
    gpkg = , geojson = , json = path,
    stop("Unsupported file type: .", ext, ". Use a zipped shapefile, .gpkg or .geojson.",
         call. = FALSE)
  )

  x <- sf::st_read(layer_path, quiet = TRUE, stringsAsFactors = FALSE)
  clean_openres(x, name)
}

#' Clean an OpenRES layer and record anything the user should know about.
clean_openres <- function(x, name = "data") {
  issues <- character()

  if (nrow(x) == 0) stop("The layer has no features.", call. = FALSE)
  if (is.na(sf::st_crs(x))) {
    stop("The layer has no coordinate reference system (.prj file missing?).", call. = FALSE)
  }

  # Older OpenRES outputs: bring variable names up to date.
  for (old in names(RENAMED_VARS)) {
    new <- RENAMED_VARS[[old]]
    if (old %in% names(x) && !new %in% names(x)) {
      names(x)[names(x) == old] <- new
      issues <- c(issues, sprintf("%s was renamed to %s, its name since OpenRES 1.5.0.", old, new))
    }
  }

  # Stable row id, so results can always be joined back to the original layer.
  x$.fpz_id <- seq_len(nrow(x))

  # Z/M coordinates are not needed and trip up web maps.
  if (!is.null(sf::st_z_range(x)) || !is.null(sf::st_m_range(x))) {
    x <- sf::st_zm(x, drop = TRUE, what = "ZM")
  }

  empty <- sf::st_is_empty(x)
  if (any(empty)) {
    issues <- c(issues, sprintf(
      "%d feature%s with no geometry %s removed (row %s).",
      sum(empty), plural(sum(empty)), if (sum(empty) == 1) "was" else "were",
      paste(which(empty), collapse = ", ")
    ))
    x <- x[!empty, ]
  }

  gtype <- unique(as.character(sf::st_geometry_type(x)))
  geom <- if (all(gtype %in% c("LINESTRING", "MULTILINESTRING"))) {
    "line"
  } else if (all(gtype %in% c("POINT", "MULTIPOINT"))) {
    if ("MULTIPOINT" %in% gtype) {
      x <- suppressWarnings(sf::st_cast(x, "POINT"))
      x$.fpz_id <- seq_len(nrow(x))
    }
    "point"
  } else {
    stop("Unsupported geometry: ", paste(gtype, collapse = ", "),
         ". ShinyFPZ needs OpenRES line segments or points.", call. = FALSE)
  }

  # Text columns: trim, and treat empty strings as missing.
  attr_cols <- setdiff(names(x), attr(x, "sf_column"))
  for (col in attr_cols) {
    v <- x[[col]]
    if (is.character(v)) {
      v <- trimws(v)
      n_blank <- sum(v == "", na.rm = TRUE)
      v[v == ""] <- NA_character_
      if (n_blank > 0 && col %in% OPENRES_VARS) {
        issues <- c(issues, sprintf("%s is blank for %d segment%s (treated as missing).",
                                    col, n_blank, plural(n_blank)))
      }
      fix <- intersect(names(TRUNCATED_LABELS), unique(v))
      if (length(fix) > 0) {
        for (f in fix) v[v %in% f] <- TRUNCATED_LABELS[[f]]
        issues <- c(issues, sprintf(
          "%s labels shortened by the shapefile format were restored (%s).", col,
          paste(sprintf("%s -> %s", fix, TRUNCATED_LABELS[fix]), collapse = ", ")
        ))
      }
      x[[col]] <- v
    } else if (is.numeric(v)) {
      v[!is.finite(v)] <- NA
      x[[col]] <- v
    }
  }

  # Missing values in OpenRES variables, on one line.
  num_vars <- setdiff(intersect(OPENRES_VARS, attr_cols), "GEO")
  n_na <- vapply(num_vars, function(col) sum(is.na(x[[col]])), numeric(1))
  n_na <- n_na[n_na > 0]
  if (length(n_na) > 0) {
    issues <- c(issues, sprintf("Missing values (segments): %s.",
                                paste(sprintf("%s %d", names(n_na), as.integer(n_na)), collapse = ", ")))
  }

  # Gower divides each variable by its range, so a few extreme values can leave
  # a variable with little say in the classification.
  squeezed <- num_vars[vapply(num_vars, function(col) is_squeezed(x[[col]]), logical(1))]
  if (length(squeezed) > 0) {
    issues <- c(issues, sprintf(
      "Extreme values: 99%% of segments fall in the lower third of the range of %s. Check the largest values in OpenRES; Gower distance scales by the range, so %s little weight.",
      paste(sprintf("%s (largest %s)", squeezed,
                    vapply(squeezed, function(col) format(signif(max(x[[col]], na.rm = TRUE), 4)), character(1))),
            collapse = ", "),
      if (length(squeezed) == 1) "it carries" else "they carry"))
  }

  missing_vars <- setdiff(OPENRES_VARS, attr_cols)
  if (length(missing_vars) == length(OPENRES_VARS)) {
    issues <- c(issues, "No OpenRES variables (ELE, PRE, VW ...) were found. Is this an OpenRES output?")
  }

  if (nrow(x) > WARN_SEGMENTS) {
    issues <- c(issues, sprintf(
      "%s segments is a large network: clustering needs a distance between every pair of segments and may take several minutes and a lot of memory.",
      format(nrow(x), big.mark = ",")
    ))
  }

  list(sf = x, issues = issues, geom = geom, name = name)
}

#' TRUE when 99% of the values sit in the lowest third of the range.
is_squeezed <- function(v) {
  v <- v[!is.na(v)]
  if (!is.numeric(v) || length(v) < 100 || diff(range(v)) == 0) return(FALSE)
  unname(stats::quantile(v, 0.99) - min(v)) / diff(range(v)) < 1 / 3
}

#' Names of the numeric attribute columns that could be clustered.
#'
#' Identifier columns (t_ID, OBJECTID, anything ending in "id") are left out.
numeric_columns <- function(x) {
  df <- sf::st_drop_geometry(x)
  cols <- names(df)[vapply(df, is.numeric, logical(1))]
  cols <- setdiff(cols, ".fpz_id")
  is_id <- grepl("(^|_)id$|^(object|o)?fid$|^objectid$|reachcode|nhdplusid|comid",
                 cols, ignore.case = TRUE) | grepl("ID$", cols)
  cols <- cols[!is_id | cols %in% OPENRES_VARS]
  # OpenRES variables first, in their usual order.
  c(intersect(OPENRES_VARS, cols), setdiff(cols, OPENRES_VARS))
}

#' Names of text/factor columns with a manageable number of categories.
categorical_columns <- function(x) {
  df <- sf::st_drop_geometry(x)
  cols <- names(df)[vapply(df, function(v) {
    (is.character(v) || is.factor(v)) && length(unique(stats::na.omit(v))) %in% 2:30
  }, logical(1))]
  c(intersect("GEO", cols), setdiff(cols, "GEO"))
}

# Stream network fields ----------------------------------------------------
# OpenRES outputs carry whatever attributes the input stream network had
# (NHDPlus, HydroRIVERS, a national hydrography layer ...), or none at all
# beyond t_ID. These fields are optional and chosen after upload; the
# guesses below only pre-fill the choices.

RIVER_ID_GUESSES <- c("GNIS_ID", "gnis_id", "MAIN_RIV", "main_riv", "river_id", "RIVER_ID",
                      "RiverID", "stream_id", "STREAM_ID", "StreamID")
RIVER_NAME_GUESSES <- c("GNIS_Name", "GNIS_NAME", "gnis_name", "RIV_NAME", "river_name",
                        "RIVER_NAME", "RiverName", "stream_name", "STREAM_NAME", "StreamName",
                        "NAME", "Name", "name")

#' Attribute columns that could describe the stream network (not OpenRES
#' variables, not empty).
network_field_choices <- function(x) {
  df <- sf::st_drop_geometry(x)
  cols <- setdiff(names(df), c(OPENRES_VARS, ".fpz_id"))
  cols[vapply(df[cols], function(v) any(!is.na(v)), logical(1))]
}

guess_field <- function(x, guesses) {
  hit <- intersect(guesses, network_field_choices(x))
  if (length(hit)) hit[1] else ""
}

#' Text columns that could be used to leave segments out (e.g. NHD fcode_desc).
exclude_field_choices <- function(x) {
  df <- sf::st_drop_geometry(x)
  cols <- network_field_choices(x)
  cols[vapply(df[cols], function(v) {
    (is.character(v) || is.factor(v)) && length(unique(stats::na.omit(v))) %in% 2:50
  }, logical(1))]
}

guess_exclude_field <- function(x) {
  if ("fcode_desc" %in% exclude_field_choices(x)) "fcode_desc" else ""
}

plural <- function(n) if (n == 1) "" else "s"
