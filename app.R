# CitiBIM Map Maker: web app (trial version)
# Upload a layer, fill in the text fields, preview the map, download it.

options(shiny.maxRequestSize = 100 * 1024^2)   # uploads up to 100 MB

library(shiny)
library(colourpicker)
library(terra)
library(sf)
library(png)
library(maptiles)   # listed explicitly so the deployment includes it
library(leaflet)    # live map in the map panel
library(classInt)   # natural breaks (Jenks) for turning continuous rasters into classes
source("R/citibim_map.R")

LOGO  <- "www/CitiBIM Logo blue.png"
INSET <- "www/Africa_inset.png"

# Nigeria-wide elevation hosted online (Cloudflare R2). It is read remotely:
# only the part under the map is downloaded, never the whole file.
DEM_URL    <- "https://pub-4b78ab5a5e414713b955eb52f6a440c1.r2.dev/DEM/nigeria_dem.vrt"
DEM_VSI    <- paste0("/vsicurl/", DEM_URL)
DEM_CREDIT <- "SRTM (NASA/USGS)"   # added to Credits; confirm it matches the DEM you hosted

# State and LGA boundaries (GRID3 Nigeria) for the top-right locator map, hosted as
# GeoJSON. Leave the column settings as NULL to detect them from common names, or
# name them if the check reports that a column was not found.
STATES_URL      <- "https://pub-4b78ab5a5e414713b955eb52f6a440c1.r2.dev/Vector/states.geojson"
LGA_URL         <- "https://pub-4b78ab5a5e414713b955eb52f6a440c1.r2.dev/Vector/lga.geojson"
STATE_COL       <- NULL   # column with the state name in the states file
LGA_COL         <- NULL   # column with the LGA name in the LGA file
LGA_STATE_COL   <- NULL   # column with the parent state in the LGA file (optional)
BOUNDARY_CREDIT <- "Boundaries: GRID3"

# Africa map for the bottom-left inset, drawn from data (Nigeria is highlighted
# automatically). If it cannot be loaded, the PNG in INSET is used instead.
AFRICA_URL      <- "https://pub-4b78ab5a5e414713b955eb52f6a440c1.r2.dev/Vector/Africa.json"
AFRICA_NAME_COL <- NULL   # column holding the country name (optional; Nigeria is found anyway)
AFRICA_CREDIT   <- ""     # source of Africa.json, e.g. "Africa boundaries: <source>"; added to Credits

try(terra::setGDALconfig(c("GDAL_DISABLE_READDIR_ON_OPEN=EMPTY_DIR",
                           "CPL_VSIL_CURL_ALLOWED_EXTENSIONS=.tif,.tiff,.vrt",
                           "GDAL_HTTP_MAX_RETRY=3", "GDAL_HTTP_RETRY_DELAY=1")),
    silent = TRUE)

# TRUE once the hosted DEM has opened successfully (re-tested after a failure)
dem_online <- local({
  ok <- FALSE
  function() {
    if (!ok) ok <<- tryCatch({ r <- rast(DEM_VSI); nlyr(r) == 1L }, error = function(e) FALSE)
    ok
  }
})

# The boundaries are read once, when someone first asks for a locator map, and kept.
# A failure is remembered for a minute so a broken link does not slow every map.
bnd_state <- new.env()
get_boundaries <- function() {
  if (!is.null(bnd_state$data)) return(bnd_state$data)
  if (!is.null(bnd_state$failed) && difftime(Sys.time(), bnd_state$failed, units = "secs") < 60) return(NULL)
  bnd_state$data <- tryCatch(
    citibim_load_boundaries(STATES_URL, LGA_URL, state_col = STATE_COL, lga_col = LGA_COL,
                            lga_state_col = LGA_STATE_COL),
    error = function(e) { bnd_state$failed <- Sys.time(); bnd_state$error <- conditionMessage(e); NULL })
  bnd_state$data
}

# The Africa file is read once, when first needed, and kept (a failure is remembered for a minute).
africa_state <- new.env()
get_africa <- function() {
  if (!is.null(africa_state$data)) return(africa_state$data)
  if (!is.null(africa_state$failed) && difftime(Sys.time(), africa_state$failed, units = "secs") < 60) return(NULL)
  africa_state$data <- tryCatch(citibim_load_africa(AFRICA_URL, name_col = AFRICA_NAME_COL),
                                error = function(e) { africa_state$failed <- Sys.time(); NULL })
  africa_state$data
}

RAMPS <- list(
  "Blue (low to high)" = c("#f7fbff", "#6baed6", "#08306b"),
  "Elevation (blue, green, yellow, red)" = c("#2b83ba", "#abdda4", "#ffffbf", "#fdae61", "#d7191c"),
  "Green to brown" = c("#f7fcb9", "#78c679", "#238443", "#8c510a"),
  "Yellow to red" = c("#ffffb2", "#fd8d3c", "#bd0026"),
  "Grey (light to dark)" = c("#f2f2f2", "#7f7f7f", "#000000"),
  "Red (low to high)" = c("#fff5f0", "#fb6a4a", "#67000d")
)

# Starting palettes for class colours (every colour can still be edited afterwards).
# Palettes for ordered classes made from a continuous raster (low values light, high values dark).
SEQ_PALETTES <- c("YlGnBu", "Blues 3", "Greens 3", "YlOrRd", "Reds 3", "Purples 3", "Viridis", "Spectral", "Terrain", "Zissou 1")
seq_cols <- function(n, name)
  grDevices::hcl.colors(n, name, rev = name %in% c("YlGnBu", "Blues 3", "Greens 3", "YlOrRd", "Reds 3", "Purples 3"))
CLASS_PALETTES <- c("Dark 3", "Set 2", "Set 3", "Pastel 1", "Harmonic", "Dynamic", "Spectral", "Viridis", "Zissou 1")

# A button that always reaches the server, even when it is drawn again (see CitiBIMClear).
evt_btn <- function(id, label, class = "btn btn-default btn-sm")
  tags$button(type = "button", class = class, label,
              onclick = sprintf("Shiny.setInputValue('%s', Math.random(), {priority: 'event'})", id))

`%||%` <- function(a, b) if (is.null(a) || (length(a) == 1 && is.na(a))) b else a

# polygon, line or point, the same way the map engine decides it (mixed layers count as polygon)
geom_kind <- function(g) if (grepl("POLYGON", g)) "polygon" else if (grepl("LINE", g)) "line" else "point"

# One SVG symbol per feature for the live map (shapes other than the circle).
svg_icon_urls <- function(shape, fill, fop, stroke, sw, px) {
  one <- function(f, s) {
    pad <- ceiling(sw) + 1; W <- s + 2 * pad; c0 <- pad + s / 2
    body <- switch(shape,
      square = sprintf("<rect x='%.1f' y='%.1f' width='%.1f' height='%.1f'", pad, pad, s, s),
      diamond = sprintf("<polygon points='%.1f,%.1f %.1f,%.1f %.1f,%.1f %.1f,%.1f'", c0, pad, pad + s, c0, c0, pad + s, pad, c0),
      triangle = sprintf("<polygon points='%.1f,%.1f %.1f,%.1f %.1f,%.1f'", c0, pad, pad + s, pad + s, pad, pad + s),
      triangle_down = sprintf("<polygon points='%.1f,%.1f %.1f,%.1f %.1f,%.1f'", pad, pad, pad + s, pad, c0, pad + s))
    svg <- sprintf("<svg xmlns='http://www.w3.org/2000/svg' width='%.0f' height='%.0f'>%s fill='%s' fill-opacity='%.2f' stroke='%s' stroke-width='%.1f'/></svg>",
                   W, W, body, f, fop, if (sw > 0) stroke else "none", sw)
    paste0("data:image/svg+xml;charset=utf-8,", utils::URLencode(svg, reserved = TRUE))
  }
  vapply(seq_along(px), function(i) one(fill[i], px[i]), "")
}

# Input id for a raster class, built from the class VALUE (not its row position).
# A minus sign becomes "m" and a decimal point "p" so the id stays valid.
class_id <- function(prefix, value)
  paste0(prefix, gsub("\\.", "p", gsub("-", "m", format(value, scientific = FALSE, trim = TRUE))))

# Missing credits would leave a source off every map, so say so when the app starts.
if (!nzchar(AFRICA_CREDIT))
  message("CitiBIM Map Maker: AFRICA_CREDIT is empty, so the Africa inset has no source line.")

# Copies an upload to its own folder under its real name. A zip is unpacked and
# the first map file inside it is returned.
stage_upload <- function(f) {
  if (is.null(f) || !nrow(f)) return(NULL)
  d <- tempfile("up_"); dir.create(d)
  dest <- file.path(d, basename(f$name[1]))
  file.copy(f$datapath[1], dest)
  if (tolower(tools::file_ext(dest)) == "zip") {
    unzip(dest, exdir = d, junkpaths = TRUE)
    hits <- list.files(d, pattern = "\\.(shp|gpkg|geojson|json|tif|tiff)$",
                       full.names = TRUE, ignore.case = TRUE)
    if (!length(hits)) stop("The zip file has no .shp, .gpkg, .geojson or .tif file in it.")
    return(hits[1])
  }
  dest
}

STEPS      <- c("data", "style", "text", "layout", "export")
STEP_NAMES <- c("Data", "Style", "Text", "Layout", "Export")
LEG_LABELS <- c(symbols = "Symbols", doughnut = "Doughnut chart", bar = "Bar chart",
                ramp = "Colour bar", flow = "Flow (lines)")

lab  <- function(x) tags$label(class = "control-label", x)
seg  <- function(id, choices) div(class = "seg", radioButtons(id, NULL, choices, inline = TRUE))
pane <- function(title, lead, ...) div(class = "pane", h1(title), p(class = "lead", lead), ...)
drop_zone <- function(id, hint, accept)
  div(class = "drop",
      fileInput(id, NULL, accept = accept, buttonLabel = "Choose a file",
                placeholder = "or drop it here", width = "100%"),
      div(class = "drop-hint", hint))

ui <- fluidPage(
  title = "CitiBIM Map Maker",
  tags$head(
    tags$link(rel = "stylesheet",
              href = "https://fonts.googleapis.com/css2?family=Inter:wght@400;500;600;700&display=swap"),
    tags$link(rel = "stylesheet", href = "citibim.css"),
    # Remove button: clears the file box in the browser straight away and tells the server
    # with an "event" value, which is always delivered (a re-drawn action button could
    # repeat its old click count and be ignored, which looked like a frozen button).
    tags$script(HTML("window.CitiBIMClear = function(id, btn) {
      if (btn) { btn.disabled = true; btn.textContent = 'Removing...'; }
      var $i = $('#' + id); $i.val('');
      $i.closest('.input-group').find('input[type=text]').val('');
      $('#' + id + '_progress').css('visibility', 'hidden');
      Shiny.setInputValue(id, null, {priority: 'event'}); };
      $(document).on('click', '.shiny-colour-input', function() {
        var el = this;
        setTimeout(function() {
          var pn = $(el).closest('.shiny-input-container').find('.colourpicker-panel:visible')[0];
          if (pn && pn.scrollIntoView) pn.scrollIntoView({block: 'nearest', behavior: 'smooth'});
        }, 150); });"))),
  div(class = "top",
      div(class = "brand", "CitiBIM", span("Map Maker")),
      tags$img(src = "CitiBIM%20Logo%20blue.png", alt = "CitiBIM Nigeria Limited", height = "34")),
  div(class = "app",
    div(class = "panel",
      tabsetPanel(id = "step",
        tabPanel("Data", value = "data",
          pane("Data", "Add the layer you want to map.",
            lab("Map layer"),
            conditionalPanel("!output.has_layer_file",
              drop_zone("layer", "Drop a GeoTIFF, or a zipped shapefile, GeoPackage or GeoJSON",
                        c(".tif", ".tiff", ".zip", ".gpkg", ".geojson", ".json"))),
            uiOutput("layer_card"),
            lab("Area of interest (optional)"),
            conditionalPanel("!output.has_aoi_file",
              drop_zone("aoi", "Drop a zipped shapefile, GeoPackage or GeoJSON",
                        c(".zip", ".gpkg", ".geojson", ".json"))),
            uiOutput("aoi_card"),
            p(class = "hint", "A shapefile must be one .zip holding the .shp, .dbf, .shx and .prj files. ",
              "If a GeoTIFF has a background value, set it as no data in the Style step."))),
        tabPanel("Style", value = "style",
          pane("Style", "Choose how the layer is coloured and how the legend looks.",
            uiOutput("layer_options"), uiOutput("aoi_style"), uiOutput("legend_ui"), div(class = "pick-room"))),
        tabPanel("Text", value = "text",
          pane("Text", "Fill in the words that appear on the finished map.",
            textInput("title", "Title", "Map title"),
            textInput("subtitle", "Subtitle", ""),
            textInput("author", "Author", ""),
            textInput("credits", "Credits", ""),
            textInput("legend_title", "Legend title", "Legend"),
            textAreaInput("writeup", "About this map (write-up)", "", rows = 4,
                          placeholder = "Explain what the map shows and where the data comes from."),
            uiOutput("writeup_note"))),
        tabPanel("Layout", value = "layout",
          pane("Layout", "Set the page and the locator map. The basemap and coordinate ticks are added automatically.",
            lab("Page"),
            seg("orientation", c(Portrait = "portrait", Landscape = "landscape", Automatic = "auto")),
            lab("Locator map (top right)"),
            seg("loc_level", c(Automatic = "auto", Nothing = "none", "State(s)" = "state", "LGA(s)" = "lga")),
            conditionalPanel("input.loc_level == 'state'",
              selectizeInput("loc_states", "State(s) to highlight", choices = NULL, multiple = TRUE,
                             options = list(placeholder = "Choose one or more states"))),
            conditionalPanel("input.loc_level == 'lga'",
              selectizeInput("loc_lgas", "LGA(s) to highlight", choices = NULL, multiple = TRUE,
                             options = list(placeholder = "Type to search, e.g. Shiroro"))),
            uiOutput("loc_note"))),
        tabPanel("Export", value = "export",
          pane("Export", "Check the summary, then download the full-quality map below the preview.",
            uiOutput("summary"),
            p(class = "hint", "The preview is a quick draft. The download is full quality and exact, ",
              "and can take a minute for large layers.")))),
      div(class = "nav",
          conditionalPanel("input.step != 'data'", actionButton("back", "Back")),
          div(class = "nav-r",
              conditionalPanel("input.step != 'export'", actionButton("nxt", "Next: Style", class = "btn-primary"))))),
    div(class = "main",
      div(class = "mh",
          div(h2("Map"), p("A live map of your area. Press Preview map to see the finished layout.")),
          actionButton("go", "Preview map", class = "btn-primary")),
      div(class = "mapbox", leafletOutput("live", height = "100%")),
      div(class = "bar",
          tags$b("Before you download"), uiOutput("checks", inline = TRUE), span(class = "sp"),
          div(class = "fmt", selectInput("fmt", "Format", c(PNG = "png", PDF = "pdf"), width = "110px")),
          uiOutput("dl_ui", inline = TRUE)),
      p(class = "note", em("Trial version on a public link. Please use non-sensitive data only. ",
                           "Uploaded files are used only to draw your map.")))))

server <- function(input, output, session) {

  note <- function(msg, type = "error", duration = NULL)
    showNotification(msg, type = type, duration = duration)

  # ---- temp file housekeeping --------------------------------------------------
  # Everything this session writes under tempdir() (staged uploads, preview images)
  # is removed when the session ends, and earlier copies are removed as soon as a
  # newer one replaces them, so a long-running server does not slowly fill its disk.
  staged_dirs <- character()
  stage <- function(f) {
    p <- stage_upload(f)
    if (!is.null(p)) staged_dirs <<- c(staged_dirs, dirname(p))
    p
  }
  session$onSessionEnded(function() {
    unlink(staged_dirs, recursive = TRUE)
    p <- isolate(preview_file())
    if (!is.null(p)) unlink(p)
  })

  # Read the state/LGA and Africa boundary files once, right after the page has appeared, so
  # the first upload does not wait for the download. They are kept and shared by everyone.
  session$onFlushed(function() {
    try(get_boundaries(), silent = TRUE)
    try(get_africa(), silent = TRUE)
  }, once = TRUE)

  # ---- uploads ---------------------------------------------------------------
  layer_info <- reactive({
    req(input$layer)
    tryCatch({
      p <- stage(input$layer)
      if (tolower(tools::file_ext(p)) %in% c("tif", "tiff")) {
        r <- rast(p)
        if (nlyr(r) != 1L) stop("The raster has more than one band. Please upload a single-band raster.")
        list(type = "raster", path = p, r = r)
      } else {
        x <- st_read(p, quiet = TRUE)
        list(type = "vector", path = p,
             geom = paste(unique(as.character(st_geometry_type(x))), collapse = ", "),
             n = nrow(x), fields = setdiff(names(x), attr(x, "sf_column")),
             attrs = sf::st_drop_geometry(x))
      }
    }, error = function(e) { note(paste("Could not read the layer:", conditionMessage(e))); NULL })
  })

  aoi_path <- reactive({
    if (is.null(input$aoi)) return(NULL)
    tryCatch(stage(input$aoi),
             error = function(e) { note(paste("Could not read the AOI:", conditionMessage(e))); NULL })
  })

  # Relief shading always comes from the hosted Nigeria elevation. This is a plain
  # function (not a reactive) so a failed connection is retried on the next map.
  dem_path <- function() {
    if (dem_online()) return(DEM_VSI)
    note("The hosted Nigeria elevation could not be reached, so the map is drawn without terrain shading.",
         "warning", 10)
    NULL
  }

  # ---- raster classes --------------------------------------------------------
  raster_sample <- reactive({
    li <- layer_info(); req(li$type == "raster")
    s <- spatSample(li$r, 10000, method = "regular", na.rm = TRUE, as.df = TRUE)[[1]]
    s[is.finite(s)]
  })
  # approximate share of each class, from the same regular sample
  class_share <- reactive({
    v <- class_values(); s <- raster_sample()
    nd <- input$nodata %||% NA
    if (!is.na(nd)) s <- s[s != nd]
    if (!length(s)) return(rep(NA_real_, length(v)))
    vapply(v, function(x) 100 * mean(s == x), numeric(1))
  })

  # NULL = values are not whole numbers (so continuous)
  raster_values <- reactive({
    li <- layer_info(); req(li$type == "raster")
    r <- li$r
    s <- raster_sample()
    if (!length(s)) return(numeric())
    if (any(s != round(s))) return(NULL)
    su <- sort(unique(s))
    if (length(su) > 60) return(su)     # clearly many values: no need to read every cell
    withProgress(message = "Reading the raster's values...", value = 0.4, {
      v <- sort(terra::unique(r)[[1]])
      v[is.finite(v)]
    })
  })

  eff_mode <- reactive({
    li <- layer_info(); req(li$type == "raster")
    m <- input$rmode %||% "auto"
    if (m != "auto") return(m)
    v <- raster_values()
    if (is.null(v) || length(v) > 20) "continuous" else "categorical"
  })

  class_values <- reactive({
    v <- raster_values()
    if (is.null(v)) return(numeric())
    nd <- input$nodata %||% NA
    if (!is.na(nd)) v <- setdiff(v, nd)
    v
  })

  # A raster whose values are not whole-number classes (or that has more than 50 of them)
  # cannot be shown as categories directly, so it is grouped into n classes by natural breaks.
  needs_breaks <- reactive({
    li <- layer_info(); req(li$type == "raster")
    if (eff_mode() != "categorical") return(FALSE)
    v <- raster_values()
    is.null(v) || length(v) > 50
  })
  # Sample used for the breaks: only cells inside the AOI when one is given.
  break_sample <- reactive({
    li <- layer_info(); req(li$type == "raster")
    r <- li$r
    ap <- aoi_path()
    if (is.null(ap)) return(raster_sample())
    tryCatch({
      av <- vect(st_transform(st_read(ap, quiet = TRUE), crs(r)))
      e <- terra::intersect(ext(av), ext(r))
      if (is.null(e)) return(raster_sample())
      w <- r; window(w) <- e
      pts <- spatSample(w, 20000, method = "regular", as.points = TRUE, na.rm = TRUE)
      pts <- pts[terra::is.related(pts, av, "intersects"), ]
      s <- as.numeric(terra::values(pts)[[1]])
      s <- s[is.finite(s)]
      if (length(s) < 50) raster_sample() else s
    }, error = function(e) raster_sample())
  })
  class_breaks <- reactive({
    req(needs_breaks())
    n <- max(2L, min(15L, as.integer(input$nbreaks %||% 5)))
    s <- break_sample()
    nd <- input$nodata %||% NA
    if (!is.na(nd)) s <- s[s != nd]
    s <- s[is.finite(s)]
    validate(need(length(s) > 1 && length(unique(s)) > 1, "There are not enough different values to make classes."))
    lo <- min(s); hi <- max(s)
    s3 <- if (length(s) > 3000) s[round(seq(1, length(s), length.out = 3000))] else s
    k <- min(n, length(unique(s3)))
    b <- tryCatch(classInt::classIntervals(s3, k, style = "jenks")$brks,
                  error = function(e) stats::quantile(s3, probs = seq(0, 1, length.out = k + 1), names = FALSE))
    b <- sort(unique(as.numeric(b)))
    b[1] <- lo; b[length(b)] <- hi
    b <- sort(unique(b))
    validate(need(length(b) >= 2, "There are not enough different values to make classes."))
    k <- length(b) - 1L
    ci <- cut(s, b, include.lowest = TRUE, labels = FALSE)
    list(breaks = b, n = k, labels = citibim_break_labels(b),
         share = 100 * tabulate(ci, nbins = k) / sum(!is.na(ci)))
  })
  break_classes_df <- function() {
    cb <- class_breaks()
    data.frame(
      value = seq_len(cb$n),
      label = vapply(seq_len(cb$n), function(i) {
        x <- input[[paste0("bk_label_", i)]]
        if (is.null(x) || !nzchar(trimws(x))) cb$labels[i] else x }, ""),
      color = vapply(seq_len(cb$n), function(i) input[[paste0("bk_color_", i)]] %||% "#888888", ""),
      stringsAsFactors = FALSE)
  }

  output$layer_options <- renderUI({
    li <- layer_info(); req(li)
    if (li$type == "raster") {
      tagList(
        lab("Raster type"),
        seg("rmode", c(Automatic = "auto", Categories = "categorical", Continuous = "continuous")),
        lab("Value to treat as no data"),
        div(class = "nd", numericInput("nodata", NULL, value = NA)),
        uiOutput("raster_style"))
    } else {
      tagList(
        lab("Colour the features"),
        seg("vmode", c("One colour" = "single", "By category" = "categorical", "By value" = "graduated")),
        conditionalPanel("input.vmode != 'single'",
                         lab("Column"), selectInput("field", NULL, choices = li$fields)),
        conditionalPanel("input.vmode == 'graduated'",
                         lab("Number of classes"), numericInput("nclass", NULL, 5, min = 2, max = 10)),
        uiOutput("vec_style"), uiOutput("vec_geom"))
    }
  })

  # ---- editable colour ramp (continuous rasters and graduated polygons) ---------
  # rv$base holds the starting colours (a preset, or the last edit when a colour is added or
  # removed); the colour boxes are the live values. Boxes are redrawn only when rv$ver changes.
  rv <- reactiveValues(base = RAMPS[[2]], ver = 0L, preset = names(RAMPS)[2])
  observeEvent(layer_info(), {
    li <- layer_info()
    nm <- if (li$type == "raster") names(RAMPS)[2] else names(RAMPS)[1]
    rv$preset <- nm; rv$base <- RAMPS[[nm]]; rv$ver <- rv$ver + 1L
  }, ignoreNULL = TRUE)
  observeEvent(input$ramp, {
    if (!identical(input$ramp, rv$preset) && input$ramp %in% names(RAMPS)) {
      rv$preset <- input$ramp; rv$base <- RAMPS[[input$ramp]]; rv$ver <- rv$ver + 1L
    }
  }, ignoreInit = TRUE)
  ramp_edit <- function() {
    b <- rv$base
    vapply(seq_along(b), function(i) input[[paste0("rampc_", i)]] %||% b[i], "")
  }
  ramp_cols <- reactive({
    cols <- ramp_edit()
    if (isTRUE(input$ramp_rev)) rev(cols) else cols
  })
  observeEvent(input$ramp_add, {
    cur <- ramp_edit(); rv$base <- c(cur, cur[length(cur)]); rv$ver <- rv$ver + 1L
  })
  observeEvent(input$ramp_del, {
    cur <- ramp_edit()
    if (length(cur) > 2) { rv$base <- cur[-length(cur)]; rv$ver <- rv$ver + 1L }
  })
  output$ramp_stops <- renderUI({
    rv$ver
    b <- isolate(rv$base)
    div(class = "stops", lapply(seq_along(b), function(i)
      colourInput(paste0("rampc_", i), NULL, value = b[i], showColour = "background")))
  })
  output$ramp_preview <- renderUI(
    div(class = "ramp-bar", style = sprintf("background:linear-gradient(90deg,%s)",
                                            paste(ramp_cols(), collapse = ","))))
  ramp_ui <- function() {
    swatch <- function(n) tagList(
      tags$i(class = "rs", style = sprintf("background:linear-gradient(90deg,%s)",
                                           paste(RAMPS[[n]], collapse = ","))), n)
    tagList(lab("Colour ramp"),
            div(class = "rps", radioButtons("ramp", NULL, choiceNames = lapply(names(RAMPS), swatch),
                                            choiceValues = names(RAMPS), selected = isolate(rv$preset))),
            lab("Edit the colours"),
            uiOutput("ramp_preview"),
            uiOutput("ramp_stops"),
            div(class = "stops-btns",
                evt_btn("ramp_add", "Add colour"), evt_btn("ramp_del", "Remove last"),
                checkboxInput("ramp_rev", "Reverse", FALSE)))
  }

  # ---- area of interest: fill, outline, opacity and legend entry -----------------
  output$aoi_style <- renderUI({
    req(aoi_path())
    keep <- function(id, default) isolate(input[[id]]) %||% default
    tagList(
      tags$hr(class = "aoi-hr"),
      lab("Area of interest"),
      div(class = "aoi-grid",
          div(tags$small("Fill"), colourInput("aoi_fill", NULL, value = keep("aoi_fill", "#FFFFFF"), showColour = "background")),
          div(tags$small("Outline"), colourInput("aoi_line", NULL, value = keep("aoi_line", "#444444"), showColour = "background"))),
      sliderInput("aoi_fill_op", "Fill opacity (%)", min = 0, max = 100, step = 5,
                  value = keep("aoi_fill_op", 0), ticks = FALSE),
      sliderInput("aoi_lwd", "Outline width", min = 0.2, max = 4, step = 0.1,
                  value = keep("aoi_lwd", 0.9), ticks = FALSE),
      checkboxInput("aoi_leg", "Show in the legend", keep("aoi_leg", TRUE)),
      conditionalPanel("input.aoi_leg", textInput("aoi_label", "Legend label", keep("aoi_label", "Area of interest"))))
  })

  output$raster_style <- renderUI({
    req(layer_info()$type == "raster")
    m <- eff_mode()
    if (m == "continuous") {
      ramp_ui()
    } else if (needs_breaks()) {
      bp <- isolate(input$bk_pal) %||% "YlGnBu"
      tagList(
        lab("Number of classes"),
        div(class = "nd", numericInput("nbreaks", NULL, isolate(input$nbreaks) %||% 5, min = 2, max = 15, step = 1)),
        p(class = "hint", "These values are continuous, so they are grouped into classes using natural breaks (Jenks). ",
          "Class limits are worked out from a sample of the cells inside the map area."),
        div(class = "hd", tags$b("Classes"), span("Share of mapped area (approx.)")),
        div(class = "pal-row", selectInput("bk_pal", NULL, SEQ_PALETTES, selected = bp),
            evt_btn("bk_apply", "Apply palette")),
        uiOutput("break_rows"))
    } else {
      v <- class_values()
      validate(need(length(v) > 0 && length(v) <= 50,
                    "This raster needs 1 to 50 whole-number classes. Choose Continuous values instead."))
      pal <- isolate(input$cl_pal) %||% "Dark 3"
      cols <- grDevices::hcl.colors(length(v), pal)
      sh <- class_share()
      # Inputs are keyed by class VALUE, and a class keeps the colour and label already
      # chosen for it, so changing "no data" cannot move edits onto other classes.
      tagList(
        div(class = "hd", tags$b("Classes"), span("Share of mapped area (approx.)")),
        div(class = "pal-row",
            selectInput("cl_pal", NULL, CLASS_PALETTES, selected = pal),
            evt_btn("cl_pal_apply", "Apply palette")),
        div(class = "cls", lapply(seq_along(v), function(i)
          div(class = "crow",
              colourInput(class_id("cl_color_", v[i]), NULL,
                          value = isolate(input[[class_id("cl_color_", v[i])]]) %||% cols[i],
                          showColour = "background"),
              textInput(class_id("cl_label_", v[i]), NULL,
                        value = isolate(input[[class_id("cl_label_", v[i])]]) %||% as.character(v[i])),
              span(class = "pct", if (is.na(sh[i])) "" else sprintf("%.1f%%", sh[i]))))))
    }
  })
  output$break_rows <- renderUI({
    cb <- class_breaks()
    cols <- seq_cols(cb$n, isolate(input$bk_pal) %||% "YlGnBu")
    div(class = "cls", lapply(seq_len(cb$n), function(i)
      div(class = "crow",
          colourInput(paste0("bk_color_", i), NULL, value = cols[i], showColour = "background"),
          textInput(paste0("bk_label_", i), NULL, value = cb$labels[i]),
          span(class = "pct", sprintf("%.1f%%", cb$share[i])))))
  })
  observeEvent(input$bk_apply, {
    cb <- class_breaks()
    cols <- seq_cols(cb$n, input$bk_pal %||% "YlGnBu")
    for (i in seq_len(cb$n)) updateColourInput(session, paste0("bk_color_", i), value = cols[i])
  })
  observeEvent(input$cl_pal_apply, {
    v <- class_values(); req(length(v) > 0)
    cols <- grDevices::hcl.colors(length(v), input$cl_pal %||% "Dark 3")
    for (i in seq_along(v)) updateColourInput(session, class_id("cl_color_", v[i]), value = cols[i])
  })

  # ---- vector colours: one colour, a colour and label per category, or a ramp -------
  vector_cats <- reactive({
    li <- layer_info(); req(li$type == "vector")
    f <- input$field; req(f, f %in% names(li$attrs))
    v <- li$attrs[[f]]
    sort(unique(as.character(v[!is.na(v)])))
  })
  output$vec_style <- renderUI({
    li <- layer_info(); req(li$type == "vector")
    m <- input$vmode %||% "single"
    if (m == "single") {
      tagList(lab("Colour"),
              colourInput("symcol", NULL, value = isolate(input$symcol) %||% CITIBIM_BLUE,
                          showColour = "background"),
              lab("Legend label"), textInput("symlab", NULL, isolate(input$symlab) %||% "Feature"))
    } else if (m == "categorical") {
      cats <- vector_cats()
      validate(need(length(cats) > 0 && length(cats) <= 50,
                    "This column needs 1 to 50 different values. Choose another column, or By value."))
      pal <- isolate(input$vc_pal) %||% "Dark 3"
      cols <- grDevices::hcl.colors(length(cats), pal)
      tagList(
        lab("Colours and labels"),
        div(class = "pal-row", selectInput("vc_pal", NULL, CLASS_PALETTES, selected = pal),
            evt_btn("vc_apply", "Apply palette")),
        div(class = "cls", lapply(seq_along(cats), function(i)
          div(class = "crow",
              colourInput(paste0("vc_color_", i), NULL, value = cols[i], showColour = "background"),
              textInput(paste0("vc_label_", i), NULL, value = cats[i]),
              span(class = "pct", "")))))
    } else if (grepl("POLYGON", li$geom)) {
      ramp_ui()
    } else {
      tagList(lab("Colour"),
              colourInput("symcol", NULL, value = isolate(input$symcol) %||% CITIBIM_BLUE,
                          showColour = "background"),
              p(class = "hint", "Symbol size grows with the value."))
    }
  })
  # Symbol, line and polygon options (shape, size, opacity, outline, dash, line outline).
  output$vec_geom <- renderUI({
    li <- layer_info(); req(li$type == "vector")
    kind <- geom_kind(li$geom)
    keep <- function(id, default) isolate(input[[id]]) %||% default
    dashes <- c("Solid" = "solid", "Dashed" = "dashed", "Dotted" = "dotted", "Dash-dot" = "dotdash")
    grad <- "input.vmode == 'graduated'"
    outline_ui <- function(width_label)
      tagList(
        div(class = "aoi-grid",
            div(tags$small("Outline colour"),
                colourInput("v_outline", NULL, value = keep("v_outline", "#333333"), showColour = "background"))),
        sliderInput("v_outline_w", width_label, min = 0, max = 2, step = 0.05,
                    value = keep("v_outline_w", 0.15), ticks = FALSE))
    if (kind == "point") {
      tagList(tags$hr(class = "aoi-hr"), lab("Symbols"),
        selectInput("v_shape", "Shape",
                    c("Circle" = "circle", "Square" = "square", "Diamond" = "diamond",
                      "Triangle (up)" = "triangle", "Triangle (down)" = "triangle_down"),
                    selected = keep("v_shape", "circle")),
        conditionalPanel(paste0("!(", grad, ")"),
          sliderInput("v_size", "Size (mm)", min = 1, max = 12, step = 0.5, value = keep("v_size", 3), ticks = FALSE)),
        conditionalPanel(grad,
          sliderInput("v_size_rng", "Size range (mm)", min = 1, max = 14, step = 0.5,
                      value = keep("v_size_rng", c(2, 6)), ticks = FALSE)),
        sliderInput("v_fill_op", "Fill opacity (%)", min = 0, max = 100, step = 5, value = keep("v_fill_op", 100), ticks = FALSE),
        outline_ui("Outline width (mm)"))
    } else if (kind == "line") {
      tagList(tags$hr(class = "aoi-hr"), lab("Lines"),
        conditionalPanel(paste0("!(", grad, ")"),
          sliderInput("v_width", "Width (mm)", min = 0.2, max = 6, step = 0.1, value = keep("v_width", 0.8), ticks = FALSE)),
        conditionalPanel(grad,
          sliderInput("v_size_rng", "Width range (mm)", min = 0.2, max = 8, step = 0.1,
                      value = keep("v_size_rng", c(0.6, 4)), ticks = FALSE)),
        selectInput("v_dash", "Dash style", dashes, selected = keep("v_dash", "solid")),
        sliderInput("v_line_op", "Opacity (%)", min = 0, max = 100, step = 5, value = keep("v_line_op", 100), ticks = FALSE),
        lab("Line outline"),
        div(class = "aoi-grid",
            div(tags$small("Outline colour"),
                colourInput("v_casing", NULL, value = keep("v_casing", "#FFFFFF"), showColour = "background"))),
        sliderInput("v_casing_w", "Outline width (mm, 0 = none)", min = 0, max = 2, step = 0.05,
                    value = keep("v_casing_w", 0), ticks = FALSE))
    } else {
      tagList(tags$hr(class = "aoi-hr"), lab("Polygons"),
        sliderInput("v_fill_op", "Fill opacity (%)", min = 0, max = 100, step = 5, value = keep("v_fill_op", 100), ticks = FALSE),
        outline_ui("Outline width (mm, 0 = none)"),
        selectInput("v_dash", "Outline style", dashes, selected = keep("v_dash", "solid")))
    }
  })
  observeEvent(input$vc_apply, {
    cats <- vector_cats(); req(length(cats) > 0)
    cols <- grDevices::hcl.colors(length(cats), input$vc_pal %||% "Dark 3")
    for (i in seq_along(cats)) updateColourInput(session, paste0("vc_color_", i), value = cols[i])
  })

  # Legend styles the layer can use (from the map engine), so a wrong pick is never offered.
  legend_choices <- reactive({
    li <- layer_info(); req(li)
    kind <- if (li$type == "raster") "raster" else if (grepl("POLYGON", li$geom)) "polygon" else
      if (grepl("LINE", li$geom)) "line" else "point"
    mode <- if (kind == "raster") eff_mode() else (input$vmode %||% "single")
    ok <- tryCatch(citibim_legend_options(kind, mode), error = function(e) "symbols")
    c(Automatic = "auto", setNames(ok, LEG_LABELS[ok]))
  })
  output$legend_ui <- renderUI({
    ch <- legend_choices(); sel <- isolate(input$chart)
    tagList(lab("Legend style"),
            div(class = "chips", radioButtons("chart", NULL, ch, inline = TRUE,
                                              selected = if (!is.null(sel) && sel %in% ch) sel else "auto")))
  })

  classes_df <- function() {
    v <- class_values()
    data.frame(
      value = v,
      label = vapply(seq_along(v), function(i) {
        x <- input[[class_id("cl_label_", v[i])]]
        if (is.null(x) || !nzchar(trimws(x))) as.character(v[i]) else x
      }, ""),
      color = vapply(seq_along(v), function(i)
        input[[class_id("cl_color_", v[i])]] %||% "#888888", ""),
      stringsAsFactors = FALSE)
  }

  # ---- write-up (required) -----------------------------------------------------
  writeup_ok <- function() nzchar(trimws(input$writeup %||% ""))

  output$dl_ui <- renderUI({
    if (writeup_ok()) downloadButton("dl", "Download full-quality map")
    else tagList(
      tags$button("Download full-quality map", class = "btn btn-default disabled", disabled = "disabled"),
      tags$p(tags$small(em("Add the write-up (About this map) to enable the download."))))
  })

  # ---- locator map -------------------------------------------------------------
  # "Automatic" (the default) works out the LGA or state from the data when the map is drawn,
  # so nothing has to be chosen. Picking State(s) or LGA(s) instead lets the user change it.

  # Fills the State and LGA dropdowns and sets what is selected in them.
  fill_locator <- function(states = isolate(input$loc_states), lgas = isolate(input$loc_lgas)) {
    b <- get_boundaries()
    if (is.null(b)) {
      note(paste("The state and LGA boundaries could not be loaded:", bnd_state$error %||% "no connection"),
           "warning", 15)
      return(NULL)
    }
    ch <- citibim_boundary_choices(b)
    updateSelectizeInput(session, "loc_states", choices = ch$states, selected = states)
    updateSelectizeInput(session, "loc_lgas", choices = ch$lgas, selected = lgas, server = TRUE)
    b
  }

  # The area the map is about: the AOI if there is one, otherwise the layer's own footprint
  # (the cells that hold data, the hull of the features, or failing that its bounding box).
  study_area <- function() {
    ap <- aoi_path()
    if (!is.null(ap)) {
      a <- tryCatch(st_zm(st_read(ap, quiet = TRUE)), error = function(e) NULL)
      if (!is.null(a)) return(a)
    }
    d <- live_data()
    if (is.null(d)) return(NULL)
    box <- function() st_as_sfc(d$bbox)
    if (d$type == "vector") {
      g <- if (!is.null(d$x)) tryCatch(st_convex_hull(st_union(st_geometry(d$x))), error = function(e) NULL)
      return(if (is.null(g)) box() else g)
    }
    tryCatch({
      b <- live_raster_base()
      p <- terra::as.polygons(terra::ifel(is.na(b), NA, 1))
      if (!nrow(p)) stop("no data cells")
      st_geometry(st_as_sf(p))
    }, error = function(e) box())
  }

  # The LGA or state(s) the data falls in. A reactive is only worked out when something asks
  # for it (the preview, the download or the Layout note), so adding a file stays quick, and
  # the result is reused until the layer, AOI or no-data value changes. NULL = not found.
  detected_locator <- reactive({
    req(input$layer)
    li <- layer_info(); req(li)
    b <- get_boundaries()
    if (is.null(b)) return(NULL)
    tryCatch(citibim_detect_locator(b, study_area()), error = function(e) NULL)
  })

  # Choosing State(s) or LGA(s) starts from what was detected, ready to be changed.
  observeEvent(input$loc_level, {
    if (!input$loc_level %in% c("state", "lga")) return()
    r <- if (!is.null(input$layer)) tryCatch(detected_locator(), error = function(e) NULL)
    st <- isolate(input$loc_states); lg <- isolate(input$loc_lgas)
    if (!length(st) && !is.null(r)) st <- r$state
    if (!length(lg) && !is.null(r) && r$level == "lga") lg <- as.character(r$ids)
    fill_locator(states = st, lgas = lg)
  }, ignoreInit = TRUE)

  output$loc_note <- renderUI({
    if ((input$loc_level %||% "auto") != "auto") return(NULL)
    if (is.null(input$layer))
      return(p(class = "hint", "The state or LGA will be picked from your data once a layer is added."))
    r <- tryCatch(detected_locator(), error = function(e) NULL)
    if (is.null(r))
      p(class = "hint", "The state or LGA could not be found for this data, so no locator map is drawn. ",
        "Choose State(s) or LGA(s) above to pick one.")
    else
      p(class = "hint", r$text, " Choose State(s) or LGA(s) above to change it.")
  })

  # ---- drawing ---------------------------------------------------------------
  credits_text <- function() {
    parts <- c(trimws(input$credits %||% ""),
               if (nzchar(DEM_CREDIT) && dem_online()) paste0("Elevation: ", DEM_CREDIT))
    paste(parts[nzchar(parts)], collapse = ". ")
  }

  build_args <- function(out, dpi, max_cells, fast = FALSE) {
    li <- layer_info(); req(li)
    a <- list(
      aoi = aoi_path(), dem = dem_path(),
      title = input$title, subtitle = input$subtitle, author = input$author,
      credits = credits_text(), writeup = input$writeup,
      legend_title = input$legend_title, chart = input$chart %||% "auto",
      orientation = input$orientation,
      logo = LOGO, inset = INSET, out_file = out, dpi = dpi, max_cells = max_cells,
      basemap_cache = file.path(tempdir(), "tiles"), fast = fast,
      boundary_credit = BOUNDARY_CREDIT, africa_credit = AFRICA_CREDIT)
    a$africa <- get_africa()
    if (!is.null(a$aoi)) {                      # AOI is always drawn, in the chosen style
      a$aoi_outline <- TRUE
      a$aoi_style <- list(fill = input$aoi_fill %||% "#FFFFFF",
                          fill_opacity = (input$aoi_fill_op %||% 0) / 100,
                          outline = input$aoi_line %||% "#444444",
                          width = input$aoi_lwd %||% 0.9,
                          legend = isTRUE(input$aoi_leg %||% TRUE),
                          label = input$aoi_label %||% "Area of interest")
    }
    lvl <- input$loc_level %||% "auto"
    if (lvl == "auto") {
      r <- tryCatch(detected_locator(), error = function(e) NULL)
      if (!is.null(r)) {
        a$boundaries <- get_boundaries()
        a$locator <- if (r$level == "state") list(level = "state", names = r$names)
                     else list(level = "lga", ids = as.integer(r$ids))
      }
    } else if (lvl == "state" && length(input$loc_states)) {
      a$boundaries <- get_boundaries()
      a$locator <- list(level = "state", names = input$loc_states)
    } else if (lvl == "lga" && length(input$loc_lgas)) {
      a$boundaries <- get_boundaries()
      a$locator <- list(level = "lga", ids = as.integer(input$loc_lgas))
    }
    a$basemap <- "OpenStreetMap"     # always on (the engine skips it if the tiles cannot be fetched)
    a$coord_ticks <- TRUE            # always on
    if (li$type == "raster") {
      a$raster <- li$path
      m <- eff_mode()
      a$symbology <- m
      nd <- input$nodata %||% NA
      if (!is.na(nd)) a$nodata <- nd
      if (m == "categorical") {
        if (needs_breaks()) {
          a$class_breaks <- class_breaks()$breaks
          a$classes <- break_classes_df()
        } else a$classes <- classes_df()
      } else a$palette <- ramp_cols()
    } else {
      a$vector <- li$path
      a$symbology <- input$vmode %||% "single"
      if (a$symbology == "single") {
        a$symbol_color <- input$symcol %||% CITIBIM_BLUE
        a$symbol_label <- input$symlab %||% "Feature"
      } else {
        a$field <- input$field
        if (a$symbology == "categorical") {
          cats <- vector_cats()
          a$classes <- data.frame(
            value = cats,
            label = vapply(seq_along(cats), function(i) {
              x <- input[[paste0("vc_label_", i)]]
              if (is.null(x) || !nzchar(trimws(x))) cats[i] else x }, ""),
            color = vapply(seq_along(cats), function(i)
              input[[paste0("vc_color_", i)]] %||% "#888888", ""),
            stringsAsFactors = FALSE)
        } else {
          a$n_classes <- as.integer(input$nclass %||% 5)
          if (grepl("POLYGON", li$geom)) a$palette <- ramp_cols()
          else a$symbol_color <- input$symcol %||% CITIBIM_BLUE
        }
      }
      # shape, size, opacity, outline, dash and line outline (the controls exist only for the layer's own type)
      a$point_size <- input$v_size %||% 3
      a$line_width <- input$v_width %||% 0.8
      sr <- input$v_size_rng
      if (a$symbology == "graduated" && geom_kind(li$geom) != "polygon" && length(sr) == 2) a$size_range <- sr
      a$stroke_color <- input$v_outline %||% "#333333"
      a$vector_style <- list(shape = input$v_shape %||% "circle",
                             fill_opacity = (input$v_fill_op %||% 100) / 100,
                             outline = a$stroke_color,
                             outline_width = input$v_outline_w %||% NA_real_,
                             line_opacity = (input$v_line_op %||% 100) / 100,
                             dash = input$v_dash %||% "solid",
                             casing = input$v_casing %||% "#FFFFFF",
                             casing_width = input$v_casing_w %||% 0)
    }
    a
  }

  run_map <- function(args) {
    msgs <- character()
    ok <- withCallingHandlers(
      tryCatch({ do.call(citibim_map, args); TRUE },
               error = function(e) { note(paste("The map could not be drawn:", conditionMessage(e))); FALSE }),
      warning = function(w) {
        # a missing write-up only blocks the download, so a preview stays quiet about it
        if (!(isTRUE(args$fast) && grepl("^No write-up supplied", conditionMessage(w))))
          msgs <<- c(msgs, conditionMessage(w))
        invokeRestart("muffleWarning") },
      message = function(m) invokeRestart("muffleMessage"))
    if (length(msgs)) note(paste(unique(msgs), collapse = "\n"), "warning", 12)
    gc()
    ok
  }

  preview_file <- reactiveVal(NULL)

  observeEvent(input$go, {
    req(layer_info())
    lvl <- input$loc_level %||% "auto"
    if (lvl == "auto" && is.null(tryCatch(detected_locator(), error = function(e) NULL)))
      note("The state or LGA could not be found for this data, so the locator map is left out.", "message", 8)
    else if ((lvl == "state" && !length(input$loc_states)) || (lvl == "lga" && !length(input$loc_lgas)))
      note("No state or LGA is chosen, so the locator map is left out.", "message", 6)
    withProgress(message = "Drawing preview...", value = 0.5, {
      out <- tempfile(fileext = ".png")
      if (run_map(build_args(out, dpi = 100, max_cells = 4e5, fast = TRUE)) && file.exists(out)) {
        old <- preview_file()
        preview_file(out)
        if (!is.null(old)) unlink(old)
        showModal(modalDialog(
          title = "Map preview",
          imageOutput("preview", height = "auto"),
          size = "l", easyClose = TRUE,
          footer = tagList(
            tags$small(class = "mute", "Draft quality. The download is full quality."),
            modalButton("Close"))))
      } else unlink(out)     # a failed draw can leave a partial file behind
    })
  })

  output$preview <- renderImage({
    p <- preview_file(); req(p)
    list(src = p, contentType = "image/png", width = "100%", alt = "Map preview")
  }, deleteFile = FALSE)

  # ---- live map (map panel) ----------------------------------------------------
  # What the live map needs from the upload: a lon/lat bounding box, and for vector
  # layers the features themselves (only when there are few enough to draw quickly).
  live_data <- reactive({
    li <- layer_info(); req(li)
    tryCatch({
      if (li$type == "raster") {
        r <- li$r
        bb <- st_bbox(st_transform(st_as_sfc(st_bbox(
          c(xmin = xmin(r), ymin = ymin(r), xmax = xmax(r), ymax = ymax(r)),
          crs = st_crs(crs(r)))), 4326))
        list(type = "raster", bbox = bb)
      } else {
        x <- st_zm(st_transform(st_read(li$path, quiet = TRUE), 4326))
        list(type = "vector", bbox = st_bbox(x), x = if (nrow(x) <= 2000) x else NULL,
             geom = li$geom)
      }
    }, error = function(e) NULL)
  })

  # Same OpenStreetMap tiles the exported map uses (no key needed). The "osm-light"
  # class is softened in citibim.css to resemble the faded basemap in the export.
  osm_tiles <- function(map)
    addTiles(map, urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
             attribution = "&copy; <a href='https://www.openstreetmap.org/copyright'>OpenStreetMap</a> contributors",
             options = tileOptions(className = "osm-light"), group = "base")

  output$live <- renderLeaflet({
    leaflet(options = leafletOptions(zoomControl = TRUE)) %>%
      osm_tiles() %>%
      addMapPane("aoi_pane", zIndex = 450) %>%
      addScaleBar(position = "bottomleft",
                  options = scaleBarOptions(metric = TRUE, imperial = FALSE)) %>%
      fitBounds(2.7, 4.2, 14.7, 13.9)          # Nigeria
  })

  # ---- the raster on the live map --------------------------------------------------
  # A coarse copy (about 150,000 cells) of the raster, cut to the AOI when there is one. It
  # is rebuilt only when the layer, the AOI or the no-data value changes; colours are applied
  # separately, so restyling is quick.
  live_raster_base <- reactive({
    li <- layer_info(); req(li$type == "raster")
    r <- li$r
    ap <- aoi_path()
    av <- NULL; w <- r
    if (!is.null(ap)) {
      av <- tryCatch(vect(st_transform(st_read(ap, quiet = TRUE), crs(r))), error = function(e) NULL)
      if (!is.null(av)) {
        e <- tryCatch(terra::intersect(ext(av), ext(r)), error = function(e) NULL)
        if (!is.null(e)) window(w) <- e
      }
    }
    b <- terra::spatSample(w, 150000, method = "regular", as.raster = TRUE)[[1]]
    if (!is.null(av)) b <- terra::mask(b, av)
    nd <- input$nodata %||% NA
    if (!is.na(nd)) b <- terra::subst(b, nd, NA)
    b
  })

  live_raster <- function(p) {
    b <- live_raster_base()
    ttl <- input$legend_title %||% "Legend"
    if (eff_mode() == "continuous") {
      v <- terra::values(b, mat = FALSE); v <- v[is.finite(v)]
      rng <- range(v)
      pal <- colorNumeric(ramp_cols(), domain = rng, na.color = "transparent")
      p %>% addRasterImage(b, colors = pal, opacity = 0.85, method = "bilinear", group = "layer",
                           maxBytes = 8 * 1024 * 1024) %>%
        addLegend(position = "bottomright", pal = pal, values = rng, title = ttl,
                  opacity = 1, layerId = "live_leg")
    } else {
      if (needs_breaks()) {
        cb <- class_breaks()$breaks; cls <- break_classes_df()
        inner <- cb[-c(1L, length(cb))]
        b <- terra::classify(b, cbind(c(-Inf, inner), c(inner, Inf), seq_len(length(inner) + 1L)),
                             include.lowest = TRUE, right = TRUE)
      } else cls <- classes_df()
      colfun <- function(v) { out <- cls$color[match(v, cls$value)]; out[is.na(out)] <- "#00000000"; out }
      p %>% addRasterImage(b, colors = colfun, opacity = 0.85, method = "ngb", group = "layer",
                           maxBytes = 8 * 1024 * 1024) %>%
        addLegend(position = "bottomright", colors = cls$color, labels = cls$label, title = ttl,
                  opacity = 1, layerId = "live_leg")
    }
    TRUE
  }

  # ---- vectors on the live map, in the chosen style ------------------------------------
  live_vector <- function(p, d) {
    kind <- geom_kind(d$geom)
    x <- d$x
    if (kind == "point") x <- suppressWarnings(sf::st_cast(x, "POINT"))
    n <- nrow(x)
    m <- input$vmode %||% "single"
    col <- rep(input$symcol %||% CITIBIM_BLUE, n)
    size <- rep(if (kind == "line") (input$v_width %||% 0.8) else (input$v_size %||% 3), n)
    leg <- NULL
    if (m == "categorical") {
      f <- input$field; cats <- vector_cats()
      cols <- vapply(seq_along(cats), function(i) input[[paste0("vc_color_", i)]] %||% "#888888", "")
      labs <- vapply(seq_along(cats), function(i) {
        z <- input[[paste0("vc_label_", i)]]; if (is.null(z) || !nzchar(trimws(z))) cats[i] else z }, "")
      k <- match(as.character(x[[f]]), cats)
      col <- ifelse(is.na(k), "#999999", cols[k])
      leg <- list(colors = cols, labels = labs)
    } else if (m == "graduated") {
      f <- input$field
      v <- suppressWarnings(as.numeric(x[[f]]))
      rng <- range(v, na.rm = TRUE)
      validate(need(all(is.finite(rng)), "This column has no numeric values."))
      nn <- if (diff(rng) == 0) 1L else max(1L, as.integer(input$nclass %||% 5))
      br <- if (nn == 1L) rng else seq(rng[1], rng[2], length.out = nn + 1)
      k <- if (nn == 1L) rep(1L, n) else cut(v, br, include.lowest = TRUE, labels = FALSE)
      cols <- if (kind == "polygon") grDevices::colorRampPalette(ramp_cols())(nn) else rep(input$symcol %||% CITIBIM_BLUE, nn)
      col <- cols[k]; col[is.na(col)] <- "#999999"
      if (kind != "polygon") {
        sr <- input$v_size_rng
        if (length(sr) != 2) sr <- if (kind == "point") c(2, 6) else c(0.6, 4)
        sz <- if (nn == 1L) mean(sr) else seq(sr[1], sr[2], length.out = nn)
        size <- sz[k]; size[is.na(size)] <- sr[1]
      } else if (nn > 1L) leg <- list(colors = cols, labels = citibim_break_labels(br))
    }
    px <- 3.78                                         # about 1 mm in screen pixels
    ol <- input$v_outline %||% "#333333"
    olw <- (input$v_outline_w %||% 0.15) * px
    dash <- switch(input$v_dash %||% "solid", dashed = "8,6", dotted = "1,6", dotdash = "8,5,1,5", NULL)
    fop <- (input$v_fill_op %||% 100) / 100
    lop <- (input$v_line_op %||% 100) / 100
    if (kind == "polygon") {
      p %>% addPolygons(data = x, group = "layer", stroke = olw > 0, color = ol, weight = max(olw, 0.1),
                        opacity = 1, dashArray = dash, fillColor = col, fillOpacity = fop)
    } else if (kind == "line") {
      cw <- (input$v_casing_w %||% 0) * px
      if (cw > 0)
        p %>% addPolylines(data = x, group = "layer", color = input$v_casing %||% "#FFFFFF",
                           weight = size * px + 2 * cw, opacity = 1)
      p %>% addPolylines(data = x, group = "layer", color = col, weight = size * px,
                         opacity = lop, dashArray = dash)
    } else {
      shape <- input$v_shape %||% "circle"
      dia <- pmin(pmax(size * px, 4), 60)
      if (shape == "circle") {
        p %>% addCircleMarkers(data = x, group = "layer", radius = dia / 2, stroke = olw > 0, color = ol,
                               weight = max(olw, 0.1), opacity = 1, fillColor = col, fillOpacity = fop)
      } else {
        urls <- svg_icon_urls(shape, col, fop, ol, olw, dia)
        wpx <- dia + 2 * (ceiling(olw) + 1)
        p %>% addMarkers(data = x, group = "layer",
                         icon = icons(iconUrl = urls, iconWidth = wpx, iconHeight = wpx,
                                      iconAnchorX = wpx / 2, iconAnchorY = wpx / 2))
      }
    }
    if (!is.null(leg))
      p %>% addLegend(position = "bottomright", colors = leg$colors, labels = leg$labels,
                      title = input$legend_title %||% "Legend", opacity = 1, layerId = "live_leg")
    TRUE
  }

  # Draw the layer. If something cannot be drawn (too many features, an unreadable column)
  # the layer's outline box is shown instead, so the map never ends up empty.
  observe({
    p <- leafletProxy("live") %>% clearGroup("layer") %>% removeControl("live_leg")
    d <- live_data()
    if (is.null(d)) return()
    ok <- tryCatch({
      if (d$type == "raster") live_raster(p)
      else if (!is.null(d$x)) live_vector(p, d)
      else FALSE
    }, error = function(e) FALSE)
    if (!isTRUE(ok)) {
      b <- d$bbox
      p %>% removeControl("live_leg") %>%
        addRectangles(b[["xmin"]], b[["ymin"]], b[["xmax"]], b[["ymax"]], group = "layer",
                      color = CITIBIM_BLUE, weight = 2, fillOpacity = 0.08)
    }
  })

  # Zoom to the layer, or to the AOI when there is one. Only when they change, so restyling
  # never moves the map.
  observe({
    d <- live_data()
    fb <- if (is.null(d)) NULL else d$bbox
    ap <- aoi_path()
    if (!is.null(ap)) {
      a <- tryCatch(st_zm(st_transform(st_read(ap, quiet = TRUE), 4326)), error = function(e) NULL)
      if (!is.null(a)) fb <- st_bbox(a)
    }
    if (!is.null(fb))
      leafletProxy("live") %>% fitBounds(fb[["xmin"]], fb[["ymin"]], fb[["xmax"]], fb[["ymax"]])
  })

  output$dl <- downloadHandler(
    filename = function()
      paste0(gsub("[^A-Za-z0-9]+", "_", input$title %||% "map"), ".", input$fmt),
    content = function(file) {
      # the write-up is required for the full-quality map, whatever the buttons show
      if (!writeup_ok()) {
        note("Please add the write-up (About this map) before downloading.", "warning", 8)
        stop("The write-up is required for the download.")
      }
      out <- tempfile(fileext = paste0(".", input$fmt))
      on.exit(unlink(out), add = TRUE)
      withProgress(message = "Drawing full-quality map...", value = 0.5, {
        ok <- run_map(build_args(out, dpi = 200, max_cells = 1.5e6))
      })
      if (!ok || !file.exists(out)) stop("The map could not be drawn.")
      file.copy(out, file, overwrite = TRUE)
    })
  # ---- Data step: file cards ---------------------------------------------------
  output$has_layer_file <- reactive(!is.null(input$layer))
  # The AOI is drawn on its own (above the layer) so restyling it does not move the map.
  observe({
    ap <- aoi_path()
    p <- leafletProxy("live") %>% clearGroup("aoi")
    if (is.null(ap)) return()
    a <- tryCatch(st_zm(st_transform(st_read(ap, quiet = TRUE), 4326)), error = function(e) NULL)
    if (is.null(a)) return()
    op <- (input$aoi_fill_op %||% 0) / 100
    p %>% addPolygons(data = a, group = "aoi", color = input$aoi_line %||% "#444444",
                      weight = max(1, 2 * (input$aoi_lwd %||% 0.9)), opacity = 1,
                      fill = op > 0, fillColor = input$aoi_fill %||% "#FFFFFF", fillOpacity = op,
                      options = pathOptions(pane = "aoi_pane"))
  })
  output$has_aoi_file   <- reactive(!is.null(input$aoi))

  file_card <- function(f, detail, target, bad = FALSE)
    div(class = paste("file", if (bad) "bad"),
        div(class = "fi", tags$b(f$name[1]), br(), span(class = "mute", detail)),
        tags$button(type = "button", class = "btn btn-default btn-sm", "Remove",
                    onclick = sprintf("CitiBIMClear('%s', this)", target)))
  size_txt <- function(f) format(structure(f$size[1], class = "object_size"), units = "auto")

  output$layer_card <- renderUI({
    f <- input$layer; if (is.null(f)) return(NULL)
    li <- layer_info()
    if (is.null(li)) return(file_card(f, "This file could not be read. Remove it and try another.", "layer", TRUE))
    detail <- if (li$type == "raster")
      sprintf("GeoTIFF, %s, %d x %d cells", size_txt(f), ncol(li$r), nrow(li$r))
    else sprintf("Vector, %s, %d features (%s)", size_txt(f), li$n, li$geom)
    file_card(f, detail, "layer")
  })
  output$aoi_card <- renderUI({
    f <- input$aoi; if (is.null(f)) return(NULL)
    if (is.null(aoi_path())) return(file_card(f, "This file could not be read. Remove it and try another.", "aoi", TRUE))
    file_card(f, paste("Area of interest,", size_txt(f)), "aoi")
  })

  # ---- step navigation, checks, summary -----------------------------------------
  go_step <- function(i) updateTabsetPanel(session, "step", selected = STEPS[i])
  observeEvent(input$nxt,  go_step(min(match(input$step, STEPS) + 1L, 5L)))
  observeEvent(input$back, go_step(max(match(input$step, STEPS) - 1L, 1L)))
  observeEvent(input$step, {
    i <- match(input$step, STEPS)
    if (i < 5L) updateActionButton(session, "nxt", label = paste0("Next: ", STEP_NAMES[i + 1L]))
  })
  output$writeup_note <- renderUI(if (!writeup_ok()) div(class = "note-w", "Add the write-up to unlock the full-quality download. Preview works without it."))
  has_layer <- function() !is.null(input$layer) && !is.null(layer_info())
  output$checks <- renderUI({
    chk <- function(ok, yes, no) span(class = if (ok) "ok" else "no", if (ok) paste("\u2713", yes) else no)
    tagList(chk(has_layer(), "Layer added", "Layer needed"),
            chk(nzchar(trimws(input$title %||% "")), "Title", "Title needed"),
            if (writeup_ok()) chk(TRUE, "Write-up", ""))
  })
  output$summary <- renderUI({
    row <- function(k, v, bad = FALSE) div(class = "sum", span(class = "mute", k), tags$b(class = if (bad) "no", v))
    lvl <- input$loc_level %||% "auto"
    loc <- switch(lvl, auto = "Automatic (from your data)", none = "None", state = paste(input$loc_states, collapse = ", "),
                  lga = paste(length(input$loc_lgas), "LGA(s) chosen"))
    ch <- input$chart %||% "auto"
    div(class = "cls",
        row("Layer", if (has_layer()) input$layer$name[1] else "Missing", !has_layer()),
        row("Title", if (nzchar(trimws(input$title %||% ""))) input$title else "Missing", !nzchar(trimws(input$title %||% ""))),
        row("Write-up", if (writeup_ok()) "Added" else "Missing", !writeup_ok()),
        row("Page", tools::toTitleCase(input$orientation %||% "portrait")),
        row("Legend", if (ch == "auto") "Automatic" else LEG_LABELS[[ch]]),
        row("Locator", if (!nzchar(loc)) "None chosen" else loc))
  })
  for (o in c("has_layer_file", "has_aoi_file", "layer_options", "raster_style",
              "vec_style", "vec_geom", "aoi_style", "ramp_stops", "ramp_preview", "break_rows", "legend_ui", "layer_card", "aoi_card", "checks", "summary"))
    outputOptions(output, o, suspendWhenHidden = FALSE)
}

shinyApp(ui, server)
