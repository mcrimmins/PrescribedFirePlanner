# ==============================================================================
# app.R -- Prescribed Fire Weather Explorer (RxWx), v0.1 (repo: PrescribedFirePlanner)
#
# A training tool for the Prescribed Fire Training Center: how often, and
# when, is a weather station inside a burn prescription? See docs/SPEC.md and
# docs/ARCHITECTURE.md.
#
# Which tabs and Climatology views show: R/config.R (?tabs=all shows them all).
#
# Run locally: shiny::runApp()  |  Deploy: rsconnect::deployApp(appName = "...")
# ==============================================================================

library(shiny)
library(bslib)

# Fixed order; every file namespaces its other packages (CLAUDE.md).
# shinylive finds packages by scanning the code; these are only called with ::
if (FALSE) { library(plotly); library(leaflet) }

for (f in c("constants", "config", "shared_cache", "fems_download", "sun", "hourly", "quality", "rx", "climatology",
            "tooltips", "totals", "plots", "mod_station", "mod_rx", "mod_quality", "mod_climatology", "mod_event", "mod_same", "mod_season")) {
  if (f == "fems_download" && RXWX_STATIC) next       # static build: no FEMS layer (and its files aren't shipped)
  source(file.path("R", paste0(f, ".R")))
}
app_load_fems_env()     # the FEMS login on shinyapps.io (R/config.R)

app_css <- "
.station-card { border: 1px solid var(--bs-border-color); border-radius: .5rem; padding: .5rem .6rem; }
/* sidebar: compact, two clearly separated sections */
.bslib-sidebar-layout > .sidebar > .sidebar-content { gap: .5rem; padding-top: .75rem; }
.sb-head { font-size: .75rem; font-weight: 600; letter-spacing: .06em; text-transform: uppercase; color: var(--bs-secondary-color); margin-bottom: .35rem; }
.sb-rule { margin: .4rem 0 .2rem; border-top: 1px solid var(--bs-border-color); opacity: 1; }
.rx-note { font-size: .75rem; color: var(--bs-secondary-color); line-height: 1.3; }
.rx-var { padding: .1rem 0 .2rem; }
.rx-var .form-group, .rx-var .shiny-input-container { margin-bottom: 0; }
.rx-var .checkbox { margin: 0; }
.rx-var .checkbox label { font-size: .875rem; font-weight: 500; }
.rx-label { font-size: .875rem; font-weight: 500; margin-bottom: .1rem; }
.rx-preset select { font-size: .85rem; padding-top: .2rem; padding-bottom: .2rem; }
.rx-preset .form-group { margin-bottom: .25rem; }
.rx-body { padding-left: 1.5rem; }
.rx-body .irs { margin-top: .15rem; }
.rx-var + .rx-var { margin-top: .1rem; }
.rx-body .irs--shiny .irs-min, .rx-body .irs--shiny .irs-max { display: none; }
.rx-sector select { font-size: .8rem; padding: .15rem 1.6rem .15rem .4rem; }
.dq-item { border-left: 4px solid var(--bs-border-color); padding: .5rem .75rem; margin-bottom: .6rem; background: var(--bs-body-bg); }
.dq-affects { border-left-color: var(--bs-warning); }
.coming-soon { max-width: 46rem; }
.about-page { max-width: 52rem; }
.about-page h5 { margin-top: 1.4rem; }
.about-tabs dt { margin-top: .6rem; }
.about-tabs dd { margin-left: 0; color: var(--bs-body-color); }
/* by-limit tables: one line per cell, labels left, counts right */
.tbl-limits th, .tbl-limits td { white-space: nowrap; }
.tbl-limits td:nth-child(-n+2), .tbl-limits th:nth-child(-n+2) { text-align: left !important; }
/* banner logos: sized so the RxWx tagline is readable; the navbar grows only as much as they need */
.navbar .navbar-brand { display: flex; align-items: center; height: 52px; padding: 0; margin-right: 1.5rem; }
.navbar .app-logo { display: block; height: 52px; width: auto; }
.navbar .ua-link { display: flex; align-items: center; height: 52px; padding: 0 !important; }
.navbar .ua-logo { display: block; height: 40px; width: auto; }
"

coming <- function(title, what) {
  shiny::div(class = "coming-soon",
             shiny::h4(title), shiny::p(what),
             shiny::p(class = "text-muted", "Coming in v1. It will use the station and prescription in the sidebar."))
}

# Banner logos: small cropped copies of www/RxWxLogo_compact.png and www/UAlogo.jpg
# (the originals are 1.1 MB / wide margins). File names are case-sensitive on
# Posit Connect, so they must match www/ exactly.
APP_NAME <- "Prescribed Fire Weather Explorer"
APP_BLUE <- "#0b5e80"   # the RxWx logo's blue

# The About page; `tabs` and `views` (R/config.R) decide what it describes.
about_page <- function(tabs, views) {
  on <- function(t) isTRUE(tabs[[t]])
  div(class = "about-page",
    h4("About this tool"),
    p("The Prescribed Fire Weather Explorer (RxWx) shows how often, and when, a weather station's conditions fall inside a prescribed-fire prescription. ",
      "It uses hourly RAWS observations from 2005 to 2025, the latest observations, and the FEMS forecast. It is a training tool for the Prescribed Fire Training Center, ",
      "under development; it is not an operational planning tool, and the presets are draft examples, not recommendations."),

    h5("Getting started"),
    tags$ol(
      tags$li(strong("Choose a station."), " Pick a featured station in the sidebar (these load instantly), search by name or ID, or click one on the Station tab map."),
      tags$li(strong("Set the prescription."), " Start from a preset. Just under it, set an ignition period and a minimum usable window if you like: counts, runs and usable days ",
              "then use only the ignition hours (clock time), and a usable day is one with at least the minimum window of consecutive hours in prescription. ",
              "Then adjust the limits: tick a variable to limit it and drag the slider ends. A handle at the end of a slider means no limit on that side. ",
              "Wind direction is a clockwise sector chosen from two compass menus."),
      tags$li(strong("Explore the tabs."), " Every chart follows the sidebar. Hover for details, drag to zoom, double-click to reset, and use the CSV buttons to report the counts.")),

    h5("The tabs"),
    tags$dl(class = "about-tabs",
      tags$dt("Climatology"), tags$dd("When is this station usually in prescription? The share of hours, 2005-2025, by day of year and hour (with sunrise, sunset and the ignition period), ",
                                      if (isTRUE(views[["month"]])) "by month and hour, " else "",
                                      "and for each limit on its own, so you can see which limit closes the window. Daily ranges show the spread of each variable through the year. ",
                                      "The tables below count hours in a typical year, the lowest and highest years, and the totals."),
      if (on("season")) tagList(tags$dt("Season tracker"), tags$dd("How is this season going? Hours in prescription each day for the current year (with the latest observations and the FEMS forecast) or any past year, ",
                                         "against the typical year, its middle half and the record. \"Last 7 days + forecast\" and \"Last 30 days + forecast\" zoom to the recent past and the coming week.",
                                         if (on("past")) " Click a day to open it on Past event." else "")),
      if (on("past")) tagList(tags$dt("Past event"), tags$dd("What happened, hour by hour? Up to 14 days of temperature, RH, wind and any other limited variable, with the prescription range shaded, ",
                                     "the hours in prescription marked, and an x wherever a limit failed. Useful for reviewing a burn day.")),
      if (on("same")) tagList(tags$dt("Same dates"), tags$dd("How does one window of the year (say 15 Mar to 15 Apr) compare across every year in the record? Hours in prescription each day, usable days outlined, ",
                                     "and per-year totals.")),
      if (on("quality")) tagList(tags$dt("Data quality"), tags$dd("What to know about this station's record: gaps, sensor faults that were removed, and changes in how readings were taken. ",
                                       "The badge beside the station name counts the items that affect results.")),
      if (on("forecast")) tagList(tags$dt("Forecast"), tags$dd("A synthetic practice forecast for class exercises is planned; real FEMS forecasts are already on the Season tracker."))),

    h5("Reading the colours"),
    p("On the heatmaps, warm colours are below your outline threshold and blues at or above it, getting darker as the share rises, in 10% steps. ",
      "The black line marks the threshold, so the usual burn window stands out with or without colour vision.",
      if (on("same")) " On Same dates the colours split at the minimum window instead." else "",
      if (on("past")) " On Past event, blue points are hours in prescription and an orange x marks a limit that failed." else "",
      if (on("season")) " On the Season tracker, hatched bars are forecast and triangles mark usable days." else ""),
    p("Hours are local standard time (LST) all year, as FEMS reports them. At stations that observe daylight saving, a toggle shows clock time instead; the ignition period is always clock time."),

    h5("Data"),
    p("Hourly RAWS weather from the USDA Forest Service Fire Environment Mapping System (FEMS). Featured stations are bundled with the app as a snapshot and topped up ",
      "with the latest observations when you open the Season tracker; other stations download from FEMS. Clear sensor faults are removed before analysis",
      if (on("quality")) " and listed on the Data quality tab" else "", ". ",
      "FEMS forecasts are hourly, about 7 days ahead, and are never mixed into observed counts."),

    h5("Contact"),
    p("Questions, ideas or problems with the tool:"),
    tags$ul(
      tags$li("Mike Crimmins, University of Arizona Cooperative Extension: ", tags$a(href = "mailto:crimmins@arizona.edu", "crimmins@arizona.edu")),
      tags$li("Chuck Maxwell: ", tags$a(href = "mailto:cmaxwell1@arizona.edu", "cmaxwell1@arizona.edu"))),
    tags$img(src = "UA_CSAP_CLIMAS_logos_horiz.png", alt = "University of Arizona, CSAP and CLIMAS logos", style = "max-width: 420px; width: 100%;"),
    p(class = "small text-muted mt-2", paste0("Version ", APP_VERSION, ".")))
}

# The page for one visitor. all = TRUE shows every tab and view (?tabs=all);
# otherwise the switches in R/config.R decide.
app_ui <- function(all = FALSE) {
  tabs <- app_tabs(all)
  on <- function(t) isTRUE(tabs[[t]])
  page_navbar(
    title = tags$img(src = "RxWxLogo_banner.png", height = "52", class = "app-logo",
                     alt = paste0("RxWx: ", APP_NAME)),
    window_title = APP_NAME,
    fillable = FALSE,   # tabs scroll; the Climatology chart and its totals stack instead of sharing one screen
    id = "main_nav",
    theme = bs_theme(version = 5, primary = APP_BLUE),
    header = tags$head(tags$style(HTML(app_css))),
    sidebar = sidebar(
      width = 330,
      mod_station_sidebar_ui("station"),
      tags$hr(class = "sb-rule"),
      mod_rx_ui("rx")),
    nav_panel("Station", value = "station", mod_station_map_ui("station")),
    nav_panel("Climatology", value = "climatology", mod_climatology_ui("clim", views = app_clim_views(all))),
    if (on("season")) nav_panel("Season tracker", value = "season", mod_season_ui("season")),
    if (on("past")) nav_panel("Past event", value = "past", mod_event_ui("event")),
    if (on("same")) nav_panel("Same dates", value = "same", mod_same_ui("same", event_link = on("past"))),
    if (on("forecast")) nav_panel("Forecast", value = "forecast",
              coming("Synthetic forecast", "Practice reading a forecast: pick a past issue time, see a forecast with widening uncertainty, then reveal what happened. Always marked SYNTHETIC - FOR TRAINING ONLY.")),
    if (on("quality")) nav_panel("Data quality", value = "quality", mod_quality_ui("quality")),
    nav_panel("About", value = "about", about_page(tabs, app_clim_views(all))),
    nav_spacer(),
    nav_item(tags$a(href = "https://www.arizona.edu", target = "_blank", rel = "noopener", title = "The University of Arizona", class = "ua-link",
                    tags$img(src = "UAlogo_banner.png", class = "ua-logo", alt = "The University of Arizona"))))
}

# Shiny calls ui(req) on every page load, so ?tabs=all applies to that visitor only.
ui <- function(req) app_ui(app_show_all(req$QUERY_STRING))

server <- function(input, output, session) {
  # the same switches the page was built with (R/config.R; ?tabs=all shows everything)
  all <- app_show_all(isolate(session$clientData$url_search))
  tabs <- app_tabs(all); on <- function(t) isTRUE(tabs[[t]])

  station <- mod_station_server("station", quality_tab = on("quality"))
  rx <- mod_rx_server("rx")
  if (on("quality")) mod_quality_server("quality", station$st)
  mod_climatology_server("clim", station$st, rx, views = app_clim_views(all), quality_tab = on("quality"))
  # the Season tracker tops up the record with the latest FEMS observations;
  # Past event and Same dates use that fuller record (the stored one if it's hidden)
  season <- if (on("season"))
    mod_season_server("season", station$st, rx, active = reactive(identical(input$main_nav, "season")), to_event = on("past"))
  st_full <- if (is.null(season)) station$st else season$st_full
  event <- if (on("past")) mod_event_server("event", st_full, rx)
  if (on("same")) mod_same_server("same", st_full, rx, if (is.null(event)) reactive(NULL) else event$dates)
  if (!is.null(season) && !is.null(event)) observeEvent(season$goto(), {
    event$set_week(season$goto()$date)
    nav_select("main_nav", "past")
  })

  # after a station loads, go to Climatology; the badge opens Data quality
  observeEvent(station$st(), {
    if (!is.null(station$st())) nav_select("main_nav", "climatology")
  }, ignoreInit = TRUE)
  if (on("quality")) observeEvent(station$open_quality(), nav_select("main_nav", "quality"), ignoreInit = TRUE)
}

shinyApp(ui, server)
