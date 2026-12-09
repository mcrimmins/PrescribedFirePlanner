# ==============================================================================
# R/config.R -- which tabs and Climatology views the app shows
#
# Edit the TRUE/FALSE switches below, commit and redeploy (Connect with
# scripts/deploy.R; the GitHub Pages copy rebuilds on push). Station,
# Climatology and About are always shown.
#
# A hidden tab is left out of the page entirely and its server code doesn't
# run. Links into it go too: with Past event hidden, clicking a Season tracker
# day does nothing; with Data quality hidden, the station card has no data-notes
# badge.
#
# Instructors can see everything without a redeploy by adding ?tabs=all to the
# app's own address, e.g. https://viz.datascience.arizona.edu/rxwx/?tabs=all
# (the Connect app address, not the dashboard page around it). Everyone on the
# plain address gets the switches below.
#
# Set for the PFTC training session, 30 Nov 2026.
# ==============================================================================

SHOW_TABS <- c(
  season   = TRUE,     # Season tracker
  past     = FALSE,    # Past event
  same     = FALSE,    # Same dates
  forecast = FALSE,    # Forecast (synthetic practice forecast, placeholder)
  quality  = FALSE)    # Data quality

SHOW_CLIM_VIEWS <- c(  # the views inside the Climatology tab
  doy    = TRUE,       # Day of year
  month  = FALSE,      # Month x hour
  byvar  = TRUE,       # By variable
  ranges = TRUE,       # Daily ranges
  table  = TRUE)       # Table

# ---- helpers (no need to edit) ---------------------------------------------------
# shinyapps.io has no setting for environment variables, so scripts/deploy.R
# uploads a small fems.env (FEMS_USER and FEMS_KEY only) with that copy of the
# app. Read it at startup unless the session already has a key (Connect, or
# .Renviron on your laptop). fems.env never goes to git or Connect.
app_load_fems_env <- function(path = "fems.env") {
  if (nzchar(Sys.getenv("FEMS_KEY")) || !file.exists(path)) return(invisible(FALSE))
  readRenviron(path)
  invisible(nzchar(Sys.getenv("FEMS_KEY")))
}

# TRUE when the address asks for everything (?tabs=all)
app_show_all <- function(query) {
  if (is.null(query) || !nzchar(query)) return(FALSE)
  identical(tolower(shiny::parseQueryString(query)$tabs), "all")
}
# the switches in force: everything on with ?tabs=all
app_tabs <- function(all = FALSE) if (isTRUE(all)) SHOW_TABS | TRUE else SHOW_TABS
app_clim_views <- function(all = FALSE) if (isTRUE(all)) SHOW_CLIM_VIEWS | TRUE else SHOW_CLIM_VIEWS
