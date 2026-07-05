# global.R \u00b7 EchoTrace bootstrap: load libraries, data, shared helpers.
suppressMessages({
  library(shiny); library(bslib); library(plotly); library(DT)
  library(data.table); library(dplyr); library(tidyr); library(lubridate); library(scales)
})
source("load_data.R", local = FALSE)
for (f in list.files("modules", pattern = "\\.R$", full.names = TRUE)) source(f, local = FALSE)

DATA_DIR <- local({
  web <- Sys.getenv("ECHO_DATA_DIR", "")            # set by the shinylive web build
  cand <- if (nzchar(web)) c(file.path("..", web), web) else c("../data", "data")
  hit <- Filter(dir.exists, cand)
  if (length(hit)) hit[[1]] else "data"
})
D        <- ld_build_all(DATA_DIR)
EVENTS   <- D$EVENTS; CHAINS <- D$CHAINS; ORG <- D$ORG
ROLE_LUT <- D$ROLE_LUT; ORG_FLOW <- D$ORG_FLOW; ORG_TIERS <- D$ORG_TIERS; INCIDENTS <- D$INCIDENTS

CHAIN_TYPES <- c("Incident")   # only incident campaigns; no storm/normal reconstruction
TYPE_COL    <- c(Incident = "#dc2626")
KIND_COL    <- c(Campaign = "#dc2626")
DATE_MIN    <- min(EVENTS$date, na.rm = TRUE); DATE_MAX <- max(EVENTS$date, na.rm = TRUE)
DT_MIN      <- min(EVENTS$ts, na.rm = TRUE); DT_MAX <- max(EVENTS$ts, na.rm = TRUE)   # full second-level range
fmt_dt      <- function(x) format(as.POSIXct(x, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
parse_dt    <- function(x) suppressWarnings(as.POSIXct(x, tz = "UTC",
                  tryFormats = c("%Y-%m-%d %H:%M:%S","%Y-%m-%d %H:%M","%Y-%m-%d")))
MOI_ID      <- 373902                                       # the anomalous John Windward post

# EchoTrace theme
ECHO_THEME <- bs_theme(version = 5, bootswatch = "flatly",
  primary = "#1d4ed8", "navbar-bg" = "#1d4ed8",
  base_font = font_collection("Segoe UI", "system-ui", "sans-serif"))

# precompute the unfiltered person-level interaction net (instant Organisation landing)
org_net_default <- local({               # lazy: built on first use, then cached (lighter boot)
  cache <- NULL
  function() { if (is.null(cache)) cache <<- build_net(EVENTS, "person"); cache }
})

# precomputed Case-Summary stats (instant landing, no heavy compute)
OVERVIEW_STATS <- list(
  events    = nrow(EVENTS),
  agents    = length(ORG$persons),
  chains    = data.table::uniqueN(EVENTS$chain_id),
  incidents = nrow(INCIDENTS)
)
