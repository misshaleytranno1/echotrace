# deploy.R  -- ONE COMMAND to push EchoTrace to shinyapps.io
# Run from the project root (the folder that contains app/ and data/):
#   Rscript deploy.R
suppressMessages(library(rsconnect))

rsconnect::setAccountInfo(
  name   = "haleythanhvan",
  token  = "B58B77878C1B6ED29120B0B028AE1009",
  secret = "kJvVsGQnuU3jslNWKgJ4v4L/Ie78TwTTfjxKLwjn")

# ---- build the bundle --------------------------------------------------
# shinyapps.io runs from a flat directory where global.R sits.
# data/ must be a sub-folder of that same directory.
stage <- file.path(tempdir(), "echotrace_deploy")
unlink(stage, recursive = TRUE)
dir.create(stage, recursive = TRUE)

# copy app code (global.R, ui.R, server.R, load_data.R, modules/, www/)
invisible(file.copy(list.files("app", full.names = TRUE), stage, recursive = TRUE))

# copy processed data into stage/data/
dir.create(file.path(stage, "data"), showWarnings = FALSE)
invisible(file.copy(list.files("data", full.names = TRUE),
                    file.path(stage, "data"), recursive = TRUE))

# verify the bundle looks right before uploading
f <- list.files(stage, recursive = TRUE)
cat("Bundle files:\n"); cat(paste(" ", sort(f)), sep="\n")
cat(sprintf("\nBundle size: %.1f MB\n",
    sum(file.info(file.path(stage, f))$size, na.rm=TRUE)/1e6))

# verify data is accessible the same way shinyapps.io will access it
stopifnot(file.exists(file.path(stage, "data", "app_cache.rds")))
stopifnot(file.exists(file.path(stage, "data", "MC2_events.csv.gz")))
cat("Bundle validated -- data/ present and contains cache.\n\n")

# ---- deploy ------------------------------------------------------------
cat("Deploying to https://haleythanhvan.shinyapps.io/echotrace/ ...\n")
rsconnect::deployApp(
  appDir        = stage,
  appName       = "echotrace",
  appTitle      = "EchoTrace - VAST MC2 Forensics",
  account       = "haleythanhvan",
  forceUpdate   = TRUE,
  launch.browser = FALSE   # set TRUE if you want the browser to open after deploy
)
cat("\nDone. Visit: https://haleythanhvan.shinyapps.io/echotrace/\n")
