# run_app.R — launch EchoTrace.  Usage:  Rscript run_app.R
# If the app data marts are missing, build them first via the pipeline.
if (!file.exists("data/MC2_events.csv") && !file.exists("data/MC2_events.csv.gz") ||
    !file.exists("data/chains_index.csv")) {
  message("App data missing — running the pipeline (./run_pipeline.sh) ...")
  system("bash run_pipeline.sh")
}
shiny::runApp("app", launch.browser = TRUE, port = 8080)
