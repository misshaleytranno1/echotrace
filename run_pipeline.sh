#!/usr/bin/env bash
# EchoTrace data pipeline — run end to end. Each stage is independent & debuggable.
set -e
cd "$(dirname "$0")"
echo "[1/3] flatten raw log -> data_bi/ (events + exploded BI table + org)"
python3 pipeline/mc2_pipeline.py
echo "[2/3] reconstruct chains (3 layers, notebook logic) -> data_bi/MC2_data_enriched.csv"
python3 pipeline/mc2_chains.py
echo "[3/3] assemble app table (+ org/actor mapping) -> data/"
Rscript pipeline/build_app_table.R
echo "DONE. Launch:  cd app && R -e 'shiny::runApp(\".\")'"
