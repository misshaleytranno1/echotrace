# Data pipeline (OPTIONAL - not needed to run the Shiny app)

The Shiny app reads prebuilt CSVs from `../data/`. These scripts only exist to
REBUILD those CSVs from the raw 67 MB `MC2_data.json` + `org_chart.json`.

Stages (run via ../run_pipeline.sh):
  1. mc2_pipeline.py    raw JSON -> event-grain table + org tables
  2. mc2_chains.py      adds chain_type / chain_id / step_in_chain / is_virus
                        (3 layers: Incident / Replication_Storm / Normal; 11 checks)
  3. build_app_table.R  -> ../data/MC2_events.csv, chains_index.csv, org_nodes.csv, org_edges.csv

If you are only running or debugging the app, you can ignore this whole folder.
