# Putting EchoTrace online (no more local running)

You have two good options. **shinyapps.io** is the fastest (a few minutes, free to start).
**Docker / a small VPS** is the most robust for this dataset's memory needs.

The app data now ships gzipped (`data/MC2_events.csv.gz`, ~7 MB instead of 152 MB), so
bundles upload quickly.

---

## Option A — shinyapps.io (recommended to start)

1. Create a free account at <https://www.shinyapps.io>.
2. On your Mac, in R: `install.packages("rsconnect")`.
3. shinyapps.io → avatar (top-right) → **Tokens** → **Show** → copy the
   `rsconnect::setAccountInfo(name=…, token=…, secret=…)` line.
4. Open `deploy.R`, paste that line where marked, save.
5. In a terminal, from this folder: `Rscript deploy.R`.

When it finishes it opens `https://YOURNAME.shinyapps.io/echotrace`. That URL is live 24/7;
anyone you share it with can open it directly — no local R, no re-rendering.

**Memory note.** The app loads ~185k rows × 187 columns into memory (~0.5–0.8 GB at peak).
The free tier gives 1 GB per instance, which usually fits but is tight. If you see the app
go grey / disconnect under load, bump the instance to the **Basic** plan (in the app's
Settings on shinyapps.io) for headroom — no code change needed.


## Verified to boot

This build was test-booted end to end on R 4.3.3 with the exact package set
(shiny, bslib, plotly, DT, data.table, dplyr, tidyr, lubridate, scales,
fontawesome, jsonlite, htmltools). Data load takes ~4-5s; the UI assembles and
all six tab modules render without error. Gzipped data is read via `gzip -dc`,
so the deployment does **not** need the R.utils package.

---

## Option B — Docker (self-host anywhere, most reliable)

A `Dockerfile` is included. From this folder:

```bash
docker build -t echotrace .
docker run -p 8080:8080 echotrace
```

Then open <http://localhost:8080>. To make it public, run the same image on any small
cloud VM (e.g. a 2 GB DigitalOcean / Fly.io / Render instance) and point a domain at it.
2 GB RAM gives the app comfortable headroom.

---

## What I could not do for you from here

I prepared everything above, but I could not press "publish" myself: deploying needs your
private shinyapps.io token, and this build sandbox has no network access to shinyapps.io.
Running `Rscript deploy.R` on your machine (after pasting your token) does the actual push.

## Performance on shinyapps.io (important)

The app ships a prebuilt boot cache (`data/app_cache.rds`). A deployed worker
starts with ONE fast `readRDS` instead of parsing the 152 MB CSV, so startup is
seconds, not minutes. Two dashboard settings still matter -- open
https://www.shinyapps.io -> your app `echotrace` -> **Settings**:

1. **General -> Instance Size**: set to **Large (1 GB)** (the biggest on the
   free plan). The app uses ~200-300 MB, so 1 GB gives comfortable headroom.
2. **Advanced -> Startup Timeout**: set to **300**. With the cache this is just
   a safety margin; the worker should be up in well under a minute.
   Also set **Idle Timeout** to the maximum your plan allows so the app is not
   put to sleep between visits (a sleeping app has to boot again on the next
   visit, which is what makes it feel slow or "broken" for the first viewer).

If anything looks wrong on the live site, read the live logs from your Mac:

```r
rsconnect::showLogs(appName = "echotrace", streaming = TRUE)
```

That prints the same `[load_data] ...` lines you see locally, plus any errors.
