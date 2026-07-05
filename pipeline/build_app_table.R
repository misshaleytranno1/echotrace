#!/usr/bin/env Rscript
# =============================================================================
# build_app_table.R — assemble the single event table the EchoTrace app loads.
# Chain assignment comes from pipeline/mc2_chains.py, which identifies ONLY the
# 3 incident campaigns (chain_type="Incident"). No other chain reconstruction is
# performed; every other event is tagged chain_type="Other", chain_id=NA and is
# NOT merged into any synthetic chain. Here we attach that Incident label onto
# the event-grain table, keep ALL original raw columns, and add org-mapped
# actor types + From/To.
# Output: data/MC2_events.csv, data/chains_index.csv, data/org_*.csv
# =============================================================================
suppressMessages({library(data.table)})
HERE <- normalizePath(file.path(dirname(sub("--file=", "", grep("--file=", commandArgs(FALSE), value=TRUE)[1])), ".."))
if (is.na(HERE) || !dir.exists(HERE)) HERE <- getwd()
BI <- file.path(HERE, "data_bi"); DATA <- file.path(HERE, "data"); dir.create(DATA, showWarnings = FALSE)

`%||%`  <- function(a,b) if (is.null(a)||length(a)==0||(length(a)==1&&is.na(a))) b else a
first_tok <- function(x){ s<-as.character(x); sub("\\s*\\|.*$","",sub("^\\[?'?","",s)) }
second_tok<- function(x){ s<-as.character(x); o<-sub("^[^|]*\\|\\s*","",s); ifelse(o==s,NA_character_,sub("\\s*\\|.*$","",o)) }
is_file <- function(x) grepl("/", x) | grepl("\\.(txt|md|csv|json|pdf|docx?|xlsx?|log|py)$", x, ignore.case=TRUE)
coalesce2 <- function(a,b){ a<-as.character(a); b<-as.character(b); ifelse(is.na(a)|!nzchar(a), b, a) }
actor_type <- function(raw){               # org-chart mapping: agent / human / system / file
  raw <- as.character(raw)
  ifelse(grepl("^Agent/", raw), "agent",
   ifelse(grepl("^person:", raw), "human",
    ifelse(grepl("^(system|world):", raw), "system",
     ifelse(!is.na(raw) & nzchar(raw) & is_file(raw), "file", NA_character_))))
}

# ---- 1. event-grain table (all raw cols) + chain assignment from the notebook -----
ev  <- fread(file.path(BI, "MC2_events.csv"), integer64 = "double")
enr <- fread(file.path(BI, "MC2_data_enriched.csv"), integer64 = "double",
             select = c("id","chain_type","chain_id","step_in_chain","is_virus"))
enr <- unique(enr, by = "id")
comp <- merge(ev, enr, by = "id", all.x = TRUE, sort = FALSE)
comp[, chain_type := ifelse(is.na(chain_type), "Other", chain_type)]
stopifnot(all(comp$chain_type %in% c("Incident","Other")))  # incidents-only schema
comp[, chain_kind := ifelse(chain_type == "Incident", sub("_.*$", "", chain_id), NA_character_)]

# ---- 2. org chart -> resolve name/kind/dept/team for any raw actor token ----------
nodes <- fread(file.path(BI, "org_nodes.csv"))
key <- function(x){ x <- tolower(as.character(x)); sub("^[a-z]+:", "", sub("^agent/", "", x)) }
lut <- nodes[, .(slug = key(slug %||% label), pretty = pretty_name, dept, team, title, kind)]
setkey(lut, slug)
resolve <- function(raw){
  k <- key(raw); r <- lut[k]
  nm   <- ifelse(!is.na(r$pretty), r$pretty, NA_character_)
  kind <- ifelse(grepl("^Agent/", raw), "agent",
           ifelse(!is.na(r$kind) & r$kind=="person", "human",
            ifelse(grepl("^(system|world):", raw), "system", NA_character_)))
  fm <- !grepl("^(Agent/)?(person|system|world|team|department|company):", raw) & is_file(raw)
  nm <- ifelse(fm, basename(raw), nm); kind <- ifelse(fm, "file", kind)
  list(name=nm, kind=kind, dept=r$dept, team=r$team, title=r$title)
}

g <- function(col) if (col %in% names(comp)) comp[[col]] else rep(NA, nrow(comp))
sn <- as.character(g("short_name")); sn[is.na(sn)] <- ""
partyA <- first_tok(g("parties")); partyB <- second_tok(g("parties"))
tgt <- as.character(g("details.target")); person <- g("details.person")
fileop <- sn %in% c("create_file","read_file","delete_file","write_file","edit_file","append_file","list_files","access_files")
postop <- grepl("post|saidit|flex", sn, ignore.case = TRUE)

# actor = parties[0]; From/To are ACTORS only (file -> file_target, never To)
comp[, actor := partyA]
comp[, actor_type := actor_type(partyA)]
rA <- resolve(partyA)
comp[, `:=`(actor_name = rA$name, actor_dept = rA$dept, actor_team = rA$team, actor_title = rA$title)]

from_all <- coalesce2(g("details.from"), partyA)
to_all   <- g("details.to")
to_all   <- coalesce2(to_all, g("details.target_agent"))
to_all   <- ifelse((is.na(to_all)|!nzchar(to_all)) & fileop, "system:file_system", to_all)
to_all   <- ifelse((is.na(to_all)|!nzchar(to_all)) & postop,
                   ifelse(grepl("flex", sn, ignore.case=TRUE), "system:flex","system:saidit"), to_all)
to_all   <- coalesce2(to_all, partyB); to_all <- coalesce2(to_all, person)
rF <- resolve(from_all); rT <- resolve(to_all)
comp[, `:=`(from_raw = from_all, from_name = rF$name, from_actor_type = actor_type(from_all),
            from_dept = rF$dept, from_team = rF$team,
            to_raw = to_all, to_name = rT$name, to_actor_type = actor_type(to_all),
            to_dept = rT$dept, to_team = rT$team,
            file_target = ifelse(is_file(tgt), tgt, NA_character_))]

# payload fingerprint
comp[, size_bytes := suppressWarnings(as.numeric(g("details.size_hint")))]
comp[, word_count := suppressWarnings(as.numeric(g("details.word_count")))]
comp[, has_words := !is.na(word_count) & word_count > 0]
comp[, is_opaque := !is.na(size_bytes) & (is.na(word_count) | word_count == 0)]
body <- coalesce2(coalesce2(coalesce2(g("details.content"), g("details.details.content")),
                            g("details.draft_for_review.body")), basename(ifelse(is_file(tgt), tgt, "")))
comp[, body_excerpt := substr(as.character(body), 1, 240)]

# ---- org mapping: for EVERY column that carries an org-id-like token, add a
#      companion <col>_kind that says agent / human / system / file. This is what
#      makes "filter agents / humans / systems" robust on any field.
id_cols <- intersect(c("parties","details.from","details.to","details.person",
                       "details.target_agent","details.meeting.organizer","details.poster_id",
                       "details.requester","details.recipient","details.owner"), names(comp))
for (cc in id_cols) {
  tok <- if (cc == "parties") partyA else first_tok(comp[[cc]])    # first token if list-like
  comp[[paste0(cc, "_kind")]] <- actor_type(tok)
  comp[[paste0(cc, "_name")]] <- resolve(tok)$name
}
KIND_DERIV <- c(setNames(paste0(id_cols, "_kind"), id_cols))      # for the app's "how derived" view

front <- intersect(c("id","corrected_datetime","when","short_name","chain_type","chain_id","chain_kind",
                     "step_in_chain","is_virus","actor","actor_type","actor_name","actor_dept","actor_team",
                     "from_raw","from_name","from_actor_type","to_raw","to_name","to_actor_type","file_target",
                     "size_bytes","word_count","has_words","is_opaque","body_excerpt"), names(comp))
setcolorder(comp, front)
fwrite(comp, file.path(DATA, "MC2_events.csv"))
# The app loads the gzipped copy (data/MC2_events.csv.gz, ~7 MB vs ~152 MB raw).
# gzip it here and drop the large plain csv so `data/` is exactly what app/ reads.
gzf <- file.path(DATA, "MC2_events.csv.gz")
if (file.exists(gzf)) file.remove(gzf)
system2("gzip", c("-f", shQuote(file.path(DATA, "MC2_events.csv"))))   # -> MC2_events.csv.gz
cat(sprintf("build_app_table.R: data/MC2_events.csv.gz  rows=%d cols=%d\n", nrow(comp), ncol(comp)))
cat("chain_type:\n"); print(comp[, .N, by=chain_type][order(-N)])

# ---- 3. chains_index.csv: ONLY the 3 incident chains (no synthetic chain for the rest) --
idx <- comp[chain_type == "Incident", .(
  chain_type = chain_type[1], chain_kind = chain_kind[1], n_events = .N,
  t_start = min(corrected_datetime), t_end = max(corrected_datetime),
  n_actors = uniqueN(actor[!is.na(actor)]),
  pct_agent = round(100*mean(from_actor_type=="agent", na.rm=TRUE)),
  pct_human = round(100*mean(from_actor_type=="human", na.rm=TRUE)),
  total_bytes = sum(size_bytes, na.rm=TRUE), total_words = sum(word_count, na.rm=TRUE),
  any_opaque = as.integer(any(is_opaque, na.rm=TRUE)),
  short_names = paste(unique(short_name), collapse=", ")
), by = chain_id][order(-n_events)]
fwrite(idx, file.path(DATA, "chains_index.csv"))
cat(sprintf("build_app_table.R: data/chains_index.csv chains=%d\n", nrow(idx)))
cat("chains per type:\n"); print(idx[, .(chains=.N), by=chain_type])

# ---- 4. org files ----------------------------------------------------------------
file.copy(file.path(BI, "org_nodes.csv"), file.path(DATA, "org_nodes.csv"), overwrite = TRUE)
file.copy(file.path(BI, "org_edges.csv"), file.path(DATA, "org_edges.csv"), overwrite = TRUE)
# remove stale 2-type chain files
for (f in c("chains_incidents.csv","chains_baseline.csv"))
  if (file.exists(file.path(DATA,f))) file.remove(file.path(DATA,f))
cat("build_app_table.R: assembling data/app_cache.rds (fast-boot cache) ...\n")
# the data just changed, so any old cache is stale -- delete, then rebuild it
unlink(file.path(DATA, "app_cache.rds"))
source("app/load_data.R", local = TRUE)          # defines ld_build_all()
invisible(ld_build_all(DATA))                    # builds from fresh CSVs + writes the cache
cat("build_app_table.R: DONE -> data/ has MC2_events.csv.gz, chains_index.csv, org_nodes.csv, org_edges.csv, app_cache.rds\n")
