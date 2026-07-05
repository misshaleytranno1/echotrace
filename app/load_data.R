# =============================================================================
# load_data.R \u00b7 EchoTrace data layer (single source of truth for the app).
# Reads data/MC2_events.csv (3-layer chains from the notebook) + chains_index +
# org files, and derives every global the 5 tabs need. Modular step functions so
# each piece is easy to debug in isolation: ld_<step>().
# =============================================================================
suppressMessages({library(data.table); library(dplyr); library(lubridate)})
`%||%` <- function(a,b) if (is.null(a)||length(a)==0||(length(a)==1&&is.na(a))) b else a

# Only these columns are used anywhere in the app (50 of 190). Loading just them
# cuts memory ~4x and makes every filter/subset far faster (vital on shinyapps.io).
LD_KEEP <- c("id","event_id","corrected_datetime","when","date","ts","short_name",
  "chain_type","chain_id","step_in_chain","is_virus","incident",
  "actor","actor_type","actor_name","actor_dept","actor_team",
  "from_name","from_actor_type","from_dept","from_team","to_name","to_actor_type",
  "file_target","size_bytes","word_count","parties","parties_kind","description",
  "details","details.from","details.to","details.from_kind","details.to_kind",
  "details.subject","details.status","details.person","details.person_kind",
  "details.task","details.details","details.action","details.target",
  "details.topic","details.advice","details.target_agent","details.target_agent_kind",
  "details.args.path","details.content","details.forum","details.content_source",
  "body_excerpt")

ld_read <- function(dir) {                                   # A. raw files
  gz  <- file.path(dir, "MC2_events.csv.gz")
  raw <- file.path(dir, "MC2_events.csv")
  cmd <- if (file.exists(gz)) paste("gzip -dc", shQuote(gz)) else NULL
  hdr <- if (!is.null(cmd)) names(fread(cmd = cmd, nrows = 0)) else names(fread(raw, nrows = 0))
  sel <- intersect(LD_KEEP, hdr)                             # tolerate missing cols
  ev  <- if (!is.null(cmd)) fread(cmd = cmd, select = sel, integer64 = "double")
         else fread(raw, select = sel, integer64 = "double")
  list(
    ev  = ev,
    idx = fread(file.path(dir, "chains_index.csv")),
    nod = fread(file.path(dir, "org_nodes.csv")),
    edg = fread(file.path(dir, "org_edges.csv"))
  )
}

ld_events <- function(ev) {                                  # B. events + display fields
  ev[, ts := suppressWarnings(as.POSIXct(corrected_datetime, tz = "UTC"))]
  # secondary indices: make the sidebar filters (dept/team/person/type/chain) near-instant
  setindex(ev, actor_dept); setindex(ev, actor_team); setindex(ev, actor_name)
  setindex(ev, actor_type); setindex(ev, chain_id);   setindex(ev, chain_type)
  if (!"event_id" %in% names(ev)) ev[, event_id := id]
  ev[, date := as.Date(ts)]
  ev
}

ld_org <- function(nod) {                                    # C. org dimension for filters
  setnames(nod, old = intersect(c("pretty_name"), names(nod)), new = "name", skip_absent = TRUE)
  nod[, name := name %||% label]
  list(
    nodes = nod,
    departments = sort(unique(nod$dept[!is.na(nod$dept) & nzchar(nod$dept)])),
    teams       = sort(unique(nod$team[!is.na(nod$team) & nzchar(nod$team)])),
    persons     = sort(unique(nod$name[nod$kind == "person" & !is.na(nod$name)]))
  )
}

ld_role_lut <- function(nod) {                               # D. name -> role/color/dept/team (for D3)
  pal <- c(executive = "#6d3bd1", department_lead = "#c77b00", team_member = "#5b6671")
  is_lead <- nod$is_lead %in% c(TRUE, "True", "TRUE", 1, "1")
  title   <- as.character(nod$title %||% "")
  # executives are the C-level titles (CEO/CFO/COO/...); leads are flagged is_lead; rest members
  is_exec <- grepl("CEO|CFO|COO|CTO|CIO|CMO|chief|president|officer", title, ignore.case = TRUE)
  role <- ifelse(is_lead, "department_lead", ifelse(is_exec, "executive", "team_member"))
  lut <- setNames(lapply(seq_len(nrow(nod)), function(i)
    list(role = role[i], color = unname(pal[role[i]]), dept = nod$dept[i] %||% "", team = nod$team[i] %||% "")),
    nod$name)
  lut
}

ld_org_flow <- function(nod, edg) {                          # E. org tree nodes/links for drawOrg
  nodes <- lapply(seq_len(nrow(nod)), function(i)
    list(id = nod$name[i], name = nod$name[i], depth = as.integer(nod$depth[i] %||% 0),
         kind = nod$kind[i], dept = nod$dept[i] %||% "", team = nod$team[i] %||% ""))
  id2name <- setNames(nod$name, nod$id)
  links <- lapply(seq_len(nrow(edg)), function(i)
    list(source = unname(id2name[as.character(edg$parent_id[i] %||% edg$source[i])]) %||% NA,
         target = unname(id2name[as.character(edg$child_id[i]  %||% edg$target[i])]) %||% NA))
  links <- Filter(function(l) !is.na(l$source) && !is.na(l$target), links)
  list(nodes = nodes, links = links)
}

ld_incidents <- function(ev) {                              # F. the 3 campaigns + PZ/exit
  inc <- ev[chain_type == "Incident"]
  out <- inc[, {
    relays <- .SD[short_name == "queue_subordinate_task"][order(ts)]
    post   <- .SD[grepl("saidit_post", short_name)][order(ts)]
    .(base        = sub("^Campaign_", "", chain_id[1]),
      patient_zero= if (nrow(relays)) relays$from_name[1] else from_name[1],
      exit_node   = if (nrow(post))   post$from_name[1]   else NA_character_,
      n_events    = .N,
      n_hops      = sum(short_name == "queue_subordinate_task"),
      n_agents    = as.integer(uniqueN(c(from_name, to_name)[!is.na(c(from_name, to_name))])),
      payload_bytes = { v <- suppressWarnings(max(size_bytes, na.rm = TRUE)); as.double(if (is.finite(v)) v else NA_real_) },
      t_start = min(corrected_datetime), t_end = max(corrected_datetime))
  }, by = chain_id]
  out
}

ld_build_all <- function(dir) {
  # FAST PATH: a prebuilt binary cache ships with the app (data/app_cache.rds).
  # One readRDS replaces the whole CSV parse + derivation below -- this is what
  # makes boot fast on shinyapps.io's single slow core. Falls back to the CSVs.
  cache <- file.path(dir, "app_cache.rds")
  if (file.exists(cache)) {
    cat("[load_data] A: reading prebuilt cache", cache, "\n")
    G <- tryCatch(readRDS(cache), error = function(e) NULL)
    if (!is.null(G) && all(c("EVENTS","CHAINS","ORG","ROLE_LUT","ORG_FLOW","ORG_TIERS","INCIDENTS") %in% names(G))) {
      setDT(G$EVENTS); setDT(G$CHAINS)                      # restore data.table selfref
      setindex(G$EVENTS, actor_dept); setindex(G$EVENTS, actor_team)
      setindex(G$EVENTS, actor_name); setindex(G$EVENTS, actor_type)
      setindex(G$EVENTS, chain_id);   setindex(G$EVENTS, chain_type)
      cat(sprintf("[load_data] B: %d events | %d chains | %d incidents | %d persons (cache)\n",
                  nrow(G$EVENTS), nrow(G$CHAINS), nrow(G$INCIDENTS), length(G$ORG$persons)))
      return(G)
    }
    cat("[load_data] cache unreadable; rebuilding from csv\n")
  }
  cat("[load_data] A: reading", dir, "\n"); raw <- ld_read(dir)
  EV  <- ld_events(raw$ev)
  ORG <- ld_org(raw$nod)
  RL  <- ld_role_lut(ORG$nodes)
  OF  <- ld_org_flow(ORG$nodes, raw$edg)
  OT  <- ld_org_tiers(raw$nod, raw$edg)
  INC <- ld_incidents(EV)
  cat(sprintf("[load_data] B: %d events | %d chains | %d incidents | %d persons\n",
              nrow(EV), nrow(raw$idx), nrow(INC), length(ORG$persons)))
  G <- list(EVENTS = EV, CHAINS = raw$idx, ORG = ORG, ROLE_LUT = RL, ORG_FLOW = OF, ORG_TIERS = OT, INCIDENTS = INC)
  # write the cache for next boot (best effort; the app dir may be read-only)
  tryCatch({ saveRDS(G, cache, compress = "gzip"); cat("[load_data] cache written:", cache, "\n") },
           error = function(e) invisible(NULL))
  G
}

# org hierarchy as STRICT TIERS, ported from test3.Rmd:
# company(0) -> Executive Suite(1) -> executives(2) ; Executive Suite -> departments(3)
# -> department leads(4) -> teams(5) -> members(6). Persons carry their fronting Agent/<name>.
ld_org_tiers <- function(nod, edg) {
  lab <- setNames(nod$label, nod$id); typ <- setNames(nod$type, nod$id)
  ttl <- setNames(nod$title %||% rep("", nrow(nod)), nod$id)
  contains_to <- function(src) edg$target[edg$source == src & edg$relation == "contains"]
  led_by_of   <- function(src){ e <- edg$target[edg$source == src & edg$relation == "led_by"]; if (length(e)) e[1] else NA }
  company <- nod$id[nod$type == "company"][1]
  all_d   <- contains_to(company)
  suite   <- all_d[lab[all_d] == "Executive Suite"]
  op_d    <- setdiff(all_d, suite)
  execs   <- contains_to(suite)
  nodes <- list(); links <- list()
  addn <- function(id,label,kind,tier,person=NA) nodes[[id]] <<- list(id=id,name=label,label=label,kind=kind,tier=tier,
            agent = if(!is.na(person)) paste0("Agent/", lab[person]) else NA, person = if(!is.na(person)) unname(lab[person]) else NA)
  addl <- function(a,b) links[[length(links)+1]] <<- list(source=a,target=b)
  addn(company, unname(lab[company]), "company", 0)
  addn(suite,   unname(lab[suite]),   "suite",   1); addl(company, suite)
  for (ex in execs) { nid <- paste0("exec::",ex)
    addn(nid, paste0(ttl[ex] %||% "Exec", ": ", lab[ex]), "exec", 2, person=ex); addl(suite, nid) }
  for (d in op_d) { addn(d, unname(lab[d]), "dept", 3); addl(suite, d) }
  for (d in op_d) {
    lead <- led_by_of(d); pft <- d
    if (!is.na(lead)) { lid <- paste0("lead::",lead); addn(lid, paste0("Lead: ", lab[lead]), "lead", 4, person=lead); addl(d, lid); pft <- lid }
    for (tm in contains_to(d)) { if (typ[tm] != "team") next
      addn(tm, unname(lab[tm]), "team", 5); addl(pft, tm)
      for (mb in contains_to(tm)) { if (typ[mb] != "person") next
        mid <- paste0("mbr::",mb); addn(mid, unname(lab[mb]), "member", 6, person=mb); addl(tm, mid) } }
  }
  po <- list(); for (l in links) po[[l$target]] <- l$source
  for (id in names(nodes)) nodes[[id]]$parent <- po[[id]] %||% NA
  list(nodes = unname(nodes), links = unname(links))
}
