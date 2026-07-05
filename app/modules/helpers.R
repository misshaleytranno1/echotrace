# helpers.R \u00b7 small shared UI/plot builders used across tabs.
`%||%` <- function(a,b) if (is.null(a)||length(a)==0||(length(a)==1&&is.na(a))) b else a

kpi_card <- function(value, label, accent = "#1d4ed8", icon = NULL)
  div(class = "echo-kpi", style = sprintf("--kpi-accent:%s", accent),
      if (!is.null(icon)) div(class = "echo-kpi-ic", HTML(as.character(icon_html(icon)))),
      div(class = "echo-kpi-body",
          div(class = "echo-kpi-val", value), div(class = "echo-kpi-lab", label)))

filt_select <- function(id, label, choices, multiple = TRUE)
  selectizeInput(id, label, choices = choices, multiple = multiple, width = "100%",
                 options = list(placeholder = paste("All", tolower(label)),
                                dropdownParent = "body"))

empty_note <- function(msg) div(class = "echo-empty", msg)

# apply the shared department/team/person/date filter to an events data.table
apply_filter <- function(ev, f) {
  d <- ev
  if (length(f$dept))   d <- d[actor_dept %in% f$dept | from_dept %in% f$dept]
  if (length(f$team))   d <- d[actor_team %in% f$team | from_team %in% f$team]
  if (length(f$person)) d <- d[actor_name %in% f$person | from_name %in% f$person | to_name %in% f$person]
  if (length(f$hsa))    d <- d[actor_type %in% f$hsa]
  if (!is.null(f$dts) && length(f$dts)==2 && all(!is.na(f$dts))) d <- d[ts >= f$dts[1] & ts <= f$dts[2]]
  d
}

# build a (capped) named choice vector of chain ids for client-side selectize
chain_choices <- function(d, cap = 800) {
  ch <- d[, .N, by = chain_id][order(-N)]
  if (nrow(ch) > cap) ch <- ch[1:cap]
  setNames(ch$chain_id, sprintf("%s  (%d)", ch$chain_id, ch$N))
}

# render a data table showing ONLY columns that have at least one value here
# (blank/all-NA columns are dropped, so each tab shows how its rows were derived)
populated_cols <- function(d, prefer = NULL) {
  s <- if (nrow(d) > 4000) as.data.frame(d)[sample(nrow(d), 4000), , drop = FALSE] else d         # scan a sample, not all 185k rows
  keep <- names(s)[vapply(s, function(x) {
    if (is.numeric(x)) any(is.finite(x)) else any(!is.na(x) & nzchar(as.character(x)))
  }, logical(1))]
  if (!is.null(prefer)) keep <- c(intersect(prefer, keep), setdiff(keep, prefer))
  keep
}
derive_dt <- function(d, prefer = NULL, page = 8, cap = 500) {
  if (!nrow(d)) return(DT::datatable(data.frame(note = "no rows for this selection"), rownames = FALSE))
  cols <- populated_cols(d, prefer)
  total <- nrow(d)
  dd <- as.data.frame(d)[, cols, drop = FALSE]
  cap_note <- NULL
  if (total > cap) { dd <- head(dd, cap); cap_note <- sprintf("showing first %s of %s rows", format(cap, big.mark=","), format(total, big.mark=",")) }
  DT::datatable(dd, rownames = FALSE, caption = cap_note,
                options = list(pageLength = page, scrollX = TRUE, dom = "tip"))
}
DERIVE_PREFER <- c("id","corrected_datetime","short_name","chain_type","chain_id","step_in_chain",
                   "actor","actor_type","from_name","from_actor_type","to_name","to_actor_type",
                   "details.subject","details.target","details.task","details.content_source","details.args.path",
                   "details.action","details.topic","details.advice","details.details","details.status",
                   "file_target","parties_kind","details.from_kind","details.to_kind","details.person_kind",
                   "details.target_agent_kind","size_bytes","word_count","is_virus")

# build an interaction network (nodes+edges) from events at a chosen level.
# level: "person" (from_name/to_name), "team" or "dept" (mapped via ROLE_LUT).
build_net <- function(ev, level = "person", cap = 28) {
  e <- ev[!is.na(from_name) & !is.na(to_name) & nzchar(from_name) & nzchar(to_name)]
  if (!nrow(e)) return(list(nodes = list(), edges = list()))
  kind_lut <- e[, .N, by = .(from_name, k = from_actor_type)][order(-N)]
  kind_of  <- function(nm) { r <- kind_lut[from_name == nm]; if (nrow(r)) as.character(r$k[1]) else NA }
  if (level == "person") { e[, `:=`(s = from_name, d = to_name)] }
  else {
    fld <- if (level == "dept") "dept" else "team"
    mp  <- vapply(names(ROLE_LUT), function(n) ROLE_LUT[[n]][[fld]] %||% NA_character_, character(1))
    e[, `:=`(s = unname(mp[from_name]), d = unname(mp[to_name]))]
    e <- e[!is.na(s) & !is.na(d) & nzchar(s) & nzchar(d)]
  }
  if (!nrow(e)) return(list(nodes = list(), edges = list()))
  ec  <- e[s != d, .(count = .N), by = .(s, d)]
  deg <- rbind(ec[, .(n = s, c = count)], ec[, .(n = d, c = count)])[, .(deg = sum(c)), by = n][order(-deg)]
  deg <- deg[!is.na(n) & nzchar(n) & n != 'NA']                     # never include a blank dot
  keep <- head(deg$n, cap); ec <- ec[s %in% keep & d %in% keep]; deg <- deg[n %in% keep]
  ec <- ec[order(-count)][seq_len(min(.N, 70))]            # keep the strongest hops only (declutter)
  team2dept <- NULL
  if (level == "team") {
    tm <- vapply(names(ROLE_LUT), function(n) ROLE_LUT[[n]]$team %||% NA_character_, character(1))
    dp <- vapply(names(ROLE_LUT), function(n) ROLE_LUT[[n]]$dept %||% NA_character_, character(1))
    ok <- !is.na(tm) & nzchar(tm); team2dept <- setNames(dp[ok], tm[ok])
  }
  meta <- function(nm) { info <- ROLE_LUT[[nm]] %||% list()
    tdep <- if (level == "team") { v <- unname(team2dept[nm]); if (length(v) && !is.na(v)) v else "" }
            else info$dept %||% (if (level == "dept") nm else "")
    list(kind = if (level == "person") (kind_of(nm) %||% "human") else level,
         dept = tdep,
         team = info$team %||% (if (level == "team") nm else ""),
         role = info$role %||% "") }
  nodes <- lapply(deg$n, function(nm) c(list(id = nm, name = nm, deg = as.integer(deg[n == nm]$deg)), meta(nm)))
  edges <- lapply(seq_len(nrow(ec)), function(i) list(s = ec$s[i], d = ec$d[i], count = as.integer(ec$count[i])))
  list(nodes = nodes, edges = edges)
}

# edge list behind a network visual (shows HOW interactions are counted)
net_edge_df <- function(net) {
  if (!length(net$edges)) return(data.frame(note = "no interactions for this selection"))
  df <- data.frame(
    from         = vapply(net$edges, function(e) e$s, character(1)),
    to           = vapply(net$edges, function(e) e$d, character(1)),
    interactions = vapply(net$edges, function(e) as.integer(e$count), integer(1)),
    stringsAsFactors = FALSE)
  df[order(-df$interactions), ]
}
# node degree table behind a network
net_node_df <- function(net) {
  if (!length(net$nodes)) return(data.frame(note = "no nodes"))
  df <- data.frame(
    node = vapply(net$nodes, function(n) n$name, character(1)),
    kind = vapply(net$nodes, function(n) n$kind %||% "", character(1)),
    dept = vapply(net$nodes, function(n) n$dept %||% "", character(1)),
    team = vapply(net$nodes, function(n) n$team %||% "", character(1)),
    interactions = vapply(net$nodes, function(n) as.integer(n$deg), integer(1)),
    stringsAsFactors = FALSE)
  df[order(-df$interactions), ]
}
# table of just the chosen columns (dropping fully-blank ones), the data a visual draws from
focus_dt <- function(d, cols, page = 8, cap = 500) {
  cols <- intersect(cols, names(d)); if (!length(cols) || !nrow(d))
    return(DT::datatable(data.frame(note = "no rows"), rownames = FALSE))
  s <- if (nrow(d) > 4000) as.data.frame(d)[sample(nrow(d), 4000), , drop = FALSE] else as.data.frame(d)
  keep <- cols[vapply(cols, function(c){ x <- s[[c]]
    if (is.numeric(x)) any(is.finite(x)) else any(!is.na(x) & nzchar(as.character(x))) }, logical(1))]
  total <- nrow(d); dd <- as.data.frame(d)[, keep, drop = FALSE]; capn <- NULL
  if (total > cap) { dd <- head(dd, cap); capn <- sprintf("showing first %s of %s rows", format(cap, big.mark=","), format(total, big.mark=",")) }
  DT::datatable(dd, rownames = FALSE, caption = capn, options = list(pageLength = page, scrollX = TRUE, dom = "tip"))
}

# one-line human description of an event (for the propagation timeline cards)
g <- function(r, col) { v <- r[[col]]; if (is.null(v) || is.na(v) || !nzchar(as.character(v))) "" else as.character(v) }
describe_event <- function(r) {
  sn <- g(r,"short_name"); tgt <- g(r,"details.target"); ap <- g(r,"details.args.path")
  cs <- g(r,"details.content_source"); to <- g(r,"to_name"); tk <- g(r,"details.task")
  sz <- g(r,"size_bytes"); sub <- g(r,"details.subject")
  switch(sn,
    read_file  = paste0("reads ", tgt),
    create_file= paste0("writes ", tgt, if (nzchar(sz)) paste0(" (", sz, " bytes)") else ""),
    delete_file= paste0("deletes ", tgt, " \u00b7 evidence removal"),
    queue_subordinate_task = paste0("orders ", to, " to ", tk, " ", ap, " \u00b7 lateral spread"),
    saidit_post= paste0("posts ", cs, " to forum \u00b7 terminal payload"),
    send_message = paste0("emails ", to, if (nzchar(sub)) paste0(" \u00b7 \u201c", sub, "\u201d") else ""),
    propose_meeting = paste0("proposes meeting ", if (nzchar(sub)) paste0("\u201c", sub, "\u201d") else ""),
    paste(sn, tgt))
}

# the consistent filter dimensions + key payload columns every tab's table shows
STD_FILTER_COLS <- c(time = "corrected_datetime", person = "actor_name",
                     department = "actor_dept", team = "actor_team", hsa = "actor_type")
STD_PAYLOAD <- c("short_name","from_name","to_name","chain_type","chain_id","step_in_chain",
                 "details.target","details.task","details.subject","details.content_source",
                 "details.args.path","size_bytes","word_count","is_virus","id")
# standard table: always carries time/person/department/team/hsa (the filter dims) + payload,
# dropping fully-blank columns. `d` must already be filtered.
std_table <- function(d, extra = NULL, page = 8, cap = 500) {
  if (!nrow(d)) return(DT::datatable(data.frame(note = "no rows for this selection"), rownames = FALSE))
  total <- nrow(d)
  pay   <- intersect(c(STD_PAYLOAD, extra), names(d))
  allc  <- c("corrected_datetime","actor_name","actor_dept","actor_team","actor_type", pay)
  allc  <- intersect(allc, names(d))
  # decide which columns to keep using a sample (cheap), then build only capped rows
  si    <- if (total > 4000) sample(total, 4000) else seq_len(total)
  samp  <- as.data.frame(d[si, allc, with = FALSE])
  keepc <- allc[vapply(allc, function(c){ x <- samp[[c]]
    if (is.numeric(x)) any(is.finite(x)) else any(!is.na(x) & nzchar(as.character(x))) }, logical(1))]
  hd    <- as.data.frame(d[seq_len(min(total, cap)), keepc, with = FALSE])
  if ("corrected_datetime" %in% names(hd))
    hd$corrected_datetime <- format(as.POSIXct(hd$corrected_datetime, tz = "UTC"), "%Y-%m-%d %H:%M:%S")
  ren   <- c(corrected_datetime="time", actor_name="person", actor_dept="department",
             actor_team="team", actor_type="type")
  nm <- names(hd)
  nm <- ifelse(nm %in% names(ren), ren[nm], nm)
  nm <- gsub("_", " ", sub("^details\\.", "", nm))   # prettify any leftover raw column names
  names(hd) <- nm
  capn  <- if (total > cap) sprintf("showing first %s of %s filtered rows", format(cap, big.mark=","), format(total, big.mark=",")) else NULL
  DT::datatable(hd, rownames = FALSE, caption = capn, options = list(pageLength = page, scrollX = TRUE, dom = "tip"))
}

# faithful raw-log JSON for one event (reconstructs the original nested structure:
# id / short_name / when / corrected_datetime / parties[] / details{...}), dropping
# the analysis-time enrichment columns so it reads like the raw data log.
.assign_nested <- function(lst, keys, val) {
  if (length(keys) == 1) { lst[[keys]] <- val; return(lst) }
  if (is.null(lst[[keys[1]]]) || !is.list(lst[[keys[1]]])) lst[[keys[1]]] <- list()
  lst[[keys[1]]] <- .assign_nested(lst[[keys[1]]], keys[-1], val); lst
}
raw_log_json <- function(ev) {
  d <- as.data.frame(ev)[1, , drop = FALSE]
  keep_top <- c("id", "short_name", "when", "corrected_datetime", "parties")
  out <- list()
  # ordered top-level first
  for (c in keep_top) {
    if (!c %in% names(d)) next
    x <- d[[c]]; if (is.na(x) || !nzchar(trimws(as.character(x)))) next
    if (c == "parties") { p <- gsub("[][\"']", "", as.character(x))
      out[["parties"]] <- as.list(trimws(unlist(strsplit(p, "[|,]")))); next }
    xc <- as.character(x); num <- suppressWarnings(as.numeric(xc))
    out[[c]] <- if (!is.na(num) && grepl("^-?[0-9.]+$", xc)) num else xc
  }
  # nested details.*
  for (c in grep("^details\\.", names(d), value = TRUE)) {
    x <- d[[c]]; if (is.na(x) || !nzchar(trimws(as.character(x)))) next
    xc <- as.character(x); num <- suppressWarnings(as.numeric(xc))
    val <- if (!is.na(num) && grepl("^-?[0-9.]+$", xc)) num else xc
    out <- .assign_nested(out, strsplit(c, ".", fixed = TRUE)[[1]], val)
  }
  jsonlite::toJSON(out, pretty = TRUE, auto_unbox = TRUE, na = "null")
}

# chain_reason(d): explains WHY the filtered events form a chain, using the
# notebook's 3-layer logic (Incident = payload-file artifact; Replication storm =
# shared details.target; Normal = shared artifact). Returns a structured list.
chain_reason <- function(d) {
  if (!nrow(d)) return(NULL)
  df  <- as.data.frame(d)
  ct  <- d[, .N, by = chain_type][order(-N)]
  dom <- ct$chain_type[1]
  pick <- function(col) if (col %in% names(df)) df[[col]] else rep(NA_character_, nrow(df))
  arts <- c(pick("details.content_source"), pick("details.args.path"), pick("details.target"))
  arts <- arts[!is.na(arts) & nzchar(trimws(arts))]
  txt  <- grep("\\.txt$", arts, value = TRUE)
  art  <- if (length(txt)) names(sort(table(txt), decreasing = TRUE))[1]
          else if (length(arts)) names(sort(table(arts), decreasing = TRUE))[1] else NA
  seqv <- d[, .(t = min(ts)), by = short_name][order(t)]$short_name
  list(dom = dom, art = art, seq = seqv, n = nrow(d),
       nchains = uniqueN(d$chain_id), types = ct)
}

# distinct non-blank values of a chosen details field across the filtered rows
pattern_values <- function(d, field, cap = 12) {
  df <- as.data.frame(d)
  if (!field %in% names(df)) return(character(0))
  v <- df[[field]]; v <- trimws(as.character(v)); v <- v[!is.na(v) & nzchar(v)]
  if (!length(v)) return(character(0))
  tb <- sort(table(v), decreasing = TRUE)
  head(setNames(as.integer(tb), names(tb)), cap)
}

# professional inline-SVG icon (no external CSS/font dependency; inherits text colour & size)
icon_html <- function(name) htmltools::HTML(as.character(fontawesome::fa(name, fill = "currentColor", height = "0.95em")))
tags_b    <- function(x) paste0("<b>", htmltools::htmlEscape(x %||% ""), "</b>")

# --- readable labels: turn raw identifiers (actor strings, event types, field
# names) into human text so nothing raw/underscored leaks into the UI ----------
pretty_name <- function(v) {                       # "person:isaac_mast"->"Isaac Mast"; "Agent/person:.."->"Isaac Mast (agent)"
  v <- as.character(v)
  agent <- grepl("^agent", v, ignore.case = TRUE)
  nm <- sub(".*:", "", v)                          # drop everything up to the last colon
  nm <- gsub("_", " ", nm)
  nm <- vapply(nm, function(s) if (nzchar(trimws(s))) gsub("(^|\\s)([a-z])", "\\1\\U\\2", s, perl = TRUE) else s,
               character(1), USE.NAMES = FALSE)
  ifelse(agent & nzchar(nm), paste0(nm, " (agent)"), nm)
}
ev_label <- function(v) {                          # "queue_subordinate_task" -> "queue subordinate task"
  v <- gsub("_", " ", as.character(v))
  gsub("saidit", "SaidIt", v, ignore.case = TRUE)
}
