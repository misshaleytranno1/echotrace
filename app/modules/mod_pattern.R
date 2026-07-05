# mod_pattern.R · TAB: Event Pattern.
# Compares two incident campaigns side by side (Incident A vs Incident B).
# Both pickers are locked to the 3 incident chains — no Normal/baseline, no storm.
# All visuals (layout, D3 nets, plotly charts, flow chips, table) preserved exactly
# from the original; only the chain-type selector is removed.
RED  <- "#dc2626"
BLUE <- "#2563eb"

.side_ui <- function(ns, col, accent, title) {
  card(class = "echo-side", style = sprintf("border-top:5px solid %s", accent),
    card_header(title),
    selectizeInput(ns(paste0(col,"_id")), "Campaign", choices = NULL, width = "100%"),
    h6("Pattern 1 \u00b7 word count vs size hint"),
    plotlyOutput(ns(paste0(col,"_p1")), height = "210px"),
    h6("Pattern 2 \u00b7 interactive relay dots (size = spread, drag me, hover for arrows)"),
    div(id = paste0("pat_", col, "_net"), class = "echo-d3", style = "height:310px;position:relative;"),
    h6("Pattern 3 \u00b7 who relays to whom (files they touch)"),
    uiOutput(ns(paste0(col,"_flow"))),
    plotlyOutput(ns(paste0(col,"_resp")), height = "230px"),
    h6("How these rows were derived"),
    DTOutput(ns(paste0(col,"_tbl"))))
}

mod_pattern_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="echo-task",
        HTML("<b>Incident A versus Incident B.</b> Pick any two of the three identified campaigns and set them side by side — compare event types, relay paths, and agent spread.")),
    uiOutput(ns("verdict")),
    layout_columns(
      .side_ui(ns, "g", BLUE, "Incident A"),
      .side_ui(ns, "r", RED,  "Incident B"),
      col_widths = c(6,6)))
}

mod_pattern_server <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    fev <- reactive(apply_filter(EVENTS, filters()))

    # Both pickers show ONLY incident chains
    inc_choices <- reactive({
      d <- fev()[chain_type == "Incident"]
      chain_choices(d)
    })

    # Populate picker A (default: SwiftWren)
    observeEvent(inc_choices(), {
      ch <- inc_choices(); ids <- unname(ch)
      def_g <- if ("Campaign_SwiftWren" %in% ids) "Campaign_SwiftWren" else ids[1]
      cur   <- isolate(input$g_id) %||% ""
      sel   <- if (nzchar(cur) && cur %in% ids) cur else def_g
      updateSelectizeInput(session, "g_id", choices = ch, selected = sel)
    })

    # Populate picker B (default: HiddenOrca so they differ on load)
    observeEvent(inc_choices(), {
      ch <- inc_choices(); ids <- unname(ch)
      def_r <- if ("Campaign_HiddenOrca" %in% ids) "Campaign_HiddenOrca" else ids[min(2, length(ids))]
      cur   <- isolate(input$r_id) %||% ""
      sel   <- if (nzchar(cur) && cur %in% ids) cur else def_r
      updateSelectizeInput(session, "r_id", choices = ch, selected = sel)
    })

    G <- reactive({ req(input$g_id); fev()[chain_id == input$g_id][order(ts)] })
    R <- reactive({ req(input$r_id); fev()[chain_id == input$r_id][order(ts)] })

    num <- function(x) suppressWarnings(as.numeric(x))
    relay_n  <- function(d) nrow(d[short_name == "queue_subordinate_task"])
    files_n  <- function(d) uniqueN(d[["details.target"]][!is.na(d[["details.target"]]) & nzchar(d[["details.target"]])])
    agents_n <- function(d) uniqueN(c(d$from_name, d$to_name))

    output$verdict <- renderUI({
      g <- G(); r <- R(); if (!nrow(g) || !nrow(r)) return(NULL)
      gr <- relay_n(g); rr <- relay_n(r); gf <- files_n(g); rf <- files_n(r)
      ga <- agents_n(g); ra <- agents_n(r)
      gn <- sub("^Campaign_","", input$g_id %||% "A")
      rn <- sub("^Campaign_","", input$r_id %||% "B")
      div(class = "echo-verdict",
        tags$b("Comparison: "),
        sprintf("%s has %d relay hops across %d agents (%d files). %s has %d relay hops across %d agents (%d files).",
                gn, gr, ga, gf, rn, rr, ra, rf))
    })

    p1 <- function(d, accent) {
      df <- data.table(metric = c("size (bytes)","word count"),
                       value = c(suppressWarnings(max(num(d$size_bytes), na.rm=TRUE)),
                                 sum(num(d$word_count), na.rm=TRUE)))
      df[!is.finite(value), value := 0]
      plot_ly(df, x = ~metric, y = ~value, type = "bar",
              marker = list(color = accent)) |>
        layout(yaxis = list(title="", type="log"), xaxis = list(title=""),
               paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)")
    }

    flow <- function(d) {
      ents <- character(); kinds <- character(); files <- character()
      for (i in seq_len(nrow(d))) {
        for (c in c("from","to")) {
          nm <- d[[paste0(c,"_name")]][i]; kd <- d[[paste0(c,"_actor_type")]][i]
          if (!is.na(nm) && nzchar(nm)) { ents <- c(ents, nm); kinds <- c(kinds, as.character(kd)) }
        }
        if (!is.na(d$file_target[i]) && nzchar(d$file_target[i])) files <- c(files, d$file_target[i])
      }
      if (!length(ents)) return(empty_note("no resolved actors"))
      keep <- c(TRUE, ents[-1] != ents[-length(ents)]); ents <- ents[keep]; kinds <- kinds[keep]
      more <- if (length(ents) > 36) length(ents)-36 else 0
      ents <- head(ents,36); kinds <- head(kinds,36)
      col <- function(k) switch(k %||% "?", agent="#dc2626", human="#2563eb", system="#7c3aed","#94a3b8")
      chips <- lapply(seq_along(ents), function(j) tagList(
        tags$span(class="echo-chip", style=sprintf("background:%s",col(kinds[j])), ents[j]),
        if (j<length(ents)) tags$span(class="echo-arrow", HTML("&rarr;"))))
      fl <- unique(files); fl <- head(fl, 8)
      tagList(
        div(class="echo-flow", chips,
            if (more) tags$span(class="echo-more", sprintf("+%d", more))),
        if (length(fl)) div(class="echo-files", tags$b("files: "),
            lapply(fl, function(f) tags$code(style="margin:0 4px", f))))
    }

    resp <- function(d, accent) {
      rl <- d[short_name == "queue_subordinate_task" & !is.na(from_name), .(hops=.N), by=from_name][order(hops)]
      if (!nrow(rl)) rl <- d[!is.na(from_name), .(hops=.N), by=from_name][order(hops)][tail(seq_len(.N),15)]
      rl <- tail(rl, 18)
      kmap <- d[!is.na(from_name), .(k = as.character(from_actor_type)[1]), by = from_name]
      rl <- merge(rl, kmap, by = "from_name", all.x = TRUE, sort = FALSE)[order(hops)]
      rl[, from_name := factor(from_name, levels = from_name)]
      kcol <- function(k) switch(k %||% "?", agent="#dc2626", human="#2563eb", system="#7c3aed","#94a3b8")
      bars <- vapply(as.character(rl$k), kcol, character(1))
      plot_ly(rl, x = ~hops, y = ~from_name, type="bar", orientation="h",
              marker=list(color=bars)) |>
        layout(xaxis=list(title="re-spread (out-hops) \u00b7 colour = actor kind (agent red \u00b7 human blue \u00b7 system purple)"),
               yaxis=list(title=""), paper_bgcolor="rgba(0,0,0,0)", plot_bgcolor="rgba(0,0,0,0)")
    }

    sendnet <- function(d, box) {
      if (!nrow(d)) return()
      net <- build_net(d, "person")
      inc <- INCIDENTS[chain_id == d$chain_id[1]]
      net$box    <- box
      net$origin <- if (nrow(inc)) inc$patient_zero[1] else NULL
      net$exit   <- if (nrow(inc)) inc$exit_node[1]    else NULL
      session$sendCustomMessage("patnet_data", net)
    }
    observe(sendnet(G(), "pat_g_net"))
    observe(sendnet(R(), "pat_r_net"))

    output$g_p1   <- renderPlotly(p1(G(), BLUE))
    output$r_p1   <- renderPlotly(p1(R(), RED))
    output$g_flow <- renderUI(flow(G()))
    output$r_flow <- renderUI(flow(R()))
    output$g_resp <- renderPlotly(resp(G(), BLUE))
    output$r_resp <- renderPlotly(resp(R(), RED))
    output$g_tbl  <- renderDT(std_table(G()[order(ts)], page = 6))
    output$r_tbl  <- renderDT(std_table(R()[order(ts)], page = 6))
  })
}
