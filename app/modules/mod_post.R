# mod_post.R · TAB 5 Post: interactive safety gate. Filter-aware chain picker.
# Gate payload always reads from the full EVENTS (complete chain) but chain
# picker respects the sidebar filter for browsing.
mod_post_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="echo-task", HTML("<b>Meaning and containment.</b> What the flagged post actually says \u2014 and the single relay you could block to stop a repeat.")),
    card(
      card_header(div(class="echo-head-row",
        span("Single intervention point \u00b7 interactive safety gate"),
        div(style="display:flex;gap:8px;align-items:center;",
          selectInput(ns("ctype"), NULL, choices = c("Incident"),
                      selected = "Incident", width="150px"),
          selectizeInput(ns("cid"), NULL, choices = NULL, width="240px",
                         options=list(dropdownParent="body"))))),
      div(class="gatehead",
        tags$button(id="gatereset", class="btn btn-sm btn-outline-secondary",
                    HTML("&#8634; Reset gate")),
        div(class="echo-hint", HTML("Hover a dot: red = sends to, blue = receives from (with counts) \u00b7 the colour key (top-left) updates with the chain you pick"))),
      div(id="gatecounter", class="gate-counter"),
      div(id="gatesum",     class="gatesum", ""),
      div(id="gatebox",     class="echo-d3", style="height:410px;position:relative;"),
      div(id="gateexp",     class="gateexp"),
      div(id="gatetip",     class="echo-tip")),
    card(card_header("The filtered relay events behind the gate \u00b7 time \u00b7 person \u00b7 department \u00b7 team \u00b7 human/agent/system"),
         DTOutput(ns("tbl")))
  )
}
mod_post_server <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    # Apply shared filter for the chain picker
    fev <- reactive(apply_filter(EVENTS, filters()))

    observeEvent(list(input$ctype, fev()), {
      d  <- fev()
      ct <- input$ctype %||% "All"
      if (ct != "All") d <- d[chain_type == ct]
      ch  <- chain_choices(d)
      def <- if ("Campaign_SwiftWren" %in% unname(ch)) "Campaign_SwiftWren"
             else (unname(ch)[1] %||% "")
      cur <- isolate(input$cid) %||% ""
      sel <- if (nzchar(cur) && cur %in% unname(ch)) cur else def
      updateSelectizeInput(session, "cid", choices = ch, selected = sel)
    })

    # Stable chain id even when picker is still loading
    cur_cid <- reactiveVal("Campaign_SwiftWren")
    observeEvent(input$cid, {
      if (!is.null(input$cid) && nzchar(input$cid)) cur_cid(input$cid)
    })

    # Gate payload always uses the FULL chain (not filtered) for completeness
    gate_payload <- reactive({
      cid <- cur_cid()
      ce  <- EVENTS[chain_id == cid &
                    !is.na(from_name) & !is.na(to_name) &
                    nzchar(from_name) & nzchar(to_name) &
                    from_name != to_name]
      if (!nrow(ce))
        ce <- EVENTS[chain_id == cid & !is.na(from_name) & nzchar(from_name)]
      ed  <- ce[, .(count = .N), by = .(s = from_name, d = to_name)]
      nm  <- unique(c(ed$s, ed$d)); nm <- nm[!is.na(nm) & nzchar(nm)]
      deg <- ce[, .N, by = from_name]
      degv <- setNames(deg$N, deg$from_name)
      info   <- INCIDENTS[chain_id == cid]
      origin <- if (nrow(info)) info$patient_zero[1] else (ce[order(ts)]$from_name[1] %||% nm[1])
      exit   <- if (nrow(info)) info$exit_node[1]    else (ce[order(ts)]$to_name[nrow(ce)] %||% nm[length(nm)])
      list(nodes  = lapply(nm, function(x)
             list(id=x, name=x, deg=as.integer(degv[x] %||% 0L))),
           dedges = lapply(seq_len(nrow(ed)), function(i)
             list(s=ed$s[i], d=ed$d[i], count=as.integer(ed$count[i]))),
           origin = origin, exit = exit)
    })
    observeEvent(gate_payload(), session$sendCustomMessage("gate_data", gate_payload()))

    output$tbl <- renderDT(std_table(EVENTS[chain_id == cur_cid()][order(ts)], page=10))
  })
}
