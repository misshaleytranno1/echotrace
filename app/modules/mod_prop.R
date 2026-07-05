# mod_prop.R · TAB 4 Propagation. Chain picker reacts to the shared filter.
# chain_events() reads EVENTS directly (not just the filter subset) so the full
# chain timeline is always complete, but the network and table DO respect the filter.
mod_prop_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="echo-task", HTML("<b>The propagation path.</b> The full route from the first compromised account to the public post, with the underlying log for every hop.")),
    card(class="echo-filtcard",
      card_header(HTML(paste0(icon_html("sliders"), " Propagation controls"))),
      layout_columns(
        selectInput(ns("ctype"), "Chain Type", choices = c("Incident"), selected = "Incident"),
        selectizeInput(ns("cid"), "Chain ID", choices = NULL, width="100%",
                       options=list(dropdownParent="body")),
        col_widths = c(5,7))),
    card(
      card_header("Propagation network \u00b7 who relays to whom (reacts to every filter)"),
      div(class="echo-hint", HTML("Node size = spread (interaction count, shown inside each dot) \u00b7 hover: red = sends to, blue = receives from \u00b7 drag dots \u00b7 click to filter \u00b7 colour key top-left")),
      div(id="propnet", class="echo-d3", style="height:410px;position:relative;")),
    layout_columns(
      card(card_header("Exact chain of events (interactive timeline) \u00b7 click a card for its raw JSON"),
           div(class="echo-timeline", uiOutput(ns("timeline")))),
      card(card_header("Raw event JSON"), uiOutput(ns("eventjson"))),
      col_widths = c(7,5)),
    card(card_header("The filtered events behind this chain \u00b7 time \u00b7 person \u00b7 department \u00b7 team \u00b7 human/agent/system"),
         DTOutput(ns("tbl")))
  )
}
mod_prop_server <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    # Apply shared filter once
    fev <- reactive(apply_filter(EVENTS, filters()))

    # Update chain picker when filter or chain-type selection changes
    observeEvent(list(input$ctype, fev()), {
      d  <- fev()
      ct <- input$ctype %||% "All"
      if (ct != "All") d <- d[chain_type == ct]
      choices <- c("(all in filter)" = "", chain_choices(d))
      cur     <- isolate(input$cid) %||% ""
      sel     <- if (nzchar(cur) && cur %in% unname(choices)) cur else ""
      updateSelectizeInput(session, "cid", choices = choices, selected = sel)
    })

    # Filtered + chain-type subset (for network and table)
    tabev <- reactive({
      d  <- fev()
      ct <- input$ctype %||% "All"
      if (ct != "All") d <- d[chain_type == ct]
      cid <- input$cid %||% ""
      if (nzchar(cid)) d <- d[chain_id == cid]
      d
    })

    # Network uses filtered events
    netdata <- reactive({
      d  <- build_net(tabev(), "person")
      ii <- unique(tabev()[chain_type == "Incident"]$chain_id)
      if (length(ii) == 1) {
        i <- INCIDENTS[chain_id == ii[1]]
        if (nrow(i)) { d$origin <- i$patient_zero[1]; d$exit <- i$exit_node[1] }
      }
      d
    })
    observeEvent(netdata(), session$sendCustomMessage("propnet_data", netdata()))

    # Chain timeline reads the FULL EVENTS table for completeness (not filtered)
    chain_events <- reactive({
      cid <- input$cid %||% ""
      if (!nzchar(cid)) {
        tc <- tabev()[, .N, by = chain_id][order(-N)]
        if (!nrow(tc)) return(EVENTS[0])
        cid <- tc$chain_id[1]
      }
      EVENTS[chain_id == cid][order(ts)]
    })

    output$timeline <- renderUI({
      ce <- chain_events()
      if (!nrow(ce)) return(empty_note("no chain in this filter"))
      inc <- INCIDENTS[chain_id == ce$chain_id[1]]
      pz  <- if (nrow(inc)) inc$patient_zero[1] else ""
      df  <- as.data.frame(ce)
      card_for <- function(i) {
        r   <- df[i, ]
        sn  <- g(r, "short_name")
        cls <- if (g(r,"from_name") == pz) "origin"
               else if (sn %in% c("saidit_post","delete_file")) "exit"
               else "relay"
        tags$div(class = paste("tl-card", cls),
          onclick = sprintf("Shiny.setInputValue('%s', %s, {priority:'event'})",
                            session$ns("eventpick"), g(r,"id")),
          tags$div(class="tl-head",
            tags$span(class="tl-step", paste0("#", i)),
            tags$span(class="tl-time", fmt_dt(r$ts)),
            tags$span(class="tl-sn",   ev_label(sn)),
            tags$span(class="tl-act",  paste0(" \u00b7 ", pretty_name(g(r,"actor"))))),
          tags$div(class="tl-desc", describe_event(r)),
          tags$div(class="tl-more", "click for raw data-log JSON \u25b8"))
      }
      tags$div(
        tags$div(class="tl-count",
                 sprintf("%d events in this chain \u00b7 first shown, scroll for all", nrow(df))),
        do.call(tagList, lapply(seq_len(nrow(df)), card_for)))
    })

    picked <- reactiveVal(NULL)
    observeEvent(input$eventpick,  picked(input$eventpick))
    observeEvent(chain_events(),   picked(NULL))

    output$eventjson <- renderUI({
      ce <- chain_events()
      if (!nrow(ce)) return(empty_note("\u00b7"))
      ev <- if (is.null(picked())) ce[1] else {
        ev0 <- EVENTS[as.character(id) == as.character(picked())]
        if (nrow(ev0)) ev0[1] else ce[1]
      }
      js <- raw_log_json(ev)
      tagList(
        tags$div(class="echo-jsonhd",
                 paste(ev_label(g(as.data.frame(ev)[1,], "short_name")), "\u00b7", fmt_dt(ev$ts))),
        tags$pre(class="echo-json", HTML(as.character(js))))
    })

    output$tbl <- renderDT(std_table(chain_events(), page = 10))
  })
}
