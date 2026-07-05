# mod_org.R · TAB 1 Organisation. Left: whole-org hierarchy (strict tiers).
# Right: interaction map, reactive to filter + level picker. Both D3 messages
# are sent only when their specific inputs change (not on every reactive update).
mod_org_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class="echo-task", HTML("<b>Mapping the organisation.</b> Who the actors are, where they sit, and how communication actually flows between them.")),
    layout_columns(
      uiOutput(ns("kpi_events")), uiOutput(ns("kpi_interactions")),
      uiOutput(ns("kpi_chains")), uiOutput(ns("kpi_incident")),
      col_widths = c(3,3,3,3)),
    div(class = "echo-2col",
      card(
        card_header(div(class="echo-head-row",
          span("Whole-organisation hierarchy \u00b7 click a person to filter"),
          tags$button(id="orgreset", class="btn btn-sm btn-outline-secondary",
                      HTML("\u27f3 reset layout")))),
        div(class="echo-hint", HTML("Scroll to zoom \u00b7 drag to move \u00b7 red outline = filtered person \u00b7 colour key top-left")),
        div(id="orgflow", class="echo-d3", style="height:430px;position:relative;")),
      card(
        card_header(div(class="echo-head-row",
          span("Interaction map (current filter)"),
          radioButtons(ns("level"), NULL,
                       c("Department"="dept","Team"="team","Person"="person"),
                       selected="person", inline=TRUE))),
        div(class="echo-hint", HTML("Node size = interactions (shown inside dot) \u00b7 hover: red = sends to, blue = receives from, with counts \u00b7 click dot to filter \u00b7 colour key top-left")),
        div(id="orgnet", class="echo-d3", style="height:430px;position:relative;"))),
    uiOutput(ns("connbox")),
    card(card_header("The filtered events behind both charts \u00b7 time \u00b7 person \u00b7 department \u00b7 team \u00b7 human/agent/system"),
         DTOutput(ns("tbl")))
  )
}
mod_org_server <- function(id, filters) {
  moduleServer(id, function(input, output, session) {
    # Apply filter ONCE; every output reuses this result
    fev <- reactive({ apply_filter(EVENTS, filters()) })

    # Org-tree: send when filter changes (controls highlight of filtered persons)
    observeEvent(filters(), {
      f <- filters()
      session$sendCustomMessage("orgtree_data", c(ORG_TIERS, list(
        fperson = as.list(f$person %||% character(0)),
        fteam   = as.list(f$team   %||% character(0)),
        fdept   = as.list(f$dept   %||% character(0)))))
    }, ignoreInit = FALSE)

    # Interaction net: rebuild when filter OR level changes
    netdata <- reactive({
      f   <- filters()
      lvl <- input$level %||% "person"
      full <- is.null(f$dept) && is.null(f$team) && is.null(f$person) && is.null(f$hsa) &&
              isTRUE(all.equal(as.numeric(f$dts), c(as.numeric(DT_MIN), as.numeric(DT_MAX))))
      d <- if (full && lvl == "person") org_net_default() else build_net(fev(), lvl)
      d$focus   <- f$person %||% NA
      d$colorBy <- if (lvl == "person") "role" else lvl
      d
    })
    observeEvent(netdata(), {
      session$sendCustomMessage("orgnet_data", netdata())
    })

    output$kpi_events <- renderUI(kpi_card(format(nrow(fev()), big.mark=","), "Events (in filter)", "#1d4ed8"))
    output$kpi_interactions <- renderUI({
      n <- sum(vapply(netdata()$edges, function(e) e$count, integer(1)))
      kpi_card(format(n, big.mark=","), "Interactions", "#0f766e")
    })
    output$kpi_chains  <- renderUI(kpi_card(format(uniqueN(fev()[chain_type=="Incident"]$chain_id), big.mark=","), "Incident chains", "#c77b00"))
    output$kpi_incident <- renderUI({
      ni <- uniqueN(fev()[chain_type=="Incident"]$chain_id)
      kpi_card(if (ni>0) paste("YES \u00b7", ni) else "no", "In an incident?",
               if (ni>0) "#dc2626" else "#5b6671")
    })

    output$connbox <- renderUI({
      foc <- filters()$person %||% filters()$team %||% filters()$dept
      d   <- netdata()
      if (is.null(foc) || !length(d$nodes))
        return(div(class="echo-conn",
                   "Click a person in the hierarchy (or a dot in the map) to see how they connect."))
      out  <- Filter(function(e) e$s == foc, d$edges)
      inn  <- Filter(function(e) e$d == foc, d$edges)
      topfmt <- function(es, key) {
        if (!length(es)) return("none")
        v <- sort(setNames(sapply(es, function(e) e$count),
                           sapply(es, function(e) e[[key]])), decreasing=TRUE)
        paste(sprintf("%s (%d)", names(v)[1:min(5,length(v))],
                      v[1:min(5,length(v))]), collapse=", ")
      }
      info <- ROLE_LUT[[foc]] %||% list()
      div(class="echo-conn echo-conn-live",
        div(class="conn-head",
            tags$b(foc),
            if (!is.null(info$dept))
              tags$span(class="conn-sub",
                        sprintf("  \u00b7  %s / %s", info$dept, info$team %||% "")),
            tags$span(class="conn-auto", "updates automatically with your selection")),
        tags$div(class="conn-out", tags$b("sends to \u2192 "),  topfmt(out, "d")),
        tags$div(class="conn-in",  tags$b("\u2190 receives from "), topfmt(inn, "s")))
    })

    output$tbl <- renderDT(std_table(fev()))
  })
}
