# server.R · shared filter, cascade choices, 6 tab modules (Activity Mapping removed).
server <- function(input, output, session) {

  # ---- cascade team/person choices when department changes -----------------
  observeEvent(input$flt_dept, ignoreNULL = FALSE, {
    nod <- ORG$nodes
    if (length(input$flt_dept)) nod <- nod[dept %in% input$flt_dept]
    teams   <- sort(unique(nod$team[!is.na(nod$team)  & nzchar(nod$team  %||% "")]))
    persons <- sort(unique(nod$name[nod$kind == "person" & !is.na(nod$name)]))
    updateSelectizeInput(session, "flt_team",   choices = teams,   selected = isolate(input$flt_team))
    updateSelectizeInput(session, "flt_person", choices = persons, selected = isolate(input$flt_person))
  })

  # ---- time range: a reactiveVal keeps POSIXct precision; slider is numeric --
  dt_range <- reactiveVal(c(DT_MIN, DT_MAX))
  observeEvent(input$flt_trange, {
    v  <- input$flt_trange
    nr <- c(as.POSIXct(v[1], origin = "1970-01-01", tz = "UTC"),
            as.POSIXct(v[2], origin = "1970-01-01", tz = "UTC"))
    if (!isTRUE(all.equal(as.numeric(nr), as.numeric(dt_range())))) dt_range(nr)
  }, ignoreInit = TRUE)
  observeEvent(input$flt_apply_dt, {
    a <- parse_dt(input$flt_from); b <- parse_dt(input$flt_to)
    if (is.na(a)) a <- DT_MIN;  if (is.na(b)) b <- DT_MAX;  if (b < a) b <- DT_MAX
    dt_range(c(a, b))
    updateSliderInput(session, "flt_trange", value = c(as.numeric(a), as.numeric(b)))
  })
  observeEvent(input$flt_reset, {
    updateSelectizeInput(session, "flt_dept",   selected = character(0))
    updateSelectizeInput(session, "flt_team",   selected = character(0))
    updateSelectizeInput(session, "flt_person", selected = character(0))
    updateSelectizeInput(session, "flt_hsa",    selected = character(0))
    dt_range(c(DT_MIN, DT_MAX))
    updateSliderInput(session, "flt_trange", value = c(as.numeric(DT_MIN), as.numeric(DT_MAX)))
    updateTextInput(session, "flt_from", value = fmt_dt(DT_MIN))
    updateTextInput(session, "flt_to",   value = fmt_dt(DT_MAX))
    updateSliderInput(session, "flt_spread", value = 1.0)
  })

  # ---- network spacing slider -> D3 ----------------------------------------
  observeEvent(input$flt_spread, {
    session$sendCustomMessage("net_spread", input$flt_spread)
  }, ignoreInit = TRUE)

  # ---- sidebar display: current time range label ---------------------------
  output$flt_tlabel <- renderUI({
    r <- dt_range()
    div(class = "echo-trange",
      tags$div(class = "tr-row", tags$span(class="tr-lab","from"), tags$span(class="tr-val", fmt_dt(r[1]))),
      tags$div(class = "tr-row", tags$span(class="tr-lab","to"),   tags$span(class="tr-val", fmt_dt(r[2]))))
  })

  # ---- selection summary chips above filters --------------------------------
  output$selsummary <- renderUI({
    f <- FILTERS(); parts <- list()
    chip <- function(lab, val, col) tags$span(class = "sel-chip",
      style = sprintf("background:%s", col), tags$b(lab), val)
    if (length(f$dept))   parts <- c(parts, list(chip("dept ",   paste(f$dept,   collapse=", "), "#2563c9")))
    if (length(f$team))   parts <- c(parts, list(chip("team ",   paste(f$team,   collapse=", "), "#0f766e")))
    if (length(f$person)) parts <- c(parts, list(chip("person ", paste(f$person, collapse=", "), "#6d3bd1")))
    if (length(f$hsa))    parts <- c(parts, list(chip("",        paste(f$hsa,    collapse=", "), "#c77b00")))
    full <- isTRUE(all.equal(as.numeric(f$dts), c(as.numeric(DT_MIN), as.numeric(DT_MAX))))
    if (!full) parts <- c(parts, list(chip("", paste0(fmt_dt(f$dts[1]), " to ", fmt_dt(f$dts[2])), "#475569")))
    div(class = "sel-summary",
      tags$div(class = "sel-title", "Current selection"),
      if (length(parts)) div(class = "sel-chips", parts)
      else tags$span(class = "sel-all", "whole estate \u00b7 all time"))
  })

  # ---- SHARED FILTER (debounced 300ms so slider drag doesn't hammer) -------
  FILTERS <- debounce(reactive({
    list(dept   = input$flt_dept,
         team   = input$flt_team,
         person = input$flt_person,
         hsa    = input$flt_hsa,
         dts    = dt_range())
  }), 300)

  # ---- send role LUT to D3 once on connect --------------------------------
  session$onFlushed(function()
    session$sendCustomMessage("role_lut", ROLE_LUT), once = TRUE)

  # ---- dot-click in Organisation / Propagation drives the sidebar filter --
  set_filter_to <- function(nm) {
    req(nm)
    if      (nm %in% ORG$persons)     updateSelectizeInput(session, "flt_person", selected = nm)
    else if (nm %in% ORG$teams)       updateSelectizeInput(session, "flt_team",   selected = nm)
    else if (nm %in% ORG$departments) updateSelectizeInput(session, "flt_dept",   selected = nm)
  }
  observeEvent(input[["org-net_click"]],  set_filter_to(input[["org-net_click"]]))
  observeEvent(input[["prop-net_click"]], set_filter_to(input[["prop-net_click"]]))

  # ---- wire 6 modules (no gantt) ------------------------------------------
  mod_overview_server("overview", session)
  mod_org_server(     "org",      FILTERS)
  mod_pattern_server( "pattern",  FILTERS)
  mod_prop_server(    "prop",     FILTERS)
  mod_post_server(    "post",     FILTERS)
  mod_guide_server(   "guide")
}
