

  sidebar = sidebar(
    width = 300, title = "Filters", open = "always",
    uiOutput("selsummary"),
    filt_select("flt_dept",   "Department", choices = ORG$departments),
    filt_select("flt_team",   "Team",       choices = ORG$teams),
    filt_select("flt_person", "Person",     choices = ORG$persons),
    filt_select("flt_hsa",    "Human / Agent / System", choices = c("human","agent","system")),
    sliderInput("flt_trange", "Time range \u00b7 drag the handles",
                min = as.numeric(DT_MIN), max = as.numeric(DT_MAX),
                value = c(as.numeric(DT_MIN), as.numeric(DT_MAX)),
                step = 60, ticks = FALSE, width = "100%"),
    uiOutput("flt_tlabel"),
    sliderInput("flt_spread", "Network spacing \u00b7 spread the dots apart",
                min = 0.6, max = 2.4, value = 1.0, step = 0.1, ticks = FALSE, width = "100%"),
    tags$details(class = "echo-exact-d",
      tags$summary("\u00bbExact date-time range"),
      div(class = "echo-exact",
        textInput("flt_from", "From", value = fmt_dt(DT_MIN), width = "100%"),
        textInput("flt_to",   "To",   value = fmt_dt(DT_MAX), width = "100%"),
        actionButton("flt_apply_dt", "Apply exact range", class = "btn-sm btn-primary"))),
    actionButton("flt_reset", "Reset filters", class = "btn-sm btn-outline-secondary")
  ),

  nav_panel(value = "overview",    tags$span(HTML(paste0(icon_html("magnifying-glass")), " Case Summary")),   mod_overview_ui("overview")),
  nav_panel(value = "org",         tags$span(HTML(paste0(icon_html("sitemap")),          " Organisation")),    mod_org_ui("org")),
  nav_panel(value = "pattern",     tags$span(HTML(paste0(icon_html("chart-line")),       " Event Pattern")),   mod_pattern_ui("pattern")),
  nav_panel(value = "propagation", tags$span(HTML(paste0(icon_html("circle-nodes")),     " Propagation")),     mod_prop_ui("prop")),
  nav_panel(value = "post",        tags$span(HTML(paste0(icon_html("shield-halved")),    " Post")),            mod_post_ui("post")),
  nav_panel(value = "guide",       tags$span(HTML(paste0(icon_html("circle-question")),  " Guide")),           mod_guide_ui("guide"))
)
