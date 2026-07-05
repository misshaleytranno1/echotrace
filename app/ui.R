# ui.R · EchoTrace: 6 tabs (Activity Mapping removed). Incidents-only build.
# nav_panel value= is set explicitly so nav_select() in server code can target
# each tab reliably regardless of the icon SVG in the label.
ui <- page_navbar(
  title = tags$span(class = "echo-brand",
    HTML('<svg class="echo-logo" viewBox="0 0 84 84" aria-hidden="true"><circle cx="34" cy="34" r="30" fill="#0b1220" stroke="#0ea5b7" stroke-width="4"/><g stroke="#9aa6b8" stroke-width="2.6" fill="none"><path d="M34 18 V26 M34 26 H22 M34 26 H46 M22 26 V34 M46 26 V34"/></g><circle cx="34" cy="16" r="5.5" fill="#cbd5e1"/><circle cx="22" cy="38" r="5.5" fill="#7c8aa0"/><circle cx="46" cy="38" r="6.5" fill="#e11d48"/><line x1="56" y1="56" x2="74" y2="74" stroke="#0ea5b7" stroke-width="7" stroke-linecap="round"/></svg>'),
    tags$span(class = "echo-word", HTML('Echo<b>Trace</b>'))),
  theme = ECHO_THEME, fillable = FALSE, id = "nav",
  header = tags$head(
    tags$script(src = "d3.min.js"), tags$script(src = "echo.js"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(HTML(paste(
        "document.addEventListener('shiny:connected',function(){[500,1500,3000].forEach(function(t){setTimeout(function(){window.dispatchEvent(new Event('resize'));},t);});});",
        "function echoRedraw(){window.dispatchEvent(new Event('resize'));if(window.Plotly){document.querySelectorAll('.js-plotly-plot').forEach(function(g){try{Plotly.Plots.resize(g);}catch(e){}});}}",
        "document.addEventListener('shown.bs.tab',function(){setTimeout(echoRedraw,60);setTimeout(echoRedraw,260);});",
        "document.addEventListener('click',function(e){if(e.target&&e.target.closest&&e.target.closest('.nav-link')){setTimeout(echoRedraw,120);setTimeout(echoRedraw,400);}});",
        sep="\n"))),
    tags$script(HTML("$(document).on('shiny:value', function(){setTimeout(function(){window.dispatchEvent(new Event('resize'));},80);});"))
  ),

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
