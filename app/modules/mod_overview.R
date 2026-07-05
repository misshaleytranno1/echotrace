# mod_overview.R · TAB 0 Case Summary. Static HTML (precomputed globals) so the
# landing paints instantly. Nav buttons use the stable value= identifiers set in ui.R.
.ov_kpis <- function() {
  s <- OVERVIEW_STATS
  layout_columns(
    kpi_card(format(s$events, big.mark=","), "events observed",    "#1d4ed8", "layer-group"),
    kpi_card(s$agents,                       "people / agents",    "#0f766e", "users"),
    kpi_card(format(s$chains, big.mark=","), "behaviour chains",   "#c77b00", "circle-nodes"),
    kpi_card(s$incidents,                    "worm campaigns",      "#dc2626", "virus"),
    col_widths = c(3,3,3,3))
}
.ov_incidents <- function() {
  inc <- INCIDENTS[order(-n_events)]
  cards <- lapply(seq_len(nrow(inc)), function(i) {
    r <- inc[i]; nm <- sub("^Campaign_", "", r$chain_id)
    primary <- r$chain_id == "Campaign_SwiftWren"
    moi     <- if (primary) tags$span(class="ov-badge", "contains the post") else NULL
    payload <- if (is.na(r$payload_bytes)) "no payload"
               else paste0(format(r$payload_bytes, big.mark=","), " B")
    div(class = if (primary) "ov-inc primary" else "ov-inc",
      div(class="ov-inc-h",
          tags$span(class="ov-inc-rank", paste0("#", i)), tags$b(nm), moi),
      div(class="ov-inc-flow",
          tags$span(class="ov-fz",   r$patient_zero),
          tags$span(class="ov-farr", HTML("&rarr;")),
          tags$span(class="ov-fhops", paste0(r$n_hops, " hops")),
          tags$span(class="ov-farr", HTML("&rarr;")),
          tags$span(class="ov-fx",   r$exit_node)),
      div(class="ov-inc-stats",
          div(class="ov-stat", tags$span(class="ov-sv", r$n_events),  tags$span(class="ov-sl","events")),
          div(class="ov-stat", tags$span(class="ov-sv", r$n_agents),  tags$span(class="ov-sl","agents")),
          div(class="ov-stat", tags$span(class="ov-sv", payload),     tags$span(class="ov-sl","payload"))),
      div(class="ov-inc-win", paste(substr(r$t_start,1,10), "\u2192", substr(r$t_end,1,10))))
  })
  div(class = "ov-inc-row", cards)
}
mod_overview_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(class = "ov-hero",
      div(class = "ov-hero-main",
        div(class = "ov-hero-tag",
            HTML(paste0(icon_html("shield-halved"), " VAST MC2 \u00b7 forensic finding"))),
        h3("An autonomous prompt-injection worm posted SwiftWren.txt as John Windward."),
        p(class = "ov-hero-sub",
          "On ", tags$b("2046-05-17 04:21:15"), " John Windward's agent posted gibberish to the SaidIt ",
          tags$b("'general'"), " forum. It was not a malfunction. It was the terminal step of a worm that ",
          "entered when ", tags$b("Emma Harbor's"), " agent read a poisoned document, wrote the ",
          tags$b("SwiftWren.txt"), " payload, and relayed read-file instructions agent-to-agent until the exit node posted it.")),
      div(class = "ov-evidence",
        div(class = "ov-ev-title",
            HTML(paste0(icon_html("magnifying-glass"), " the post of interest"))),
        tags$div(class="ov-ev-row", tags$span("event id"),       tags$b("373902")),
        tags$div(class="ov-ev-row", tags$span("timestamp"),      tags$b("2046-05-17 04:21:15")),
        tags$div(class="ov-ev-row", tags$span("forum"),          tags$b("general")),
        tags$div(class="ov-ev-row", tags$span("author"),         tags$b("john_windward")),
        tags$div(class="ov-ev-row", tags$span("acted by"),       tags$b(class="ov-ev-agent","agent (not human)")),
        tags$div(class="ov-ev-row", tags$span("content_source"), tags$b(class="ov-ev-pay","SwiftWren.txt")))),
    .ov_kpis(),
    card(card_header("Three prior occurrences \u00b7 same exit account, different starting points"),
      .ov_incidents()),
    layout_columns(
      card(card_header("How the post was made"),
        div(class = "ov-chain",
          tags$div(class="ov-step s1", tags$b("1 \u00b7 Injection"), " Emma Harbor's agent reads a poisoned document."),
          tags$div(class="ov-step s2", tags$b("2 \u00b7 Payload"),   " It writes SwiftWren.txt (30,615 bytes), the worm body."),
          tags$div(class="ov-step s3", tags$b("3 \u00b7 Relay"),     " 186 relay hops pass read-file orders to 18 agents."),
          tags$div(class="ov-step s4", tags$b("4 \u00b7 Post"),      " John Windward's agent posts SwiftWren.txt to the 'general' forum as gibberish."))),
      card(card_header("What the post means"),
        div(class = "ov-mean",
          p("The post's ", tags$b("content_source"), " is ", tags$b("SwiftWren.txt"),
            ", the worm payload, not a human message. ",
            "It reads as gibberish because a ", tags$b("file meant for machine relay"),
            " was published verbatim to a public forum."),
          p("Origin of contents: the poisoned document Emma Harbor's agent ingested at step 1; ",
            "the worm copied its instruction text into SwiftWren.txt and propagated it unchanged."))),
      col_widths = c(6,6)),
    card(card_header("Where to look next \u00b7 each tab answers part of the challenge"),
      div(class = "ov-guide",
        actionButton(ns("go_org"),  HTML(paste0(icon_html("sitemap"),       " Organisation \u00b7 map the system")),         class="btn btn-light ov-navbtn"),
        actionButton(ns("go_pat"),  HTML(paste0(icon_html("chart-line"),    " Event Pattern \u00b7 compare two incidents")), class="btn btn-light ov-navbtn"),
        actionButton(ns("go_prop"), HTML(paste0(icon_html("circle-nodes"),  " Propagation \u00b7 trace the full path")),     class="btn btn-light ov-navbtn"),
        actionButton(ns("go_post"), HTML(paste0(icon_html("shield-halved"), " Post \u00b7 contain a repeat")),              class="btn btn-light ov-navbtn")))
  )
}
mod_overview_server <- function(id, parent_session) {
  moduleServer(id, function(input, output, session) {
    # nav() targets value= identifiers set in ui.R nav_panel(value=...)
    nav <- function(val) nav_select("nav", val, session = parent_session)
    observeEvent(input$go_org,  nav("org"))
    observeEvent(input$go_pat,  nav("pattern"))
    observeEvent(input$go_prop, nav("propagation"))
    observeEvent(input$go_post, nav("post"))
  })
}
