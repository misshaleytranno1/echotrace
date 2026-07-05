# mod_guide.R \u00b7 a short, plain-language guide: what each tab and icon does and
# how to drive the app. Static content, no server logic needed.
mod_guide_ui <- function(id) {
  ns <- NS(id)
  row <- function(ic, head, body) div(class = "guide-row",
    div(class = "guide-ic", HTML(icon_html(ic))),
    div(div(class = "guide-h", head), div(class = "guide-b", HTML(body))))
  tagList(
    div(class = "echo-task", HTML("<b>How to use EchoTrace.</b> A two-minute orientation to the tabs, the icons, and the controls.")),
    layout_columns(
      card(card_header("The tabs"),
        row("magnifying-glass", "Case Summary", "The headline finding and the three incident campaigns at a glance. Start here."),
        row("sitemap", "Organisation", "Who talks to whom. The hierarchy on the left, an interaction map on the right."),
        row("chart-line", "Event Pattern", "Two incident campaigns set side by side. Pick any two of the three campaigns in the A and B pickers to compare their event types, relay paths, and agent spread."),
        row("circle-nodes", "Propagation", "The full path from the first compromised account to the public post, for whichever incident you select."),
        row("shield-halved", "Post", "The flagged post itself, and a what-if tool to contain a repeat.")),
      card(card_header("The controls & icons"),
        row("sliders", "Filters (left panel)", "Department, team, person, type and time range apply to <b>every</b> tab at once. Your current selection shows as chips at the top."),
        row("circle-nodes", "Network spacing", "The <b>Network spacing</b> slider spreads the dots apart so labels and counts never overlap."),
        row("circle-info", "The \u201ci\u201d button on a chart", "Each network has a small <b>i</b> button (top-right). Click it to turn the hover info box off, and again to turn it back on."),
        row("shield-halved", "The shield (Post tab)", "Drag the shield onto any dot or line. The nearest target dashes red as a preview; drop it to see how many infections that one block would prevent."),
        row("arrow-pointer", "Click to filter", "Click a person in the hierarchy, or a dot in a map, to filter the whole app to them.")),
      col_widths = c(6, 6)),
    div(class = "guide-foot", HTML("Tip: the colour key sits at the top-left of every network, and red always means <b>sends to</b> while blue means <b>receives from</b>."))
  )
}
mod_guide_server <- function(id) moduleServer(id, function(input, output, session) {})
