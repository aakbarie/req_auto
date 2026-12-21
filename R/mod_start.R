# Start page: one idea, one button, and the requests already in.

start_ui <- function(id) {
  ns <- shiny::NS(id)
  step <- function(n, title, text) shiny::div(class = "how-step", shiny::div(class = "how-n", n), shiny::h3(title), shiny::p(text))
  shiny::div(class = "start-page",
    shiny::div(class = "hero",
      shiny::div(class = "aurora", `aria-hidden` = "true", shiny::span(), shiny::span(), shiny::span()),
      shiny::div(class = "hero-inner",
        eyebrow("Requirements intake"),
        shiny::h1(class = "hero-title", "Say what\u2019s in the way.", shiny::br(), shiny::span(class = "soft", "Wish for what would help.")),
        shiny::p(class = "hero-sub", "Spell out the problem, make a wish, and answer twenty short questions. ",
                 "We turn it into requirements your business owner can approve."),
        shiny::div(class = "hero-cta",
          shiny::actionButton(ns("start"), "Start", class = "btn-primary btn-lg"),
          shiny::actionLink(ns("guide"), "How it works", class = "link-arrow")),
        shiny::p(class = "hero-privacy", "Everything stays on this server and a local model does the drafting. ",
                 "Please leave out member names, ID numbers and other member details.")
      )
    ),
    shiny::div(class = "how",
      step("1", "Spell out the problem.", "What happens today, where it gets stuck, and what it costs you."),
      step("2", "Make a wish.", "If you had a genie, what would you ask for? No limits on technology or cost."),
      step("3", "Answer twenty questions.", "Who is involved, the systems, the rules, the numbers. About ten minutes."),
      step("4", "Your business owner decides.", "Every requirement keeps your words beside it, so nothing is lost in translation.")
    ),
    shiny::div(class = "page recent", shiny::uiOutput(ns("recent")))
  )
}

start_server <- function(id, cfg, store, on_start, on_open, on_guide) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    shiny::observeEvent(input$start, on_start())
    shiny::observeEvent(input$guide, on_guide())
    shiny::observeEvent(input$open, on_open(input$open))
    output$recent <- shiny::renderUI({
      store()
      lr <- utils::head(list_requests(cfg), 8)
      if (!nrow(lr)) return(NULL)
      shiny::tagList(
        shiny::h2(class = "section-title", "Recent requests"),
        shiny::div(class = "recent-list", lapply(seq_len(nrow(lr)), function(i) shiny::tags$button(
          type = "button", class = "recent-row", `data-request` = lr$id[i],
          onclick = sprintf("Shiny.setInputValue('%s', '%s', {priority: 'event'})", ns("open"), lr$id[i]),
          shiny::div(class = "recent-main", shiny::div(class = "recent-title", lr$title[i]),
                     shiny::div(class = "fine", lr$requester[i], " \u00b7 ", substr(lr$created_at[i], 1, 10), " \u00b7 ", lr$id[i])),
          shiny::div(class = "recent-chips", level_chip(lr$level[i]), priority_chip(lr$priority[i]), status_chip(lr$status[i])),
          shiny::span(class = "chev", "\u203a")))))
    })
  })
}
