# Results: what came out of one request, most actionable first.

results_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "page results-page",
    shiny::div(class = "picker-row",
      shiny::selectInput(ns("pick"), "Request", choices = c("No requests yet" = ""), width = "100%"),
      shiny::div(class = "downloads",
        shiny::downloadButton(ns("dl_docx"), "BRD \u00b7 Word", class = "btn-pill", icon = NULL),
        shiny::downloadButton(ns("dl_pdf"), "BRD \u00b7 PDF", class = "btn-pill", icon = NULL),
        shiny::downloadButton(ns("dl_xlsx"), "Workbook", class = "btn-pill", icon = NULL),
        shiny::downloadButton(ns("dl_json"), "Record", class = "btn-pill btn-pill-quiet", icon = NULL))
    ),
    shiny::uiOutput(ns("head")),
    shiny::uiOutput(ns("banner")),
    bslib::navset_pill(
      id = ns("tabs"),
      bslib::nav_panel("Overview", value = "overview", shiny::uiOutput(ns("overview"))),
      bslib::nav_panel("Today and the wish", value = "states", shiny::uiOutput(ns("states"))),
      bslib::nav_panel("Requirements", value = "requirements", shiny::uiOutput(ns("requirements"))),
      bslib::nav_panel("Use cases", value = "use_cases", shiny::uiOutput(ns("use_cases"))),
      bslib::nav_panel("Decisions", value = "decisions", shiny::uiOutput(ns("decisions"))),
      bslib::nav_panel("Agent plan", value = "plan", shiny::uiOutput(ns("plan"))),
      bslib::nav_panel("Their words", value = "words", shiny::uiOutput(ns("words"))),
      bslib::nav_panel("Answers", value = "answers", shiny::uiOutput(ns("answers")))
    )
  )
}

results_server <- function(id, cfg, org, store, current, running_id, model_state, on_redraft, on_replan = function(id) invisible()) {
  shiny::moduleServer(id, function(input, output, session) {
    shiny::observe({
      store()
      choices <- request_choices(cfg)
      sel <- current() %||% unname(choices[1])
      shiny::updateSelectInput(session, "pick", choices = choices, selected = sel)
    })
    shiny::observeEvent(input$pick, {
      if (nzchar(input$pick %||% "") && !identical(input$pick, current())) current(input$pick)
    }, ignoreInit = TRUE)

    rec <- shiny::reactive({
      store()
      id <- current()
      shiny::req(nzchar(id %||% ""))
      tryCatch(load_request(cfg, id), error = function(e) NULL)
    })
    progress <- shiny::reactive({
      r <- rec()
      shiny::req(r)
      if (!identical(r$status, "drafting")) return(NULL)
      shiny::invalidateLater(1200)
      read_progress(cfg, r$id) %||% list(stage = 0)
    })
    drafted <- function(r) !is.null(r$draft)
    waiting <- function() empty_state("The requirements are being drafted. This page updates by itself.")

    output$head <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      cl <- r$classification
      shiny::div(class = "result-head",
        shiny::h1(class = "result-title", request_title(r)),
        shiny::div(class = "result-meta", status_chip(r$status), level_chip(cl$project_level, cl$level_label), priority_chip(cl$priority),
                   shiny::span(class = "fine", sprintf("%s \u00b7 %s \u00b7 %s", r$requester, substr(r$created_at, 1, 10), r$id))))
    })

    output$banner <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      if (identical(r$status, "approved")) {
        return(notice(type = "success", shiny::tags$b(sprintf("Approved by %s on %s. ", r$approval$by, substr(r$approval$at, 1, 10))),
                      "The package is ready for the technical team. ",
                      if (is.null(r$plan)) "The plan for a coding agent is being written." else "The plan for a coding agent is under Agent plan."))
      }
      if (identical(r$status, "drafting")) {
        if (identical(running_id(), r$id)) return(shiny::div(class = "drafting", stage_view(progress(), identical(model_state$state, "ready"))))
        return(notice(type = "warning", shiny::tags$b("Drafting is queued or was interrupted. "),
                      shiny::actionButton(session$ns("redraft"), "Draft again", class = "btn-pill")))
      }
      d <- r$draft
      shiny::tagList(
        if (nzchar(d$note %||% "")) notice(type = if (identical(d$generated_by, "model")) "info" else "warning", d$note),
        shiny::div(class = "drafted-by fine", drafted_by(d), if (!is.null(d$seconds)) sprintf(" \u00b7 %s seconds", d$seconds)))
    })
    shiny::observeEvent(input$redraft, on_redraft(current()))
    shiny::observeEvent(input$replan, {
      r <- rec()
      if (!is.null(r) && identical(r$status, "approved")) {
        r$plan <- NULL
        save_request(r, cfg)
        on_replan(r$id)
      }
    })

    output$overview <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      if (!drafted(r)) return(shiny::tagList(waiting(), shiny::h3(class = "group-title", "Classification"), classification_view(r$classification)))
      d <- r$draft
      shiny::tagList(
        if (nzchar(d$summary %||% "")) shiny::p(class = "lede", d$summary),
        actions_view(r),
        overview_stats(d),
        shiny::h3(class = "group-title", "Classification"),
        classification_view(r$classification))
    })
    output$states <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      if (!drafted(r)) return(waiting())
      shiny::tagList(
        shiny::div(class = "state-grid", today_view(r$draft$current_state), wish_view(r$draft$desired_state)),
        solutions_view(r$draft$desired_state),
        gaps_view(r))
    })
    output$requirements <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      if (!drafted(r)) return(waiting())
      shiny::tagList(
        shiny::p(class = "fine legend", origin_chip("explicit"), " the employee said it. ", origin_chip("derived"),
                 " it follows from what they said or answered. ", origin_chip("proposed"),
                 " the drafter recommends it; it waits for the business owner."),
        requirements_view(r$draft$requirements))
    })
    output$use_cases <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      if (!drafted(r)) return(waiting())
      use_cases_view(r$draft$use_cases)
    })
    output$decisions <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      if (!drafted(r)) return(waiting())
      shiny::tagList(shiny::p(class = "fine", "Most unblocking first. Each names who decides and which requirements wait on it."), decisions_view(r))
    })
    output$plan <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      plan_view(r, org, session$ns, writing = identical(running_id(), r$id))
    })
    output$words <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      narrative_view(r)
    })
    output$answers <- shiny::renderUI({
      r <- rec()
      shiny::req(r)
      answers_view(r, org)
    })

    need_draft <- function(r) shiny::validate(shiny::need(!is.null(r$draft), "The requirements are still being drafted."))
    output$dl_xlsx <- shiny::downloadHandler(
      filename = function() paste0(current(), "-requirements.xlsx"),
      content = function(file) { r <- rec(); need_draft(r); write_workbook(r, org, file) })
    output$dl_docx <- shiny::downloadHandler(
      filename = function() paste0(current(), "-BRD.docx"),
      content = function(file) { r <- rec(); need_draft(r); render_brd(r, org, cfg, file, "docx") })
    output$dl_pdf <- shiny::downloadHandler(
      filename = function() paste0(current(), "-BRD.pdf"),
      content = function(file) { r <- rec(); need_draft(r); render_brd(r, org, cfg, file, "pdf") })
    output$dl_plan <- shiny::downloadHandler(
      filename = function() paste0(current(), "-coding-agent-plan.md"),
      content = function(file) {
        r <- rec()
        shiny::validate(shiny::need(!is.null(r$plan), "The plan isn't written yet."))
        writeLines(plan_markdown(r, org), file, useBytes = TRUE)
      })
    output$dl_json <- shiny::downloadHandler(
      filename = function() paste0(current(), ".json"),
      content = function(file) file.copy(request_path(cfg, current()), file))
  })
}
