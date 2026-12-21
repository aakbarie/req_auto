# Business owner review: confirm, edit or reject each requirement, then
# approve the package. Every Proposed requirement needs an explicit decision.

review_ui <- function(id) {
  ns <- shiny::NS(id)
  shiny::div(class = "page review-page",
    eyebrow("Review"),
    shiny::h1(class = "page-title", "Decide each requirement."),
    shiny::p(class = "page-sub", "Confirm, change or reject each one. Proposed requirements need your decision before you can approve."),
    shiny::div(class = "panel review-head",
      shiny::div(class = "review-fields",
        shiny::selectInput(ns("pick"), "Request", choices = c("No requests yet" = ""), width = "100%"),
        shiny::textInput(ns("reviewer"), "Your name (business owner)", width = "100%")),
      shiny::uiOutput(ns("meta")),
      shiny::uiOutput(ns("actions")),
      shiny::uiOutput(ns("messages"))
    ),
    shiny::uiOutput(ns("cards"))
  )
}

input_key <- function(req_id) gsub("[^A-Za-z0-9]", "_", req_id)

review_server <- function(id, cfg, org, store, current, on_approved = function(id) invisible()) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    messages <- shiny::reactiveVal(NULL)

    # Saving refreshes the list; the request being reviewed stays selected.
    shiny::observe({
      store()
      choices <- request_choices(cfg, statuses = c("drafted", "approved"))
      sel <- shiny::isolate(input$pick) %||% ""
      if (!sel %in% choices) {
        cur <- shiny::isolate(current())
        sel <- if (!is.null(cur) && cur %in% choices) cur else unname(choices[1])
      }
      shiny::updateSelectInput(session, "pick", choices = choices, selected = sel)
    })
    # A request opened on Results becomes the one to review, once it is drafted.
    shiny::observeEvent(current(), {
      if (current() %in% request_choices(cfg, statuses = c("drafted", "approved"))) {
        shiny::updateSelectInput(session, "pick", selected = current())
      }
    }, ignoreInit = TRUE)
    shiny::observeEvent(input$pick, messages(NULL), ignoreInit = TRUE)

    rec <- shiny::reactive({
      store()
      id <- input$pick
      shiny::req(nzchar(id %||% ""))
      r <- tryCatch(load_request(cfg, id), error = function(e) NULL)
      shiny::req(r, !is.null(r$draft))
      r
    })

    output$meta <- shiny::renderUI({
      r <- rec()
      named <- named_approver(r, org)
      pending_prop <- sum(vapply(r$draft$requirements, function(x) identical(x$origin, "proposed") && identical(x$decision, "pending"), logical(1)))
      shiny::div(class = "review-meta",
        level_chip(r$classification$project_level, r$classification$level_label), priority_chip(r$classification$priority),
        status_chip(r$status),
        shiny::span(class = "fine", sprintf("Requester %s \u00b7 Named approver %s", r$requester, named)),
        if (pending_prop && !identical(r$status, "approved"))
          shiny::span(class = "needs-decision", sprintf("%d proposed requirement%s need%s your decision", pending_prop,
                                                        if (pending_prop == 1) "" else "s", if (pending_prop == 1) "s" else "")))
    })

    output$actions <- shiny::renderUI({
      r <- rec()
      if (identical(r$status, "approved")) {
        return(shiny::p(class = "approved-lock",
          sprintf("\U0001F512 Approved by %s on %s. The package can no longer be changed.",
                                       r$approval$by, substr(r$approval$at, 1, 10))))
      }
      shiny::div(class = "review-actions",
        shiny::actionButton(ns("approve"), "Approve package", class = "btn-primary"),
        shiny::actionButton(ns("save"), "Save review", class = "btn-pill"),
        shiny::actionButton(ns("confirm_ed"), "Confirm all Explicit and Derived", class = "btn-quiet"))
    })

    output$messages <- shiny::renderUI({
      m <- messages()
      if (is.null(m)) return(NULL)
      notice(type = m$type, class = "review-message", lapply(m$text, shiny::div))
    })

    output$cards <- shiny::renderUI({
      r <- rec()
      approved <- identical(r$status, "approved")
      shiny::div(class = "review-cards", lapply(r$draft$requirements, function(x) {
        key <- input_key(x$id)
        needs <- identical(x$origin, "proposed") && identical(x$decision, "pending") && !approved
        shiny::div(
          class = paste("req-card review-card", paste0("req-", x$origin), if (needs) "needs-decision-card"),
          `data-req` = x$id,
          shiny::div(class = "req-top",
            shiny::span(class = "req-id", x$id), origin_chip(x$origin), priority_chip(x$priority), chip(x$type, "plain"),
            if (needs) shiny::span(class = "needs-decision", "Needs your decision"),
            if (approved) decision_chip(x$decision)),
          if (approved) shiny::div(class = "req-statement", x$statement)
          else shiny::textAreaInput(ns(paste0("stmt_", key)), NULL, value = x$statement, rows = 2, width = "100%", resize = "vertical"),
          if (isTRUE(x$edited)) shiny::div(class = "fine", shiny::tags$b("Originally: "), x$original_statement),
          acceptance_list(x),
          words_view(x),
          if (identical(x$origin, "proposed")) shiny::div(class = "rationale", shiny::tags$b("Why the drafter proposes it. "), x$rationale %||% ""),
          if (length(x$flags)) shiny::div(class = "flag", shiny::tags$b("Check. "), paste(x$flags, collapse = " ")),
          if (!approved) shiny::div(class = "decide-row",
            shiny::div(class = "seg", shiny::radioButtons(ns(paste0("dec_", key)), NULL, inline = TRUE,
                                choices = c("Pending" = "pending", "Confirm" = "confirmed", "Reject" = "rejected"),
                                selected = x$decision %||% "pending")),
            shiny::textInput(ns(paste0("note_", key)), NULL, value = x$review_note %||% "", width = "100%", placeholder = "Note (optional)"))
          else if (nzchar(x$review_note %||% "")) shiny::div(class = "fine", shiny::tags$b("Note: "), x$review_note)
        )
      }))
    })

    collect <- function(r) {
      out <- list()
      for (x in r$draft$requirements) {
        key <- input_key(x$id)
        out[[x$id]] <- list(
          decision = input[[paste0("dec_", key)]] %||% x$decision,
          statement = input[[paste0("stmt_", key)]] %||% x$statement,
          note = input[[paste0("note_", key)]] %||% x$review_note %||% "")
      }
      out
    }

    shiny::observeEvent(input$confirm_ed, {
      r <- rec()
      if (identical(r$status, "approved")) return()
      for (x in r$draft$requirements) {
        key <- input_key(x$id)
        if (x$origin %in% c("explicit", "derived") && identical(input[[paste0("dec_", key)]] %||% x$decision, "pending")) {
          shiny::updateRadioButtons(session, paste0("dec_", key), selected = "confirmed")
        }
      }
      messages(list(type = "info", text = "Explicit and Derived requirements are marked Confirm. Save or approve to keep it. Proposed ones still need your decision."))
    })

    save_review <- function() {
      r <- rec()
      reviewer <- trimws(input$reviewer %||% "")
      if (nchar(reviewer) < 2) {
        messages(list(type = "danger", text = "Enter your name as the reviewer."))
        return(NULL)
      }
      if (same_person(reviewer, r$requester)) {
        messages(list(type = "danger", text = c("Not saved.", "The person who submitted the request can't review or approve it.")))
        return(NULL)
      }
      r <- apply_review(r, collect(r), reviewer)
      save_request(r, cfg)
      r
    }

    shiny::observeEvent(input$save, {
      if (identical(rec()$status, "approved")) return()
      r <- save_review()
      if (is.null(r)) return()
      store(store() + 1)
      pending <- sum(vapply(r$draft$requirements, function(x) identical(x$decision, "pending"), logical(1)))
      messages(list(type = "success", text = sprintf("Review saved. %d requirement(s) still pending.", pending)))
    })

    shiny::observeEvent(input$approve, {
      if (identical(rec()$status, "approved")) return()
      reviewer <- trimws(input$reviewer %||% "")
      r <- save_review()
      if (is.null(r)) return()
      problems <- approval_problems(r, reviewer)
      if (length(problems)) {
        store(store() + 1)
        messages(list(type = "danger", text = c("Not approved yet.", problems)))
        return()
      }
      warnings <- approval_warnings(r, reviewer, org)
      r <- approve_request(r, reviewer, org)
      save_request(r, cfg)
      store(store() + 1)
      on_approved(r$id)
      messages(list(type = "success", text = c(sprintf("Approved by %s. The package is ready for the technical team, and the plan for a coding agent is being written.", reviewer), warnings)))
    })
  })
}
