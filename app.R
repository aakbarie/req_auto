# req_auto: local, AI-assisted requirements intake.
# Shiny sources R/ before this file. Run with shiny::runApp().

library(shiny)
library(bslib)

cfg <- reqauto_config(getwd())
org <- load_org(cfg)
dir.create(cfg$data_dir, recursive = TRUE, showWarnings = FALSE)

# One background R process for the model work.
mirai::daemons(1)
shiny::onStop(function() mirai::daemons(0))

ui <- page_navbar(
  title = tags$span(class = "brand", tags$span(class = "brand-mark", `aria-hidden` = "true"), "Requirements intake"),
  id = "nav",
  window_title = "Requirements intake",
  fillable = FALSE,
  theme = reqauto_theme(),
  header = tags$head(
    tags$meta(name = "viewport", content = "width=device-width, initial-scale=1"),
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(src = "app.js", defer = NA)),
  nav_panel("Start", value = "start", start_ui("start")),
  nav_panel("New request", value = "intake", intake_ui("intake")),
  nav_panel("Results", value = "results", results_ui("results")),
  nav_panel("Review", value = "review", review_ui("review")),
  nav_panel("Guide", value = "guide", div(class = "page guide-page", includeMarkdown("www/how_to.md"))),
  nav_spacer(),
  nav_item(uiOutput("model_pill"))
)

server <- function(input, output, session) {
  model_state <- check_model(cfg)
  output$model_pill <- renderUI(tags$span(class = paste("model-pill", paste0("model-", model_state$state)),
                                          tags$span(class = "dot"), model_state$text))

  store <- reactiveVal(0)          # bumped after every save, so lists refresh
  current <- reactiveVal(NULL)     # the request shown on Results
  queue <- reactiveVal(list())     # jobs waiting: list(id, kind), kind "draft" or "plan"
  running <- reactiveVal(NULL)     # the job running now
  running_id <- reactive(running()$id)
  bump <- function() store(store() + 1)

  # One background R process does the model work, so the app stays
  # responsive: drafting after submission, the plan after approval.
  worker <- ExtendedTask$new(function(rec, cfg, kind) {
    mirai::mirai({
      for (f in list.files(file.path(cfg$root, "R"), pattern = "[.]R$", full.names = TRUE)) source(f)
      org <- load_org(cfg)
      progress <- function(stage, label) write_progress(cfg, rec$id, stage, label)
      if (kind == "plan") list(id = rec$id, plan = run_plan(rec, org, cfg, progress))
      else list(id = rec$id, draft = run_draft(rec, org, cfg, progress))
    }, rec = rec, cfg = cfg, kind = kind)
  })

  start_next <- function() {
    if (!is.null(running()) || !length(queue())) return(invisible())
    job <- queue()[[1]]
    queue(queue()[-1])
    rec <- tryCatch(load_request(cfg, job$id), error = function(e) NULL)
    if (is.null(rec) || (job$kind == "plan" && !identical(rec$status, "approved"))) return(start_next())
    if (job$kind == "draft" && !identical(rec$status, "drafting")) {
      rec <- set_status(rec, "drafting")
      save_request(rec, cfg)
    }
    if (job$kind == "plan") {
      rec$in_progress <- "plan"
      save_request(rec, cfg)
    }
    running(job)
    bump()
    worker$invoke(rec, cfg, job$kind)
  }
  enqueue <- function(id, kind = "draft") {
    same <- function(j) identical(j$id, id) && identical(j$kind, kind)
    if (!any(vapply(c(queue(), list(running())), function(j) !is.null(j) && same(j), logical(1)))) queue(c(queue(), list(list(id = id, kind = kind))))
    start_next()
  }

  observeEvent(worker$status(), {
    st <- worker$status()
    job <- running()
    if (!st %in% c("success", "error") || is.null(job)) return()
    rec <- load_request(cfg, job$id)
    # If the background process itself failed (not the model, which falls back
    # by itself), fixed rules do the job here, so nothing is ever stuck.
    msg <- if (st == "error") tryCatch({ worker$result(); "" }, error = function(e) conditionMessage(e)) else ""
    rules_cfg <- modifyList(cfg, list(llm_enabled = FALSE))
    if (job$kind == "plan") {
      plan <- if (st == "success") worker$result()$plan else run_plan(rec, org, rules_cfg)
      if (nzchar(msg)) plan$error <- paste("Background work failed:", msg)
      rec$plan <- plan
      rec$in_progress <- NULL
      rec <- add_event(rec, "plan written", plan_drafted_by(plan), plan$error %||% "")
    } else {
      draft <- if (st == "success") worker$result()$draft else run_draft(rec, org, rules_cfg)
      if (nzchar(msg)) draft$note <- paste("Background drafting failed, so fixed rules drafted this instead:", msg)
      rec$draft <- draft
      rec <- set_status(rec, "drafted")
      rec <- add_event(rec, "drafted", drafted_by(draft), draft$note %||% "")
    }
    clear_progress(cfg, job$id)
    save_request(rec, cfg)
    running(NULL)
    bump()
    start_next()
  })

  # Work left unfinished when the app last stopped is picked up again.
  local({
    rows <- list_requests(cfg)
    for (id in rows$id[rows$status == "drafting"]) enqueue(id, "draft")
    for (id in rows$id[rows$status == "approved"]) {
      r <- tryCatch(load_request(cfg, id), error = function(e) NULL)
      if (!is.null(r) && is.null(r$plan)) enqueue(id, "plan")
    }
  })

  start_server("start", cfg, store,
    on_start = function() nav_select("nav", "intake", session = session),
    on_open = function(id) { current(id); nav_select("nav", "results", session = session) },
    on_guide = function() nav_select("nav", "guide", session = session))

  intake_server("intake", cfg, org, on_submit = function(rec) {
    rec <- set_status(rec, "drafting")
    save_request(rec, cfg)
    current(rec$id)
    bump()
    enqueue(rec$id)
    nav_select("nav", "results", session = session)
  })

  results_server("results", cfg, org, store, current, running_id, model_state,
    on_redraft = function(id) if (nzchar(id %||% "")) enqueue(id, "draft"),
    on_replan = function(id) if (nzchar(id %||% "")) enqueue(id, "plan"))

  review_server("review", cfg, org, store, current,
    on_approved = function(id) enqueue(id, "plan"))
}

shinyApp(ui, server)
