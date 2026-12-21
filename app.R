library(shiny)
for (path in c("intake","store","export")) source(file.path("R",paste0(path,".R")),local=TRUE)
cfg <- read_json(Sys.getenv("REQ_PROFILE","config/alliance.json"))
invisible(labels(cfg))
model <- trimws(Sys.getenv("REQ_MODEL",""))
db_path <- Sys.getenv("REQ_DB","")
demo <- !nzchar(db_path)
reviewers <- trimws(strsplit(Sys.getenv("REQ_REVIEWERS",""),",",fixed=TRUE)[[1]])
ui <- function(request) {
  tagList(
    tags$head(tags$title("Requests · Alliance"),
      tags$meta(name="viewport",content="width=device-width, initial-scale=1"),
      tags$link(rel="stylesheet",href="intake.css"),
      tags$script(src="intake.js",defer=NA)),
    tagList(tags$div(id="app", "Connecting to the request workspace…"),
      tags$div(id="notice",role="status",""),
      tags$div(id="exports",hidden=NA,downloadButton("docx","Word BRD"),downloadButton("xlsx","Excel tracker"))))
}
server <- function(input,output,session) {
  who <- if(demo) "Demo requester" else session$user
  send <- function(type,x) session$sendCustomMessage(type,encode(x))
  if(!demo && (!is.character(who) || length(who)!=1 || is.na(who) || !nzchar(who))) {
    observeEvent(input$command,send("unavailable","Sign in through the app host to use this workspace."))
    return()
  }
  db <- store_open(if(demo) ":memory:" else db_path)
  session$onSessionEnded(function() DBI::dbDisconnect(db))
  active <- reactiveVal(NULL)
  observeEvent(input$command,{
    tryCatch({
      m <- decode(one(input$command,2000000,TRUE))
      action <- one(m$action,30,TRUE)
      if(action=="role" && demo) {
        who <<- if(who=="Demo requester") "Demo reviewer" else "Demo requester"
        action <- "home"
      }
      reviewer <- if(demo) who=="Demo reviewer" else who %in% reviewers
      d <- NULL
      if(action %in% c("new","example")) {
        check(action!="example" || (demo && cfg$version=="Alliance pilot 0.1"),"Example unavailable.")
        d <- new_entry(db,who,cfg)
        if(action=="example") d$a <- read_json("config/example.json")
      } else if(action!="home") {
        if(is.null(m$id) && action %in% c("save","generate")) {
          d <- new_entry(db,who,cfg)
        } else d <- load_entry(db,m$id,who,reviewer,m$rev)
        if(action!="open") d <- perform(db,d,m,who,reviewer,model)
        if(action=="return") d <- NULL
      }
      if(!is.null(d) && d$rev>0) {
        d <- load_entry(db,d$id,who,reviewer,d$rev)
        d$history <- history_for(db,d$id)
      }
      active(d)
      send("workspace",list(entry=d,action=action,org=cfg$organization,user=who,
        demo=demo,example=demo && cfg$version=="Alliance pilot 0.1",model=model,
        reviewer=reviewer,entries=list_entries(db,who,reviewer)))
    },error=function(e) {
      msg <- if(is.null(conditionCall(e))) conditionMessage(e) else "Could not process this request. Check the configuration and try again."
      send("problem",msg)
    })
  })
  register <- function(ext,writer) {
    force(ext); force(writer)
    downloadHandler(filename=function() paste0("Request-",active()$id,"-v",active()$rev,".",ext),
      content=function(file) {
        old <- active()
        d <- load_entry(db,old$id,who,if(demo) who=="Demo reviewer" else who %in% reviewers,old$rev)
        req(!is.null(d$draft))
        dest <- tempfile(fileext=paste0(".",ext))
        on.exit(unlink(dest))
        writer(d,history_for(db,d$id),dest)
        check(file.copy(dest,file,overwrite=TRUE),"Export failed.")
      })
  }
  output$docx <- register("docx",export_docx)
  output$xlsx <- register("xlsx",export_xlsx)
  for(id in c("docx","xlsx")) outputOptions(output,id,suspendWhenHidden=FALSE)
}
shinyApp(ui,server)
