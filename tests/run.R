# Run from the repository root using Rscript tests/run.R
for (path in c("intake","store","export")) source(file.path("R",paste0(path,".R")))
fails <- function(x) inherits(try(force(x),silent=TRUE),"try-error")
cfg <- read_json("config/alliance.json")
a <- read_json("config/example.json")
stopifnot(length(labels(cfg))==21L,identical(answers(a,cfg,TRUE),a),
          fails(answers(blank(cfg),cfg,TRUE)),fails(answers(list(),cfg)))
test_model <- list(rows=list(draft_row("W","I wish","Explicit","See coverage")),gaps=list())
b <- validate_model(test_model,a,"test")
stopifnot(b$rows[[1]]$origin=="Proposed")
test_model$rows[[1]]$quote <- "invented statement"
stopifnot(fails(validate_model(test_model,a,"test")))
dbfile <- tempfile()
db <- store_open(dbfile)
do <- function(act,d,user="owner",reviewer=FALSE,edits=NULL,feedback="Reviewed")
  perform(db,d,list(action=act,a=a,edits=edits,feedback=feedback),user,reviewer,"")
d <- do("save",new_entry(db,"owner",cfg))
DBI::dbDisconnect(db)
db <- store_open(dbfile)
old <- load_entry(db,d$id,"owner",FALSE)
d <- do("generate",old)
stopifnot(fails(do("save",old)), fails(load_entry(db,d$id,"stranger",TRUE)),
          length(list_entries(db,"owner",FALSE))==1, length(list_entries(db,"stranger",TRUE))==0)
d <- load_entry(db,d$id,"owner",FALSE)
stopifnot(length(d$draft$rows)==5L,length(d$draft$gaps)==1L,fails(do("submit",d,edits=d$draft)))
edits <- d$draft
edits$level <- cfg$levels[[4]]
edits$notes <- "UM director to confirm deadlines before design."
edits$rows <- lapply(edits$rows,function(r) {
  r$decision <- "Accept"
  r$priority <- "Optimization"
  r$test <- "Supervisor sees shift coverage for the selected date."
  r$quote <- "client-side forgery"
  r
})
edits$rows[[1]]$decision <- "Exclude"
d <- do("submit",d,edits=edits)
stopifnot(d$draft$rows[[1]]$quote==a$Q14, length(included(d))==4L,
          fails(do("approve",d,"owner",TRUE)),fails(do("approve",d,"other")),
          fails(do("approve",d,"director",TRUE,feedback="")),fails(do("revise",d)))
d <- do("return",d,"director",TRUE)
d <- do("correct",d)
d <- do("submit",d,edits=edits)
d <- do("approve",d,"director",TRUE)
d <- load_entry(db,d$id,"director",TRUE)
hist <- history_for(db,d$id)
stopifnot(d$status=="Approved",nrow(hist)==7L,fails(do("revise",d)),fails(load_entry(db,d$id,"owner",FALSE,1)))
x <- tempfile(fileext=".xlsx")
w <- tempfile(fileext=".docx")
export_xlsx(d,hist,x)
export_docx(d,hist,w)
stopifnot(length(openxlsx::getSheetNames(x))==7,
          ncol(openxlsx::read.xlsx(x,sheet="Requirements",startRow=3,skipEmptyCols=FALSE))==19,
          any(grepl("Approved for technical assessment",officer::docx_summary(officer::read_docx(w))$text)))
d$draft$rows[[1]]$decision <- "Accept"
d$draft$rows <- list(d$draft$rows[[1]])
d$draft$gaps <- list()
export_xlsx(d,hist,x)
DBI::dbDisconnect(db)
unlink(c(dbfile,w,x))
cat("All request workflow tests passed.\n")
