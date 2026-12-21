# Export only from a saved server snapshot. Keep exclusions out of the active scope.
stamp_for <- function(d) paste(if(d$status=="Approved") "Approved for technical assessment" else
  paste("DRAFT",d$status), "·", d$id, "· revision",d$rev)
included <- function(d) Filter(function(r) r$decision!="Exclude", d$draft$rows)
records <- function(rows,keys,headers=keys) {
  cols <- lapply(keys,function(k) vapply(rows,function(r) r[[k]],""))
  as.data.frame(setNames(cols,headers),stringsAsFactors=FALSE,check.names=FALSE)
}
export_xlsx <- function(d,history,path) {
  w <- openxlsx::createWorkbook()
  sheet <- function(nm,df,widths) {
    openxlsx::addWorksheet(w,nm,gridLines=FALSE)
    openxlsx::writeData(w,nm,stamp_for(d),startRow=1)
    openxlsx::mergeCells(w,nm,1:2,rows=1)
    openxlsx::writeData(w,nm,df,startRow=3,withFilter=nrow(df)>0,keepNA=FALSE)
    openxlsx::addStyle(w,nm,openxlsx::createStyle(fgFill="#153643",fontColour="white",
      textDecoration="bold",wrapText=TRUE,valign="center"),rows=3,cols=seq_along(df),gridExpand=TRUE)
    openxlsx::setRowHeights(w,nm,3,36)
    if(nrow(df)) {
      openxlsx::addStyle(w,nm,openxlsx::createStyle(wrapText=TRUE,valign="top"),
                         rows=3+seq_len(nrow(df)),cols=seq_along(df),gridExpand=TRUE)
      lines <- sapply(seq_along(df),function(i)
        ceiling(nchar(as.character(df[[i]]))/(widths[i]*.82))+lengths(strsplit(as.character(df[[i]]),"\n")))
      openxlsx::setRowHeights(w,nm,3+seq_len(nrow(df)),pmin(405,pmax(35,16*apply(matrix(lines,nrow=nrow(df)),1,max))))
    }
    openxlsx::setColWidths(w,nm,seq_along(df),widths)
    openxlsx::freezePane(w,nm,firstActiveRow=4,firstActiveCol=2)
  }
  a <- d$a
  b <- d$draft
  summary <- data.frame(Field=c("Organization","Instrument","Requester","Problem","Impact",
    "Current process","Desired process","Wishlist","Success","Business authority","Project level",
    "Draft method","Decision notes","Reviewer feedback"),
    Value=c(d$cfg$organization,d$cfg$version,d$owner,a$Q01,a$Q08,a$Q04,a$Q15,a$W,
            a$Q19,a$Q20,b$level,b$method,b$notes,d$feedback))
  sheet("BRD Summary",summary,c(26,105))
  req <- records(included(d),c("id","kind","priority","area","scenario","need","test"),
    c("Req #","Requirement type","Priority","Scope category","Scenario / Use case","Requirement","Acceptance criteria"))
  for(h in c("Business approval notes","Change updates","Assigned owner","Approver 1 validation",
             "Approver 2 validation","App Services review","ADO requirement","Solution status",
             "Configuration status","UAT status","% complete","Status comments")) req[[h]] <- rep("",nrow(req))
  sheet("Requirements",req,c(16,20,21,24,48,58,55,rep(23,12)))
  sheet("Evidence",records(b$rows,c("id","source","quote","origin","rule","decision","need"),
        c("Req #","Source","Original excerpt","Origin","Rule","Disposition","Candidate")),c(16,16,65,18,52,18,55))
  sheet("Use Cases",records(included(d),c("id","scenario","test"),c("Req #","Scenario","Expected check")),c(18,70,70))
  sheet("Open items",data.frame(Item=c(unlist(b$gaps),"Decision notes","Reviewer feedback"),
    Response=c(rep("",length(b$gaps)),b$notes,d$feedback)),c(70,72))
  sheet("Interview",data.frame(Source=names(a),Question=unname(labels(d$cfg)),Response=unlist(a,use.names=FALSE)),c(15,58,90))
  sheet("History",history,c(16,34,24,46))
  openxlsx::saveWorkbook(w,path,overwrite=TRUE)
}
export_docx <- function(d,history,path) {
  doc <- officer::read_docx()
  add <- function(s,style="Normal") {
    for(v in strsplit(s,"\n",fixed=TRUE)[[1]]) doc <<- officer::body_add_par(doc,v,style=style)
  }
  section <- function(s) add(s,"heading 2")
  add("Business requirements","heading 1")
  add(stamp_for(d))
  add(paste(d$cfg$organization,d$cfg$version,d$owner,sep="  /  "))
  add(paste(d$draft$level,d$draft$method,sep="  /  "))
  sections <- list("Business problem"=1:3,"Current workflow and workload"=4:8,
    "Systems, data and business rules"=9:12,"Exceptions and desired capabilities"=13:16,
    "Reporting, deadlines and validation"=17:20,"End-user wishlist"=21)
  for(h in names(sections)) {
    section(h)
    for(i in sections[[h]]) {
      add(paste(names(d$a)[i],labels(d$cfg)[i],"—",d$a[[i]]))
    }
  }
  section("Requirements and use cases")
  for(r in included(d)) {
    add(paste(r$id,r$area,r$priority,r$decision,sep="  /  "),"heading 3")
    add(r$need)
    for(k in c("rule","scenario","test")) {
      label <- c(rule="Rule",scenario="Scenario",test="Acceptance criterion")[[k]]
      add(paste(label,"—",if(nzchar(r[[k]])) r[[k]] else "Unspecified"))
    }
    add(paste(r$kind,r$origin,r$source,r$quote,sep="  /  "))
  }
  section("Open items and business decisions")
  for(g in d$draft$gaps) add(g)
  add(d$draft$notes)
  add(d$feedback)
  section("Revision history (UTC)")
  for(i in seq_len(nrow(history))) add(paste(unlist(history[i,]),collapse="  /  "))
  print(doc,target=path)
}
