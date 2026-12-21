store_open <- function(path) {
  db <- DBI::dbConnect(RSQLite::SQLite(),path)
  DBI::dbExecute(db,"PRAGMA busy_timeout=5000")
  DBI::dbExecute(db,"CREATE TABLE IF NOT EXISTS revisions (
    id TEXT NOT NULL, rev INTEGER NOT NULL, owner TEXT NOT NULL, actor TEXT NOT NULL,
    stamp TEXT NOT NULL, status TEXT NOT NULL, event TEXT NOT NULL, body TEXT NOT NULL,
    PRIMARY KEY(id,rev))")
  db
}
load_entry <- function(db,id,user,reviewer,rev=NULL) {
  q <- DBI::dbGetQuery(db,"SELECT * FROM revisions WHERE id=? ORDER BY rev DESC LIMIT 1",
                       params=list(one(id,40,TRUE)))
  check(nrow(q)==1L && (q$owner==user || (reviewer && q$status %in% c("Submitted","Approved"))),
        "Request unavailable.")
  if(!is.null(rev)) check(identical(as.numeric(rev),as.numeric(q$rev)),
                          "This request changed in another session. Reopen the latest version.")
  c(as.list(q[1,setdiff(names(q),"body")]),decode(q$body))
}
history_for <- function(db,id) DBI::dbGetQuery(db,
  "SELECT rev,actor,stamp,event FROM revisions WHERE id=? ORDER BY rev DESC",params=list(id))
list_entries <- function(db,user,reviewer) {
  q <- DBI::dbGetQuery(db,"SELECT id,rev,status,owner,stamp,substr(json_extract(body,'$.a.Q01'),1,95) AS title
    FROM revisions r WHERE rev=(SELECT max(rev) FROM revisions WHERE id=r.id)
    AND (owner=? OR (?=1 AND status IN ('Submitted','Approved'))) ORDER BY stamp DESC",
    params=list(user,as.integer(reviewer)))
  lapply(seq_len(nrow(q)),function(i) as.list(q[i,]))
}
persist <- function(db,d,user,event) {
  rev <- d$rev+1L
  n <- DBI::dbExecute(db,"INSERT INTO revisions (id,rev,owner,actor,stamp,status,event,body)
    SELECT ?,?,?,?,strftime('%Y-%m-%d %H:%M:%S','now'),?,?,?
    WHERE COALESCE((SELECT max(rev) FROM revisions WHERE id=?),0)=?",
    params=list(d$id,rev,d$owner,user,d$status,event,
                encode(d[c("a","cfg","draft","feedback")]),d$id,d$rev))
  check(n==1L,"Another save occurred. Reopen the request.")
  d$rev <- rev
  d
}
new_entry <- function(db,user,cfg) {
  list(id=DBI::dbGetQuery(db,"SELECT lower(hex(randomblob(10))) AS id")$id,rev=0L,
    owner=user,status="Draft",cfg=cfg,a=blank(cfg),draft=NULL,feedback="")
}
perform <- function(db,d,msg,user,reviewer,model) {
  action <- one(msg$action,20,TRUE)
  owner <- identical(d$owner,user)
  if(action %in% c("save","generate")) {
    check(owner && d$status=="Draft","Reopen the interview before editing.")
    d$a <- answers(msg$a,d$cfg,action=="generate")
    d$draft <- NULL
    if(action=="generate") {
      d$draft <- generate(d$a,d$cfg,model)
      d$status <- "Review"
    }
  } else if(action=="revise") {
    check(owner && d$status %in% c("Review","Returned"),"This version is locked.")
    d$status <- "Draft"
    d$draft <- NULL
  } else if(action %in% c("review","submit")) {
    check(owner && d$status=="Review","This version is locked.")
    d$draft <- review(d$draft,msg$edits,d$cfg,action=="submit",d$a)
    if(action=="submit") d$status <- "Submitted"
  } else if(action %in% c("approve","return")) {
    check(reviewer && !owner && d$status=="Submitted","An independent reviewer is required.")
    d$feedback <- one(msg$feedback,3000,TRUE)
    d$status <- if(action=="approve") "Approved" else "Returned"
  } else if(action=="correct") {
    check(owner && d$status=="Returned","This request is not awaiting updates.")
    d$status <- "Review"
  } else stop("Unknown action.")
  events <- c(save="Draft saved",generate="Requirements drafted",revise="Interview reopened",
    review="Review saved",submit="Sent for review",approve="Approved for technical assessment",
    return="Changes requested",correct="Review reopened")
  persist(db,d,user,unname(events[action]))
}
