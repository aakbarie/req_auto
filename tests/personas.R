# Test personas shared by the unit tests and the UAT run. Fictional people.

persona_answers <- function(...) {
  x <- list(...)
  lapply(x, function(v) if (is.list(v)) v else list(value = v, detail = ""))
}

# A utilization management nurse: the example from the project brief.
persona_um_nurse <- list(
  requester = "Jordan Lee",
  problem = paste(
    "We're spending too much time manually assigning authorizations, and our supervisors constantly have to redistribute work.",
    "A supervisor reads each request and assigns it to a nurse based on what they know about each nurse's skills and caseload.",
    "When someone is out, half the queue has to be moved by hand.",
    "Urgent requests sometimes sit for hours before anyone picks them up."
  ),
  wishlist = paste(
    "I wish the system would automatically assign authorizations so I don't have to keep checking everyone's workload and moving cases around.",
    "I'd love to see at a glance who has capacity, and have urgent cases jump to the front of the line."
  ),
  answers = persona_answers(
    Q1 = "Utilization Management",
    Q2 = "I do the work",
    Q3 = paste("Requests come in by fax, the provider portal and phone and land in one queue.",
               "A supervisor reads each one, checks who is free and assigns it to a nurse in the authorization system.",
               "The nurse reviews it and approves it, pends it for more information, or sends it to a medical director."),
    Q4 = c("Authorization or utilization management system", "Member or provider portal", "Phone or call center system"),
    Q5 = "Between our systems",
    Q6 = "My department",
    Q7 = "Not sure",
    Q8 = "21–100",
    Q9 = "Many times a day",
    Q10 = "21–40 hours",
    Q11 = "Urgent requests must be decided within 72 hours and standard ones within 5 business days. Only nurses trained in behavioral health review behavioral health cases.",
    Q12 = "When a nurse is out, a supervisor moves their whole queue by hand. Requests missing clinical notes sit until someone calls the provider.",
    Q13 = "It costs too much time or money",
    Q14 = "No fixed date",
    Q15 = "Member health information",
    Q16 = "Indirectly",
    Q17 = c("DHCS", "NCQA"),
    Q18 = "Members or providers are affected",
    Q19 = "Urgent authorizations are assigned within 30 minutes of arrival, and supervisors move fewer than 5% of assignments by hand.",
    Q20 = "Sam Rivera"
  ),
  expect = list(level = 2L, priority = "Mission Critical")
)

# A small reporting fix in Member Services. Leaves the two optional questions blank.
persona_report_fix <- list(
  requester = "Alex Morgan",
  problem = paste(
    "Our weekly call volume report is missing the caller's language, so every Monday someone copies it in from another spreadsheet.",
    "It takes about an hour and mistakes slip in."
  ),
  wishlist = "I'd ask the genie for a report that already has each caller's language in it, so Monday mornings are just reading the report.",
  answers = persona_answers(
    Q1 = "Member Services", Q2 = "I do the work",
    Q3 = "Every Monday I export the call volume report, open the language spreadsheet, and copy each caller's language into the report by hand.",
    Q4 = c("Data warehouse or reporting", "Spreadsheets"), Q5 = "Within one system", Q6 = "My team",
    Q7 = "A setting or small fix", Q8 = "6–20", Q9 = "Weekly", Q10 = "1–5 hours",
    Q11 = character(0), Q12 = character(0),
    Q13 = "It costs too much time or money", Q14 = "No fixed date", Q15 = "No", Q16 = "No", Q17 = "None",
    Q18 = "A minor inconvenience",
    Q19 = "The Monday report includes the language column and nobody copies it in by hand.",
    Q20 = "Priya Natarajan"
  ),
  expect = list(level = 4L, priority = "Optimization")
)
