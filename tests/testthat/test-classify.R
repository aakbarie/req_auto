test_that("the personas get the expected level and priority", {
  org <- test_org()
  for (p in list(persona_um_nurse, persona_report_fix)) {
    cl <- classify_request(p$answers, org)
    expect_identical(cl$project_level, p$expect$level)
    expect_identical(cl$priority, p$expect$priority)
  }
})
test_that("the same answers always give the same classification", {
  org <- test_org()
  expect_identical(classify_request(persona_um_nurse$answers, org), classify_request(persona_um_nurse$answers, org))
})
test_that("the most complex dimension sets the level", {
  org <- test_org()
  ans <- persona_report_fix$answers
  ans$Q18 <- list(value = "A regulatory or financial penalty", detail = "")
  cl <- classify_request(ans, org)
  expect_identical(cl$project_level, 1L)
  expect_true("Services affected" %in% cl$deciding_dimensions)
})
test_that("Not sure opens an issue that names the question, and assumes the more complex level", {
  org <- test_org()
  cl <- classify_request(persona_um_nurse$answers, org)
  scope <- Filter(function(d) d$dimension == "scope", cl$dimensions)[[1]]
  expect_lte(scope$level, 2L)
  q <- vapply(cl$issues, `[[`, "", "question")
  expect_true(any(grepl("Q7", q) & grepl("How big a change", q, fixed = TRUE)))
})
test_that("member health information together with direct decisions is Level 1 risk", {
  org <- test_org()
  ans <- persona_report_fix$answers
  ans$Q15 <- list(value = "Member health information", detail = "")
  ans$Q16 <- list(value = "Yes, directly", detail = "")
  risk <- Filter(function(d) d$dimension == "risk", classify_request(ans, org)$dimensions)[[1]]
  expect_identical(risk$level, 1L)
})
test_that("a regulatory driver makes the request Regulatory", {
  org <- test_org()
  ans <- persona_report_fix$answers
  ans$Q13 <- list(value = "A regulation, contract or audit requires it", detail = "")
  expect_identical(classify_request(ans, org)$priority, "Regulatory")
})
test_that("conditional documents resolve from the answers", {
  org <- test_org()
  docs <- classify_request(persona_um_nurse$answers, org)$documents
  expect_identical(docs$status[docs$document == "Regulatory requirements"], "Required")
  docs2 <- classify_request(persona_report_fix$answers, org)$documents
  expect_identical(docs2$status[docs2$document == "Regulatory requirements"], "Not needed")
})
