test_that("the Alliance config loads with 20 keyed questions and 19 columns", {
  org <- test_org()
  expect_length(org$questions, 20)
  expect_equal(nrow(org$columns), 19)
  expect_setequal(org$priority_values, c("Regulatory", "Mission Critical", "Optimization"))
  expect_identical(qid_for(org, "approver"), "Q20")
  expect_identical(qid_for(org, "success_measure"), "Q19")
  expect_true(all(nzchar(vapply(org$questions, `[[`, "", "key"))))
})
test_that("a level row naming a non-existent answer is rejected", {
  org <- test_org()
  org$levels <- rbind(org$levels, data.frame(dimension = "scope", qid = "Q7", option = "Huge", level = 1,
                                             unsure = FALSE, exclude = "", stringsAsFactors = FALSE))
  expect_error(validate_org(org), "not an answer")
})
test_that("the app needs the questions it relies on by key", {
  org <- test_org()
  org$questions[[20]]$key <- "someone"
  expect_error(validate_org(org), "approver")
})
