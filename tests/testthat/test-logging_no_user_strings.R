# The error log is kept on the server and copied off it: an upload's ids must not be in it.

box::use(
  testthat[...],
)

box::use(
  app / logic / discounting / scoring,
  app / logic / discounting / systematic,
  app / logic / logging_utils,
)

logged <- function(expr) {
  log_file <- withr::local_tempfile()
  logger::log_appender(logger::appender_file(log_file))
  withr::defer(logger::log_appender(logger::appender_console))
  force(expr)
  readLines(log_file)
}

log_failure <- function(expr) {
  err <- tryCatch(expr, error = identity)
  stopifnot(inherits(err, "error"))
  logged(logging_utils$log_error_enhanced(
    paste("Scoring failed:", conditionMessage(err)), error_object = err, context = "test"
  ))
}

mcq <- function(questionid) {
  data.frame(subjectid = "person_TEST42", questionid = questionid, response = 0)
}

describe("log_error_enhanced() with a participant's data in the message", {
  it("writes the failure but no id or cell value", {
    cases <- list(
      quote(scoring$score_and_format_mcq(mcq(1:26))),
      quote(scoring$score_and_format_mcq(mcq(c(1:26, 26)))),
      quote(scoring$score_and_format_mcq(mcq(c(1:26, "person_TEST42")))),
      quote(systematic$compute_systematic_discounting(
        data.frame(id = "person_TEST42", x = c(1, 7, 7), y = c(.9, .6, .3))
      ))
    )
    for (case in cases) {
      lines <- log_failure(eval(case))
      expect_true(any(grepl("Scoring failed:", lines, fixed = TRUE)))
      expect_false(any(grepl("person_TEST42", lines, fixed = TRUE)))
    }
  })
})
