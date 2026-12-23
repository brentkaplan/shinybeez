# Regression tests for the MCQ scoring cluster in the 2026-07-01 triage.
#
# 1155c2d9 (21 events — the second-largest signature):
#     Impute method must be one of none, ggm, GGM, inn, INN
#   resolve_imputation() guarded only is.null(), so an empty-string value from an
#   uninitialised selectInput sailed through to beezdiscounting and aborted.
#
# Batch-2 finding #4:
#     Response length \n not equal to 27 \n for subjectid: 1
#   score_mcq27() aborts unless every subject has exactly 27 rows.
#
# ...and the translator bug that hid both from users: friendly_discounting_error() matches
# with grepl(fixed = TRUE), but beezdiscounting's real messages are wrapped across lines with
# runs of padding spaces, so the patterns NEVER matched and every user saw the generic
# "An error occurred during scoring:" fallback. The pre-existing test for this passed a clean
# single-line string, which is exactly why the bug survived.

box::use(
  testthat[...],
)

box::use(
  app / logic / discounting / scoring,
)

# The message beezdiscounting actually emits (captured verbatim from score_mcq27), as opposed
# to the tidied-up single-line version the old test used.
real_response_length_error <- function() {
  paste0(
    "Response length\n",
    "                                                      not equal to 27\n",
    "                                                      for subjectid: 1"
  )
}

mcq_long <- function(n_subjects = 2) {
  data.frame(
    subjectid = rep(seq_len(n_subjects), each = 27),
    questionid = rep(1:27, n_subjects),
    response = rep(c(1L, 0L), length.out = 27 * n_subjects)
  )
}

describe("resolve_imputation", {
  it("treats an empty imputation value as none (1155c2d9)", {
    # An uninitialised selectInput yields "", which beezdiscounting rejects outright.
    expect_identical(scoring$resolve_imputation("")$impute_method, "none")
  })

  it("treats an unrecognised imputation value as none", {
    expect_identical(scoring$resolve_imputation("bogus")$impute_method, "none")
    expect_identical(scoring$resolve_imputation(NA)$impute_method, "none")
  })

  it("still resolves NULL to none", {
    expect_identical(scoring$resolve_imputation(NULL)$impute_method, "none")
  })

  # Pin the UI options to the Yeh et al. (2023) methods they are meant to select
  # (doi:10.1371/journal.pone.0292258). `random` is a separate boolean argument to
  # score_mcq27 — "insert a random draw (0 or 1) for NAs" — NOT an imputation method, so the
  # whitelist must constrain impute_method without collapsing the INN-with-random option.
  it("maps each UI option to its Yeh et al. method and random flag", {
    expected <- list(
      none = list(impute_method = "none", random = FALSE),
      GGM = list(impute_method = "GGM", random = FALSE),
      INN = list(impute_method = "INN", random = FALSE),
      INN_random = list(impute_method = "INN", random = TRUE)
    )

    for (ui_value in names(expected)) {
      resolved <- scoring$resolve_imputation(ui_value)
      expect_identical(
        resolved$impute_method, expected[[ui_value]]$impute_method,
        info = ui_value
      )
      expect_identical(resolved$random, expected[[ui_value]]$random, info = ui_value)
    }
  })
})

describe("friendly_discounting_error", {
  it("translates the real multi-line response-length message", {
    # Pre-fix this fell through to the generic fallback, because the real message wraps
    # across lines and grepl(fixed = TRUE) could never match the flat pattern.
    msg <- scoring$friendly_discounting_error(real_response_length_error())

    expect_match(msg, "exactly 27 items", fixed = TRUE)
    expect_no_match(msg, "An error occurred during scoring", fixed = TRUE)
  })

  it("still translates a clean single-line message", {
    msg <- scoring$friendly_discounting_error("Response length not equal to 27")
    expect_match(msg, "exactly 27 items", fixed = TRUE)
  })

  it("translates a wrapped impute-method message", {
    msg <- scoring$friendly_discounting_error(
      "Impute method must be one of\n   none, ggm, GGM, inn, INN"
    )
    expect_match(msg, "Invalid imputation method", fixed = TRUE)
  })

  it("translates the singular-gradient message from a failed regression fit", {
    msg <- scoring$friendly_discounting_error(
      "singular gradient matrix at initial parameter estimates"
    )
    expect_match(msg, "could not be fit", fixed = TRUE)
    expect_no_match(msg, "An error occurred during scoring", fixed = TRUE)
  })

  it("still falls back for genuinely unknown errors", {
    msg <- scoring$friendly_discounting_error("something completely unknown")
    expect_match(msg, "An error occurred during scoring", fixed = TRUE)
  })
})

describe("score_and_format_mcq", {
  it("names the offending subject and its row count", {
    # Subject 1 is one item short. The raw abort says only "for subjectid: 1"; the user
    # deserves to be told how many items it actually has.
    short <- mcq_long(2)[-1, ]

    expect_error(
      scoring$score_and_format_mcq(short),
      "Subject \"1\" has 26 of the 27 required MCQ items",
      fixed = TRUE
    )
  })

  it("reports every offending subject, not just the first", {
    short <- mcq_long(3)
    short <- short[-c(1, 28), ] # subjects 1 and 2 each lose an item

    err <- expect_error(scoring$score_and_format_mcq(short))
    expect_match(conditionMessage(err), "Subject \"1\"", fixed = TRUE)
    expect_match(conditionMessage(err), "Subject \"2\"", fixed = TRUE)
  })

  it("scores a complete 27-item dataset", {
    expect_no_error(scoring$score_and_format_mcq(mcq_long(2)))
  })
})

describe("check_mcq_item_counts - subject identifier validation", {
  # Codex Finding 2: the row-count guard used table(subjectid), which silently
  # DROPS NA identifiers (they never appear, so a subject that is entirely NA is
  # invisible to the count) and treats a blank "" as an ordinary subject. Both
  # then reach score_mcq27() as an unnamed/missing subject. This mirrors the
  # blank-identifier validation already enforced for Qualtrics ResponseId.

  it("rejects rows with an NA subject identifier", {
    dat <- mcq_long(1)
    dat$subjectid <- NA_integer_ # 27 rows, all NA - invisible to table()

    err <- expect_error(scoring$score_and_format_mcq(dat))
    expect_match(
      conditionMessage(err), "missing or blank subject identifier",
      fixed = TRUE
    )
  })

  it("rejects rows with a blank subject identifier", {
    dat <- mcq_long(1)
    dat$subjectid <- "   " # 27 rows, all blank - table() counts "" as a subject

    err <- expect_error(scoring$score_and_format_mcq(dat))
    expect_match(
      conditionMessage(err), "missing or blank subject identifier",
      fixed = TRUE
    )
  })

  it("rejects a single NA row mixed into otherwise complete subjects", {
    dat <- mcq_long(2)
    dat$subjectid <- as.character(dat$subjectid)
    dat$subjectid[5] <- NA # one NA row; must be named as blank, not a short-count

    err <- expect_error(scoring$score_and_format_mcq(dat))
    expect_match(
      conditionMessage(err), "missing or blank subject identifier",
      fixed = TRUE
    )
  })

  it("still scores clean nonblank identifiers", {
    expect_no_error(scoring$score_and_format_mcq(mcq_long(2)))
  })
})

describe("check_mcq_item_counts - shape guards", {
  # 2026-09-30 (mcq_scoring :: argument is of length zero) and 2026-10-07
  # (8fa1311a, replacement has 1 row, data has 0): MCQ was run on data left over
  # from another analysis type. The guard skipped data with no subjectid column
  # and passed a 0-row frame, so score_mcq27() aborted with a raw base-R error.

  it("rejects data without the MCQ columns", {
    idp <- data.frame(id = rep(1:2, each = 3), x = rep(c(1, 10, 100), 2), y = 0.5)

    err <- expect_error(scoring$score_and_format_mcq(idp))
    expect_match(conditionMessage(err), "subjectid, questionid, response", fixed = TRUE)
  })

  it("rejects an empty data frame", {
    err <- expect_error(scoring$score_and_format_mcq(mcq_long(1)[0, ]))
    expect_match(conditionMessage(err), "no rows", fixed = TRUE)
  })

  it("translates a residual empty-data abort", {
    msg <- scoring$friendly_discounting_error("replacement has 1 row, data has 0")
    expect_false(grepl("An error occurred during scoring", msg, fixed = TRUE))
  })
})

# 27 rows is not 27 questions. A participant whose file repeats one question and omits
# another passed the row count, and the scorer returned NA or a k from the wrong items.
describe("score_and_format_mcq - one row per question", {
  mcq_rows <- function(questionid, subjectid = "s1") {
    data.frame(subjectid = subjectid, questionid = questionid, response = 0)
  }

  it("rejects a participant with a repeated question, naming the participant and question", {
    dat <- mcq_rows(c(1:26, 26))
    expect_error(scoring$score_and_format_mcq(dat), "s1", fixed = TRUE)
    expect_error(scoring$score_and_format_mcq(dat), "26", fixed = TRUE)
    expect_error(scoring$score_and_format_mcq(dat), "more than once", fixed = TRUE)
  })

  it("rejects question numbers outside 1 to 27", {
    expect_error(scoring$score_and_format_mcq(mcq_rows(c(1:26, 28))), "1 to 27", fixed = TRUE)
    expect_error(scoring$score_and_format_mcq(mcq_rows(c(0:26))), "1 to 27", fixed = TRUE)
  })

  it("accepts questions 1 to 27 in any order, as numbers or text", {
    expect_no_error(suppressWarnings(scoring$score_and_format_mcq(mcq_rows(27:1))))
    shuffled <- mcq_rows(as.character(c(14:27, 1:13)))
    expect_no_error(suppressWarnings(scoring$score_and_format_mcq(shuffled)))
  })
})

# "01" to "27" passed every check, but joined to no question of the k table, so the
# proportion at the lowest k was wrong and a rank without a k appeared.
describe("MCQ question ids with leading zeros", {
  padded <- data.frame(
    subjectid = "s1", questionid = sprintf("%02d", 1:27), response = c(0, rep(1, 26))
  )
  plain <- transform(padded, questionid = 1:27)

  it("gives the same proportions as plain question numbers", {
    expect_equal(scoring$mean_prop_ss(padded), scoring$mean_prop_ss(plain))
    expect_equal(scoring$mean_prop_ss(padded)$prop_ss[1], 0.33)
  })

  it("gives the same scores as plain question numbers", {
    expect_equal(
      scoring$score_and_format_mcq(padded)$results, scoring$score_and_format_mcq(plain)$results
    )
  })
})
