# 2026-10-15 (demand_empirical_measures :: Problem with argument `data`:): beezdemand
# raises cli errors whose e$message is only the header. The handlers logged and showed
# e$message, so the user (and telemetry) saw "Problem with argument `data`:" and never
# the reason. A duplicate price within one id reproduces it: descriptives and a Pooled
# fit accept the data, get_empirical_measures() does not.

box::use(
  testthat[...],
  shiny,
)

box::use(
  app / view / demand_data_table,
)

duplicated_price_data <- function() {
  prices <- c(0.01, 0.1, 1, 10, 100)
  d <- data.frame(
    id = rep(c("1", "2"), each = 5),
    x = rep(prices, 2),
    y = c(10, 8, 5, 2, 0, 12, 9, 6, 3, 1)
  )
  rbind(d, d[1, ])
}

describe("demand data table error notifications", {
  it("shows the cause of a beezdemand error, not just its header", {
    shown <- character()
    # box gives the view module its own locked copy of the shiny exports, so
    # swap showNotification there.
    shiny_env <- environment(demand_data_table$server)$shiny
    fn <- "showNotification"
    original <- shiny_env[[fn]]
    unlockBinding(fn, shiny_env)
    assign(fn, function(ui, ...) {
      shown <<- c(shown, as.character(ui))
      invisible(NULL)
    }, envir = shiny_env)
    withr::defer({
      assign(fn, original, envir = shiny_env)
      lockBinding(fn, shiny_env)
    })
    shiny$testServer(
      demand_data_table$server,
      args = list(
        isgroup = shiny$reactive(FALSE),
        data_r = shiny$reactiveValues(data_d = duplicated_price_data())
      ),
      {
        session$userData$data <- list(demand = TRUE)
        expect_null(empirical_r())
      }
    )
    expect_true(any(grepl("Duplicates found where id", shown, fixed = TRUE)))
  })
})

# 2026-12-18 (demand_descriptives / demand_systematic_check :: Grouping requested but
# no 'group' column found in data.): the grouping box was checked for a file with no
# group column. Each table logged an error and left a sticky raw message on screen.

ungrouped_data <- function() {
  data.frame(
    id = rep(c("1", "2"), each = 5),
    x = rep(c(0.01, 0.1, 1, 10, 100), 2),
    y = c(10, 8, 5, 2, 0, 12, 9, 6, 3, 1)
  )
}

# Runs `expr_fn(session, reactives)` in the module and returns the notifications shown.
capture_notifications <- function(data, grouped, body) {
  shown <- list()
  shiny_env <- environment(demand_data_table$server)$shiny
  fn <- "showNotification"
  original <- shiny_env[[fn]]
  unlockBinding(fn, shiny_env)
  assign(fn, function(ui, ..., duration = 5, id = NULL) {
    shown[[length(shown) + 1]] <<- list(
      text = gsub("\\s+", " ", as.character(ui)), duration = duration, id = id
    )
    invisible(NULL)
  }, envir = shiny_env)
  withr::defer({
    assign(fn, original, envir = shiny_env)
    lockBinding(fn, shiny_env)
  })
  shiny$testServer(
    demand_data_table$server,
    args = list(
      isgroup = shiny$reactive(grouped),
      data_r = shiny$reactiveValues(data_d = data)
    ),
    {
      session$userData$data <- list(demand = TRUE)
      session$setInputs(deltaq = 0.025, bounce = 0.1, reversals = 0, ncons0 = 2)
      body(list(
        descriptives = descriptives_r, empirical = empirical_r, systematic = systematic_r_raw
      ))
    }
  )
  shown
}

describe("demand data tables when grouping is on but the data has no group column", {
  for (table in c("descriptives", "empirical", "systematic")) {
    it(paste("shows one short-lived explanation and no table:", table), {
      result <- "not run"
      shown <- capture_notifications(ungrouped_data(), TRUE, function(r) {
        result <<- r[[table]]()
      })
      expect_null(result)
      # testServer also flushes the outputs, so the same notice can be sent more than once;
      # the shared id makes the browser keep a single one.
      expect_gte(length(shown), 1)
      texts <- vapply(shown, `[[`, character(1), "text")
      expect_true(all(grepl("there is no 'group' column in the data", texts, fixed = TRUE)))
      expect_true(all(vapply(shown, function(n) identical(n$duration, 10), logical(1))))
      ids <- unique(lapply(shown, `[[`, "id"))
      expect_length(ids, 1)
      expect_type(ids[[1]], "character")
    })

    it(paste("still computes with the box off, and with a group column:", table), {
      off <- NULL
      expect_length(
        capture_notifications(ungrouped_data(), FALSE, function(r) off <<- r[[table]]()), 0
      )
      expect_s3_class(off, "data.frame")
      grouped <- cbind(ungrouped_data(), group = rep(c("a", "b"), each = 5))
      on <- NULL
      expect_length(
        capture_notifications(grouped, TRUE, function(r) on <<- r[[table]]()), 0
      )
      expect_s3_class(on, "data.frame")
    })
  }
})
