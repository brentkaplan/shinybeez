# Export All, through the navpanel module and its download handler: the systematic sheet must
# describe the analysis that the other sheets describe. The fit itself is a stub that returns
# one real, memoized model (helper-mixed.R).

box::use(
  testthat[...],
  openxlsx,
  shiny,
)

box::use(
  app / logic / mixed_effects / model_fitting,
  app / view / mixed_effects_demand_navpanel,
)

stub_task <- function(fit) {
  status <- shiny$reactiveVal("initial")
  list(
    status = status,
    invoke = function(spec, data) status("success"),
    result = function() list(fit = fit, duration_ms = 1, worker_rss_mb = 1),
    outcome = function() "success",
    error_message = function() NULL,
    cancel = function() NULL
  )
}

# The sidebar's return value, with the controls a test changes held in reactiveVals.
fake_sidebar <- function(df) {
  value <- function(x) function() x
  list(
    run_trigger = shiny$reactiveVal(NULL),
    data_to_analyze_trigger = shiny$reactiveVal(df),
    y_var = shiny$reactiveVal("y_ll4"),
    selected_factors = shiny$reactiveVal("drug"),
    id_var = value("monkey"), x_var = value("x"), equation_form = value("zben"),
    factor_interaction = value(FALSE), random_effects_spec = value(c("Q0", "alpha")),
    covariance_structure = value("pdDiag"), k_mixed = value(2),
    collapse_levels_reactive = value(NULL), nlme_controls = value(model_fitting$clamp_nlme_control(list())),
    covariate = value(NULL), cov_center = value(FALSE), cov_scale = value(FALSE),
    cov_at_natural = value(NULL), cov_stats = value(NULL)
  )
}

fixture <- function() {
  df <- load_mixed_fixture()
  df$site <- ifelse(df$monkey %in% c("A", "B"), "north", "south")
  df
}

read_sheet <- function(path, sheet) openxlsx$read.xlsx(path, sheet = sheet)

describe("Export All and the systematic criteria", {
  it("follows the sidebar before a fit", {
    side <- fake_sidebar(fixture())
    shiny$testServer(
      mixed_effects_demand_navpanel$navpanel_server,
      args = list(sidebar_reactives = side, fit_task = stub_task(NULL)),
      {
        session$setInputs(systematic_group_by = "drug")
        out <- read_sheet(output$export_all_xlsx, "Systematic_Criteria")
        expect_identical(nrow(out), nrow(unique(fixture()[c("monkey", "drug")])))
      }
    )
  })

  it("keeps the data, response and grouping of the fit after the sidebar changes", {
    side <- fake_sidebar(fixture())
    shiny$testServer(
      mixed_effects_demand_navpanel$navpanel_server,
      args = list(sidebar_reactives = side, fit_task = stub_task(fit_mixed_fixture())),
      {
        session$setInputs(systematic_group_by = "drug")
        side$run_trigger(1)
        session$flushReact()
        before <- read_sheet(output$export_all_xlsx, "Systematic_Criteria")
        expect_identical(nrow(before), nrow(unique(fixture()[c("monkey", "drug")])))

        side$selected_factors("site")
        side$y_var("y")
        side$data_to_analyze_trigger(fixture()[1:10, ])
        session$setInputs(systematic_group_by = "site")
        after <- read_sheet(output$export_all_xlsx, "Systematic_Criteria")
        expect_identical(after, before)
      }
    )
  })

  it("lets the user regroup by the fitted factors after the fit", {
    side <- fake_sidebar(fixture())
    shiny$testServer(
      mixed_effects_demand_navpanel$navpanel_server,
      args = list(sidebar_reactives = side, fit_task = stub_task(fit_mixed_fixture())),
      {
        session$setInputs(systematic_group_by = "drug")
        side$run_trigger(1)
        session$flushReact()
        session$setInputs(systematic_group_by = character(0))
        out <- read_sheet(output$export_all_xlsx, "Systematic_Criteria")
        expect_identical(nrow(out), length(unique(fixture()$monkey)))
      }
    )
  })
})
