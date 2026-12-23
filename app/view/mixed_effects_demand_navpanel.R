#' Mixed Effects Demand - Navpanel Module
#'
#' Contains navpanel_ui and navpanel_server for the mixed effects demand tab.

box::use(
  beezdemand,
  bslib,
  dplyr,
  DT,
  esquisse,
  ggplot2,
  ggprism,
  htmltools,
  openxlsx,
  rlang,
  shiny,
  stats
)

box::use(
  app / logic / async / daemons,
  app / logic / utils,
  app / logic / logging_utils,
  app / logic / plot_downloads,
  app / logic / plot_style,
  app / logic / telemetry_utils,
  app / logic / mixed_effects_demand_utils,
  app / logic / mixed_effects / comparisons,
  app / logic / mixed_effects / data_prep,
  app / logic / mixed_effects / emms_compute,
  app / logic / mixed_effects / emms_utils,
  app / logic / mixed_effects / export_utils,
  app / logic / mixed_effects / model_fitting,
  app / logic / mixed_effects / model_output_utils,
  app / logic / mixed_effects / model_summary,
  app / logic / mixed_effects / plotting,
  app / logic / mixed_effects / systematic_utils,
  app / logic / mixed_effects / validation_utils,
  app / view / shared / aesthetic_gate,
  app / view / shared / palette_picker[palette_note, palette_picker],
  app / view / shared / plot_layers
)

#' @export
navpanel_ui <- function(id) {
  ns <- shiny$NS(id)
  shiny$tagList(
    bslib$navset_card_tab(
      id = ns("data_display_tabs"),
      title = "Data Overview",
      bslib$nav_panel(
        title = "Data",
        DT$DTOutput(ns("input_data_table"))
      ),
      bslib$nav_panel(
        title = "Descriptives",
        DT$DTOutput(ns("descriptives_ll4_table"))
      ),
      bslib$nav_panel(
        title = "Systematic Criteria",
        bslib$card(
          style = "border: none; ",
          bslib$layout_sidebar(
            fillable = TRUE,
            sidebar = bslib$sidebar(
              title = "Systematic Settings",
              open = FALSE,
              shiny$numericInput(
                inputId = ns("deltaq"),
                label = "Criteria #1: Relative change (DeltaQ)",
                value = .025,
                min = 0,
                max = 1,
                step = .005
              ),
              shiny$numericInput(
                inputId = ns("bounce"),
                label = "Criteria #2: Price to price increases (Bounce)",
                value = .10,
                min = 0,
                max = 1,
                step = .01
              ),
              shiny$numericInput(
                inputId = ns("reversals"),
                label = "Criteria #3: Number of reversals (Reversals)",
                value = 0,
                min = 0,
                max = 4,
                step = 1
              ),
              shiny$numericInput(
                inputId = ns("ncons0"),
                label = "Criteria #3a: Number of consecutive 0s used to flag reversals",
                value = 2,
                min = 0,
                max = 4,
                step = 1
              ),
              shiny$uiOutput(ns("systematic_group_ui"))
            ),
            DT$DTOutput(ns("systematic_table"))
          )
        )
      )
    ),
    bslib$navset_card_tab(
      id = ns("results_display_tabs"),
      title = "Mixed Model Results",
      bslib$nav_panel(
        title = "Model Summary",
        shiny$uiOutput(ns("model_summary_structured"))
      ),
      bslib$nav_panel(
        title = "Fixed Effects",
        DT$DTOutput(ns("fixed_effects_table"))
      ),
      bslib$nav_panel(
        title = "Random Effects",
        shiny$div(
          shiny$uiOutput(ns("individual_random_effects_table")),
          shiny$hr(),
          shiny$h3("Random Effects (deviations from fixed effects):"),
          DT$DTOutput(ns("random_effects_table"))
        )
      ),
      bslib$nav_panel(
        title = "EMMs & EV",
        shiny$div(
          shiny$h4("Q0 Estimates"),
          DT$DTOutput(ns("emms_q0_table")),
          shiny$hr(),
          shiny$h4("Alpha Estimates"),
          DT$DTOutput(ns("emms_alpha_table")),
          shiny$hr(),
          shiny$h4("Essential Value (EV)"),
          DT$DTOutput(ns("emms_ev_table"))
        )
      ),
      bslib$nav_panel(
        title = "Pairwise Comparisons",
        shiny$div(
          shiny$uiOutput(ns("comparison_factor_selector_ui")),
          shiny$uiOutput(ns("contrast_by_selector_ui")),
          shiny$selectInput(
            ns("comparison_adjust_method"),
            "P-value Adjustment:",
            choices = c(
              "tukey",
              "scheffe",
              "sidak",
              "bonferroni",
              "dunnettx",
              "mvt",
              "holm",
              "hochberg",
              "hommel",
              "fdr",
              "none"
            ),
            selected = "fdr"
          ),
          shiny$radioButtons(
            ns("comparison_display_type"),
            label = "Display comparisons as:",
            choices = list(
              "Log10 Differences" = "log10",
              "Natural Scale Ratios" = "ratio"
            ),
            selected = "log10",
            inline = TRUE
          ),
        ),
        shiny$div(
          shiny$hr(),
          shiny$uiOutput(ns("comparisons_q0_ui")),
          shiny$hr(),
          shiny$uiOutput(ns("comparisons_alpha_ui"))
        ),
      ),
      bslib$nav_panel(
        title = "Plot",
        bslib$card(
          style = "border: none;",
          bslib$layout_sidebar(
            fillable = TRUE,
            sidebar = bslib$sidebar(
              title = "Plot Settings",
              open = FALSE,
              shiny$textInput(
                ns("plot_title"),
                "Plot Title",
                "Mixed Model Demand Plot"
              ),
              shiny$textInput(
                ns("plot_subtitle"),
                "Plot Subtitle",
                ""
              ),
              shiny$textInput(
                ns("plot_xlab"),
                "X-axis Label",
                "Price (Fixed Ratio)"
              ),
              shiny$textInput(
                ns("plot_ylab"),
                "Y-axis Label",
                "Consumption (Natural Scale)"
              ),
              shiny$selectInput(
                ns("plot_theme"),
                "Plot Theme",
                choices = c(
                  "Default (ggplot2)" = "default",
                  "GraphPad Prism" = "prism",
                  "Classic" = "classic",
                  "Minimal" = "minimal"
                ),
                selected = "default"
              ),
              shiny$selectInput(
                ns("plot_style"),
                "Plot Style (beezdemand)",
                choices = c("Modern" = "modern", "APA" = "apa"),
                selected = "modern"
              ),
              shiny$numericInput(
                ns("plot_font_size"),
                "Base Font Size",
                value = 14,
                min = 10,
                max = 20,
                step = 1
              ),
              shiny$selectInput(
                ns("plot_legend_position"),
                "Legend Position",
                choices = c(
                  "Right" = "right",
                  "Bottom" = "bottom",
                  "None" = "none"
                ),
                selected = "right"
              ),
              palette_picker(ns("plot_palette")),
              shiny$uiOutput(ns("palette_note")),
              shiny$selectInput(
                ns("plot_color_by"),
                "Color lines/points by:",
                choices = NULL,
                # Native select so the "None" (value "") option stays selectable
                # to deselect; selectize drops empty-value options after a pick.
                selectize = FALSE
              ),
              shiny$selectInput(
                ns("plot_linetype_by"),
                "Linetype by:",
                choices = NULL,
                selectize = FALSE
              ),
              shiny$selectInput(
                ns("plot_facet_by"),
                "Facet by:",
                choices = NULL,
                selectize = FALSE
              ),
              shiny$selectInput(
                ns("plot_shape_by"),
                "Shape by:",
                choices = NULL,
                selectize = FALSE
              ),
              shiny$selectInput(
                ns("plot_x_trans"),
                "X-Axis Scale",
                choices = c(
                  "Log 10" = "log10",
                  "Log (natural)" = "log",
                  "Linear" = "linear",
                  "Pseudo-Log" = "pseudo_log"
                ),
                selected = "log10"
              ),
              shiny$selectInput(
                ns("plot_y_trans"),
                "Y-Axis Scale",
                choices = c(
                  "Log 10" = "log10",
                  "Log (natural)" = "log",
                  "Linear" = "linear",
                  "Pseudo-Log" = "pseudo_log"
                ),
                selected = "log10"
              ),
              plot_layers$ui(ns("layers"), engine = "beezdemand_nlme"),
              shiny$checkboxInput(
                ns("show_watermark"),
                "Show shinybeez Watermark",
                value = TRUE
              ),
              shiny$actionButton(ns("update_plot_settings"), "Update Plot")
            ),
            esquisse$ggplot_output(
              ns("mixed_model_plot"),
              downloads = plot_downloads$download_labels()
            )
          )
        )
      ),
      bslib$nav_item(
        shiny$downloadButton(
          ns("export_all_xlsx"),
          "Export All",
          icon = shiny$icon("download"),
          class = "btn-link nav-link px-3"
        )
      )
    )
  )
}

#' @export
navpanel_server <- function(id, sidebar_reactives, fit_task) {
  shiny$moduleServer(id, function(input, output, session) {
    ns <- session$ns

    # Create session-specific logger for navpanel
    session_logger <- logging_utils$create_session_logger(session)

    # Shared Layers section (population / individual / observed show + prominence)
    layers <- plot_layers$server("layers", engine = "beezdemand_nlme")

    # Guard flag to suppress notifications during initial reactive cascade
    initialized <- shiny$reactiveVal(FALSE)
    shiny$observe({
      shiny$req(sidebar_reactives$y_var(), sidebar_reactives$equation_form())
      shiny$isolate(initialized(TRUE))
    }) |> shiny$bindEvent(sidebar_reactives$data_to_analyze_trigger(), once = TRUE)

    # Helper: build transformed covariate column using extracted module
    # Uses covariate controls from sidebar_reactives
    build_covariate_modeling_info <- function(df_in) {
      covar <- sidebar_reactives$covariate()
      if (is.null(covar) || !nzchar(covar) || !(covar %in% names(df_in))) {
        return(list(df = df_in, model_covariate_name = NULL, at_list = NULL))
      }

      result <- model_fitting$process_covariate(
        df = df_in,
        covariate_col = covar,
        center = isTRUE(sidebar_reactives$cov_center()),
        scale = isTRUE(sidebar_reactives$cov_scale()),
        at_value = sidebar_reactives$cov_at_natural()
      )

      # Show notification if scale failed
      if (isTRUE(result$transform_info$scale_failed)) {
        shiny$showNotification(
          "Scale requested but the covariate's SD is not positive; scaling was not applied.",
          type = "warning"
        )
      }

      result
    }

    data_to_analyze <- shiny$reactive({
      df <- sidebar_reactives$data_to_analyze_trigger()
      shiny$req(df)

      # Decide y_for_model once, based on the equation choice + user's Y selection
      y_var_col_name <- sidebar_reactives$y_var()
      equation_choice <- sidebar_reactives$equation_form()
      shiny$req(y_var_col_name, equation_choice)

      # ZBEn: LL4 of the selected Y (y_ll4 as it is only when it is the selected Y);
      # simplified / exponentiated: the selected Y as it is
      df <- data_prep$add_model_response(df, y_var_col_name, equation_choice)
      shiny$req(df)

      # Convert any nonfactors selected to factors
      factors_to_convert <- setdiff(
        sidebar_reactives$selected_factors(),
        "None"
      )

      # Only proceed if there are factors to convert and they exist in the data
      if (
        length(factors_to_convert) > 0 && all(factors_to_convert %in% names(df))
      ) {
        # find which are actually nonfactors (need to be converted)
        is_factor_status <- sapply(df[factors_to_convert], is.factor)
        nonfactor_columns <- names(is_factor_status)[!is_factor_status]

        # convert any nonfactors to factors
        if (length(nonfactor_columns) > 0) {
          df <- df |>
            dplyr$mutate(dplyr$across(
              dplyr$all_of(nonfactor_columns),
              as.factor
            ))
        }
      }
      # Add transformed covariate column if selected
      cov_info <- build_covariate_modeling_info(df)
      df <- cov_info$df

      return(df)
    }) |>
      shiny$bindCache(
        sidebar_reactives$data_to_analyze_trigger(),
        sidebar_reactives$equation_form(),
        sidebar_reactives$y_var(),
        sidebar_reactives$selected_factors(),
        sidebar_reactives$covariate(),
        sidebar_reactives$cov_center(),
        sidebar_reactives$cov_scale()
      )

    # Informational notification when equation or Y selection changes
    shiny$observeEvent(
      list(
        sidebar_reactives$equation_form(),
        sidebar_reactives$y_var()
      ),
      {
        shiny$req(initialized())
        eq <- sidebar_reactives$equation_form()
        yname <- sidebar_reactives$y_var()
        df_now <- sidebar_reactives$data_to_analyze_trigger()
        shiny$req(eq, yname, df_now)
        if (identical(eq, "zben")) {
          if (identical(yname, "y_ll4")) {
            # y_ll4 selected: already transformed, used as it is
            shiny$showNotification(
              "ZBEn: using the selected y_ll4 column as it is.",
              type = "message",
              duration = 3
            )
          } else {
            shiny$showNotification(
              "ZBEn: applying LL4 to selected Y.",
              type = "message",
              duration = 3
            )
          }
        } else if (identical(eq, "exponentiated")) {
          shiny$showNotification(
            paste("Exponentiated: using selected Y column '", yname, "'."),
            type = "message",
            duration = 3
          )
        } else {
          shiny$showNotification(
            paste("Simplified: using selected Y column '", yname, "'."),
            type = "message",
            duration = 3
          )
        }
      },
      ignoreInit = TRUE
    )

    output$input_data_table <- DT$renderDT({
      shiny$req(data_to_analyze())
      df_display <- data_to_analyze()
      numeric_cols <- which(sapply(df_display, is.numeric))
      DT$datatable(
        df_display,
        rownames = FALSE,
        extensions = c("Buttons", "Scroller"),
        fillContainer = FALSE,
        options = list(
          # Scroller needs a fixed viewport: without scrollY the scroll body
          # grew to the full virtual height and the info line read "1 to 0".
          scrollY = 300,
          scrollX = TRUE,
          pageLength = 5,
          autoWidth = TRUE,
          dom = "Bti",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Input_Data"
          ),
          deferRender = TRUE,
          scroller = TRUE
        ),
        filter = "top",
        class = "compact hover"
      ) |>
        DT$formatRound(columns = numeric_cols, digits = 4)
    })

    # Descriptive stats for y_ll4
    output$descriptives_ll4_table <- DT$renderDT({
      df_processed <- data_to_analyze()
      shiny$req(df_processed, "y_for_model" %in% names(df_processed))

      factors <- sidebar_reactives$selected_factors()
      x_var_sel <- sidebar_reactives$x_var()
      shiny$req(x_var_sel)

      grouping_vars <- c(factors, x_var_sel)
      desc_data <- export_utils$build_descriptives(df_processed, grouping_vars)
      shiny$req(desc_data)

      DT$datatable(
        desc_data,
        caption = "Descriptive Statistics for Y variable used in model (y_for_model)",
        rownames = FALSE,
        extensions = c("Buttons"),
        options = list(
          scrollX = TRUE,
          pageLength = 10,
          autoWidth = TRUE,
          dom = "Bti",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Descriptives"
          )
        ),
        filter = "top",
        class = "compact hover"
      )
    })

    # The grouping selector is only drawn while factors are selected, but its input keeps
    # its last value after it disappears. Group only by factors that are still selected, so
    # the table and the export cannot stay grouped by a control the user can no longer see.
    systematic_group_vars <- function() {
      intersect(
        input$systematic_group_by,
        setdiff(sidebar_reactives$selected_factors(), c("None", ""))
      )
    }

    # Systematic Criteria: optional grouping selector (multi-select)
    output$systematic_group_ui <- shiny$renderUI({
      facs <- sidebar_reactives$selected_factors()
      if (is.null(facs) || length(facs) == 0) {
        return(NULL)
      }
      shiny$selectizeInput(
        ns("systematic_group_by"),
        "Group results by (optional):",
        choices = stats$setNames(facs, facs),
        selected = facs, # default to all selected factors; empty selection means no grouping
        multiple = TRUE,
        options = list(
          placeholder = "Select factors to group by (leave empty for none)"
        )
      )
    })

    # Export All reads this selector too. Drawn only with its tab open, it had no value until
    # then, and the export pooled the levels of a within-subject factor.
    shiny$outputOptions(output, "systematic_group_ui", suspendWhenHidden = FALSE)

    # Systematic Criteria table. A reactive read only by the table output, so it
    # computes while the Systematic Criteria subtab is visible and not before.
    # The early exits cancel rather than clear, keeping the last table on screen.
    systematic_r <- shiny$reactive({
      # Add dependency on selected factors so changes there retrigger this calculation
      facs_dep <- sidebar_reactives$selected_factors()
      df_raw <- sidebar_reactives$data_to_analyze_trigger()
      shiny$req(df_raw)
      id_col <- sidebar_reactives$id_var()
      x_col <- sidebar_reactives$x_var()
      y_col <- sidebar_reactives$y_var()
      shiny$req(id_col, x_col, y_col)

      # Guard against race: ensure selected columns exist in current data
      if (!all(c(id_col, x_col, y_col) %in% names(df_raw))) {
        shiny$req(FALSE, cancelOutput = TRUE)
      }

      # Friendly note if using transformed Y
      if (identical(y_col, "y_ll4")) {
        shiny$showNotification(
          "Systematic Criteria using y_ll4 (transformed). Consider selecting raw y for conventional checks.",
          type = "message",
          duration = 5
        )
      }

      group_vars <- systematic_group_vars()

      # Validate group vars if provided
      missing_groups <- systematic_utils$validate_group_vars(group_vars, df_raw)
      if (length(missing_groups) > 0) {
        shiny$showNotification(
          paste0(
            "Selected group-by variable(s) not found: ",
            paste(missing_groups, collapse = ", ")
          ),
          type = "error",
          duration = NULL
        )
        shiny$req(FALSE, cancelOutput = TRUE)
      }

      shiny$withProgress(message = "Computing systematic criteria...", {
        systematic_utils$compute_systematic_criteria(
          df_raw = df_raw,
          id_col = id_col,
          x_col = x_col,
          y_col = y_col,
          group_vars = group_vars,
          deltaq = input$deltaq,
          bounce = input$bounce,
          reversals = input$reversals,
          ncons0 = input$ncons0,
          prepare_fn = mixed_effects_demand_utils$prepare_systematic_input
        )
      })
    })

    output$systematic_table <- DT$renderDT(server = FALSE, {
      DT$datatable(
        systematic_r(),
        rownames = FALSE,
        extensions = c("Buttons", "Scroller", "FixedColumns"),
        fillContainer = FALSE,
        options = list(
          autoWidth = FALSE,
          ordering = TRUE,
          dom = "Bti",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Systematic_Criteria"
          ),
          deferRender = TRUE,
          scrollY = 250,
          scroller = TRUE,
          scrollX = TRUE,
          fixedColumns = list(leftColumns = 1)
        )
      )
    })

    # The fit runs on a mirai daemon via fit_task (app/logic/async). The click
    # observer validates and invokes; the status observer handles the outcome;
    # `fitted_model_reactive` stays the single read point for the rest of the
    # module and holds the last SUCCESSFUL model.
    last_fit <- shiny$reactiveVal(NULL)
    fit_generation <- shiny$reactiveVal(0L)
    pending_fit <- shiny$reactiveVal(NULL)
    # Snapshot of the data frame the last successful fit ran on, and of the
    # covariate modeling info derived from it. The fit is async, so the sidebar
    # (data, covariate, centering/scaling, "at" value) can change while it runs;
    # the post-hoc readers must condition on what the fit actually used, not on
    # live sidebar state. Sidebar changes take effect on the next Run.
    last_fit_df <- shiny$reactiveVal(NULL)
    last_fit_cov <- shiny$reactiveVal(NULL)
    last_fit_settings <- shiny$reactiveVal(NULL)
    # The systematic-criteria grouping that goes with the fit. The selector offers only the
    # factors selected now, so once other factors are picked its value no longer says how the
    # fitted data were grouped.
    last_fit_groups <- shiny$reactiveVal(NULL)
    shiny$observe({
      fitted <- last_fit_settings()
      groups <- systematic_group_vars()
      if (!is.null(fitted) && setequal(sidebar_reactives$selected_factors(), fitted$factors)) {
        last_fit_groups(groups)
      }
    })

    # The sidebar settings an export describes. Read live here; a copy is taken when a fit
    # starts (pending_fit) and kept with a successful fit (last_fit_settings).
    current_fit_settings <- function() {
      list(
        equation = sidebar_reactives$equation_form(),
        factors = sidebar_reactives$selected_factors(),
        factor_interaction = sidebar_reactives$factor_interaction(),
        id_var = sidebar_reactives$id_var(),
        x_var = sidebar_reactives$x_var(),
        y_var = sidebar_reactives$y_var(),
        random_effects = sidebar_reactives$random_effects_spec(),
        covariance_structure = sidebar_reactives$covariance_structure(),
        collapse_info = tryCatch(
          sidebar_reactives$collapse_levels_reactive(), error = function(e) NULL
        ),
        nlme_ctrl = tryCatch(sidebar_reactives$nlme_controls(), error = function(e) NULL),
        df_raw = tryCatch(sidebar_reactives$data_to_analyze_trigger(), error = function(e) NULL),
        systematic_groups = systematic_group_vars()
      )
    }

    shiny$observeEvent(sidebar_reactives$run_trigger(), {
      df <- data_to_analyze()
      shiny$req(df)

      # Get the user's selected parameters for random effects (e.g., c("alpha", "q0"))
      # and map them to the formal parameter names used in the model.
      random_params_for_formula <- model_fitting$map_random_effects(
        sidebar_reactives$random_effects_spec()
      )

      if (length(random_params_for_formula) == 0) {
        shiny$showNotification(
          "No random effects selected for model parameters.
            \n\nTry using the demand tab at the top of the page.",
          type = "error"
        )
        return(NULL) # Stop if nothing is selected
      }

      # The formula the fit will use, as a string (e.g., "Q0 + alpha ~ 1")
      random_formula_str <- paste0(
        paste(random_params_for_formula, collapse = " + "),
        " ~ 1"
      )

      # Read the y-scale flag prepared in data_to_analyze()
      y_is_ll4 <- isTRUE(attr(df, "y_is_ll4"))

      # Ensure the authoritative column exists
      shiny$validate(
        shiny$need(
          "y_for_model" %in% names(df),
          "Internal error: 'y_for_model' not found."
        )
      )

      sel_factors <- setdiff(
        sidebar_reactives$selected_factors(),
        "None"
      )
      if (length(sel_factors) == 0) {
        sel_factors <- NULL
      }

      # User-selected advanced fitting controls travel to the worker as a plain
      # list; the worker builds the nlmeControl object on the other side.
      user_ctrl_vals <- sidebar_reactives$nlme_controls()

      current_collapse_levels <- sidebar_reactives$collapse_levels_reactive()

      # Check for invalid collapse definitions
      if (
        identical(current_collapse_levels, "ERROR_OVERLAP") ||
          identical(current_collapse_levels, "ERROR_SINGLE_LEVEL")
      ) {
        shiny$showNotification(
          "Cannot fit model due to an invalid collapse definition (overlap or single resulting level).",
          type = "error",
          duration = 7
        )
        return(NULL)
      }

      # X must be numeric before it reaches fit_demand_mixed (production error
      # e84804c9). Coerce a clean character column in place; reject anything
      # else with an actionable message instead of beezdemand's raw error.
      # Runs before the notification and telemetry so an invalid X never
      # reports a fit as "started".
      x_col <- sidebar_reactives$x_var()
      if (is.null(x_col) || !nzchar(x_col) || !(x_col %in% names(df))) {
        shiny$showNotification(
          "No X (price/ratio) variable is selected — choose a numeric column in the sidebar.",
          type = "error",
          duration = 10
        )
        return(NULL)
      }
      x_coerced <- data_prep$coerce_x_numeric(df[[x_col]])
      if (!x_coerced$ok) {
        shiny$showNotification(
          paste0(
            "The selected X variable '", x_col, "' is not numeric (",
            x_coerced$n_bad, " value(s) could not be read as numbers). ",
            "Choose a numeric price/ratio column."
          ),
          type = "error",
          duration = 10
        )
        return(NULL)
      }
      df[[x_col]] <- x_coerced$values

      # Refuse a concurrent fit before any notification or telemetry is
      # recorded — a refused click should not log a phantom "started" event.
      if (identical(fit_task$status(), "running")) {
        shiny$showNotification(
          "A model fit is already running — wait for it or press Cancel.",
          type = "warning",
          duration = 5
        )
        return(NULL)
      }

      notif_id <- shiny$showNotification(
        "Fitting mixed-effects model... This may take a moment.",
        type = "message",
        duration = NULL
      )

      # Prepare covariate info for modeling (ensures transformed column exists)
      cov_info <- build_covariate_modeling_info(df)
      cont_covars_to_pass <- cov_info$model_covariate_name

      # Counts and fixed-vocabulary codes only: factor and covariate names are the user's
      # column names and must never reach telemetry. random_params_for_formula holds model
      # parameter names (Q0, alpha, k), not columns.
      telemetry_utils$track_configuration(
        "mixed_effects",
        config = list(
          equation_form = sidebar_reactives$equation_form(),
          n_factors = length(sel_factors),
          factor_interaction = sidebar_reactives$factor_interaction(),
          random_effects = paste(random_params_for_formula, collapse = "_"),
          n_random_effects = length(random_params_for_formula),
          covariance_structure = sidebar_reactives$covariance_structure(),
          n_covariates = length(cont_covars_to_pass),
          n_rows = nrow(df),
          n_groups = length(unique(df[[sidebar_reactives$id_var()]]))
        ),
        session = session
      )
      telemetry_utils$track_model_fitting(
        "mixed_effects",
        parameters = list(
          equation = sidebar_reactives$equation_form(),
          n_factors = length(sel_factors)
        ),
        status = "started",
        session = session
      )

      spec <- model_fitting$build_mixed_fit_spec(
        x_var = sidebar_reactives$x_var(),
        id_var = sidebar_reactives$id_var(),
        equation_form = sidebar_reactives$equation_form(),
        random_effects_params = random_params_for_formula,
        factors = sel_factors,
        factor_interaction = sidebar_reactives$factor_interaction(),
        k = sidebar_reactives$k_mixed(),
        collapse_levels = current_collapse_levels,
        covariance_structure = sidebar_reactives$covariance_structure(),
        nlme_control = user_ctrl_vals,
        continuous_covariates = cont_covars_to_pass
      )

      pending_fit(list(
        df = df,
        cov_info = cov_info,
        y_is_ll4 = y_is_ll4,
        notif_id = notif_id,
        sel_factors = sel_factors,
        equation_form = sidebar_reactives$equation_form(),
        id_var = sidebar_reactives$id_var(),
        settings = current_fit_settings()
      ))
      fit_task$invoke(spec, df)
    })

    # Task outcome -> notifications, logging, telemetry, last_fit.
    shiny$observeEvent(fit_task$status(), {
      st <- fit_task$status()
      p <- pending_fit()
      if (is.null(p) || st %in% c("initial", "running")) {
        return()
      }
      shiny$removeNotification(p$notif_id)
      on.exit(pending_fit(NULL), add = TRUE)
      # Telemetry parameters: the equation code and a factor COUNT (factor names are the
      # user's column names).
      fit_params <- list(
        equation = p$equation_form,
        n_factors = length(p$sel_factors)
      )

      if (identical(st, "success")) {
        r <- fit_task$result()
        model_fit <- r$fit
        session_logger$performance(
          "mixed_effects_model_fit",
          duration_ms = r$duration_ms,
          additional_metrics = list(
            status = "success",
            worker_rss_mb = r$worker_rss_mb
          ),
          always_log = TRUE
        )

        if (is.null(model_fit) || is.null(model_fit$model)) {
          shiny$showNotification(
            "Model fitting failed or did not converge.",
            type = "error"
          )
          session_logger$model_fitting(
            model_type = "mixed_effects_demand",
            parameters = list(
              equation = p$equation_form,
              factors = p$sel_factors
            ),
            status = "failed",
            metrics = list(error = "Model did not converge")
          )
          telemetry_utils$track_model_fitting(
            "mixed_effects",
            parameters = fit_params,
            status = "failed",
            session = session
          )
          last_fit_df(NULL)
          last_fit_cov(NULL)
          last_fit_settings(NULL)
          last_fit(NULL)
          fit_generation(fit_generation() + 1L)
          return()
        }

        # Persist the scale info for plotting
        model_fit$param_info$y_is_ll4 <- p$y_is_ll4

        shiny$showNotification("Model fitting complete.", type = "message")

        telemetry_utils$track_model_fitting(
          "mixed_effects",
          parameters = c(
            fit_params,
            list(
              n_rows = nrow(p$df),
              n_groups = length(unique(p$df[[p$id_var]]))
            )
          ),
          status = "completed",
          session = session
        )

        # Log dataset metadata for usage analysis
        session_logger$performance(
          "mixed_effects_model_fit_metadata",
          duration_ms = 0,
          additional_metrics = list(
            n_rows = nrow(p$df),
            n_groups = length(unique(p$df[[p$id_var]])),
            equation = p$equation_form
          ),
          always_log = TRUE
        )

        last_fit_df(p$df)
        last_fit_cov(p$cov_info)
        last_fit_groups(p$settings$systematic_groups)
        last_fit_settings(p$settings)
        last_fit(model_fit)
        fit_generation(fit_generation() + 1L)
        if (isTRUE(r$worker_rss_mb > daemons$rss_limit_mb())) {
          daemons$recycle_daemons()
        }
        return()
      }

      outcome <- fit_task$outcome()
      msg <- fit_task$error_message()

      if (identical(outcome, "cancelled")) {
        shiny$showNotification(
          "Model fitting cancelled.",
          type = "warning",
          duration = 5
        )
        telemetry_utils$track_model_fitting(
          "mixed_effects",
          parameters = fit_params,
          status = "cancelled",
          session = session
        )
        return()
      }

      if (identical(outcome, "timeout")) {
        shiny$showNotification(
          sprintf(
            paste(
              "Model fitting did not finish within %d minutes (including time",
              "waiting for the worker). Try fewer factors or a simpler",
              "random-effects structure."
            ),
            round(daemons$fit_timeout_ms() / 60000)
          ),
          type = "error",
          duration = NULL
        )
        telemetry_utils$track_model_fitting(
          "mixed_effects",
          parameters = fit_params,
          status = "timeout",
          session = session
        )
        last_fit_df(NULL)
        last_fit_cov(NULL)
        last_fit_settings(NULL)
        last_fit(NULL)
        fit_generation(fit_generation() + 1L)
        return()
      }

      shiny$showNotification(
        paste("Model fitting error:", msg),
        type = "error",
        duration = NULL
      )
      session_logger$error_enhanced(
        paste("Model fitting error:", msg), simpleError(msg),
        context = "mixed_effects_model_fit",
        details = fit_params
      )
      session_logger$model_fitting(
        model_type = "mixed_effects_demand",
        parameters = list(
          equation = p$equation_form,
          factors = p$sel_factors
        ),
        status = "failed",
        metrics = list(error = msg)
      )
      telemetry_utils$track_model_fitting(
        "mixed_effects",
        parameters = c(fit_params, list(error = msg)),
        status = "failed",
        session = session
      )
      last_fit_df(NULL)
      last_fit_cov(NULL)
      last_fit_settings(NULL)
      last_fit(NULL)
      fit_generation(fit_generation() + 1L)
    })

    # Drop-in for the readers below: the last successful model.
    fitted_model_reactive <- shiny$reactive(last_fit())

    output$model_summary_structured <- shiny$renderUI({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)

      spec <- model_summary$get_model_spec(model_fit)
      fit_stats <- model_summary$get_fit_statistics(model_fit)
      vc <- model_summary$get_variance_components(model_fit)

      shiny$tagList(
        bslib$layout_columns(
          col_widths = c(6, 6),
          # Model Specification card
          bslib$card(
            bslib$card_header("Model Specification"),
            bslib$card_body(
              if (!is.null(spec)) {
                shiny$tags$dl(
                  class = "row mb-0",
                  shiny$tags$dt(class = "col-sm-5", "Equation"),
                  shiny$tags$dd(class = "col-sm-7", spec$equation),
                  shiny$tags$dt(class = "col-sm-5", "Y Variable"),
                  shiny$tags$dd(class = "col-sm-7", shiny$tags$code(spec$y_var)),
                  shiny$tags$dt(class = "col-sm-5", "X Variable"),
                  shiny$tags$dd(class = "col-sm-7", shiny$tags$code(spec$x_var)),
                  shiny$tags$dt(class = "col-sm-5", "ID Variable"),
                  shiny$tags$dd(class = "col-sm-7", shiny$tags$code(spec$id_var)),
                  shiny$tags$dt(class = "col-sm-5", "Factors"),
                  shiny$tags$dd(class = "col-sm-7", spec$factors),
                  shiny$tags$dt(class = "col-sm-5", "Observations"),
                  shiny$tags$dd(class = "col-sm-7", format(spec$n_observations, big.mark = ",")),
                  shiny$tags$dt(class = "col-sm-5", "Groups"),
                  shiny$tags$dd(class = "col-sm-7", spec$n_groups)
                )
              } else {
                shiny$p(class = "text-muted", "Could not extract model specification.")
              }
            )
          ),
          # Fit Statistics card
          bslib$card(
            bslib$card_header("Fit Statistics"),
            bslib$card_body(
              if (!is.null(fit_stats)) {
                shiny$tags$dl(
                  class = "row mb-0",
                  shiny$tags$dt(class = "col-sm-5", "AIC"),
                  shiny$tags$dd(class = "col-sm-7", fit_stats$AIC),
                  shiny$tags$dt(class = "col-sm-5", "BIC"),
                  shiny$tags$dd(class = "col-sm-7", fit_stats$BIC),
                  shiny$tags$dt(class = "col-sm-5", "Log-Likelihood"),
                  shiny$tags$dd(class = "col-sm-7", fit_stats$logLik),
                  shiny$tags$dt(class = "col-sm-5", "Residual SE"),
                  shiny$tags$dd(class = "col-sm-7", fit_stats$sigma),
                  shiny$tags$dt(
                    class = "col-sm-5",
                    shiny$tags$abbr(
                      title = paste(
                        "Observations minus the number of",
                        "fixed-effect parameters (N - p)"
                      ),
                      "Residual df"
                    )
                  ),
                  shiny$tags$dd(class = "col-sm-7", fit_stats$df_residual)
                )
              } else {
                shiny$p(class = "text-muted", "Could not extract fit statistics.")
              }
            )
          )
        ),
        # Random Effects Variance Components
        if (!is.null(vc)) {
          bslib$card(
            bslib$card_header("Random Effects Variance Components"),
            bslib$card_body(
              DT$datatable(
                vc,
                rownames = FALSE,
                options = list(dom = "t", ordering = FALSE, paging = FALSE)
              )
            )
          )
        },
        # Collapsible raw output for power users
        bslib$accordion(
          open = FALSE,
          bslib$accordion_panel(
            title = "Raw Model Output",
            icon = shiny$icon("code"),
            shiny$verbatimTextOutput(ns("model_summary_raw"))
          )
        )
      )
    })

    output$model_summary_raw <- shiny$renderPrint({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)
      print(model_fit)
    })

    output$fixed_effects_table <- DT$renderDT({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)
      fe_df <- model_output_utils$get_fixed_effects_df(model_fit)
      shiny$req(fe_df)
      DT$datatable(
        fe_df,
        rownames = FALSE,
        extensions = c("Buttons"),
        options = list(
          dom = "Btip",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Fixed_Effects"
          )
        )
      )
    })

    output$individual_random_effects_table <- shiny$renderUI({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)

      individual_coefs <- model_output_utils$get_individual_coefficients_df(
        model_fit,
        beezdemand_ref = beezdemand
      )

      if (is.null(individual_coefs)) {
        return(NULL)
      }

      shiny$tagList(
        shiny$h3("Individual Random Effects"),
        DT$datatable(
          individual_coefs,
          rownames = FALSE,
          extensions = c("Buttons"),
          options = list(
            dom = "Btip",
            buttons = export_utils$build_dt_buttons(
              "shinybeez_MixedEffects_Individual_Coefficients"
            )
          )
        )
      )
    })

    output$random_effects_table <- DT$renderDT({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)

      re_df <- model_output_utils$get_random_effects_df(model_fit)
      shiny$req(re_df)

      DT$datatable(
        re_df,
        rownames = FALSE,
        extensions = c("Buttons"),
        options = list(
          scrollX = TRUE,
          pageLength = 5,
          autoWidth = TRUE,
          dom = "Btip",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Random_Effects"
          )
        ),
        class = "compact hover",
        filter = "top"
      )
    })

    # EMMs and EV - Shared reactive for EMM data
    # Only calculates when EMMs tab is active or model changes
    emms_data_reactive <- shiny$reactive({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)

      # Use the model's actual factors (handles asymmetric collapse where
      # Q0 and alpha may have different factor structures)
      model_factors <- model_fit$param_info$factors
      if (is.null(model_factors) || length(model_factors) == 0) {
        model_factors <- NULL
      }

      # Build 'at' for covariate conditioning from the fit's own snapshot
      shiny$req(last_fit_df())
      cov_info <- last_fit_cov()
      emms_data <- tryCatch(
        session_logger$with_performance(
          "mixed_effects_emms",
          function() {
            emms_compute$run_observed_emms(
              fit_obj = model_fit,
              factors_in_emm = model_factors,
              at = cov_info$at_list,
              include_ev = TRUE,
              ci_level = 0.95
            )
          },
          always_log = TRUE
        ),
        error = function(e) {
          session_logger$error_enhanced(
            paste("Error getting EMMs:", e$message), e,
            context = "mixed_effects_emms"
          )
          shiny$showNotification(
            paste("Error getting EMMs:", e$message),
            type = "error"
          )
          NULL
        }
      )
      emms_data
    })

    # Q0 Estimates Table
    output$emms_q0_table <- DT$renderDT({
      emms_data <- emms_data_reactive()
      shiny$req(emms_data)
      q0_data <- emms_utils$prepare_q0_display_data(emms_data)
      if (is.null(q0_data)) {
        return(DT$datatable(
          emms_utils$build_empty_emm_message("Q0"),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }
      DT$datatable(
        q0_data,
        rownames = FALSE,
        extensions = c("Buttons"),
        options = emms_utils$build_emm_dt_options(
          "shinybeez_MixedEffects_Q0_EMMs",
          export_utils
        )
      )
    })

    # Alpha Estimates Table
    output$emms_alpha_table <- DT$renderDT({
      emms_data <- emms_data_reactive()
      shiny$req(emms_data)
      alpha_data <- emms_utils$prepare_alpha_display_data(emms_data)
      if (is.null(alpha_data)) {
        return(DT$datatable(
          emms_utils$build_empty_emm_message("Alpha"),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }
      DT$datatable(
        alpha_data,
        rownames = FALSE,
        extensions = c("Buttons"),
        options = emms_utils$build_emm_dt_options(
          "shinybeez_MixedEffects_Alpha_EMMs",
          export_utils
        )
      )
    })

    # Essential Value (EV) Table
    output$emms_ev_table <- DT$renderDT({
      emms_data <- emms_data_reactive()
      shiny$req(emms_data)

      ev_data <- emms_utils$prepare_ev_display_data(emms_data)
      if (is.null(ev_data)) {
        return(DT$datatable(
          emms_utils$build_empty_emm_message("EV"),
          rownames = FALSE,
          options = list(dom = "t")
        ))
      }

      DT$datatable(
        ev_data,
        rownames = FALSE,
        extensions = c("Buttons"),
        options = emms_utils$build_emm_dt_options(
          "shinybeez_MixedEffects_EV_EMMs",
          export_utils
        )
      )
    })

    # Populate factor selectors for comparisons
    # Use the model's actual factors (handles asymmetric collapse)
    shiny$observe({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)

      # Get factors from the fitted model - source of truth for comparisons
      model_factors <- model_fit$param_info$factors %||% character(0)

      output$comparison_factor_selector_ui <- shiny$renderUI({
        if (!comparisons$can_compare(model_factors)) {
          return(shiny$helpText(
            "No factors available for comparison (intercept-only model)."
          ))
        }
        shiny$selectInput(
          ns("comparison_factor"),
          "Compare levels of:",
          choices = model_factors,
          selected = model_factors[1]
        )
      })

      output$contrast_by_selector_ui <- shiny$renderUI({
        main_comparison_factor <- input$comparison_factor
        shiny$req(main_comparison_factor)

        other_factors <- comparisons$get_other_factors(
          model_factors,
          main_comparison_factor
        )
        if (length(other_factors) == 0) {
          return(NULL)
        }

        shiny$selectInput(
          ns("contrast_by_factor"),
          "...within levels of (optional):",
          choices = c("None" = "", other_factors),
          selected = ""
        )
      })
    })

    # Pairwise Comparisons
    comparisons_reactive <- shiny$reactive({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)

      # Check if model has any factors to compare
      model_factors <- model_fit$param_info$factors
      if (!comparisons$can_compare(model_factors)) {
        return(NULL)
      }

      # Require a valid comparison factor selection
      main_factor <- input$comparison_factor
      if (!comparisons$is_valid_comparison_factor(main_factor, model_factors)) {
        return(NULL)
      }

      by_factor <- input$contrast_by_factor

      # Build specs string and contrast_by arg using module helpers
      specs_str <- comparisons$build_specs_string(
        main_factor,
        by_factor,
        model_factors
      )
      contrast_by_arg <- comparisons$get_contrast_by_arg(
        by_factor,
        model_factors,
        main_factor = main_factor
      )

      # Build 'at' for covariate conditioning from the fit's own snapshot
      shiny$req(last_fit_df())
      cov_info <- last_fit_cov()

      comps <- tryCatch(
        session_logger$with_performance(
          "mixed_effects_comparisons",
          function() {
            comparisons$run_demand_comparisons(
              fit_obj = model_fit,
              param = c("Q0", "alpha"),
              compare_specs = comparisons$build_specs_formula(specs_str),
              contrast_by = contrast_by_arg,
              at = cov_info$at_list,
              adjust = input$comparison_adjust_method,
              report_ratios = TRUE
            )
          },
          always_log = TRUE
        ),
        error = function(e) {
          session_logger$error_enhanced(
            paste("Error in comparisons:", e$message), e,
            context = "mixed_effects_comparisons"
          )
          shiny$showNotification(
            paste("Error in comparisons:", e$message),
            type = "error"
          )
          NULL
        }
      )
      comps
    }) |>
      shiny$bindCache(
        fit_generation(),
        input$comparison_factor,
        input$contrast_by_factor,
        input$comparison_adjust_method,
        input$comparison_display_type,
        sidebar_reactives$covariate(),
        sidebar_reactives$cov_center(),
        sidebar_reactives$cov_scale(),
        sidebar_reactives$cov_at_natural(),
        cache = "session"
      )

    output$comparisons_q0_table <- DT$renderDT({
      comps <- comparisons_reactive()
      shiny$req(comps, comps$Q0)

      prep <- comparisons$prepare_comparison_display(
        comps$Q0,
        input$comparison_display_type,
        "Q0"
      )
      shiny$req(prep)

      DT$datatable(
        prep$display_data,
        caption = htmltools$tags$caption(
          style = "caption-side: top; text-align: center;",
          prep$caption_text
        ),
        rownames = FALSE,
        extensions = c("Buttons"),
        options = list(
          scrollX = TRUE,
          pageLength = 5,
          autoWidth = TRUE,
          dom = "Btip",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Q0_Comparisons"
          )
        ),
        class = "compact hover",
        filter = "top"
      )
    })

    # Conditional UI for Q0 Comparisons
    output$comparisons_q0_ui <- shiny$renderUI({
      comps <- comparisons_reactive()
      state <- comparisons$get_comparison_ui_state(
        comps$Q0,
        input$comparison_display_type
      )
      switch(
        state,
        "hide" = NULL,
        "show_empty_message" = shiny$tagList(
          shiny$h4("Q0 Comparisons"),
          shiny$helpText(shiny$em(comparisons$build_empty_comparison_message(
            "Q0"
          )))
        ),
        "show_table" = shiny$tagList(
          shiny$h4("Q0 Comparisons"),
          DT$DTOutput(ns("comparisons_q0_table"))
        )
      )
    })

    # Conditional UI for Alpha Comparisons
    output$comparisons_alpha_ui <- shiny$renderUI({
      comps <- comparisons_reactive()
      state <- comparisons$get_comparison_ui_state(
        comps$alpha,
        input$comparison_display_type
      )
      switch(
        state,
        "hide" = NULL,
        "show_empty_message" = shiny$tagList(
          shiny$h4("Alpha Comparisons"),
          shiny$helpText(shiny$em(comparisons$build_empty_comparison_message(
            "alpha"
          )))
        ),
        "show_table" = shiny$tagList(
          shiny$h4("Alpha Comparisons"),
          DT$DTOutput(ns("comparisons_alpha_table"))
        )
      )
    })

    output$comparisons_alpha_table <- DT$renderDT({
      comps <- comparisons_reactive()
      shiny$req(comps, comps$alpha)

      prep <- comparisons$prepare_comparison_display(
        comps$alpha,
        input$comparison_display_type,
        "alpha"
      )
      shiny$req(prep)

      DT$datatable(
        prep$display_data,
        caption = htmltools$tags$caption(
          style = "caption-side: top; text-align: center;",
          prep$caption_text
        ),
        rownames = FALSE,
        extensions = c("Buttons"),
        options = list(
          scrollX = TRUE,
          pageLength = 5,
          autoWidth = TRUE,
          dom = "Btip",
          buttons = export_utils$build_dt_buttons(
            "shinybeez_MixedEffects_Alpha_Comparisons"
          )
        ),
        class = "compact hover",
        filter = "top"
      )
    })

    # Plotting Logic
    # Holds the plot render until the browser applies the selections the defaults observer below
    # pushes on a refit (see app/view/shared/aesthetic_gate.R). The render expression waits on it.
    aes_gate <- aesthetic_gate$new(function() {
      list(
        color = input$plot_color_by,
        linetype = input$plot_linetype_by,
        facet = input$plot_facet_by,
        shape = input$plot_shape_by
      )
    })

    # Populate plot aesthetic choices
    shiny$observe({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)
      # Use the factors from the fitted model as the source of truth
      factors_in_model <- model_fit$param_info$factors
      if (is.null(factors_in_model)) {
        factors_in_model <- character(0)
      }
      choices_with_none <- c("None" = "", factors_in_model)

      # Compute smart defaults using plotting module
      defaults <- plotting$compute_aesthetic_defaults(
        current_color = shiny$isolate(input$plot_color_by) %||% "",
        current_linetype = shiny$isolate(input$plot_linetype_by) %||% "",
        current_facet = shiny$isolate(input$plot_facet_by) %||% "",
        factors_in_model = factors_in_model,
        current_shape = shiny$isolate(input$plot_shape_by) %||% ""
      )
      # Shut the gate before the updates below so the render in this flush sees it.
      aes_gate$push(defaults)

      shiny$updateSelectInput(
        session,
        "plot_color_by",
        choices = choices_with_none,
        selected = defaults$color
      )
      shiny$updateSelectInput(
        session,
        "plot_linetype_by",
        choices = choices_with_none,
        selected = defaults$linetype
      )
      shiny$updateSelectInput(
        session,
        "plot_facet_by",
        choices = choices_with_none,
        selected = defaults$facet
      )
      shiny$updateSelectInput(
        session,
        "plot_shape_by",
        choices = choices_with_none,
        selected = defaults$shape
      )
    }, priority = 10) |>
      shiny$bindEvent(fitted_model_reactive())

    # Validated aesthetics, shared by the plot reactive and the telemetry snapshot.
    aesthetics_r <- shiny$reactive({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)
      valid_factors <- model_fit$param_info$factors %||% character(0)
      plotting$build_validated_aesthetics(
        color_input = input$plot_color_by,
        linetype_input = input$plot_linetype_by,
        facet_input = input$plot_facet_by,
        valid_factors = valid_factors,
        shape_input = input$plot_shape_by
      )
    })

    # Accessibility note under the palette picker. Live on the palette, the colour mode and
    # the colour-by level count; deliberately not gated on Update Plot so it describes what
    # the next render will do. Before a fit, or with no colour-by, the level count is unknown
    # and the preflight runs at the palette's own size.
    output$palette_note <- shiny$renderUI({
      model_fit <- fitted_model_reactive()
      n_levels <- NULL
      if (!is.null(model_fit) && !is.null(model_fit$model)) {
        color_var <- aesthetics_r()$color
        if (!is.null(color_var) && nzchar(color_var) && color_var %in% names(model_fit$data)) {
          levels_seen <- plotting$color_levels_in(color_var, model_fit$data)
          # A column with no usable levels is "unknown", not zero: keep the palette-size checks.
          if (length(levels_seen) > 0L) {
            n_levels <- length(levels_seen)
          }
        }
      }
      palette_note(utils$palette_preflight(
        input$plot_palette,
        n_levels = n_levels,
        dark = identical(session$rootScope()$input$dark_mode, "dark")
      ))
    })
    # The picker sits in the Plot Settings sidebar, which is collapsed by default
    # (open = FALSE -> display: none). Keep the note computed while hidden so it is
    # already right the moment the sidebar opens; it is a handful of contrast ratios.
    shiny$outputOptions(output, "palette_note", suspendWhenHidden = FALSE)

    plot_object_reactive <- shiny$reactive({
      model_fit <- fitted_model_reactive()
      shiny$req(model_fit, model_fit$model)
      aesthetics <- aesthetics_r()
      style <- layers$style()

      if (!plot_style$has_content(style)) {
        shiny$showNotification(
          "Nothing to plot. Select observed points or prediction lines.",
          type = "warning"
        )
        return(ggplot2$ggplot() + ggplot2$theme_void())
      }

      layer_args <- plot_style$plot_args_from_style(style, "beezdemand_nlme")

      y_is_ll4 <- isTRUE(model_fit$param_info$y_is_ll4)
      inv_transform_fun <- if (y_is_ll4) beezdemand$ll4_inv else identity

      # Covariate conditioning for the plot, from the fit's own snapshot
      shiny$req(last_fit_df())
      cov_info <- last_fit_cov()

      # The wrapper no longer records the error itself, so this call site - the
      # only one of the 13 without its own handler - owns it. Re-raised, so the
      # reactive behaves exactly as before.
      p <- tryCatch(
        session_logger$with_performance(
          "mixed_effects_plot",
          function() {
            do.call(
              plot,
              c(
                list(model_fit),
                layer_args,
                list(
                  inv_fun = inv_transform_fun,
                  x_trans = input$plot_x_trans,
                  y_trans = input$plot_y_trans,
                  style = input$plot_style,
                  at = cov_info$at_list,
                  facet = aesthetics$facet_formula,
                  color_by = aesthetics$color,
                  linetype_by = aesthetics$linetype,
                  shape_by = aesthetics$shape,
                  title = input$plot_title,
                  subtitle = if (nzchar(input$plot_subtitle)) input$plot_subtitle else NULL,
                  x_lab = input$plot_xlab,
                  y_lab = input$plot_ylab
                )
              )
            )
          },
          always_log = TRUE
        ),
        error = function(e) {
          session_logger$error_enhanced(
            paste("Mixed effects plot failed:", e$message),
            error_object = e,
            context = "mixed_effects_plot"
          )
          stop(e)
        }
      )

      # Apply theme and styling using plotting module
      font_size <- input$plot_font_size %||% 14
      p <- plotting$apply_plot_theme(p, input$plot_theme, font_size)
      p <- plotting$apply_legend_position(p, input$plot_legend_position)

      # Add watermark if enabled
      if (isTRUE(input$show_watermark)) {
        p <- p + utils$add_shiny_logo(utils$watermark_tr)
      }

      # Apply palette if coloring by a discrete factor
      dark <- identical(session$rootScope()$input$dark_mode, "dark")
      p <- plotting$apply_color_palette(
        p,
        color_var = aesthetics$color,
        fit_data = model_fit$data,
        palette_name = input$plot_palette,
        get_palette_fn = utils$get_palette_colors,
        dark = dark
      )

      # Match the plot to the active color mode
      p <- utils$apply_dark_mode_theme(
        p,
        session$rootScope()$input$dark_mode
      )

      return(p)
    }) |>
      shiny$bindCache(
        session$rootScope()$input$dark_mode,
        fit_generation(),
        input$plot_color_by,
        input$plot_linetype_by,
        input$plot_facet_by,
        input$plot_shape_by,
        input$plot_theme,
        input$plot_style,
        input$plot_font_size,
        input$plot_legend_position,
        input$plot_palette,
        input$plot_x_trans,
        input$plot_y_trans,
        layers$style(),
        input$show_watermark,
        input$plot_title,
        input$plot_subtitle,
        input$plot_xlab,
        input$plot_ylab,
        sidebar_reactives$covariate(),
        sidebar_reactives$cov_center(),
        sidebar_reactives$cov_scale(),
        sidebar_reactives$cov_at_natural(),
        cache = "session"
      ) |>
      # Keep these event expressions identical to the other bindEvent (plot reactive <-> snapshot payload).
      shiny$bindEvent(
        input$update_plot_settings,
        fitted_model_reactive(),
        session$rootScope()$input$dark_mode,
        ignoreNULL = FALSE
      )

    # One configuration_snapshot per DISTINCT rendered plot. The snapshot line lives
    # inside the render expression below, which Shiny evaluates only while the Plot
    # tab is visible: a fit completed on another tab builds no plot and logs nothing
    # until the user looks, and a req() failure or plot error aborts the expression
    # before the snapshot line. The expression also re-runs for reasons other than a new
    # plot (the export downloads call it, and a pixel-ratio change re-draws), so the
    # recorder dedupes on (payload, fit generation). The payload is read through a
    # reactive gated on the plot's own events, so a pending, un-applied control change
    # is never reported as a plot that was not rendered.
    plot_snapshot <- plot_style$snapshot_recorder(function(payload) {
      telemetry_utils$track_configuration("mixed_effects_plot", config = payload, session = session)
    })

    plot_snapshot_payload <- function() {
      aes <- aesthetics_r()
      facet_var <- if (is.null(aes$facet_formula)) NULL else all.vars(aes$facet_formula)[1]
      plot_style$style_telemetry_payload(
        layers$style(),
        extras = list(
          palette = input$plot_palette,
          theme = input$plot_theme,
          style = input$plot_style,
          dark_mode = identical(session$rootScope()$input$dark_mode, "dark"),
          color_by = aes$color,
          linetype_by = aes$linetype,
          shape_by = aes$shape,
          facet_by = facet_var,
          legend_position = input$plot_legend_position,
          font_size = input$plot_font_size,
          x_trans = input$plot_x_trans,
          y_trans = input$plot_y_trans,
          watermark = isTRUE(input$show_watermark)
        )
      )
    }

    plot_snapshot_payload_r <- shiny$reactive(plot_snapshot_payload()) |>
      # Keep these event expressions identical to the other bindEvent (plot reactive <-> snapshot payload).
      shiny$bindEvent(
        input$update_plot_settings,
        fitted_model_reactive(),
        session$rootScope()$input$dark_mode,
        ignoreNULL = FALSE
      )

    esquisse$render_ggplot(
      id = "mixed_model_plot",
      expr = {
        # Wait for the browser to apply the defaults pushed on a refit (see aes_gate).
        shiny$req(aes_gate$open())
        p <- plot_object_reactive()
        # Runs only after the plot built without error; isolate() keeps the payload's
        # inputs from adding render dependencies beyond the plot itself. The tryCatch
        # keeps telemetry from ever replacing the plot with an error.
        tryCatch(
          shiny$isolate(plot_snapshot(plot_snapshot_payload_r(), fit_generation())),
          error = function(e) NULL
        )
        p
      },
      filename = "shinybeez-mixed-effects-demand-plot",
      width = shiny$reactive(
        if (is.null(input$esquisse_width_plot)) {
          700
        } else {
          input$esquisse_width_plot
        }
      ), # default width
      height = shiny$reactive(
        if (is.null(input$esquisse_height_plot)) {
          500
        } else {
          input$esquisse_height_plot
        }
      ) # default height
    )

    # Excel Export - Download Handler
    output$export_all_xlsx <- shiny$downloadHandler(
      filename = function() {
        timestamp <- format(Sys.time(), "%Y%m%d_%H%M%S")
        paste0("shinybeez_mixedeffects_export_", timestamp, ".xlsx")
      },
      content = function(file) {
        # Check if model is fitted (allow partial export if not)
        model_fit <- tryCatch(fitted_model_reactive(), error = function(e) NULL)
        has_model <- !is.null(model_fit) && !is.null(model_fit$model)

        wb <- openxlsx$createWorkbook()

        # --- Sheet 1: Summary (using export_utils module) ---
        # A fitted model is described by what it was fitted with, not by whatever the
        # sidebar says now: settings and data come from the fit's own snapshot.
        settings <- export_utils$export_source(
          has_model, last_fit_settings(), current_fit_settings()
        )
        summary_data <- export_utils$build_summary_sheet(settings)
        summary_data <- export_utils$add_collapse_info(
          summary_data,
          settings$collapse_info
        )
        summary_data <- export_utils$add_fitting_settings(
          summary_data,
          settings$nlme_ctrl
        )

        export_utils$write_summary_sheet(wb, summary_data, openxlsx)

        # --- Sheet 2: Data ---
        tab_data <- export_utils$excel_palette$TAB_DATA
        raw_data <- export_utils$export_source(
          has_model, last_fit_df(), tryCatch(data_to_analyze(), error = function(e) NULL)
        )
        export_utils$write_data_sheet(
          wb, "Data", raw_data, openxlsx, tab_colour = tab_data
        )

        # --- Sheet 3: Descriptives ---
        if (!is.null(raw_data) && "y_for_model" %in% names(raw_data)) {
          grouping_vars <- c(settings$factors, settings$x_var)
          grouping_vars <- grouping_vars[!grouping_vars %in% c("None", "")]
          grouping_vars <- intersect(grouping_vars, names(raw_data))
          desc_data <- export_utils$build_descriptives(raw_data, grouping_vars)
          export_utils$write_data_sheet(
            wb, "Descriptives", desc_data, openxlsx, tab_colour = tab_data
          )
        }

        # --- Sheet 4: Systematic Criteria (with groupings if selected) ---
        # Data and columns of the fit, like the sheets above; the thresholds are options of
        # the criteria and are read live. A failure here leaves the sheet out rather than
        # aborting the whole download.
        systematic_groups <- export_utils$export_source(
          has_model, last_fit_groups() %||% character(0), systematic_group_vars()
        )
        systematic <- tryCatch(
          do.call(systematic_utils$compute_systematic_criteria, c(
            export_utils$systematic_source(settings, systematic_groups),
            list(
              deltaq = input$deltaq %||% 0.025,
              bounce = input$bounce %||% 0.10,
              reversals = input$reversals %||% 0,
              ncons0 = input$ncons0 %||% 2,
              prepare_fn = mixed_effects_demand_utils$prepare_systematic_input
            )
          )),
          error = function(e) NULL
        )
        export_utils$write_data_sheet(
          wb, "Systematic_Criteria", systematic, openxlsx,
          tab_colour = tab_data
        )

        # === MODEL-DEPENDENT SHEETS (only if model is fitted) ===
        tab_model <- export_utils$excel_palette$TAB_MODEL
        if (has_model) {
          # --- Sheet 5: Model Summary ---
          model_summary_text <- tryCatch(
            utils::capture.output(print(model_fit)),
            error = function(e) "Model summary not available"
          )
          export_utils$write_model_summary_sheet(
            wb, model_summary_text, openxlsx
          )

          # --- Sheet 6: Fixed Effects ---
          fe_df <- model_output_utils$get_fixed_effects_df(
            model_fit,
            digits = 6
          )
          export_utils$write_data_sheet(
            wb, "Fixed_Effects", fe_df, openxlsx,
            tab_colour = tab_model
          )

          # --- Sheet 7: Random Effects ---
          re_df <- model_output_utils$get_random_effects_df(
            model_fit,
            digits = 6
          )
          export_utils$write_data_sheet(
            wb, "Random_Effects", re_df, openxlsx,
            tab_colour = tab_model
          )

          # --- Individual Coefficients (if factors present) ---
          individual_coefs <- model_output_utils$get_individual_coefficients_df(
            model_fit,
            beezdemand_ref = beezdemand,
            digits = 6
          )
          export_utils$write_data_sheet(
            wb, "Individual_Coefficients", individual_coefs, openxlsx,
            tab_colour = tab_model
          )
        } # end has_model

        # --- EMMs Data (Q0, Alpha, EV) - requires model ---
        emms_data <- if (has_model) {
          tryCatch(emms_data_reactive(), error = function(e) NULL)
        } else {
          NULL
        }
        if (emms_utils$has_emm_content(emms_data)) {
          q0_data <- emms_utils$prepare_q0_display_data(emms_data, digits = 6)
          export_utils$write_data_sheet(
            wb, "Q0_Estimates", q0_data, openxlsx,
            tab_colour = tab_model
          )

          alpha_data <- emms_utils$prepare_alpha_display_data(
            emms_data,
            digits = 4,
            digits_natural = 8
          )
          export_utils$write_data_sheet(
            wb, "Alpha_Estimates", alpha_data, openxlsx,
            tab_colour = tab_model
          )

          ev_data <- emms_utils$prepare_ev_display_data(emms_data, digits = 4)
          export_utils$write_data_sheet(
            wb, "EV_Estimates", ev_data, openxlsx,
            tab_colour = tab_model
          )
        }

        # --- Comparisons (requires model) ---
        comps <- if (has_model) {
          tryCatch(comparisons_reactive(), error = function(e) NULL)
        } else {
          NULL
        }

        # Q0 Comparisons (both formats)
        tab_comp <- export_utils$excel_palette$TAB_COMPARISON
        if (!is.null(comps$Q0)) {
          export_utils$write_comparison_sheet(
            wb, "Q0_Comparisons_Ratio",
            comps$Q0$contrasts_ratio, 4,
            openxlsx, dplyr, tab_colour = tab_comp
          )
          export_utils$write_comparison_sheet(
            wb, "Q0_Comparisons_Log10",
            comps$Q0$contrasts_log10, 4,
            openxlsx, dplyr, tab_colour = tab_comp
          )
        }

        # Alpha Comparisons (both formats)
        if (!is.null(comps$alpha)) {
          export_utils$write_comparison_sheet(
            wb, "Alpha_Comparisons_Ratio",
            comps$alpha$contrasts_ratio, 4,
            openxlsx, dplyr, tab_colour = tab_comp
          )
          export_utils$write_comparison_sheet(
            wb, "Alpha_Comparisons_Log10",
            comps$alpha$contrasts_log10, 4,
            openxlsx, dplyr, tab_colour = tab_comp
          )
        }

        # --- Plot Sheet (requires model) ---
        if (has_model) {
          # Skip while pushed defaults are in flight: computing the bindEvent'd plot now
          # would memoise it with stale inputs and the render would later show that.
          plot_obj <- if (shiny$isolate(aes_gate$open())) {
            tryCatch(plot_object_reactive(), error = function(e) NULL)
          }
          if (!is.null(plot_obj)) {
            openxlsx$addWorksheet(
              wb, "Plot",
              tabColour = export_utils$excel_palette$TAB_PLOT
            )
            temp_plot <- tempfile(fileext = ".png")
            ggplot2$ggsave(
              temp_plot,
              plot_obj,
              width = 10,
              height = 7,
              dpi = 150,
              bg = "white"
            )
            openxlsx$insertImage(
              wb,
              "Plot",
              temp_plot,
              width = 10,
              height = 7,
              startRow = 2,
              startCol = 2
            )
          }
        }

        # Track the export event
        row_count <- tryCatch(nrow(data_to_analyze()), error = function(e) NULL)
        telemetry_utils$track_export(
          export_type = "xlsx_all",
          module = "mixed_effects",
          file_format = "xlsx",
          row_count = row_count,
          session = session
        )

        # Save workbook
        openxlsx$saveWorkbook(wb, file, overwrite = TRUE)
      }
    )
  })
}
