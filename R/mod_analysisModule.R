#' analysisModule UI Function
#'
#' @description A shiny Module.
#'
#' @param id,input,output,session Internal parameters for {shiny}.
#'
#' @noRd
#'
#' @importFrom shiny NS tagList
#' @import decisionSupportExtra patchwork ggbeeswarm
mod_analysisModule_ui <- function(id) {
  ns <- shiny::NS(id)

  shinydashboard::tabItem(
    tabName = "analysis",
    shiny::fluidRow(
      shiny::column(
        width = 3,
        height = 15,
        shinydashboard::box(
          width = NULL,
          title = "Settings",

          shiny::fileInput(
            ns("file_name"),
            "Upload a CSV dataset",
            accept = ".csv"
          ),

          shiny::uiOutput(ns("column_selectors")),
          shiny::uiOutput(ns("data_validation")),

          shiny::numericInput(
            ns("alpha"),
            label = "Significance Level (adjusted for multiple testing)",
            min = 0.0000000001,
            max = 0.999,
            value = 0.05
          ),

          shiny::numericInput(
            inputId = ns("nboot"),
            label = "Number of Permutation or Bootstrap Resamples",
            min = 10,
            max = 5000,
            value = 100
          ),

          shinyWidgets::pickerInput(
            inputId = ns("effect"),
            label = "Select Effect:",
            choices = c("Mean", "Variance", "Bimodality", "Mean-Variance"),
            selected = "Mean"
          ),

          shiny::uiOutput(ns("group_choice_ui")),

          shiny::conditionalPanel(
            condition = sprintf('input["%s"] == "Mean-Variance"', ns("effect")),
            shiny::checkboxGroupInput(
              inputId = ns("meanvar"),
              label = "Select Test(s):",
              choices = c(
                "Anderson-Darling" = "ad",
                "Kolmogorov–Smirnov" = "ks",
                "Cramer-Von Mises" = "cvm",
                "DTS" = "dts"
              )
            )
          ),

          shiny::conditionalPanel(
            condition = sprintf('input["%s"] == "Mean"', ns("effect")),
            shiny::checkboxGroupInput(
              inputId = ns("meaneff"),
              label = "Mean Methods",
              choices = c(
                "Parametric ANOVA" = "anova.p",
                "Non-parametric ANOVA" = "anova.np",
                "Permutations (Raw)" = "perm.raw"
              )
            )
          ),

          shiny::conditionalPanel(
            condition = sprintf('input["%s"] == "Variance"', ns("effect")),
            shiny::checkboxGroupInput(
              inputId = ns("vareff"),
              label = "Variance Methods",
              choices = c(
                "Levene" = "Levene",
                "Permutations (MAD)" = "perm.mad",
                "Permutations (GiniMd)" = "perm.ginimd",
                "Permutations (SD)" = "perm.sd"
              )
            )
          ),

          shiny::conditionalPanel(
            condition = sprintf('input["%s"] == "Bimodality"', ns("effect")),
            shiny::checkboxGroupInput(
              inputId = ns("bimode"),
              label = "Bimodality Tests",
              choices = list(
                "Hartigans dip test" = "dip",
                "Mclust" = "mclust",
                "Gaussian mixR" = "GmixR",
                "Weibull mixR" = "WmixR",
                "Bimodality Coefficient" = "mt",
                "Silverman Bandwidth test" = "SI",
                "Hall and York Bandwidth test" = "HY",
                "Cheng and Hall Excess Mass" = "CH",
                "Ameijeiras-Alonso et al. Excess Mass" = "ACR",
                "Fisher and Marron Carmer-von Mises" = "FM"
              )
            )
          ),

          shiny::actionButton(
            ns("analysisButton"),
            "Analyze data"
          )
        )
      ),

      shiny::column(
        width = 9,
        shinydashboard::box(
          width = NULL,
          height = 600,
          title = "Descriptive Plots of Your Data",
          shiny::plotOutput(ns("pplt"))
        )
      ),

      shiny::column(
        width = 9,
        shinydashboard::box(
          width = NULL,
          title = "Results",
          DT::dataTableOutput(ns("resTable")),
          shiny::br(),
          shiny::downloadButton(
            ns("downloadResults"),
            "Download results"
          )
        )
      )
    )
  )
}


mod_analysisModule_server <- function(id) {
  shiny::moduleServer(
    id,
    function(input, output, session) {

      vals <- shiny::reactiveValues(
        tbl = NULL,
        raw_data = NULL,
        upld.file = NULL
      )

      # ------------------------------------------------------------
      # Results table: a single render function reacting to vals$tbl,
      # rather than reassigning output$resTable inside multiple observers.
      # ------------------------------------------------------------
      output$resTable <- DT::renderDataTable({
        if (is.null(vals$tbl) || nrow(vals$tbl) == 0) {
          return(NULL)
        }

        dt <- DT::datatable(
          vals$tbl,
          rownames = FALSE,
          options = list(scrollX = TRUE, pageLength = 10)
        )

        if ("p.value" %in% names(vals$tbl)) {
          dt <- DT::formatSignif(dt, columns = "p.value", digits = 4)
        }
        if ("Stat" %in% names(vals$tbl)) {
          dt <- DT::formatRound(dt, columns = "Stat", digits = 3)
        }

        dt
      })

      # ------------------------------------------------------------
      # Helper: generate a scalable, colorblind-friendly group palette
      # ------------------------------------------------------------
      group_palette <- function(data) {
        groups <- levels(as.factor(data$group))

        cols <- viridisLite::viridis(
          length(groups),
          option = "D",
          begin = 0.10,
          end = 0.90
        )

        stats::setNames(cols, groups)
      }

      # Normalize categorical group values consistently across validation
      # and analysis. Empty/whitespace-only labels are treated as missing.
      normalize_group <- function(x) {
        if (!(is.character(x) || is.factor(x))) {
          return(x)
        }

        x <- trimws(as.character(x))
        x[x == ""] <- NA_character_
        droplevels(as.factor(x))
      }

      # ------------------------------------------------------------
      # Read uploaded CSV without assuming any column names
      # ------------------------------------------------------------
      shiny::observeEvent(input$file_name, {
        vals$tbl <- NULL
        vals$raw_data <- NULL
        vals$upld.file <- NULL

        shiny::req(input$file_name)

        dat <- tryCatch(
          read.csv(
            input$file_name$datapath,
            header = TRUE,
            check.names = FALSE,
            stringsAsFactors = FALSE
          ),
          error = function(e) NULL
        )

        if (is.null(dat)) {
          vals$raw_data <- NULL

          shiny::showNotification(
            "The file could not be read as a CSV.",
            type = "error"
          )

          return()
        }

        if (ncol(dat) < 2) {
          shiny::showNotification(
            "The uploaded file must contain at least two columns.",
            type = "error"
          )

          return()
        }

        if (any(is.na(names(dat))) || any(trimws(names(dat)) == "")) {
          shiny::showNotification(
            "All columns must have non-blank names.",
            type = "error"
          )
          return()
        }

        if (anyDuplicated(names(dat)) > 0) {
          shiny::showNotification(
            "Column names must be unique. Please rename duplicated columns and upload the file again.",
            type = "error"
          )
          return()
        }

        vals$raw_data <- dat
      })

      # ------------------------------------------------------------
      # Populate outcome/group selectors from uploaded column names
      # ------------------------------------------------------------
      output$column_selectors <- shiny::renderUI({
        shiny::req(vals$raw_data)

        cols <- names(vals$raw_data)

        # Default outcome/group to two different columns when possible, so
        # the module doesn't open with both selectors pointing at column 1
        # (which would immediately trigger the "must be different" error).
        default_outcome <- cols[1]
        default_group <- if (length(cols) >= 2) cols[2] else cols[1]

        shiny::tagList(
          shinyWidgets::pickerInput(
            inputId = session$ns("outcome_col"),
            label = "Select outcome variable:",
            choices = cols,
            selected = default_outcome,
            options = list(`live-search` = TRUE)
          ),

          shinyWidgets::pickerInput(
            inputId = session$ns("group_col"),
            label = "Select grouping variable:",
            choices = cols,
            selected = default_group,
            options = list(`live-search` = TRUE)
          )
        )
      })

      # ------------------------------------------------------------
      # Validate selected columns
      # ------------------------------------------------------------
      data_validation <- shiny::reactive({
        shiny::req(vals$raw_data)
        shiny::req(input$outcome_col)
        shiny::req(input$group_col)

        dat <- vals$raw_data
        errors <- character(0)
        warn_msgs <- character(0)

        if (identical(input$outcome_col, input$group_col)) {
          errors <- c(
            errors,
            "The outcome and grouping variables must be different columns."
          )

          return(list(
            valid = FALSE,
            errors = errors,
            warnings = warn_msgs
          ))
        }

        outcome <- dat[[input$outcome_col]]
        group <- dat[[input$group_col]]
        group_clean <- normalize_group(group)

        # Outcome must already be numeric/integer.
        # We check whether a character/factor variable merely looks numeric,
        # but we do not silently coerce it.
        if (!is.numeric(outcome)) {
          suppressWarnings({
            converted <- as.numeric(as.character(outcome))
          })

          nonmissing_original <- !is.na(outcome)
          convertible <- all(!is.na(converted[nonmissing_original]))

          if (convertible && any(nonmissing_original)) {
            errors <- c(
              errors,
              paste0(
                "The outcome variable '",
                input$outcome_col,
                "' is stored as ",
                class(outcome)[1],
                " even though its values appear numeric. ",
                "Please convert this column to numeric in the source dataset and upload it again."
              )
            )
          } else {
            errors <- c(
              errors,
              paste0(
                "The outcome variable '",
                input$outcome_col,
                "' must be numeric. It is currently stored as ",
                class(outcome)[1],
                "."
              )
            )
          }
        }

        if (is.numeric(outcome) && any(!is.finite(outcome[!is.na(outcome)]))) {
          errors <- c(
            errors,
            paste0(
              "The outcome variable '",
              input$outcome_col,
              "' contains infinite values. Please replace or remove them before analysis."
            )
          )
        }

        # Group must be categorical.
        if (!(is.character(group) || is.factor(group))) {
          errors <- c(
            errors,
            paste0(
              "The grouping variable '",
              input$group_col,
              "' must be categorical (character or factor). It is currently stored as ",
              class(group)[1],
              ". Please update this variable in the source dataset and upload it again."
            )
          )
        }

        n_missing_outcome <- sum(is.na(outcome))
        n_missing_group <- sum(is.na(group_clean))

        if (n_missing_outcome > 0 || n_missing_group > 0) {
          warn_msgs <- c(
            warn_msgs,
            paste0(
              n_missing_outcome,
              " missing outcome value(s) and ",
              n_missing_group,
              " missing grouping value(s) will be removed before analysis."
            )
          )
        }

        if (is.character(group) || is.factor(group)) {
          complete <- !is.na(outcome) & !is.na(group_clean)

          if (is.numeric(outcome)) {
            complete <- complete & is.finite(outcome)
          }

          group_complete <- droplevels(group_clean[complete])

          if (sum(complete) == 0 || nlevels(group_complete) == 0) {
            errors <- c(
              errors,
              "No complete outcome/group observations remain for analysis."
            )
          } else {
            group_counts <- table(group_complete)

            if (any(group_counts < 2)) {
              warn_msgs <- c(
                warn_msgs,
                "At least one group contains fewer than two complete observations. Some statistical tests may not be appropriate."
              )
            }

            if (nlevels(group_complete) == 1) {
              warn_msgs <- c(
                warn_msgs,
                "Only one group remains after removing unusable rows; only single-group bimodality analyses will be available."
              )
            }
          }
        }

        list(
          valid = length(errors) == 0,
          errors = errors,
          warnings = warn_msgs
        )
      })

      # ------------------------------------------------------------
      # Display validation feedback in the UI
      # ------------------------------------------------------------
      output$data_validation <- shiny::renderUI({
        shiny::req(input$outcome_col, input$group_col)

        validation <- data_validation()

        if (!validation$valid) {
          shiny::div(
            class = "alert alert-danger",
            shiny::tags$strong("Dataset needs attention"),
            shiny::tags$ul(
              lapply(validation$errors, shiny::tags$li)
            )
          )
        } else if (length(validation$warnings) > 0) {
          shiny::div(
            class = "alert alert-warning",
            shiny::tags$strong("Dataset is usable, with the following note(s):"),
            shiny::tags$ul(
              lapply(validation$warnings, shiny::tags$li)
            )
          )
        } else {
          shiny::div(
            class = "alert alert-success",
            shiny::tags$strong("Dataset is ready for analysis.")
          )
        }
      })

      # ------------------------------------------------------------
      # Standardize the selected columns to group/value internally
      # ------------------------------------------------------------
      analysis_data <- shiny::reactive({
        shiny::req(vals$raw_data)
        shiny::req(input$outcome_col)
        shiny::req(input$group_col)

        validation <- data_validation()
        shiny::req(validation$valid)

        dat <- vals$raw_data

        out <- data.frame(
          group = normalize_group(dat[[input$group_col]]),
          value = dat[[input$outcome_col]],
          stringsAsFactors = FALSE
        )

        keep <- !is.na(out$group) & !is.na(out$value) & is.finite(out$value)
        out <- out[keep, , drop = FALSE]
        out$group <- droplevels(out$group)
        out
      })

      # Tracks whether the *previous* standardized dataset had a single
      # group, so the Effect picker is only reset when this actually
      # changes (rather than every time analysis_data() recomputes, e.g.
      # when the user simply re-picks the same columns).
      was_single_group <- shiny::reactiveVal(NA)

      # Keep the standardized dataset available to existing analysis code.
      shiny::observeEvent(analysis_data(), {
        vals$upld.file <- analysis_data()
        data <- vals$upld.file

        is_single_group <- length(unique(data$group)) < 2

        if (!identical(is_single_group, was_single_group())) {
          if (is_single_group) {
            shinyWidgets::updatePickerInput(
              session = session,
              inputId = "effect",
              label = "Select Effect:",
              choices = "Bimodality",
              selected = "Bimodality"
            )
          } else {
            shinyWidgets::updatePickerInput(
              session = session,
              inputId = "effect",
              label = "Select Effect:",
              choices = c("Mean", "Variance", "Bimodality", "Mean-Variance"),
              selected = "Mean"
            )
          }

          was_single_group(is_single_group)
        }
      })

      # ------------------------------------------------------------
      # Show group selector only when bimodality is selected
      # ------------------------------------------------------------
      output$group_choice_ui <- shiny::renderUI({
        shiny::req(vals$upld.file)

        if (!identical(input$effect, "Bimodality")) {
          return(NULL)
        }

        groups <- levels(vals$upld.file$group)

        shinyWidgets::pickerInput(
          inputId = session$ns("choice"),
          label = "Choose Group",
          choices = groups,
          selected = groups[1]
        )
      })

      # ------------------------------------------------------------
      # Descriptive plots
      # ------------------------------------------------------------
      output$pplt <- shiny::renderPlot({
        shiny::req(vals$upld.file)
        data <- vals$upld.file
        colors <- group_palette(data)

        if (length(unique(data$group)) > 1 && input$effect != "Bimodality") {

          p1 <- ggplot2::ggplot(
            data,
            ggplot2::aes(
              x = group,
              y = value,
              color = group,
              fill = group
            )
          ) +
            ggplot2::scale_color_manual(values = colors) +
            ggplot2::scale_fill_manual(values = colors) +
            ggbeeswarm::geom_quasirandom(
              width = 0.18,
              alpha = 0.70,
              size = 2
            ) +
            ggplot2::geom_boxplot(
              fill = NA,
              outliers = FALSE,
              notch = FALSE,
              width = 0.50,
              linewidth = 0.70
            ) +
            ggplot2::stat_summary(
              fun = mean,
              geom = "point",
              size = 4,
              shape = 18
            ) +
            ggplot2::labs(
              x = input$group_col,
              y = input$outcome_col
            ) +
            ggplot2::theme_classic(base_size = 16) +
            ggplot2::theme(legend.position = "none")

          p2 <- ggplot_descdist.cust(data)

          p3 <- ggplot2::ggplot(
            data,
            ggplot2::aes(x = value, color = group)
          ) +
            ggplot2::scale_color_manual(values = colors) +
            ggplot2::geom_density(linewidth = 1.3) +
            ggplot2::labs(
              x = input$outcome_col,
              y = "Density",
              color = input$group_col
            ) +
            ggplot2::theme_classic(base_size = 16) +
            ggplot2::theme(legend.position = "none")

          p4 <- patchwork::plot_spacer() +
            ggplot_table(data) +
            patchwork::plot_layout(ncol = 1)

          p1 + p2 + p3 + p4 + patchwork::plot_layout(ncol = 2)

        } else {
          shiny::req(input$choice)

          subdata <- data[data$group == input$choice, , drop = FALSE]
          shiny::req(nrow(subdata) > 0)

          color <- unname(colors[as.character(input$choice)])

          p1 <- ggplot2::ggplot(
            data = subdata,
            ggplot2::aes(
              x = group,
              y = value,
              color = group,
              fill = group
            )
          ) +
            ggplot2::scale_color_manual(values = color) +
            ggplot2::scale_fill_manual(values = color) +
            ggplot2::geom_boxplot(
              width = 0.15,
              fill = "white",
              outlier.shape = 17,
              notch = FALSE
            ) +
            ggdist::stat_halfeye(
              color = NA,
              position = ggplot2::position_nudge(x = 0.15),
              trim = FALSE,
              alpha = 0.75,
              width = 0.67
            ) +
            gghalves::geom_half_point(
              side = "l",
              range_scale = 0.25,
              alpha = 0.50,
              size = 2,
              position = ggplot2::position_nudge(x = -0.15)
            ) +
            ggplot2::theme_classic(base_size = 16) +
            ggplot2::theme(
              legend.text = ggplot2::element_text(size = 10),
              strip.background = ggplot2::element_blank(),
              axis.text.x = ggplot2::element_blank(),
              axis.ticks.x = ggplot2::element_blank(),
              legend.title = ggplot2::element_blank(),
              axis.line.x = ggplot2::element_blank(),
              legend.position = "none"
            ) +
            ggplot2::xlab("") +
            ggplot2::ylab("") +
            ggplot2::ggtitle(paste0("Raincloud plot for ", input$choice))

          value_range <- range(subdata$value, na.rm = TRUE)
          value_span <- diff(value_range)
          if (!is.finite(value_span) || value_span == 0) {
            value_span <- max(abs(value_range), 1)
          }
          annotation_y <- value_range[2] + 0.10 * value_span

          p1 <- p1 +
            ggplot2::theme(
              legend.text = ggplot2::element_text(size = 10),
              strip.background = ggplot2::element_blank(),
              axis.text.y = ggplot2::element_blank(),
              axis.ticks.y = ggplot2::element_blank(),
              legend.title = ggplot2::element_blank(),
              axis.line.y = ggplot2::element_blank(),
              legend.position = "none"
            ) +
            ggplot2::ylab("") +
            ggplot2::xlab("") +
            ggplot2::coord_flip(clip = "off") +
            ggplot2::annotate(
              geom = "text",
              x = 1.65,
              y = annotation_y,
              label = paste0("Mean = ", round(mean(subdata$value, na.rm = TRUE), 2)),
              color = color
            ) +
            ggplot2::annotate(
              geom = "text",
              x = 1.50,
              y = annotation_y,
              label = paste0("SD = ", round(stats::sd(subdata$value, na.rm = TRUE), 2)),
              color = color
            ) +
            ggplot2::annotate(
              geom = "text",
              x = 1.15,
              y = annotation_y,
              label = paste0("Median = ", round(stats::median(subdata$value, na.rm = TRUE), 2)),
              color = color
            ) +
            ggplot2::annotate(
              geom = "text",
              x = 1.00,
              y = annotation_y,
              label = paste0("MAD = ", round(stats::mad(subdata$value, na.rm = TRUE), 2)),
              color = color
            ) +
            ggplot2::annotate(
              geom = "text",
              x = 0.75,
              y = annotation_y,
              label = paste0("n = ", sum(!is.na(subdata$value))),
              color = color
            ) +
            ggplot2::annotate(
              geom = "text",
              x = 0.60,
              y = annotation_y,
              label = paste0(
                "GiniMD = ",
                round(Hmisc::GiniMd(subdata$value, na.rm = TRUE), 2)
              ),
              color = color
            )

          p2 <- ggplot_mixfit_desc(subdata$value, "normal", color) +
            ggplot_mixfit_desc(subdata$value, "lnorm", color) +
            ggplot_mixfit_desc(subdata$value, "weibull", color) +
            ggplot_mixfit_desc(subdata$value, "gamma", color)

          p2 <- p2 +
            patchwork::plot_layout(ncol = 2) +
            patchwork::plot_annotation(
              title = "Best fits under different distributional assumptions",
              caption = paste(
                "Note that none of these plots gives an overall best fit.",
                "You must determine this yourself.\nMean (SD)"
              )
            )

          cowplot::plot_grid(
            p1 + ggplot2::theme(
              plot.margin = grid::unit(c(1, 2, 0, 1), "cm")
            ),
            p2 + ggplot2::theme(
              plot.margin = grid::unit(c(0, 0, 0, 0), "cm")
            ),
            ncol = 1,
            scale = c(0.9, 0.8),
            rel_heights = c(0.6, 1)
          )
        }
      }, height = 550)

      # ------------------------------------------------------------
      # Return only methods belonging to the active effect category.
      # Hidden conditionalPanel inputs retain their previous values, so
      # concatenating all checkbox inputs can accidentally rerun old tests.
      # ------------------------------------------------------------
      selected_tests <- shiny::reactive({
        switch(
          input$effect,
          "Mean" = input$meaneff,
          "Variance" = input$vareff,
          "Mean-Variance" = input$meanvar,
          "Bimodality" = input$bimode,
          NULL
        )
      })

      # ------------------------------------------------------------
      # Run analysis only after the uploaded data pass validation
      # ------------------------------------------------------------
      shiny::observeEvent(input$analysisButton, {
        shiny::req(vals$raw_data)
        shiny::req(input$outcome_col)
        shiny::req(input$group_col)

        validation <- data_validation()

        if (!validation$valid) {
          shiny::showNotification(
            "Please correct the dataset issues before running the analysis.",
            type = "error"
          )
          return()
        }

        vals$upld.file <- analysis_data()
        tests <- selected_tests()

        if (length(tests) == 0) {
          shiny::showNotification(
            "Please select at least one analysis method before running the analysis.",
            type = "warning"
          )
          return()
        }

        if (
          length(unique(vals$upld.file$group)) > 1 &&
          input$effect != "Bimodality"
        ) {
          groups_analyzed <- levels(vals$upld.file$group)
          comp <- if (length(groups_analyzed) == 2) {
            paste(groups_analyzed, collapse = " - ")
          } else {
            paste0("Overall (", paste(groups_analyzed, collapse = ", "), ")")
          }

          vals$tbl <- rbind(
            vals$tbl,
            data.frame(
              Group = comp,
              bifurcatoR_Analysis(
                data = vals$upld.file,
                tests,
                input$nboot,
                input$alpha
              )
            )
          )
        } else {
          shiny::req(input$choice)

          vals$tbl <- rbind(
            vals$tbl,
            data.frame(
              Group = input$choice,
              bifurcatoR_Analysis(
                data = vals$upld.file[
                  vals$upld.file$group == input$choice,
                  ,
                  drop = FALSE
                ],
                tests,
                input$nboot,
                input$alpha
              )
            )
          )
        }

        if (nrow(vals$tbl) > 0) {
          # Keep the most recent result when a test is rerun. Using columns
          # directly avoids paste-based key collisions.
          key_cols <- intersect(c("Group", "Test", "nboot"), names(vals$tbl))
          if (length(key_cols) > 0) {
            duplicate_key <- duplicated(vals$tbl[key_cols], fromLast = TRUE)
            vals$tbl <- vals$tbl[!duplicate_key, , drop = FALSE]
          }
        }

        rownames(vals$tbl) <- NULL
      })

      output$downloadResults <- shiny::downloadHandler(
        filename = function() {
          paste0("analysis_results_", Sys.Date(), ".csv")
        },
        content = function(file) {
          shiny::req(vals$tbl)
          utils::write.csv(vals$tbl, file, row.names = FALSE)
        }
      )
    }
  )
}


## To be copied in the UI
# mod_analysisModule_ui("bimodalityModule_1")

## To be copied in the server
# mod_analysisModule_server("bimodalityModule_1")
