#' Check whether a date range is chronologically valid
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()] to check that the end date of a
#' requested time range is not earlier than the start date.
#' @param date_from A `Date` (or a `character`/value coercible to `Date`).
#' The start of the requested time range.
#' @param date_to A `Date` (or a `character`/value coercible to `Date`).
#' The end of the requested time range.
#' @return A single `logical` value: `TRUE` if `date_to` is on or after
#' `date_from`, `FALSE` otherwise.
#' @noRd
.wisp_valid_date_range <- function(date_from, date_to) {
  !(as.Date(date_to) < as.Date(date_from))
}

#' Check whether an hour range is valid
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()] to check that the end hour is
#' later than the start hour (the same time window is requested for each day).
#' @param hour_from A `character` string in `"HH:MM"` format.
#' @param hour_to A `character` string in `"HH:MM"` format.
#' @return A single `logical` value: `TRUE` if `hour_to` is later than
#' `hour_from`, `FALSE` otherwise.
#' @noRd
.wisp_valid_hour_range <- function(hour_from, hour_to) {
  .wisp_minutes(hour_to) > .wisp_minutes(hour_from)
}

#' Build a WISP API time-range string from a date and an hour
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()] to combine a date and an hour
#' selected in the Shiny UI into the timestamp format expected by
#' [wisp_get_reflectance_multi_data()].
#' @param date A `Date` (or a `character`/value coercible to `character`).
#' @param hour A `character` string in `"HH:00"` format (e.g. `"09:00"`).
#' @return A single `character` string in the form `"YYYY-MM-DDTHH:00"`.
#' @noRd
.wisp_build_time_range <- function(date, hour) {
  paste0(date, "T", hour)
}

#' Build the CSV download filename for the Shiny app
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()] to name the file produced by the
#' "Download CSV" button, based on the station and dates selected and on
#' whether QC and/or SR were applied.
#' @param station A `character` vector. The selected WISP station name(s);
#' several names are joined with `"_"`.
#' @param date_from A `Date` (or a `character`/value coercible to
#' `character`). Start date of the export.
#' @param date_to A `Date` (or a `character`/value coercible to
#' `character`). End date of the export.
#' @param do_sr A `logical`. Whether Sky-glint Removal was applied.
#' @param do_qc A `logical`. Whether Quality Control was applied.
#' @param include_radiometry A `logical`. Whether the irradiance and radiances
#' were downloaded too (`"_radiometry"` is added to the name).
#' @return A single `character` string with the CSV filename. The dates are
#' written as `YYYYMMDD`, like the CSV files written by the other functions
#' (only one date if `date_from` and `date_to` are the same day), e.g.
#' `"wisp_reflectance_WISPstation012_20240901_qc.csv"` or
#' `"wisp_reflectance_WISPstation012_20240901_20240930_qc_radiometry.csv"`.
#' @noRd
.wisp_build_download_filename <- function(station, date_from, date_to, do_sr, do_qc,
                                          include_radiometry = FALSE) {
  suffix <- if (isTRUE(do_sr)) "sr" else if (isTRUE(do_qc)) "qc" else "raw"
  if (isTRUE(include_radiometry)) suffix <- paste0(suffix, "_radiometry")
  dates <- format(as.Date(c(date_from, date_to)), "%Y%m%d")
  date_label <- if (identical(dates[1], dates[2])) dates[1] else paste(dates, collapse = "_")
  paste0(
    "wisp_reflectance_",
    paste(station, collapse = "_"), "_",
    date_label, "_",
    suffix,
    ".csv"
  )
}

#' Build the argument list for wisp_plot_comparison() from selected datasets
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()] to translate the datasets
#' selected by the user ("WISPstation native", "After QC", "After SR") into
#' the `raw_data`/`qc_data`/`sr_data` arguments expected by
#' [wisp_plot_comparison()]. Only datasets that are both selected and
#' actually available (non-`NULL`) are included, each kept in its own named
#' slot so that [wisp_plot_comparison()] can build a title that correctly
#' reflects which datasets are shown (e.g. `"Reflectance: QC"` when only QC
#' is selected, not mislabelled as WISPstation native).
#' @param raw_data A `tibble` (or `NULL`) with the WISPstation native data.
#' @param qc_data A `tibble` (or `NULL`) with the data after QC.
#' @param sr_data A `tibble` (or `NULL`) with the data after SR.
#' @param selected A `character` vector with any of `"raw"`, `"qc"`, `"sr"`:
#' the datasets the user asked to display.
#' @return A named `list` with zero to three elements among `raw_data`,
#' `qc_data`, `sr_data`, ready to be passed to [wisp_plot_comparison()] via
#' `do.call()`. Returns an empty `list()` if nothing is both selected and
#' available.
#' @noRd
.wisp_build_comparison_args <- function(raw_data, qc_data, sr_data, selected) {
  args <- list()
  if ("raw" %in% selected && !is.null(raw_data)) args$raw_data <- raw_data
  if ("qc"  %in% selected && !is.null(qc_data))  args$qc_data  <- qc_data
  if ("sr"  %in% selected && !is.null(sr_data))  args$sr_data  <- sr_data
  args
}

#' Parameters of wisp_trend_plot() available in a dataset
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()] to offer only the parameters that
#' are present (and not all `NA`) in the dataset selected for the time trend.
#' @param data A `tibble` (or `NULL`).
#' @return A `character` vector with the names accepted by the `params`
#' argument of [wisp_trend_plot()].
#' @noRd
.wisp_available_trend_params <- function(data) {
  if (is.null(data) || nrow(data) == 0) return(character(0))
  keep <- vapply(.wisp_trend_params, function(col) {
    col %in% names(data) && !all(is.na(as.numeric(data[[col]])))
  }, logical(1))
  names(.wisp_trend_params)[keep]
}

#' Default aggregation of the time trend
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()]: `"none"` for data of a single day,
#' `"daily_mean"` for data of more days.
#' @param data A `tibble` with the column `measurement.date` (or `NULL`).
#' @return A `character`: `"none"` or `"daily_mean"`.
#' @noRd
.wisp_default_aggregate <- function(data) {
  if (is.null(data) || !"measurement.date" %in% names(data)) return("none")
  n_days <- length(unique(stats::na.omit(as.Date(lubridate::as_datetime(data$measurement.date)))))
  if (n_days > 1) "daily_mean" else "none"
}

#' Default dataset of the time trend
#' @description `r lifecycle::badge("experimental")`
#' Internal helper used by [wisp_runApp()]: the furthest processed dataset
#' available (SR > QC > WISPstation native).
#' @param pd A `list` with the elements `raw`, `qc` and `sr` (or `NULL`).
#' @return `"sr"`, `"qc"`, `"raw"`, or `NULL` if no dataset is available.
#' @noRd
.wisp_default_trend_dataset <- function(pd) {
  for (dataset in c("sr", "qc", "raw")) {
    if (!is.null(pd[[dataset]]) && nrow(pd[[dataset]]) > 0) return(dataset)
  }
  NULL
}

#' Run shiny app for get and visualize WISP data
#' @description `r lifecycle::badge("experimental")`
#' This function runs the Shiny app for querying and visualizing data from one
#' or more WISP stations (several stations can be selected at once, e.g. when a
#' WISPstation changed its ID over time). The spectral signatures are shown in
#' the "Spectral signatures" tab ([wisp_plot_comparison()]) and the temporal
#' trend of the parameters in the "Time trend" tab ([wisp_trend_plot()]).
#' The irradiance and radiances of the WISPstation (\eqn{E_s}, \eqn{L_u},
#' \eqn{L_{sky}}) can be downloaded too (option "Also download irradiance and
#' radiances", off by default): they are added to the CSV file, while QC, SR
#' and plots use the reflectance computed by Water Insight (see the argument
#' `include_radiometry` of [wisp_get_reflectance_data()]).
#'
#' The app can also be opened directly from RStudio: open the file
#' `R/wisp_runApp.R` of the package source and click "Source" (or run all its
#' lines); the package is loaded from the source folder and the app is launched.
#' @author Alessandro Oggioni, phD <alessandro.oggioni@cnr.it>
#' @param stations A `character vector` of the station names that can be selected.
#' @param ... Other parameters passed to `shiny::runApp` (e.g. `launch.browser`,
#' `port`, `host`).
#' @return No return value, called for side effects to launch the interactive Shiny application.
#' @import shiny
#' @importFrom plotly plotlyOutput renderPlotly
#' @importFrom shinyjs useShinyjs enable disable alert
#' @importFrom readr write_csv
#' @export
#' @keywords internal
#' @examples
#' if (interactive()) {
#'   # Launch the Shiny application
#'   wisp_runApp(launch.browser = TRUE)
#' }
wisp_runApp <- function(
    stations = c("WISPstation012", "WISPstation013"),
    ...
) {
  
  app <- shinyApp(
    
    ui = fluidPage(
      useShinyjs(),
      
      titlePanel("WISP station reflectance data"),
      
      sidebarLayout(
        sidebarPanel(
          
          selectInput(
            "station", "Select station(s):",
            choices = stations, selected = stations[1], multiple = TRUE
          ),
          
          dateInput("date_from", "Start date:", value = Sys.Date()),
          dateInput("date_to",   "End date:",   value = Sys.Date()),
          
          fluidRow(
            column(
              6,
              selectInput(
                "hour_from", "From (UTC):",
                choices = sprintf("%02d:00", 0:23),
                selected = "09:00"
              )
            ),
            column(
              6,
              selectInput(
                "hour_to", "To (UTC):",
                choices = sprintf("%02d:00", 0:23),
                selected = "17:00"
              )
            )
          ),
          
          hr(),

          checkboxInput(
            "include_radiometry",
            "Also download irradiance and radiances (Ed, Lu, Lsky)",
            FALSE
          ),
          helpText(
            "Added to the CSV file for information only: QC, SR and plots",
            "use the reflectance computed by Water Insight."
          ),

          hr(),

          checkboxInput("do_qc", "Apply Quality Control (QC)", TRUE),
          actionButton("qc_options_btn", "QC options"),
          
          checkboxInput("do_sr", "Apply Sky-glint Removal (SR, requires QC)", TRUE),
          actionButton("sr_options_btn", "SR options"),
          
          hr(),
          
          checkboxGroupInput(
            "compare_datasets", "Datasets to display:",
            choices = c(
              "WISPstation native" = "raw",
              "After QC"           = "qc",
              "After SR"           = "sr"
            ),
            selected = c("raw", "qc", "sr")
          ),
          
          hr(),
          
          actionButton("get_data_btn", "Get Reflectance Data"),
          downloadButton("download_csv", "Download CSV"),
          
          hr(),
          actionButton("logout_btn", "Change credentials")
        ),
        
        mainPanel(
          tabsetPanel(
            id = "main_tabs",
            tabPanel(
              "Spectral signatures",
              plotlyOutput("plot", height = "520px")
            ),
            tabPanel(
              "Time trend",
              br(),
              fluidRow(
                column(
                  3,
                  selectInput(
                    "trend_dataset", "Dataset:",
                    choices = c(
                      "WISPstation native" = "raw",
                      "After QC"           = "qc",
                      "After SR"           = "sr"
                    ),
                    selected = "sr"
                  )
                ),
                column(
                  4,
                  selectInput(
                    "trend_params", "Parameters:",
                    choices = names(.wisp_trend_params),
                    selected = c("TSM", "Chla"),
                    multiple = TRUE
                  )
                ),
                column(
                  3,
                  selectInput(
                    "trend_aggregate", "Aggregation:",
                    choices = c(
                      "None (single day)" = "none",
                      "Daily mean"        = "daily_mean",
                      "Daily median"      = "daily_median"
                    )
                  )
                ),
                column(
                  2,
                  checkboxInput("trend_merge", "Merge parameters with the same units", FALSE)
                )
              ),
              plotlyOutput("trend_plot", height = "650px")
            )
          ),
          hr(),
          verbatimTextOutput("messages")
        )
      )
    ),
    
    server = function(input, output, session) {
      
      # -------------------------
      # Credentials
      # -------------------------
      creds <- reactiveValues(userid = NULL, pwd = NULL, logged = FALSE)
      
      shinyjs::disable("get_data_btn")
      shinyjs::disable("download_csv")
      
      show_login <- function() {
        showModal(
          modalDialog(
            title = "WISP login required",
            textInput("userid_input", "User ID"),
            passwordInput("pwd_input", "Password"),
            footer = actionButton("login_btn", "Login"),
            easyClose = FALSE
          )
        )
      }
      
      observe({
        if (!creds$logged) show_login()
      })
      
      observeEvent(input$login_btn, {
        req(input$userid_input, input$pwd_input)
        creds$userid <- input$userid_input
        creds$pwd    <- input$pwd_input
        creds$logged <- TRUE
        removeModal()
        shinyjs::enable("get_data_btn")
        shinyjs::enable("download_csv")
        user_message("Successfully authenticated.")
      })
      
      observeEvent(input$logout_btn, {
        creds$userid <- NULL
        creds$pwd    <- NULL
        creds$logged <- FALSE
        shinyjs::disable("get_data_btn")
        shinyjs::disable("download_csv")
        user_message("Credentials cleared. Please login again.")
      })
      
      # -------------------------
      # Messages
      # -------------------------
      user_message <- reactiveVal("")

      # -------------------------
      # SR is applied on QC data only: it is available only if QC is selected
      # -------------------------
      observeEvent(input$do_qc, {
        if (isTRUE(input$do_qc)) {
          shinyjs::enable("do_sr")
          shinyjs::enable("sr_options_btn")
        } else {
          updateCheckboxInput(session, "do_sr", value = FALSE)
          shinyjs::disable("do_sr")
          shinyjs::disable("sr_options_btn")
        }
      })

      # -------------------------
      # QC OPTIONS (preset)
      # -------------------------
      qc_opts <- reactiveValues(
        maxPeak        = 0.05,
        maxPeak_blue   = 0.02,
        qa_threshold   = 0.5,
        qwip_threshold = 0.2,
        calc_scatt     = TRUE,
        calc_SPM       = TRUE,
        calc_TUR       = TRUE,
        calc_TSS       = TRUE,
        calc_gons      = TRUE,
        calc_gons740   = TRUE,
        calc_NDCI      = TRUE,
        calc_mishra    = TRUE,
        calc_dom_wave  = TRUE,
        calc_OWT       = TRUE
      )
      
      # -------------------------
      # SR OPTIONS (preset)
      # -------------------------
      sr_opts <- reactiveValues(
        calc_scatt    = TRUE,
        calc_SPM      = TRUE,
        calc_TUR      = TRUE,
        calc_TSS      = TRUE,
        calc_gons     = TRUE,
        calc_gons740  = TRUE,
        calc_NDCI     = TRUE,
        calc_mishra   = TRUE,
        calc_dom_wave = TRUE,
        calc_OWT      = TRUE
      )
      
      # -------------------------
      # QC OPTIONS POPUP
      # -------------------------
      observeEvent(input$qc_options_btn, {
        showModal(
          modalDialog(
            title = "QC options",
            
            sliderInput("qc_maxPeak", "maxPeak",
                        min = 0.01, max = 0.1, step = 0.005,
                        value = qc_opts$maxPeak),
            
            sliderInput("qc_maxPeak_blue", "maxPeak (blue)",
                        min = 0.005, max = 0.05, step = 0.0025,
                        value = qc_opts$maxPeak_blue),
            
            sliderInput("qc_qa_threshold", "QA threshold",
                        min = 0.1, max = 1, step = 0.05,
                        value = qc_opts$qa_threshold),
            
            sliderInput("qc_qwip_threshold", "QWIP threshold",
                        min = 0.05, max = 0.5, step = 0.05,
                        value = qc_opts$qwip_threshold),
            
            hr(),
            
            checkboxInput("qc_calc_scatt", "calc_scatt", qc_opts$calc_scatt),
            checkboxInput("qc_calc_SPM", "calc_SPM", qc_opts$calc_SPM),
            checkboxInput("qc_calc_TUR", "calc_TUR", qc_opts$calc_TUR),
            checkboxInput("qc_calc_TSS", "calc_TSS", qc_opts$calc_TSS),
            checkboxInput("qc_calc_gons", "calc_gons", qc_opts$calc_gons),
            checkboxInput("qc_calc_gons740", "calc_gons740", qc_opts$calc_gons740),
            checkboxInput("qc_calc_NDCI", "calc_NDCI", qc_opts$calc_NDCI),
            checkboxInput("qc_calc_mishra", "calc_mishra", qc_opts$calc_mishra),
            checkboxInput("qc_calc_dom_wave", "calc_dom_wave", qc_opts$calc_dom_wave),
            checkboxInput("qc_calc_OWT", "calc_OWT", qc_opts$calc_OWT),
            
            footer = tagList(
              modalButton("Cancel"),
              actionButton("save_qc_opts", "Save")
            )
          )
        )
      })
      
      observeEvent(input$save_qc_opts, {
        qc_opts$maxPeak        <- input$qc_maxPeak
        qc_opts$maxPeak_blue   <- input$qc_maxPeak_blue
        qc_opts$qa_threshold   <- input$qc_qa_threshold
        qc_opts$qwip_threshold <- input$qc_qwip_threshold
        
        qc_opts$calc_scatt     <- input$qc_calc_scatt
        qc_opts$calc_SPM       <- input$qc_calc_SPM
        qc_opts$calc_TUR       <- input$qc_calc_TUR
        qc_opts$calc_TSS       <- input$qc_calc_TSS
        qc_opts$calc_gons      <- input$qc_calc_gons
        qc_opts$calc_gons740   <- input$qc_calc_gons740
        qc_opts$calc_NDCI      <- input$qc_calc_NDCI
        qc_opts$calc_mishra    <- input$qc_calc_mishra
        qc_opts$calc_dom_wave  <- input$qc_calc_dom_wave
        qc_opts$calc_OWT       <- input$qc_calc_OWT
        
        removeModal()
      })
      
      # -------------------------
      # SR OPTIONS POPUP
      # -------------------------
      observeEvent(input$sr_options_btn, {
        showModal(
          modalDialog(
            title = "SR options",
            
            checkboxInput("sr_calc_scatt", "calc_scatt", sr_opts$calc_scatt),
            checkboxInput("sr_calc_SPM", "calc_SPM", sr_opts$calc_SPM),
            checkboxInput("sr_calc_TUR", "calc_TUR", sr_opts$calc_TUR),
            checkboxInput("sr_calc_TSS", "calc_TSS", sr_opts$calc_TSS),
            checkboxInput("sr_calc_gons", "calc_gons", sr_opts$calc_gons),
            checkboxInput("sr_calc_gons740", "calc_gons740", sr_opts$calc_gons740),
            checkboxInput("sr_calc_NDCI", "calc_NDCI", sr_opts$calc_NDCI),
            checkboxInput("sr_calc_mishra", "calc_mishra", sr_opts$calc_mishra),
            checkboxInput("sr_calc_dom_wave", "calc_dom_wave", sr_opts$calc_dom_wave),
            checkboxInput("sr_calc_OWT", "calc_OWT", sr_opts$calc_OWT),
            
            footer = tagList(
              modalButton("Cancel"),
              actionButton("save_sr_opts", "Save")
            )
          )
        )
      })
      
      observeEvent(input$save_sr_opts, {
        sr_opts$calc_scatt   <- input$sr_calc_scatt
        sr_opts$calc_SPM     <- input$sr_calc_SPM
        sr_opts$calc_TUR     <- input$sr_calc_TUR
        sr_opts$calc_TSS     <- input$sr_calc_TSS
        sr_opts$calc_gons    <- input$sr_calc_gons
        sr_opts$calc_gons740 <- input$sr_calc_gons740
        sr_opts$calc_NDCI    <- input$sr_calc_NDCI
        sr_opts$calc_mishra  <- input$sr_calc_mishra
        sr_opts$calc_dom_wave <- input$sr_calc_dom_wave
        sr_opts$calc_OWT      <- input$sr_calc_OWT
        
        removeModal()
      })
      
      pipeline_data <- eventReactive(input$get_data_btn, {
        
        req(creds$logged)
        user_message("")
        
        if (!.wisp_valid_date_range(input$date_from, input$date_to)) {
          shinyjs::alert("End date cannot be earlier than start date.")
          return(list(raw = NULL, qc = NULL, sr = NULL))
        }

        if (length(input$station) == 0) {
          shinyjs::alert("Select at least one station.")
          return(list(raw = NULL, qc = NULL, sr = NULL))
        }

        if (!.wisp_valid_hour_range(input$hour_from, input$hour_to)) {
          shinyjs::alert("The end hour must be later than the start hour.")
          return(list(raw = NULL, qc = NULL, sr = NULL))
        }

        time_from <- .wisp_build_time_range(input$date_from, input$hour_from)
        time_to   <- .wisp_build_time_range(input$date_to,   input$hour_to)
        
        # -------------------------
        # RAW
        # -------------------------
        raw_data <- withCallingHandlers(
          WISP.data::wisp_get_reflectance_multi_data(
            version   = "1.0",
            time_from = time_from,
            time_to   = time_to,
            station   = input$station,
            userid    = creds$userid,
            pwd       = creds$pwd,
            include_radiometry = isTRUE(input$include_radiometry)
          ),
          message = function(m) {
            user_message(paste(user_message(), m$message, sep = "\n"))
            invokeRestart("muffleMessage")
          }
        )
        
        if (is.null(raw_data) || nrow(raw_data) == 0) {
          return(list(raw = NULL, qc = NULL, sr = NULL))
        }
        
        qc_data <- NULL
        sr_data <- NULL
        
        # -------------------------
        # QC (ISOLATED)
        # -------------------------
        if (input$do_qc) {
          
          qc <- isolate(qc_opts)
          
          qc_data <- withCallingHandlers(
            WISP.data::wisp_qc_reflectance_data(
              data           = raw_data,
              maxPeak        = qc$maxPeak,
              maxPeak_blue   = qc$maxPeak_blue,
              qa_threshold   = qc$qa_threshold,
              qwip_threshold = qc$qwip_threshold,
              calc_scatt     = qc$calc_scatt,
              calc_SPM       = qc$calc_SPM,
              calc_TUR       = qc$calc_TUR,
              calc_TSS       = qc$calc_TSS,
              calc_gons      = qc$calc_gons,
              calc_gons740   = qc$calc_gons740,
              calc_NDCI      = qc$calc_NDCI,
              calc_mishra    = qc$calc_mishra,
              calc_dom_wave  = qc$calc_dom_wave,
              calc_OWT       = qc$calc_OWT
            ),
            message = function(m) {
              user_message(paste(user_message(), m$message, sep = "\n"))
              invokeRestart("muffleMessage")
            }
          )
          
          if (is.null(qc_data) || nrow(qc_data) == 0) {
            shinyjs::alert("QC removed all spectral signatures.")
            return(list(raw = raw_data, qc = NULL, sr = NULL))
          }
        }
        
        # -------------------------
        # SR (ISOLATED)
        # -------------------------
        # SR is applied on the QC data (wisp_sr_reflectance_data() requires them)
        if (isTRUE(input$do_sr) && !is.null(qc_data)) {

          sr <- isolate(sr_opts)

          sr_data <- withCallingHandlers(
            WISP.data::wisp_sr_reflectance_data(
              qc_data      = qc_data,
              calc_scatt   = sr$calc_scatt,
              calc_SPM     = sr$calc_SPM,
              calc_TUR     = sr$calc_TUR,
              calc_TSS     = sr$calc_TSS,
              calc_gons    = sr$calc_gons,
              calc_gons740 = sr$calc_gons740,
              calc_NDCI    = sr$calc_NDCI,
              calc_mishra  = sr$calc_mishra,
              calc_dom_wave = sr$calc_dom_wave,
              calc_OWT      = sr$calc_OWT
            ),
            message = function(m) {
              user_message(paste(user_message(), m$message, sep = "\n"))
              invokeRestart("muffleMessage")
            }
          )
        }
        
        list(raw = raw_data, qc = qc_data, sr = sr_data)
      })
      
      # -------------------------
      # Final dataset (used for CSV download): the furthest processed
      # dataset available (SR > QC > RAW), same semantics as before this
      # was split into pipeline_data().
      # -------------------------
      final_data <- reactive({
        pd <- pipeline_data()
        if (!is.null(pd$sr)) pd$sr else if (!is.null(pd$qc)) pd$qc else pd$raw
      })
      
      # -------------------------
      # Plot (Raw vs QC vs SR comparison)
      # -------------------------
      output$plot <- renderPlotly({
        pd <- pipeline_data()
        req(pd)
        
        args <- .wisp_build_comparison_args(pd$raw, pd$qc, pd$sr, input$compare_datasets)
        validate(need(
          length(args) > 0,
          "Select at least one dataset to display (WISPstation native, After QC, or After SR)."
        ))
        
        do.call(WISP.data::wisp_plot_comparison, args)
      })

      # -------------------------
      # Time trend
      # -------------------------
      # after each request: default dataset, parameters and aggregation
      observeEvent(pipeline_data(), {
        pd <- pipeline_data()
        dataset <- .wisp_default_trend_dataset(pd)
        if (is.null(dataset)) return()
        data <- pd[[dataset]]
        available <- .wisp_available_trend_params(data)
        selected <- intersect(isolate(input$trend_params), available)
        if (length(selected) == 0) selected <- utils::head(available, 2)
        updateSelectInput(session, "trend_dataset", selected = dataset)
        updateSelectInput(session, "trend_params", choices = available, selected = selected)
        updateSelectInput(session, "trend_aggregate", selected = .wisp_default_aggregate(data))
      })

      # parameters available in the selected dataset
      observeEvent(input$trend_dataset, {
        pd <- pipeline_data()
        data <- pd[[input$trend_dataset]]
        if (is.null(data)) return()
        available <- .wisp_available_trend_params(data)
        selected <- intersect(isolate(input$trend_params), available)
        if (length(selected) == 0) selected <- utils::head(available, 2)
        updateSelectInput(session, "trend_params", choices = available, selected = selected)
      }, ignoreInit = TRUE)

      output$trend_plot <- renderPlotly({
        pd <- pipeline_data()
        req(pd)
        data <- pd[[input$trend_dataset]]
        validate(need(
          !is.null(data) && nrow(data) > 0,
          "The selected dataset is not available: get the data (and apply QC/SR if needed) first."
        ))
        validate(need(length(input$trend_params) > 0, "Select at least one parameter."))

        fig <- tryCatch(
          suppressMessages(suppressWarnings(
            WISP.data::wisp_trend_plot(
              data       = data,
              params     = input$trend_params,
              aggregate  = input$trend_aggregate,
              merge_plot = isTRUE(input$trend_merge)
            )
          )),
          error = function(e) e
        )
        validate(need(!inherits(fig, "error"), if (inherits(fig, "error")) conditionMessage(fig)))
        fig
      })
      
      # -------------------------
      # Messages
      # -------------------------
      output$messages <- renderText({
        user_message()
      })
      
      # -------------------------
      # Download CSV
      # -------------------------
      output$download_csv <- downloadHandler(
        filename = function() {
          .wisp_build_download_filename(
            station   = input$station,
            date_from = input$date_from,
            date_to   = input$date_to,
            do_sr     = input$do_sr,
            do_qc     = input$do_qc,
            include_radiometry = input$include_radiometry
          )
        },
        content = function(file) {
          fd <- final_data()
          req(fd, nrow(fd) > 0)
          readr::write_csv(fd, file)
        }
      )
    }
  )
  
  shiny::runApp(app, ...)
}

# Launch the app when this file is sourced or run directly, e.g. with the
# "Source" button of RStudio. Nothing happens when the file is loaded as part
# of the package, because the code is then evaluated in the package namespace.
if (interactive() && identical(topenv(), globalenv())) {
  local({
    # path of this file: from source() or from the RStudio editor
    this_file <- tryCatch(sys.frame(1)$ofile, error = function(e) NULL)
    if (is.null(this_file) && requireNamespace("rstudioapi", quietly = TRUE) &&
        rstudioapi::isAvailable()) {
      this_file <- rstudioapi::getSourceEditorContext()$path
    }
    pkg_dir <- if (length(this_file) == 1 && nzchar(this_file)) {
      dirname(dirname(normalizePath(this_file)))
    } else {
      NULL
    }
    # the package source folder is loaded, otherwise the installed package is used
    if (!is.null(pkg_dir) && file.exists(file.path(pkg_dir, "DESCRIPTION")) &&
        requireNamespace("pkgload", quietly = TRUE)) {
      pkgload::load_all(pkg_dir, quiet = TRUE)
    } else if (!requireNamespace("WISP.data", quietly = TRUE)) {
      stop("To run the app from this file install the 'WISP.data' or the 'pkgload' package.")
    }
    WISP.data::wisp_runApp()
  })
}
