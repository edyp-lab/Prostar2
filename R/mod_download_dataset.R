#' @title dl
#'
#' @description  A shiny Module.
#'
#'
#' @param id internal
#' @param dataIn internal
#' @param extension Available values are `csv` (default), `qf` and `Excel`.
#' @param filename internal
#' @param excel.style xxx
#' @param remoteReset A `logical(1)` which acts as a remote command to reset
#' the module to its default values. Default is FALSE.
#' @param is.enabled xxx
#'
#' @return NA
#'
#' @name download_dataset
#' @examples
#' if (interactive()){
#' data(Exp1_R25_prot, package = "DaparToolshedData")
#' shiny::runApp(download_dataset(Exp1_R25_prot))
#' 
#' shiny::runApp(download_dataset())
#' }
#' 
#' @importFrom QFeatures addAssay removeAssay
#' @import DaparToolshed
#' @importFrom MagellanNTK Get_Code_Declare_widgets Get_Code_for_ObserveEvent_widgets Get_Code_for_rv_reactiveValues Get_Code_Declare_rv_custom Get_Code_for_dataOut format_DT_server Timestamp toggleWidget
#'
NULL


#' @importFrom shiny NS tagList actionLink fluidRow column uiOutput hr reactive
#' @importFrom DaparToolshed writeExcel
#'
#' @rdname download_dataset
#'
#' @export
#'
download_dataset_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shinyjs::useShinyjs(),
    div(style = "background: #ffffff; border: 1px solid #dddddd; border-radius: 6px;
                 padding: 18px; box-shadow: 0 2px 6px rgba(0,0,0,0.08); margin: 25px;",
        h3('Download dataset'),
        uiOutput(ns('nodataset_ui')),
        uiOutput(ns('buttons_ui'))
    )
  )
}

#' @rdname download_dataset
#' @importFrom shiny moduleServer reactiveValues observeEvent NS tagList actionLink fluidRow column uiOutput hr reactive
#'
#' @export
#'
download_dataset_server <- function(
    id,
  dataIn = reactive({NULL}),
  extension = c("xlsx", "qf"),
  filename = "myDataset",
  excel.style = NULL,
  remoteReset = reactive({0}),
  is.enabled = reactive({TRUE})) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    
    rv <- reactiveValues(
      export_file_qf = NULL,
      export_file_xlsx = NULL,
      data_save = NULL
    )
    
    output$nodataset_ui <- renderUI({
      req(is.null(rv$data_save))
      p('No dataset available')
    })
    
    # Names of the available assays
    all_assays <- reactive({
      req(rv$data_save)
      names(rv$data_save)
    })
    
    output$buttons_ui <- renderUI({
      req(rv$data_save)
      tagList(
        # Assay selection (only relevant for xlsx export)
        if ("xlsx" %in% extension) {
          tagList(
            div(style = "display: flex; align-items: center; gap: 8px; margin-bottom: 15px;",
                span(style = "font-weight: 600; font-size: 1.1em;",
                     "Assays to export (Excel):"),
                actionButton(ns("select_all"), "Select all",
                             class = "btn-xs",
                             style = "padding: 1px 8px; font-size: 0.8em;"),
                actionButton(ns("deselect_all"), "Deselect all",
                             class = "btn-xs",
                             style = "padding: 1px 8px; font-size: 0.8em;")
            ),
            checkboxGroupInput(
              ns("selected_assays"),
              label = NULL,
              choices = all_assays(),
              selected = all_assays(),
              inline = FALSE,
              width = "100%"
            ),
            uiOutput(ns("no_assay_msg"))
          )
        },
        div(style = "display: inline-block;",
            uiOutput(ns("dl_xl"))
        ),
        div(style = "display: inline-block; margin-left: 10px;",
            uiOutput(ns("dl_raw"))
        ),
        p("Please be patient after clicking the button, as the file may need some time to be created."),
        uiOutput(ns("da_section"))
      )
    })
    
    # nocov start
    observeEvent(req(dataIn()), ignoreNULL = TRUE, ignoreInit = FALSE,{
      rv$data_save <- dataIn()
    })
    # nocov end
    
    # Assay select all/none
    observeEvent(input$select_all, {
      updateCheckboxGroupInput(session, "selected_assays",
                               selected = all_assays())
    })
    
    observeEvent(input$deselect_all, {
      updateCheckboxGroupInput(session, "selected_assays",
                               selected = character(0))
    })
    
    # TRUE if at least one assay is selected
    has_selection <- reactive({
      length(input$selected_assays) > 0
    })
    
    output$no_assay_msg <- renderUI({
      if (!has_selection()) {
        div(style = "color: #b94a48; margin-bottom: 10px;",
            icon("triangle-exclamation"),
            "Please select at least one assay to export to Excel.")
      }
    })
    
    # Disable / enable the Excel download button
    observe({
      req("xlsx" %in% extension)
      req(rv$data_save)
      if (has_selection()) {
        shinyjs::enable("downloadDataExcel")
      } else {
        shinyjs::disable("downloadDataExcel")
      }
    })
    
    ## Save as .xlsx -----
    output$dl_xl <- renderUI({
      req("xlsx" %in% extension)
      
      do.call(
        paste0("download", 'Button'),
        list(
          ns("downloadDataExcel"),
          "xlsx",
          class = actionBtnClass
        )
      )
    })
    
    output$downloadDataExcel <- downloadHandler(
      filename = function() {
        tmpname <- rv$data_save@metadata$analysis$analysis
        if(is.null(tmpname) || (tmpname == "")){ 
          analysis_name <- "myDataset"
        } else {
          analysis_name <- tmpname
        }
        paste0(analysis_name, ".xlsx")
      },
      content = function(file) {
        # Safety net: never build the file if nothing is selected
        validate(need(has_selection(),
                      "Select at least one assay to export."))
        
        rv$export_file_xlsx <- tryCatch({
          shiny::withProgress(message = paste0("Builds Excel file", id), {
            shiny::incProgress(0.5)
            out.xlsx <- tempfile(fileext = ".xlsx")
            # Keep only the selected assays
            obj <- rv$data_save[, , input$selected_assays]
            DaparToolshed::writeExcel(obj = obj, filename = out.xlsx, tagNoColor = c("Quantified", "Quant. by direct id"))
            out.xlsx
          })
        },
          warning = function(w) w,
          error = function(e) e
        )
        file.copy(from = rv$export_file_xlsx, to = file)
      }
    )
    
    
    ## Save as .qf -----
    output$dl_raw <- renderUI({
      req("qf" %in% extension)
      
      do.call(
        paste0("download", 'Button'),
        list(
          ns("downloadDataQf"),
          "qf",
          class = actionBtnClass
        )
      )
    })
    
    output$downloadDataQf <- downloadHandler(
      filename = function() {
        # paste ("data-", Sys.Date(), ".qf", sep = "")
        tmpname <- rv$data_save@metadata$analysis$analysis
        if(is.null(tmpname) || (tmpname == "")){ 
          analysis_name <- "myDataset"
        } else {
          analysis_name <- tmpname
        }
        paste0(analysis_name, ".qf")
      },
      content = function(file) {
        rv$export_file_qf <- tryCatch({
          shiny::withProgress(message = paste0("Builds QFeatures file", id), {
            shiny::incProgress(0.5)
            out.qf <- tempfile(fileext = ".qf")
            saveRDS(rv$data_save, file = out.qf)
            out.qf
          })
        },
          warning = function(w) w,
          error = function(e) e
        )
        file.copy(from = rv$export_file_qf, to = file)
      }
    )
    
    
    ## DA results -----
    output$da_section <- renderUI({
      req(rv$data_save)
      req(!is.null(DaparToolshed::DifferentialAnalysis(rv$data_save[[length(rv$data_save)]])))
      req(!is.null(get_param_history(rv$data_save, "Comparison")))
      
      div(style = "margin-top: 15px;",
          span(style = "font-weight: 600; font-size: 1.1em;",
               paste0("Differential analysis (", get_param_history(rv$data_save, "Comparison"), ")")),
          div(style = "margin-top: 6px;",
              downloadButton(ns("downloadDataPairwise"),
                             "xlsx (selected comparison)",
                             class = actionBtnClass)
          )
      )
    })
    
    output$downloadDataPairwise <- downloadHandler(
      filename = function() {
        paste0("anaDiff_", get_param_history(rv$data_save, "Comparison"), ".xlsx")
      },
      content = function(fname) {
        shiny::withProgress(message = "Builds pairwise comparison file", {
          shiny::incProgress(0.5)
          Pval_table <- DaparToolshed::DifferentialAnalysis(rv$data_save[[length(rv$data_save)]])
          
          wb <- build_pairwise_comparison_workbook(
            pval_table = Pval_table,
            comparison = get_param_history(rv$data_save, "Comparison")
          )
          openxlsx::saveWorkbook(wb, file = fname, overwrite = TRUE)
        })
      }
    )
    
  })
}




#' @rdname download_dataset
#'
#' @export
#'
download_dataset <- function(
    dataIn = NULL, 
  filename = "myDataset") {
  ui <- download_dataset_ui("dl")
  
  server <- function(input, output, session) {
    download_dataset_server("dl",
      dataIn = reactive({dataIn}),
      extension = c("csv", "xlsx", "qf"),
      filename = filename
    )
  }
  
  app <- shiny::shinyApp(ui = ui, server = server)
}
