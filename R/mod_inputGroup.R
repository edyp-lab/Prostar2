#' @title Identification columns input group
#'
#' @description
#' A Shiny module to choose, for each quantitative column (sample) of a 
#' dataset, the column of the dataset which holds its identification 
#' information. One selector is displayed per quantitative column. 
#'
#' When the column of the first sample is chosen, the following samples are 
#' automatically set to the consecutive columns of the dataset (which can then 
#' be changed individually). The choice is valid when a column is selected for 
#' every sample and no column is selected twice.
#'
#' @name mod_inputGroup
#'
#' @param id A `character(1)`, the id of the module.
#' @param df A `reactive` returning a `data.frame`: the dataset whose columns 
#' can be chosen. Default is `reactive({NULL})`.
#' @param quantCols A `reactive` returning a `character()`: the names of the 
#' quantitative columns (the samples). One selector is built per element. 
#' Default is `reactive({NULL})`.
#' @param remoteReset A `reactive` which acts as a remote command to reset the 
#' module to its default values (no column selected): any change of its value 
#' triggers a reset. Default is `reactive({0})`.
#' @param is.enabled A `reactive` returning a `logical(1)`: whether the 
#' selectors are enabled. Default is `reactive({TRUE})`.
#'
#' @return
#' - `mod_inputGroup_ui()`: the UI of the module (a `shiny.tag.list`).
#' - `mod_inputGroup_server()`: a `reactive` returning a `character()` with 
#'   the selected column of each sample (in the order of `quantCols`), or 
#'   `NULL` as long as the selection is not valid. 
#' - `mod_inputGroup()`: a Shiny app, to test the module.
#'
#' @examples
#' if (interactive()) {
#'   shiny::runApp(mod_inputGroup())
#' }
#' 
#' @importFrom shiny NS tagList tags div p img uiOutput renderUI observeEvent reactive isolate req moduleServer is.reactive fluidPage shinyApp
#' @importFrom shinyjs useShinyjs
#' @importFrom QFeatures addAssay removeAssay
#' @import DaparToolshed
#' @importFrom MagellanNTK Get_Code_Declare_widgets Get_Code_for_ObserveEvent_widgets Get_Code_for_rv_reactiveValues Get_Code_Declare_rv_custom Get_Code_for_dataOut format_DT_ui format_DT_server Timestamp toggleWidget
#'
NULL


#' @rdname mod_inputGroup
#' @export
#' 
mod_inputGroup_ui <- function(id) {
  ns <- NS(id)

  tagList(
    uiOutput(ns("checkIdentificationTab")),
    uiOutput(ns("inputGroup"))
  )
}


#' @rdname mod_inputGroup
#' @export
#'
mod_inputGroup_server <- function(
    id,
    df = reactive({
      NULL
    }),
    quantCols = reactive({
      NULL
    }),
    remoteReset = reactive({
      0
    }),
    is.enabled = reactive({
      TRUE
    })) {

  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    dataOut <- reactiveVal(NULL)

    # function to read DT inputs
    shinyValue <- function(id, num) {
      unlist(lapply(seq_len(num), function(i) {
        value <- input[[paste0(id, i)]]
        if (is.null(value)) NA else value
      }))
    }

    output$inputGroup <- renderUI({
      req(quantCols())
      req(df())
      n <- length(quantCols())


      input_list <- lapply(seq_len(n), function(i) {
        inputName <- ns(paste("input_", i, sep = ""))
        div(id = ns('div_input_group'),
          div(id = ns('div_Identification_col'),
            style = "align: center;display:inline-block; padding-right: 10px;",
            p(tags$strong(paste0("Identification col. for ", quantCols()[i])))
          ),
          div(id = ns('div_inputName'),
            style = "align: center;display:inline-block;",
            shinyWidgets::pickerInput(inputName, "",
              choices = c("None", colnames(df())),
              width = "300px",
              options = list(`live-search`=TRUE)
            )
          )
        )
      })
      do.call(tagList, input_list)
    })

    # nocov start
    observeEvent(req(input[["input_1"]]), ignoreInit = TRUE, ignoreNULL = TRUE, {
      req(quantCols())
      req(df())

      n <- length(quantCols())
      lapply(seq(2, n), function(i) {
        inputName <- paste("input_", i, sep = "")
        start <- which(colnames(df()) == input[["input_1"]])

        if (input[["input_1"]] == "None") {
          .select <- "None"
        } else {
          .select <- colnames(df())[(i - 1) + start]
        }
        shinyWidgets::updatePickerInput(session, inputName, selected = .select)
      })
    })
    # nocov end

    isOk <- reactive({
      req(quantCols())
      req(df())

      shinyValue("input_", length(quantCols()))
      temp <- shinyValue("input_", length(quantCols()))

      res <- NULL
      if (length(which(temp == "None")) > 0) {
        txt <- "The identification method is not appropriately defined for each sample."
        res <- list(trigger = MagellanNTK::Timestamp(), ok = FALSE, temp = temp, txt = txt)
        dataOut(NULL)
      } else if (length(temp) != length(unique(temp))) {
          txt <- "There are duplicates in identification columns."
          res <- list(trigger = MagellanNTK::Timestamp(), ok = FALSE, temp = temp, txt = txt)
          dataOut(NULL)
      } else {
          txt <- "Correct"
          res <- list(trigger = MagellanNTK::Timestamp(), ok = TRUE, temp = temp, txt = txt)
          dataOut(temp)
      }

      res
    })

    output$checkIdentificationTab <- renderUI({
      req(isOk())
      tmp <- isOk()
      if (tmp$ok) {
        div(style = "display: flex; margin-top: -10px;",
            img(src = "images/Ok.png", height = 25),
            p(style = "margin-top: 5px;",
              tmp$txt)
        )
        
      } else {
        div(style = "display: flex; margin-top: -10px;",
            img(src = "images/Problem.png", height = 25),
            p(style = "color: red; margin-top: 5px;", 
              tmp$txt)
        )
      }
    })

    return(reactive({dataOut()}))
  })
}


#' @rdname mod_inputGroup
#' @export
#' 
mod_inputGroup <- function() {
  ui <- mod_inputGroup_ui("mod_inputGroup")

  server <- function(input, output, session) {
    file <- system.file("extdata/Exp1_R25_prot.txt", package = "DaparToolshedData")
    df <- read.csv(file, header = TRUE, sep = "\t", as.is = TRUE)

    
    rv <- reactiveValues(
      res = NULL
    )
    rv$res <- mod_inputGroup_server("mod_inputGroup",
      df = reactive({df}),
      quantCols = reactive({colnames(df)[49:54]})
    )
    #
    observe({
      message(rv$res())
    })
  }

  app <- shinyApp(ui = ui, server = server)
}
