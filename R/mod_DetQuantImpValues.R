#' @title Deterministic quantile imputation values
#'
#' @description
#' A Shiny module which displays, for each sample of a dataset, the value that 
#' would be used to impute its missing values with the "deterministic 
#' quantile" method: a quantile of the intensity distribution of the sample, 
#' multiplied by a factor.
#'
#' @name mod_DetQuantImpValues
#'
#' @param id A `character(1)`, the id of the module.
#' @param dataIn A `reactive` returning a `SummarizedExperiment`, the dataset 
#' whose imputation values are shown. Default is `reactive({NULL})`.
#' @param quant A `reactive` returning a `numeric(1)` between 0 and 100, the 
#' quantile (in percent) of the intensity distribution used as reference. 
#' Default is `reactive({1})`.
#' @param factor A `reactive` returning a `numeric(1)`, the multiplying factor 
#' applied to the quantile value. Default is `reactive({1})`.
#' @param remoteReset A `reactive`. Currently unused (the module has nothing 
#' to reset), kept for consistency with the other modules.
#' @param is.enabled A `reactive`. Currently unused, kept for consistency with 
#' the other modules.
#' @param obj A `SummarizedExperiment`, the dataset used by the test app.
#'
#' @return
#' - `mod_DetQuantImpValues_ui()`: the UI of the module (a `shiny.tag.list`).
#' - `mod_DetQuantImpValues_server()`: invisibly, `NULL`. Called for its side 
#'   effects.
#' - `mod_DetQuantImpValues()`: a Shiny app, to test the module.
#'
#' @examples
#' if (interactive()) {
#'   data(subR25prot, package = "DaparToolshed")
#'   shiny::runApp(mod_DetQuantImpValues(subR25prot[[1]]))
#' }
#'
#' @importFrom shiny NS tagList p reactive is.reactive moduleServer req
#' @importFrom shiny validate need fluidPage numericInput shinyApp
#' @importFrom SummarizedExperiment assay
#' @importFrom DT DTOutput renderDT datatable
#'
NULL


#' @rdname mod_DetQuantImpValues
#' @export
#'
mod_DetQuantImpValues_ui <- function(id) {
  ns <- NS(id)
  tagList(
    p(style = "margin: 10px 0px 0px 15px; font-size: 20px;", 
      "The missing values will be imputed by the following values :"),
    DT::DTOutput(ns("detQuantValues_DT"))
  )
}

#' @rdname mod_DetQuantImpValues
#' @export
#'
mod_DetQuantImpValues_server <- function(
    id,
    dataIn = reactive({NULL}),
    quant = reactive({1}),
    factor = reactive({1}),
    remoteReset = reactive({0}),
    is.enabled = reactive({TRUE})) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    output$detQuantValues_DT <- DT::renderDT(server = TRUE, {
      req(dataIn())

      values <- DaparToolshed::getQuantile4Imp(
        SummarizedExperiment::assay(dataIn()),
        quant() / 100, factor()
      )
      DT::datatable(as.data.frame(t(values$shiftedImpVal)),
        rownames = FALSE,
        options = list(
          initComplete = MagellanNTK::initComplete(),
          dom = "t",
          bLengthChange = FALSE
        )
      )
    })
  })
}


#' @rdname mod_DetQuantImpValues
#' @export
#'
mod_DetQuantImpValues <- function(obj) {
  ui <- fluidPage(
    mod_DetQuantImpValues_ui("Title")
  )
  server <- function(input, output) {
    mod_DetQuantImpValues_server(
      id = "Title",
      dataIn = reactive({
        obj
      })
    )
  }

  app <- shiny::shinyApp(ui, server)
}
