#' @title Experimental design examples
#'
#' @description
#' A Shiny module which displays a read-only example of a completed 
#' experimental design, to help the user fill their own (see 
#' [mod_buildDesign_ui()]). Two examples are available: a 2-levels design 
#' (`Bio.Rep` and `Tech.Rep` columns) and a 3-levels design (`Bio.Rep`, 
#' `Tech.Rep` and `Analyt.Rep` columns). In the table, each condition has its 
#' own color and grey cells highlight the structure of the replicates.
#'
#' @name design-example
#'
#' @param id A `character(1)`, the id of the module.
#' @param n A `numeric(1)`, the number of levels of the design to show: `2`
#' or `3`.
#' @param remoteReset A `reactive`. Currently unused (the module has nothing 
#' to reset), kept for consistency with the other modules.
#' @param is.enabled A `reactive`. Currently unused, kept for consistency with 
#' the other modules.
#'
#' @return
#' - `mod_designExample_ui()`: the UI of the module (a table output).
#' - `mod_designExample_server()`: invisibly, `NULL`. Called for its side 
#'   effects.
#' - `mod_designExample()`: a Shiny app, to test the module.
#'
#' @examples
#' if (interactive()) {
#'   shiny::runApp(mod_designExample(2))
#'   shiny::runApp(mod_designExample(3))
#' }
#'
#' @importFrom shiny NS reactive is.reactive moduleServer fluidPage shinyApp
#' @importFrom rhandsontable rHandsontableOutput renderRHandsontable
#' @import DaparToolshed
#'
NULL


#' @rdname design-example
#' @export
#'
mod_designExample_ui <- function(id) {
  ns <- NS(id)
  rhandsontable::rHandsontableOutput(ns("examples"))
}


#' @rdname design-example
#' @export
#'
mod_designExample_server <- function(
    id,
    n,
    remoteReset = reactive({
      0
    }),
    is.enabled = reactive({
      TRUE
    })) {
  pkgs_require(c('magrittr', "rhandsontable"))


  example_2 <- function() {
    pal <- ExtendPalette(3, "Dark2")
    color_rend <- paste0("function (instance, td, row, col, prop, value,
      cellProperties) {
      Handsontable.renderers.TextRenderer.apply(this, arguments);
      if(col==1 && (row>=0 && row<=3)) {td.style.background = '", pal[1], "';}
      if(col==1 && (row>=4 && row<=7)) {td.style.background = '", pal[2], "';}
      if(col==1 && (row>=8 && row<=14)) {td.style.background = '", pal[3], "';}
      if(col==2 && (row == 1|| row == 4|| row == 5|| row == 8|| row == 9|| row == 12|| row == 13))
      {td.style.background = 'lightgrey';}
      if(col==3 && (row == 0|| row == 2|| row == 4|| row == 6|| row == 8|| row == 10|| row == 12))
      {td.style.background = 'lightgrey';}
                    }")

    df <- data.frame(
      quantCols = paste0("Sample ", as.character(seq_len(14))),
      Condition = c(rep("A", 4), rep("B", 4), rep("C", 6)),
      Bio.Rep = as.integer(c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7)),
      Tech.Rep = seq_len(14),
      stringsAsFactors = FALSE
    )

    list(df = df, color_rend = color_rend)
  }


  example_3 <- function() {
    pal <- ExtendPalette(3, "Dark2")

    color_rend <- paste0(
      "function (instance, td, row, col, prop, value, cellProperties) {
                Handsontable.renderers.TextRenderer.apply(this, arguments);
                if(col==1 && (row>=0 && row<=7)) {td.style.background = '", pal[1], "';}
                if(col==1 && (row>=8 && row<=15))  { td.style.background = '", pal[2], "';}

                if(col==2 && (row == 0|| row == 1|| row == 2|| row == 3|| row == 8|| row == 9|| row == 10 || row == 11))
                {td.style.background = 'lightgrey';}

                if(col==3 && (row == 0|| row == 1|| row == 4|| row == 5|| row == 8|| row == 9|| row == 12 || row == 13))
                {td.style.background = 'lightgrey';}

                if(col==4 && (row == 0|| row == 2|| row == 4|| row == 6|| row == 8|| row == 10|| row == 12 || row == 14))
                {td.style.background = 'lightgrey';}
              }"
    )

    df <- data.frame(
      quantCols = paste0("Sample ", as.character(seq_len(16))),
      Condition = c(rep("A", 8), rep("B", 8)),
      Bio.Rep = as.integer(c(rep(1, 4), rep(2, 4), rep(3, 4), rep(4, 4))),
      Tech.Rep = as.integer(c(1, 1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6, 7, 7, 8, 8)),
      Analyt.Rep = seq_len(16),
      stringsAsFactors = FALSE
    )

    list(df = df, color_rend = color_rend)
  }


  moduleServer(id, function(input, output, session) {
    ns <- session$ns


    output$examples <- rhandsontable::renderRHandsontable({
      if (n == 2) {
        data <- example_2()
      } else if (n == 3) {
        data <- example_3()
      }

      rhandsontable::rhandsontable(data$df,
        rowHeaders = NULL,
        fillHandle = list(
          direction = "vertical",
          autoInsertRow = FALSE,
          maxRows = nrow(data$df)
        )
      ) |>
        rhandsontable::hot_rows(rowHeights = 30) |>
        rhandsontable::hot_context_menu(
          allowRowEdit = FALSE,
          allowColEdit = FALSE,
          allowInsertRow = FALSE,
          allowInsertColumn = FALSE,
          allowRemoveRow = FALSE,
          allowRemoveColumn = FALSE,
          autoInsertRow = FALSE
        ) |>
        rhandsontable::hot_cols(readOnly = TRUE, renderer = data$color_rend)
    })
  })
}


#' @rdname design-example
#' @export
#' 
mod_designExample <- function(n = 1) {
  ui <- mod_designExample_ui("designEx")
  server <- function(input, output, session) {
    mod_designExample_server("designEx", n)
  }

  app <- shinyApp(ui, server)
}
