#' @title Metacell histograms
#'
#' @description
#' A Shiny module which displays three histograms of the metacell tags of a 
#' dataset: the number of entries with the selected tag(s) per sample, per 
#' line, and per line and condition.
#'
#' The tags are chosen by the user in a tree, unless they are imposed with 
#' `pattern`.
#'
#' @name metacell-plots
#'
#' @param id A `character(1)`, the id of the module.
#' @param obj A `SummarizedExperiment`, the dataset used by the test app.
#' @param dataIn A `reactive` returning a `SummarizedExperiment`. Default is 
#' `reactive({NULL})`.
#' @param group For the module, a `reactive` returning a `character()`: the 
#' condition of each sample, in the order of the columns of the dataset. For 
#' `mod_ds_metacell_Histos()`, a `character()`.
#' @param pal The colors of the conditions: a `character()` (or a `reactive` 
#' returning one), or `NULL` (default) to use the default palette.
#' @param pattern For the module, a `reactive` returning a `character()`: the 
#' metacell tag(s) to display. If not `NULL`, the tag selection is hidden. 
#' For `mod_ds_metacell_Histos()`, a `character()`. Default is no tag 
#' imposed (`NULL`).
#' @param showSelect A `reactive`. Currently unused, kept for compatibility. 
#' @param remoteReset A `reactive`. Currently unused (the module has nothing 
#' to reset), kept for consistency with the other modules.
#' @param is.enabled A `reactive`. Currently unused, kept for consistency with 
#' the other modules.
#'
#' @return
#' - `mod_ds_metacell_Histos_ui()`: the UI of the module (a `shiny.tag.list`).
#' - `mod_ds_metacell_Histos_server()`: invisibly, `NULL`. Called for its side 
#'   effects.
#' - `mod_ds_metacell_Histos()`: a Shiny app, to test the module.
#'
#' @examples
#' if (interactive()) {
#'   data(subR25prot, package = "DaparToolshed")
#'   grp <- DaparToolshed::design_qf(subR25prot)$Condition
#'   shiny::runApp(mod_ds_metacell_Histos(subR25prot[[1]], group = grp))
#'
#'   # Test with pattern already defined
#'   pat <- c("Missing MEC", "Missing POV")
#'   shiny::runApp(mod_ds_metacell_Histos(subR25prot[[1]],
#'                                        group = grp,
#'                                        pattern = pat))
#' }
#'
#' @importFrom shiny NS tagList uiOutput renderUI fluidRow column p reactive
#' @importFrom shiny is.reactive moduleServer req observeEvent addResourcePath
#' @importFrom shiny fluidPage shinyApp
#' @importFrom shinyjs useShinyjs
#' @import DaparToolshed
#'
NULL

#' @rdname metacell-plots
#' @export
#' @importFrom shinyjs useShinyjs hidden toggle disable enable show
#'
mod_ds_metacell_Histos_ui <- function(id) {
  ns <- NS(id)
  tagList(
    shinyjs::useShinyjs(),
    uiOutput(ns("chooseTagUI")),
    fluidRow(
      column(
        width = 4,
        plotly::plotlyOutput(ns("histo")), height = "600px"
      ),
      column(
        width = 4,
        plotly::plotlyOutput(ns("histo_per_lines"))
      ),
      column(
        width = 4,
        plotly::plotlyOutput(ns("histo_per_lines_per_conds"))
      )
    )
  )
}


#' @rdname metacell-plots
#' @export
#' @importFrom shinyjs useShinyjs hidden toggle disable enable show
#' @importFrom DaparToolshed typeDataset
#'
mod_ds_metacell_Histos_server <- function(
    id,
    dataIn = reactive({
      NULL
    }),
    group = reactive({
      NULL
    }),
    pal = NULL,
    pattern = reactive({
      NULL
    }),
    showSelect = reactive({
      TRUE
    }),
    remoteReset = reactive({
      0
    }),
    is.enabled = reactive({
      TRUE
    })) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    addResourcePath(
      prefix = "img_ds_metacell",
      directoryPath = system.file("images", package = "DaparToolshed")
    )

    rv <- reactiveValues(
      chooseTag = pattern(),
      showSelect = if (is.null(pattern())) TRUE else showSelect(),
      type = NULL
    )
    # nocov start
    observeEvent(req(dataIn()), {
      rv$type <- DaparToolshed::typeDataset(dataIn())
    })
    # nocov end
    tmp.tags <- mod_metacell_tree_server("tree",
      dataIn = reactive({
        dataIn()
      })
    )

    # nocov start
    observeEvent(tmp.tags()$values, ignoreNULL = FALSE, ignoreInit = TRUE, {
      rv$chooseTag <- tmp.tags()$values
    })
    # nocov end

    output$chooseTagUI <- renderUI({
      req(dataIn())
      req(is.null(pattern()))
      tagList(
        p("Select one or several tag(s) to display statistics about"),
        mod_metacell_tree_ui(ns("tree"))
      )
    })

    output$histo <- plotly::renderPlotly({
      req(dataIn())
      req(group())
      tmp <- NULL
      tmp <- metacellHisto_HC(dataIn(),
        group = group(),
        pattern = rv$chooseTag,
        pal = pal
      )
      tmp
    })

    output$histo_per_lines <- plotly::renderPlotly({
      req(dataIn())
      req(group())
      tmp <- NULL
      tmp <-
        metacellPerLinesHisto_HC(dataIn(),
          group = group(),
          pattern = rv$chooseTag,
          indLegend = seq.int(from = 2, to = length(group()))
        )
      tmp
    })


    output$histo_per_lines_per_conds <- plotly::renderPlotly({
      tmp <- NULL
      req(dataIn())
      req(group())
      tmp <- metacellPerLinesHistoPerCondition_HC(dataIn(),
        group = group(),
        pattern = rv$chooseTag,
        pal = pal
      )
      tmp
    })
  })
}



#' @export
#' @rdname metacell-plots
#'
mod_ds_metacell_Histos <- function(
    obj,
    group,
    pal,
    pattern = NULL,
    showSelect) {
  ui <- fluidPage(
    mod_ds_metacell_Histos_ui("test")
  )

  server <- function(input, output) {
    rv <- reactiveValues(
      tags = NULL
    )

    observe({
      rv$tags <- mod_ds_metacell_Histos_server("test",
        dataIn = reactive({
          obj
        }),
        group = reactive({
          group
        }),
        pal = reactive({
          NULL
        }),
        pattern = reactive({
          pattern
        }),
        showSelect = reactive({
          is.null(pattern)
        })
      )
    })
  }

  app <- shiny::shinyApp(ui = ui, server = server)
}
