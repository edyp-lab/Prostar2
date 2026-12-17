#' @title Launch Prostar2
#' 
#' @description Launches the Prostar2 application, or one of its processes, 
#' through [MagellanNTK::MagellanNTK()]. Workflows are looked up in the 
#' `workflow` directory of the package: the directory is the part of the 
#' workflow name before the first underscore (e.g. 
#' `"PipelineProtein_Filtering"` is searched in `workflow/PipelineProtein`).
#' 
#' @param wf.name A `character(1)`, the name of the workflow to launch: a 
#' whole pipeline (e.g. `"PipelineProtein"`) or one of its processes 
#' (e.g. `"PipelineProtein_Filtering"`). Defaults to `"PipelineProtein"`.
#'
#' @return The value returned by [MagellanNTK::MagellanNTK()] (the Shiny 
#' application, which is run when printed in an interactive session).
#'
#' @examples
#' if (interactive()){
#' Prostar2("PipelineProtein")
#' Prostar2("PipelineProtein_Filtering")
#' Prostar2("PipelineProtein_Normalization")
#' Prostar2("PipelineProtein_Imputation")
#' Prostar2("PipelineProtein_HypothesisTest")
#' }
#'
#' @importFrom MagellanNTK MagellanNTK
#' @importFrom MagellanNTK Get_Code_Declare_widgets Get_Code_for_ObserveEvent_widgets source_shinyApp_files nav_process_ui nav_process_server source_wf_files Get_Code_for_rv_reactiveValues Get_Code_Declare_rv_custom Get_Code_for_dataOut format_DT_ui format_DT_server toggleWidget mod_popover_for_help_server mod_popover_for_help_ui
#'
#' @export
#'
Prostar2 <- function(wf.name = NULL) {
  
  pkgs_require(c('MagellanNTK', 'omXplore'))
  
  if (!is.character(wf.name) || length(wf.name) != 1L || is.na(wf.name) || !nzchar(wf.name)) {
    stop("`wf.name` must be a single non-empty character string.")
  }
  
  css <- system.file("app/www/Prostar2.css", package = "Prostar2")
    
  # Indicates pipeline directory
  dir  <- strsplit(wf.name, "_", fixed = TRUE)[[1]][1]
  wf.path <- system.file(file.path("workflow", dir), package = "Prostar2")
  
  # Verify that pipeline exist
  if (!nzchar(wf.path)) {
    available <- list.files(system.file("workflow", package = "Prostar2"))
    txt <- paste0("No workflow directory '", dir, "' for `wf.name` = '", wf.name, "' in package Prostar2.")
    if (length(available) > 0L) { 
      txt <- paste0(txt, " Available: ", paste(available, collapse = ", "), ".")
    }
    stop(txt)
  }
  
  # Launch in the Magellan workspace
  MagellanNTK::MagellanNTK(
    obj = NULL,
    workflow.path = wf.path,
    workflow.name = wf.name,
    addCSS = css
  )
}
