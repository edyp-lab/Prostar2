#' @title Save text UI
#'
#' @description Builds the information box displayed at the "Save" step of a 
#' process.
#'
#' @return A `shiny.tag`, the corresponding HTML.
#'
#' @examples
#' save_txt_ui()
#'
#' @importFrom shiny div p HTML
#'
#' @export
#'
save_txt_ui <- function() {
  shiny::div(
    style = "margin: 25px;",
    shiny::p(
      shiny::HTML(
        "Click <b>'Run'</b> to validate this step.<br>
         If you need to make changes, click <b>'Reset'</b>."
      ),
      style = "
        font-size: 17px;
        line-height: 1.6;
        margin: 0;
        padding: 12px 16px;
        background-color: #EAEAEA;
        border-radius: 4px;
      "
    )
  )
}


#' @title End process save dataset
#'
#' @description Performs the necessary steps at the end of a process: stores 
#' the pipeline name in the metadata of the `QFeatures`, appends `history` to 
#' the parameters history of the selected assay and, optionally, renames that 
#' assay.
#'
#' @param data A `QFeatures`.
#' @param i A `numeric(1)` (index) or `character(1)` (name) identifying the
#' assay to work on. Defaults to the last assay.
#' @param history A `data.frame`, the history to append to the parameters 
#' history of the selected assay.
#' @param namePipeline  A `character(1)`, the pipeline type. Stored in 
#' `metadata(data)$name.pipeline`. Defaults to `"PipelineProtein"`.
#' @param SEname A `character(1)` or `NULL`, the new name of the selected 
#' assay. If `NULL` (default), the assay is not renamed. Must not be used by 
#' another assay.
#'
#' @return The updated `QFeatures`.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' history <- InitializeHistory()
#' 
#' prepareQFsave(subR25prot, history = history,
#'               namePipeline = "PipelineProtein", SEname = "Filtered")
#' 
#' @importFrom S4Vectors metadata
#' @importFrom DaparToolshed paramshistory
#' 
#' @export
#'
prepareQFsave <- function(data, 
                          i = NULL,
                          history,
                          namePipeline = 'PipelineProtein', 
                          SEname = NULL) {
  if (missing(data)) {
    stop("'data' is required.")
  }
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be an object of class QFeatures.")
  }
  if (missing(history)) {
    stop("'history' is required.")
  }
  if (!is.data.frame(history)) {
    stop("'history' must be an object of class data.frame.")
  }
  if (!is.character(namePipeline) || is.na(namePipeline) || (length(namePipeline) != 1L)) {
    stop("'namePipeline' must be a character of length 1.")
  }
  if (!is.null(SEname) && (!is.character(SEname)  || is.na(SEname) || (length(SEname) != 1L) || !nzchar(SEname))) {
    stop("'SEname' must be a character of length 1.")
  }
  
  n <- length(data)
  if (n < 1L) {
    stop("'data' contains no assay.")
  }
  if (is.null(i)) {
    i <- n
  } else if (is.character(i) && length(i) == 1L && !is.na(i)) {
    if (!(i %in% names(data))) {
      txt <- paste0("No assay named '", i, "' in 'data'.")
      stop(txt)
    }
    i <- match(i, names(data))
  } else if (is.numeric(i) && length(i) == 1L && !is.na(i)) {
    if (i != round(i) || i < 1 || i > n) {
      txt <- paste0("'i' must be a whole number between 1 and ", n, ".")
      stop(txt)
    }
    i <- as.integer(i)
  } else {
    stop("'i' must be a numeric or a character of length 1.")
  }
  
  if (!is.null(SEname)) {
    if (SEname %in% names(data)[-i]) {
      txt <- paste0("An assay named '", SEname, "' already exists.")
      stop(txt)
    }
    names(data)[i] <- SEname
  }
  
  if (!is.null(SEname)){
    names(data)[i] <- SEname
  }
  
  S4Vectors::metadata(data)$name.pipeline <- namePipeline
  DaparToolshed::paramshistory(data[[i]]) <- rbind(DaparToolshed::paramshistory(data[[i]]),
                                                   history)
  return(data)
}


#' @title Read file
#'
#' @description Reads a file uploaded through a `fileInput` widget. Supported
#' formats are `.txt` and `.tsv` (tab-separated), `.csv` (semicolon-separated)
#' and Excel files (`.xls`, `.xlsx`). In the returned dataset, dots and
#' whitespace in column names are replaced by underscores.
#'
#' Errors are reported to the user with [shinyjs::info()] and `NULL` is
#' returned. Warnings are collected and shown in a single message, and do not
#' prevent the file from being read.
#'
#' @param file A one-row `data.frame` as returned by [shiny::fileInput()],
#'   with (at least) the columns `name` and `datapath`.
#' @param sheet A `character(1)` or `numeric(1)`, the sheet to read when the
#'   file is an Excel file. Ignored otherwise.
#'
#' @return A `data.frame`, or `NULL` if the file could not be read.
#'
#' @examples
#' f <- tempfile(fileext = ".csv")
#' write.table(data.frame(a.b = 1:2, `c d` = c("x", "y"), check.names = FALSE),
#'             f, sep = ";", row.names = FALSE)
#' readFileConvert(list(name = basename(f), datapath = f))
#'
#' @importFrom utils read.csv
#' @importFrom MagellanNTK GetExtension
#' @importFrom DaparToolshed readExcel
#' @importFrom shinyjs info
#' 
#' @export
#'
readFileConvert <- function(file,
                            sheet = NULL){
  if (is.null(file) || !is.list(file) || !all(c("name", "datapath") %in% names(file)) || 
      length(file$name) != 1L || length(file$datapath) != 1L) {
    txt <- paste0("'file' must be a single file with 'name' and 'datapath' ", "(as returned by shiny::fileInput).")
    stop(txt)
  }
  
  supported <- c("txt", "csv", "tsv", "xls", "xlsx")
  
  tryCatch({
    ext <- MagellanNTK::GetExtension(file$name)
    f.path <- file$datapath
    data <- switch(ext,
                   txt = utils::read.csv(f.path, header = TRUE, sep = "\t", as.is = TRUE),
                   csv = utils::read.csv(f.path, header = TRUE, sep = ";", as.is = TRUE),
                   tsv = utils::read.csv(f.path, header = TRUE, sep = "\t", as.is = TRUE),
                   xls = DaparToolshed::readExcel(f.path, sheet = sheet),
                   xlsx = DaparToolshed::readExcel(f.path, sheet = sheet),
                   {txt <- paste0("Unsupported file extension '.", ext, "'. Supported: ",
                                  paste0(".", supported, collapse = ", "))
                   stop(txt)}
                   )
    
    colnames(data) <- gsub(".", "_", colnames(data), fixed = TRUE)
    colnames(data) <- gsub(" ", "_", colnames(data), fixed = TRUE)
  },
  warning = function(w) {
    shinyjs::info(conditionMessage(w))
    return(NULL)
  },
  error = function(e) {
    shinyjs::info(conditionMessage(e))
    return(NULL)
  },
  finally = {
    # cleanup-code
  })
  
  return(data)
}
