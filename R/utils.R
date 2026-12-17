#' @title Add row to history
#'
#' @description Adds one row (step, substep, parameter name and value) to the 
#' history.
#'
#' @param history A `data.frame` with 4 columns, the current history (see 
#' [InitializeHistory()]).
#' @param step A `character(1)`, the process name.
#' @param substep A `character(1)`, the substep name.
#' @param param.name A `character(1)`, the parameter name.
#' @param value The value of the parameter. It is stored as a single string: 
#' `NULL` or an empty vector becomes `NA`; a vector is collapsed with 
#' `", "`; a `list` is written as `"name=value, name2=value2"`.
#' 
#' @return A `data.frame` with one added row.
#'
#' @examples
#' history <- InitializeHistory()
#' Add2History(history, "Example step", "First sub-step", "my param", "THE  value")
#' Add2History(history, "Example step", "First sub-step", "indices", c(1, 5, 8))
#'
#' @export
#'
Add2History <- function(history, step, substep, param.name, value) {
  if (!is.data.frame(history) || ncol(history) != 4L) {
    stop("`history` must be a data.frame with 4 columns: 'Step', 'Substep', 'Parameter' and 'Value'.")
  }
  if (!is.character(step) || length(step) != 1L || is.na(step)) {
    stop("`step` must be single, non-missing character strings.")
  }
  if (!is.character(substep) || length(substep) != 1L || is.na(substep)) {
    stop("`substep` must be single, non-missing character strings.")
  }
  if (!is.character(param.name) || length(param.name) != 1L || is.na(param.name)) {
    stop("`param.name` must be single, non-missing character strings.")
  }
  
  if (is.null(value) || length(value) == 0L) {
    value <- NULL
  }
  
  if (is.list(value)) {
    vals <- vapply(value,
                   function(v) paste(as.character(unlist(v)), collapse = ", "),
                   character(1))
    nms <- names(value)
    if (is.null(nms)) {
      value <- vals 
    } else {
      value <- paste(nms, vals, sep = "=")
    }
  }
  value <- paste(as.character(value), collapse = ", ")
  
  newRow <- data.frame(step, substep, param.name, value, stringsAsFactors = FALSE)
  names(newRow) <- names(history)
  history <- rbind(history, newRow)
  
  return(history)
}


#' @title Get the history of an assay
#' 
#' @description Gets the parameters history stored in an assay.
#'
#' @param dataIn A `QFeatures` (or `MultiAssayExperiment`), or NULL.
#' @param x A `character(1)`: the name of an assay, `"Description"` (the 
#' history of the `"Convert"` assay) or `"Save"` (no history).
#'
#' @return A `data.frame`, or `NULL` if there is no history for `x`.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' GetHistory(subR25prot, "Convert")
#' 
#' @importFrom DaparToolshed paramshistory
#' 
#' @export
#' 
GetHistory <- function(dataIn, x){
  if (!is.null(dataIn) && !inherits(dataIn, "QFeatures")) {
    stop("`dataIn` must be of class 'QFeatures' if not NULL.")
  }
  if (!is.character(x) || length(x) != 1L || is.na(x)) {
    stop("`x` must be single, non-missing character strings.")
  }
  
  switch(x,
         Description = {
           if ("Convert" %in% names(dataIn)) {      
             history <- DaparToolshed::paramshistory(dataIn[["Convert"]])
           } else {
             history <- NULL
           }},
         Save = {history <- NULL},
         {if (x %in% names(dataIn)) {
           history <- DaparToolshed::paramshistory(dataIn[[x]])
         } else {
           history <- NULL
         }}
  )
  
  return(history)
}


#' @title Initialize the history
#'
#' @description Initializes an empty history.
#'
#' @return An empty `data.frame` with 4 character columns (`Step`, `Substep`,
#' `Parameter` and `Value`).
#'
#' @examples
#' InitializeHistory()
#' 
#' @export
#' 
InitializeHistory <- function() {
  history <- setNames(
    data.frame(matrix(ncol = 4, nrow = 0)),
    c("Step", "Substep", "Parameter", "Value")
  )
  
  return(history)
}


#' @title Get parameter from history
#'
#' @description Gets the value of a parameter from the history of an assay.
#' 
#' @param data A `QFeatures`.
#' @param name A `character(1)`, the name of the parameter.
#' @param i A `numeric(1)` (index) or `character(1)` (name) identifying the 
#' assay whose history is searched. Defaults to the last assay.
#'
#' @return A `character(1)`, the value of the parameter (the most recent one 
#' if it appears several times in the history), or `NULL` if it is not in 
#' the history.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' get_param_history(subR25prot, "software")
#' 
#' @importFrom DaparToolshed paramshistory
#' 
#' @export
#' 
get_param_history <- function(data,
                              name,
                              i = NULL) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class `QFeatures`")
  }
  if (!is.character(name) || length(name) != 1L || is.na(name)) {
    stop("`name` must be single, non-missing character strings.")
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
  
  ph <- DaparToolshed::paramshistory(data[[i]])
  if (is.null(ph) || nrow(ph) == 0L) {
    return(NULL)
  }
  
  # Value of the row whose "Parameter" column equals `name` (NULL if absent).
  # If several rows match, the last one (most recent) is used.
  v <- as.character(ph$Value[ph$Parameter == name])
  if (length(v) == 0L) {
    return(NULL)
  }
  return(v[length(v)])
}


#' @title Check that packages are installed
#' 
#' @description Checks that the required packages are installed (without 
#' attaching them) and stops with an installation hint if some are missing.
#' 
#' @param ll.deps A `character()` vector of package names.
#' 
#' @return Invisibly, `TRUE` if all the packages are available (an error is 
#' raised otherwise).
#' 
#' @examples 
#' pkgs_require(c("stats", "utils"))
#' 
#' @author Samuel Wieczorek
#' 
#' @export
#' 
pkgs_require <- function(ll.deps){
  if (!is.character(ll.deps)) {
    stop("`ll.deps` must be a character vector.")
  }
  
  if (!requireNamespace('BiocManager', quietly = TRUE)) {
    stop("Please run: install.packages('BiocManager')")
  }
  
  lapply(ll.deps, function(x) {
    if (!requireNamespace(x, quietly = TRUE)) {
      txt <- paste0("Please install ", x, ": BiocManager::install('", x, "')")
      stop(txt)
    }
  })
}


#' @title Add resource paths
#' 
#' @description Registers the `www` and `images` directories of the package
#' as Shiny resource paths.
#'
#' @return Invisibly, `NULL`. Called for its side effect.
#' 
#' @examples
#' add_resourcePath()
#' 
#' @export
#' 
#' @importFrom shiny addResourcePath
#' @author Samuel Wieczorek
#' 
add_resourcePath <- function(){
  shiny::addResourcePath("www", system.file("app/www", package = "Prostar2"))
  shiny::addResourcePath("images", system.file("app/images", package = "Prostar2"))
}


#' @title Build color styles
#'
#' @description Builds the colors associated with each metacell tag of a
#' dataset type.
#'
#' @param typeDataset The type (level) of the dataset, as returned by 
#' [DaparToolshed::typeDataset()].
#'
#' @return A named `character` vector: the colors, named by metacell tag.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' BuildColorStyles(DaparToolshed::typeDataset(subR25prot[[1]]))
#'
#' @importFrom DaparToolshed metacellDef
#'
#' @export
#' 
BuildColorStyles <- function(typeDataset) {
  mc <- DaparToolshed::metacellDef(typeDataset)
  if (!all(c("node", "color") %in% colnames(mc))) {
    stop("The metacell definition must have 'node' and 'color' columns.")
  }
  styles <- setNames(mc$color, nm = mc$node)
  
  return(styles)
}


#' @title Build enriched quantitative data
#'
#' @description Builds a table with the quantitative data followed by the 
#' corresponding metacell tags (used to color the cells of a table). If the 
#' dataset has no metacell information, the tag columns are filled with `NA`.
#'
#' @param obj.se A `SummarizedExperiment`.
#' @param digits A `numeric(1)`, the number of decimal places used to round 
#' the quantitative data. Defaults to 2.
#'
#' @return A `data.frame` with the rounded quantitative columns followed by 
#' one metacell column per quantitative column.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' head(Build_enriched_qdata(subR25prot[[1]]))
#'
#' @importFrom SummarizedExperiment assay
#' @importFrom DaparToolshed qMetacell
#'
#' @export
#'
Build_enriched_qdata <- function(obj.se, digits = 2) {
  if (!is.numeric(digits) || length(digits) != 1L || is.na(digits)) {
    stop("`digits` must be a single number.")
  }
  
  metacell <- DaparToolshed::qMetacell(obj.se)
  qdata <- SummarizedExperiment::assay(obj.se)
  test.table <- as.data.frame(round(qdata, digits = digits))
  
  if (!is.null(names(metacell))) { 
    colnames.data <- colnames(qdata)
    colnames.metadata <- colnames(metacell)
    colnames.metadata <- gsub('metacell_', '', colnames.metadata)
    ind2keep <- which(colnames.metadata %in% colnames.data)
    
    test.table <- cbind(test.table,
                        metacell[ , ind2keep])
    
  } else {
    test.table <- cbind(test.table,
                        as.data.frame(matrix(NA, nrow = nrow(test.table), ncol = ncol(test.table)))
    )
  }
  
  return(test.table)
}


#' @title Extract value with the correct class
#'
#' @description Coerces a value to the expected class. Coercion warnings and 
#' errors are caught and give `NA`.
#'
#' @param value The value to coerce.
#' @param expected_type A `character(1)`, the expected class: one of 
#' `"numeric"`, `"character"`, `"logical"`, `"factor"` or `"integer"`.
#'
#' @return The value with the expected class, or `NA` if the coercion is not 
#' possible. 
#'
#' @examples
#' Extract_Value(1, "character")
#' Extract_Value("test", "numeric")
#'
#' @export
#'
Extract_Value <- function(value, 
                          expected_type = c("numeric", "character", "logical", "factor", "integer")) {
  expected_type <- match.arg(expected_type)
  
  tryCatch({
    switch(
      expected_type,
      numeric = as.numeric(value),
      character = as.character(value),
      logical = as.logical(value),
      factor = as.factor(value),
      integer = as.integer(value)
    )
  },
  warning = function(w) NA,
  error = function(e) NA
  )
}


#' @title Get filters scope
#'
#' @description Gets the possible scopes for filters.
#'
#' @return A named `character` vector: the names are the labels to display and 
#'  the values are the scope identifiers.
#'
#' @examples
#' GetFiltersScope()
#'
#' @export
#'
GetFiltersScope <- function(){
  c("Whole Line" = "WholeLine",
    "Whole matrix" = "WholeMatrix",
    "For every condition" = "AllCond",
    "At least one condition" = "AtLeastOneCond"
  )
}


#' @title Numeric test
#'
#' @description Tests whether an input can be interpreted as a number.
#'
#' @param input The object to test (a single value or a vector).
#'
#' @return `NULL` if all the elements can be converted to numbers, and the 
#' message `"Please input a number"` otherwise (also for empty input).
#'
#' @examples
#' not_a_numeric(1)
#' not_a_numeric("A")
#'
#' @export
#'
not_a_numeric <- function(input) {
  num <- suppressWarnings(as.numeric(input))
  
  if (length(num) == 0L || anyNA(num)) {
    "Please input a number"
  } else {
    NULL
  }
}


#' @title Object contained in another one
#'
#' @description Checks whether all the elements of a vector are contained in 
#' another one. Elements are compared for exact equality, not as substrings.
#'
#' @param strA A vector, the elements to find.
#' @param strB A vector, the elements to search in.
#'
#' @return A `logical(1)`: `TRUE` if every element of `strA` is in `strB` 
#' (also when `strA` is empty).
#'
#' @examples
#' isContainedIn("A", c("A", "B"))
#' isContainedIn("A", c("ABCDE", "FGHIJ"))
#'
#' @export
#'
isContainedIn <- function(strA, strB) {
  return(all(strA %in% strB))
}


#' @title Check missing values
#'
#' @description Checks whether an assay contains missing values.
#'
#' @param data A `QFeatures`.
#' @param i A `numeric(1)` (index) or `character(1)` (name) identifying the 
#' assay to check. Defaults to the last assay.
#'
#' @return A `logical(1)`: `TRUE` if the assay contains at least one `NA`.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' checkNA(subR25prot)
#'
#' @importFrom SummarizedExperiment assay
#'
#' @export
#'
checkNA <- function(data, 
                    i = NULL) {
  if (!inherits(data, "QFeatures")) {
    stop("'data' must be of class 'QFeatures'.")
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
  
  qdata <- SummarizedExperiment::assay(data[[i]])
  return(sum(is.na(qdata)) > 0)
}


#' @title Count pattern
#'
#' @description Counts the number of cells of a dataset which match a given 
#' metacell tag.
#'
#' @param dataSE A `SummarizedExperiment`.
#' @param pattern A `character(1)`, the metacell tag (or pattern) to count. 
#' @param level A `character(1)`, the dataset level. Defaults to the type of 
#' `dataSE` (see [DaparToolshed::typeDataset()]).
#'
#' @return A `numeric(1)`, the number of matching cells.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' countPattern(subR25prot[[length(subR25prot)]], pattern = "Missing POV")
#'
#' @importFrom DaparToolshed typeDataset matchMetacell qMetacell
#'
#' @export
#'
countPattern <- function(dataSE, 
                         pattern, 
                         level = NULL) {
  if (!is.character(pattern) || length(pattern) != 1L || is.na(pattern)) {
    stop("`pattern` must be single, non-missing character strings.")
  }
  if (is.null(level)){
    level <- DaparToolshed::typeDataset(dataSE)
  }
  
  m <- DaparToolshed::matchMetacell(
    DaparToolshed::qMetacell(dataSE),
    pattern = pattern,
    level = level)
  
  return(length(which(m)))
}


#' @title Show log console
#'
#' @description Evaluates an expression and captures its messages, warnings 
#' and errors. They are displayed, with a timestamp and a color, in the app 
#' (in the element `id_notif`) and/or in the R console. The value of `expr` is 
#' not returned: use it for code whose results are assigned as a side effect. 
#' Errors in `expr` are caught and reported, not re-thrown.
#'
#' @param expr The code to get the logs from.
#' @param id_notif  A `character(1)`, the id of the HTML element in which the
#' logs are displayed (see [shinyjs::html()]). If `NULL`, nothing is
#' displayed in the app.
#' @param cond_info A `logical(1)`, whether the messages are displayed.
#' @param cond_warning A `logical(1)`, whether the warnings are displayed.
#' @param cond_error  A `logical(1)`, whether the errors are displayed.
#' @param color_info  A `characer(1)`, the color of the messages.
#' @param color_warning A `characer(1)`, the color of the warnings.
#' @param color_error A `characer(1)`, the color of the errors.
#' @param new_first A `logical(1)`, whether the newest logs are displayed on 
#' top of the older ones.
#' @param console_message A `logical(1)`, whether all info are also displayed 
#' in the console or hidden.
#' @param prefix A `character(1)`, text to display at the beginning of every 
#' log (e.g. `"Imputation"` gives `"[Imputation-INFO]"`).
#'
#' @return A `character` vector with the logs as HTML strings, ordered 
#' according to `new_first` (`character(0)` if there are none).
#'
#' @examples
#' logs <- show_log_console({message("Starting")
#'                          warning("Something looks odd")
#'                          }, prefix = "Demo")
#' logs
#'
#' @importFrom shinyjs html
#'
#' @export
#'
show_log_console <- function(expr,
                             id_notif = NULL,
                             cond_info = TRUE,
                             cond_warning = TRUE,
                             cond_error = TRUE,
                             color_info = "grey",
                             color_warning = "blue",
                             color_error = "red",
                             new_first = TRUE,
                             console_message = TRUE,
                             prefix = "Imputation") {
  prefix <- if (nzchar(prefix)) paste0(prefix, "-") else ""
  notifications <- character(0)
  
  # Handles one condition: console output, storage and display in the app
  report <- function(cond, level, enabled, color) {
    if (!enabled) {
      return(invisible(NULL))
    }
    msg <- sub("[\r\n]+$", "", paste0(conditionMessage(cond), collapse = ""))
    if (!nzchar(msg)) {
      return(invisible(NULL))
    }
    
    if (console_message) {
      message_console(msg, 
                      level = level,
                      info_text = paste0(prefix, "INFO"),
                      warning_text = paste0(prefix, "WARNING"),
                      error_text = paste0(prefix, "ERROR"),
                      color_info = color_info,
                      color_warning = color_warning,
                      color_error = color_error)
    }
    
    entry <- sprintf(
      '<span style="color: %s"><b>[%s%s]</b> <i>%s</i> - %s</span>',
      color, htmltools::htmlEscape(prefix), level,
      format(Sys.time(), "%d-%m-%Y %X"), htmltools::htmlEscape(msg)
    )
    notifications <<- if (new_first) {
      c(entry, notifications)
    } else {
      c(notifications, entry)
    }
    
    if (!is.null(id_notif)) {
      shinyjs::html(
        id_notif,
        paste0("<ul>", paste0("<li>", notifications, "</li>", collapse = ""),
               "</ul>")
      )
    }
    invisible(NULL)
  }
  
  run <- function() {
    withCallingHandlers(
      expr,
      message = function(m) report(m, "INFO", cond_info, color_info),
      warning = function(w) report(w, "WARNING", cond_warning, color_warning)
    )
  }
  
  tryCatch(
    if (console_message) suppressMessages(suppressWarnings(run())) else run(),
    error = function(e) {
      report(e, "ERROR", cond_error, color_error)
      NULL
    }
  )
  
  notifications
}


#' @title Message console
#'
#' @description Prints a timestamped, colored log line in the console.
#'
#' @param msg A `character`, the message (several elements are concatenated).
#' @param level A `character(1)`, the type of log: `"INFO"`, `"WARNING"`, 
#' `"ERROR"` (case-insensitive) or any other text, used as is as label.
#' @param info_text A `character(1)`, the label used for `"INFO"` logs.
#' @param warning_text A `character(1)`, the label used for `"WARNING"` logs.
#' @param error_text A `character(1)`, the label used for `"ERROR"` logs.
#' @param color_info A `character(1)`, the color of `"INFO"` logs.
#' @param color_warning A `character(1)`, the color of `"WARNING"` logs.
#' @param color_error A `character(1)`, the color of `"ERROR"` logs.
#' @param color_other A `character(1)`, the color of the other types of logs.
#'
#' @return Invisibly, `NULL`. Called for its side effect.
#'
#' @examples
#' message_console("Something happened", level = "WARNING")
#'
#' @importFrom insight print_color
#'
#' @export
#'
message_console <- function(msg,
                            level = "INFO",
                            info_text = "INFO",
                            warning_text = "WARNING",
                            error_text = "ERROR",
                            color_info = "grey",
                            color_warning = "blue",
                            color_error = "red",
                            color_other = "black"){
  msg <- paste0(msg, collapse = "")
  
  # Text in the prefix and color depending on message type
  switch(toupper(level), 
         "INFO" = {
           level_text <- info_text
           color <- color_info
         },
         "WARNING" = {
           level_text <- warning_text
           color <- color_warning
         },
         "ERROR" = {
           level_text <- error_text
           color <- color_error
         },
         {level_text <- level
         color <- color_other})
  
  
  # Create message
  msg <- if(!(msg %in% c("\r", "\n", ""))){ paste0("[", level_text, "] ", format(Sys.time(), "%d-%m-%Y %X"), " - ", msg)}
  # Show custom message in console depending on message type
  switch(toupper(level),
         "INFO" = message(insight::print_color(msg, color)),
         "WARNING" = insight::print_color(paste0(msg, "\n"), color),
         "ERROR" = insight::print_color(paste0(msg, "\n"), color),
         cat(insight::print_color(msg, color), sep = "\n")
  )
}
