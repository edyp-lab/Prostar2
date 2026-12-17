#' @title Datasets processing
#'
#' @description
#' Methods for manipulating datasets stored in [QFeatures::QFeatures] objects.
#' A `QFeatures` object contains a collection of assays, each represented as
#' a `SummarizedExperiment` object.
#'
#' \describe{
#'   \item{`addDatasets(object, dataset, name, linkcol)`}{Adds a new dataset
#'   (assay) to a `QFeatures` object under a user-defined name. If possible,
#'   an assay link is created between the last existing assay and the new one.}
#'   \item{`keepDatasets(object, range)`}{Keeps only the selected datasets
#'   (assays) and removes all others. The original assay order is preserved.}
#' }
#'
#' @param object An object of class `QFeatures`.
#' @param dataset A `SummarizedExperiment` object to be added.
#' @param name A `character(1)` giving the name of the new assay. Must not
#'   already be used by another assay.
#' @param linkcol A `character(1)` naming the `rowData` column used to create
#'   the assay link. If `NULL`, the `idcol` stored in the metadata of the last
#'   existing assay is used.
#' @param range A `numeric` vector of assay indices, or a `character` vector of
#'   assay names, to retain. Defaults to all assays.
#'
#' @return A processed `QFeatures` object.
#'
#' @examples
#' data(subR25prot, package = "DaparToolshed")
#' newSE <- subR25prot[[1]]
#'
#' qf <- addDatasets(subR25prot, newSE, name = "SE2", linkcol = "Protein_IDs")
#' qf
#'
#' keepDatasets(qf, range = 2)
#'
#' @name dataset-processing
#'
#' @importFrom QFeatures addAssay addAssayLink removeAssay
#' @importFrom SummarizedExperiment rowData
#' @importFrom S4Vectors metadata setdiff
#'
NULL


#' @rdname dataset-processing
#'
#' @export
#'
addDatasets <- function(object, 
                        dataset, 
                        name, 
                        linkcol = NULL) {
  if (!inherits(object, "QFeatures")) {
    stop("`object` must be of class 'QFeatures'.")
  }
  if (!inherits(dataset, "SummarizedExperiment")) {
    stop("`dataset` must be of class 'SummarizedExperiment'.")
  }
  if (!is.character(name) || length(name) != 1L || is.na(name) || !nzchar(name)) {
    stop("`name` must be a single non-empty character string.")
  }
  if (name %in% names(object)) {
    txt <- paste0("An assay named '", name, "' already exists.")
    stop(txt)
  }
  if (!is.null(linkcol) &&
    (!is.character(linkcol) || length(linkcol) != 1L || is.na(linkcol))) {
    stop("`linkcol` must be NULL or a single character string.")
  }

  # Remember the last existing assay (if any) before adding the new one
  lastAssay <- if (length(object) > 0L) names(object)[length(object)] else NULL

  object <- QFeatures::addAssay(object, dataset, name = name)

  # Nothing to link to when the object was empty
  if (is.null(lastAssay)) {
    return(object)
  }

  if (is.null(linkcol)) {
    linkcol <- S4Vectors::metadata(object[[lastAssay]])$idcol
  }

  if (is.null(linkcol)) {
    txt <- paste0(
      "No `linkcol` supplied and no 'idcol' found in the metadata of assay '",
      lastAssay, "'. No assayLink added."
    )
    warning(txt)
    return(object)
  }

  inFrom <- linkcol %in% colnames(SummarizedExperiment::rowData(object[[lastAssay]]))
  inTo <- linkcol %in% colnames(SummarizedExperiment::rowData(object[[name]]))

  if (!inFrom || !inTo) {
    txt <- paste0(
      "Column '", linkcol, "' is missing from the rowData of ",
      paste(c(if (!inFrom) paste0("assay '", lastAssay, "'"), if (!inTo) paste0("assay '", name, "'")),
        collapse = " and "
      ), ". No assayLink added."
    )
    warning(txt)
    return(object)
  }

  object <- QFeatures::addAssayLink(object,
    from = lastAssay,
    to = name,
    varFrom = linkcol,
    varTo = linkcol
  )

  return(object)
}


#' @rdname dataset-processing
#'
#' @export
#'
keepDatasets <- function(object, 
                         range = seq_along(object)) {
  if (missing(object)) {
    stop("Provide the object to be processed.")
  }
  if (is.null(object)) {
    warning("`object` is NULL.")
    return(NULL)
  }
  if (!inherits(object, "QFeatures")) {
    stop("`object` must be of class 'QFeatures'.")
  }

  n <- length(object)

  if (is.character(range)) {
    unknown <- setdiff(range, names(object))
    if (length(unknown) > 0L) {
      txt <- paste0("Unknown assay name(s): ", paste(unknown, collapse = ", "))
      stop(txt)
    }
    range <- match(range, names(object))
  } else if (is.numeric(range)) {
    if (anyNA(range) || any(range != round(range))) {
      stop("`range` must contain whole, non-missing numbers.")
    }
    if (length(range) > 0L && (min(range) < 1 || max(range) > n)) {
      txt <- paste0("`range` must contain values between 1 and ", n, ".")
      stop(txt)
    }
  } else {
    stop("`range` must be a numeric or character vector.")
  }

  range <- unique(as.integer(range))
  if (length(range) == 0L) {
    stop("`range` must select at least one assay.")
  }

  toRemove <- S4Vectors::setdiff(seq_len(n), range)
  if (length(toRemove) > 0L) {
    object <- QFeatures::removeAssay(object, toRemove)
  }

  return(object)
}
