library(testthat)
library(Prostar2)

# ---- Initialization --------------------------------------------------------

make_se <- function(n = 5, ncol = 3, idcol = "id", with_id = TRUE, shift = 0) {
  m <- matrix(seq_len(n * ncol) + shift, nrow = n,
              dimnames = list(paste0("f", seq_len(n)), paste0("s", seq_len(ncol))))
  se <- SummarizedExperiment::SummarizedExperiment(
    assays = list(counts = m),
    colData = data.frame(row.names = colnames(m), group = seq_len(ncol))
  )
  if (with_id) {
    SummarizedExperiment::rowData(se)[[idcol]] <- rownames(m)
  }
  S4Vectors::metadata(se)$idcol <- idcol
  se
}

make_qf <- function(n_assays = 3) {
  assays <- lapply(seq_len(n_assays), function(i) make_se(shift = i * 100))
  names(assays) <- paste0("assay", seq_len(n_assays))
  QFeatures::QFeatures(assays)
}

# removeAssay() triggers an expected MultiAssayExperiment warning
# ("'experiments' dropped; see 'drops()'"). Muffle only that one.
keep_quiet <- function(...) {
  withCallingHandlers(
    keepDatasets(...),
    warning = function(w) {
      if (grepl("experiments' dropped", conditionMessage(w), fixed = TRUE)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

# ---- Tests -----------------------------------------------------------------

## ----- addDatasets -----
test_that("addDatasets errors when object is not a QFeatures", {
  expect_error(addDatasets(list(), make_se(), "new"))
  expect_error(addDatasets(NULL, make_se(), "new"))
  expect_error(addDatasets(make_se(), make_se(), "new"))
})

test_that("addDatasets errors when dataset is not a SummarizedExperiment", {
  qf <- make_qf()
  expect_error(addDatasets(qf, matrix(1:4, 2), "new"))
  expect_error(addDatasets(qf, NULL, "new"))
  expect_error(addDatasets(qf, data.frame(a = 1), "new"))
})

test_that("addDatasets adds the assay with the given name at the end", {
  qf <- make_qf(2)
  res <- addDatasets(qf, make_se(shift = 1000), "new")
  
  expect_s4_class(res, "QFeatures")
  expect_length(res, 3)
  expect_equal(names(res), c("assay1", "assay2", "new"))
  expect_equal(dim(res[["new"]]), c(5, 3))
})

test_that("addDatasets does not modify the original assays", {
  qf <- make_qf(2)
  res <- addDatasets(qf, make_se(shift = 1000), "new")
  
  expect_equal(SummarizedExperiment::assay(res[["assay1"]]), SummarizedExperiment::assay(qf[["assay1"]]))
  expect_equal(SummarizedExperiment::assay(res[["assay2"]]), SummarizedExperiment::assay(qf[["assay2"]]))
})

test_that("addDatasets creates an assayLink using idcol from metadata by default", {
  qf <- make_qf(2)
  res <- addDatasets(qf, make_se(shift = 1000), "new")
  
  link <- QFeatures::assayLink(res, "new")
  expect_s4_class(link, "AssayLink")
  expect_equal(link@from, "assay2")
  expect_equal(link@name, "new")
})

test_that("addDatasets uses the provided linkcol", {
  qf <- QFeatures::QFeatures(list(a1 = make_se(idcol = "myid")))
  new_se <- make_se(idcol = "myid", shift = 1000)
  
  res <- addDatasets(qf, new_se, "new", linkcol = "myid")
  expect_equal(QFeatures::assayLink(res, "new")@from, "a1")
})

test_that("addDatasets warns and adds no link when linkcol is absent from rowData", {
  qf <- make_qf(2)
  
  expect_warning(
    res <- addDatasets(qf, make_se(shift = 1000), "new", linkcol = "does_not_exist"),
    "No rowData corresponding to does_not_exist"
  )
  
  expect_equal(names(res), c("assay1", "assay2", "new"))
  
  # addAssay() creates a default AssayLink with no parent: `from` is NA
  link <- QFeatures::assayLink(res, "new")
  expect_true(all(is.na(link@from)))
})

test_that("addDatasets warns when linkcol is only in the new assay", {
  qf <- QFeatures::QFeatures(list(a1 = make_se(with_id = FALSE)))
  new_se <- make_se(with_id = TRUE, shift = 1000)
  
  expect_warning(
    addDatasets(qf, new_se, "new", linkcol = "id"),
    "No rowData corresponding"
  )
})

test_that("addDatasets warns when linkcol is only in the last existing assay", {
  qf <- QFeatures::QFeatures(list(a1 = make_se(with_id = TRUE)))
  new_se <- make_se(with_id = FALSE, shift = 1000)
  
  expect_warning(
    addDatasets(qf, new_se, "new", linkcol = "id"),
    "No rowData corresponding"
  )
})

test_that("addDatasets errors when a name already exists", {
  qf <- make_qf(2)
  expect_error(addDatasets(qf, make_se(shift = 1000), "assay1"))
})





## ----- keepDatasets -----
test_that("keepDatasets errors when object is missing", {
  expect_error(keepDatasets(), "Provide object to be processed")
})

test_that("keepDatasets warns and returns NULL when object is NULL", {
  expect_warning(res <- keepDatasets(NULL, range = 1), "object is NULL")
  expect_null(res)
})

test_that("keepDatasets errors when object is not a QFeatures", {
  expect_error(keepDatasets(list(1, 2), range = 1),
               "Provide object of class QFeatures")
  expect_error(keepDatasets(make_se(), range = 1),
               "Provide object of class QFeatures")
})

test_that("keepDatasets errors when range is not supplied", {
  expect_error(keepDatasets(make_qf()),
               "Provide range of array to be processed")
})

test_that("keepDatasets errors when range is not numeric", {
  qf <- make_qf()
  expect_error(keepDatasets(qf, range = "assay1"), "Provide numeric range")
  expect_error(keepDatasets(qf, range = TRUE), "Provide numeric range")
})

test_that("keepDatasets errors when range is out of bounds", {
  qf <- make_qf(3)
  expect_error(keepDatasets(qf, range = 0), "consistent with the number of assays")
  expect_error(keepDatasets(qf, range = c(1, 4)), "consistent with the number of assays")
  expect_error(keepDatasets(qf, range = -1), "consistent with the number of assays")
})

test_that("keepDatasets keeps only the selected assays", {
  qf <- make_qf(4)
  
  res <- keep_quiet(qf, range = c(1, 3))
  expect_s4_class(res, "QFeatures")
  expect_length(res, 2)
  expect_equal(names(res), c("assay1", "assay3"))
})

test_that("keepDatasets with a single index keeps one assay", {
  qf <- make_qf(3)
  res <- keep_quiet(qf, range = 2)
  expect_length(res, 1)
  expect_equal(names(res), "assay2")
})

test_that("keepDatasets keeps all assays when range covers everything", {
  qf <- make_qf(3)
  # nothing removed, so no warning is expected
  res <- keepDatasets(qf, range = 1:3)
  expect_length(res, 3)
  expect_equal(names(res), names(qf))
})

test_that("keepDatasets preserves the content of retained assays", {
  qf <- make_qf(3)
  res <- keep_quiet(qf, range = c(2, 3))
  expect_equal(SummarizedExperiment::assay(res[["assay2"]]), SummarizedExperiment::assay(qf[["assay2"]]))
  expect_equal(SummarizedExperiment::assay(res[["assay3"]]), SummarizedExperiment::assay(qf[["assay3"]]))
})

test_that("keepDatasets works on objects built with addDatasets", {
  qf <- make_qf(2)
  qf <- addDatasets(qf, make_se(shift = 1000), "new")
  res <- keep_quiet(qf, range = c(1, 3))
  expect_equal(names(res), c("assay1", "new"))
})
