#' Import a Stock Assessment into an Operating Model
#'
#' `Import()` detects the stock assessment framework from `x` and calls the
#' matching importer to build an operating model ([OM()]). Use
#' [CompareImport()] to check that the OM reproduces the assessment.
#'
#' | `x` | Framework | Importer |
#' |---|---|---|
#' | Directory containing `Report.sso`, path to a `Report.sso` file, or output of `r4ss::SS_output()` | Stock Synthesis (SS3) | [ImportSS()] |
#' | JJM R report file (`*_R.rep`) or the list returned by [ReadJJM()] | Joint Jack Mackerel model | [ImportJJM()] |
#' | Fitted `frasam` object, a list of them, or an `.rda`/`.RData`/`.rds` file containing one | frasam | [ImportFRASAM()] |
#' | Name of a stock in the `bamExtras` package, the object returned by [GetBAMOutput()], or a list with elements `rdat` and `dat` | Beaufort Assessment Model (BAM) | [ImportBAM()] |
#' | Fitted WHAM model (the list returned by `wham::fit_wham()`), or an `.rds`/`.rda`/`.RData` file containing one | Woods Hole Assessment Model (WHAM) | [ImportWHAM()] |
#' | Object returned by `SAMtool::Condition()` | Rapid Conditioning Model | [ImportCondition()] |
#' | Named list in the assessment structure of [ImportAssess()] (with elements `Number` and `Fleet`) | Age-structured assessment | [ImportAssess()] |
#'
#' If an importer cannot build the OM, it stops with an error that names the
#' importer and the assessment, and gives the cause.
#'
#' @param x The assessment output; see the table.
#' @param ... Arguments passed to the importer, e.g., `nSim`, `pYear`, `Name`.
#'
#' @return An [om-class] object.
#' @seealso [CompareImport()], [ImportAssess()]
#' @export
#' @seealso openMSE Technical Manual: [Import OM from a Stock Assessment](https://docs.openmse.com/om-import.html)
Import <- function(x, ...) {
  Framework <- .DetectFramework(x)
  if (Framework == 'SS3' && is.character(x) && length(x) == 1 && file.exists(x) && !dir.exists(x))
    x <- dirname(x)
  switch(Framework,
         SS3 = ImportSS(x, ...),
         JJM = ImportJJM(x, ...),
         frasam = ImportFRASAM(x, ...),
         BAM = ImportBAM(x, ...),
         WHAM = ImportWHAM(x, ...),
         Condition = ImportCondition(x, ...),
         Assess = ImportAssess(x, ...))
}

# an error in an importer names the importer and the assessment, with the original error as its cause
.WithImportError <- function(Importer, expr, Source = NULL) {
  withCallingHandlers(expr, error = function(e) {
    if (inherits(e, 'MSEtool_import_error')) return()
    What <- if (length(Source) == 1) cli::format_inline('{.val {Source}}') else 'the assessment'
    Msg <- c('x' = '{.fn {Importer}} could not import {What}.')
    if (!inherits(e, 'rlang_error'))
      Msg <- c(Msg, 'i' = 'The assessment output may have a structure that {.fn {Importer}} does not support. Please report it at {.url https://github.com/Blue-Matter/MSEtool/issues}.')
    cli::cli_abort(Msg, parent = e, call = NULL, class = 'MSEtool_import_error')
  })
}

.DetectFramework <- function(x) {
  if (is.character(x)) {
    if (length(x) > 1) {
      if (all(dir.exists(x)) && all(vapply(x, \(d) any(grepl('^Report\\.sso', list.files(d))), logical(1))))
        return('SS3')
      cli::cli_abort('{.arg x} must be a single file or directory path.', call = NULL)
    }
    if (dir.exists(x)) {
      Files <- list.files(x)
      if (any(grepl('^Report\\.sso', Files))) return('SS3')
      cli::cli_abort('Could not identify the assessment framework from the files in {.file {x}}.', call = NULL)
    }
    if (file.exists(x)) {
      if (grepl('^Report\\.sso', basename(x))) return('SS3')
      if (grepl('_R\\.rep$', x)) return('JJM')
      if (grepl('\\.(rda|rdata|rds)$', x, ignore.case = TRUE)) {
        Obj <- try(.GetFRASAMObject(x), silent = TRUE)
        if (!inherits(Obj, 'try-error') && .IsFRASAMList(Obj)) return('frasam')
        if (!inherits(Obj, 'try-error') && .IsWHAMFit(Obj)) return('WHAM')
        cli::cli_abort('{.file {x}} does not contain a fitted {.pkg frasam} or WHAM model.', call = NULL)
      }
      cli::cli_abort('Could not identify the assessment framework of {.file {x}}.', call = NULL)
    }
    if (nzchar(system.file(package = 'bamExtras')) && x %in% ListBAMStocks()) return('BAM')
    cli::cli_abort(c('x' = '{.val {x}} is not a file, a directory, or a {.pkg bamExtras} stock.'), call = NULL)
  }

  if (inherits(x, 'conditioned')) return('Condition')
  if (.IsAssessList(x)) return('Assess')
  if (inherits(x, 'JJMrep')) return('JJM')
  if (inherits(x, 'BAMdata') || (is.list(x) && all(c('rdat', 'dat') %in% names(x)))) return('BAM')
  if (.IsFRASAMList(x)) return('frasam')
  if (is.list(x) && (!is.null(x$SS_version) || inherits(x, 'RepList') ||
                     (length(x) && is.list(x[[1]]) && !is.null(x[[1]]$SS_version))))
    return('SS3')
  if (.IsWHAMFit(x)) return('WHAM')
  cli::cli_abort('Could not identify the assessment framework of {.arg x}.', call = NULL)
}

.IsAssessList <- function(x) {
  inherits(x, 'AssessOutput') ||
    (is.list(x) && !isS4(x) && !is.data.frame(x) && all(c('Number', 'Fleet') %in% names(x)))
}

.IsFRASAMList <- function(x) {
  .IsFRASAMFit(x) || (is.list(x) && length(x) > 0 && all(vapply(x, .IsFRASAMFit, logical(1))))
}
