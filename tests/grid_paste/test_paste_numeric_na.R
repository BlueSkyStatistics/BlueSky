# Tests that BSkyMultipleEditDataGrid (paste and undo in the data grid) keeps a numeric or integer column numeric
# when the incoming values contain missing values. An NA, a blank, or the text "NA" is a missing value, not text
# that failed to convert. Before the fix, undoing a paste over a cell that was NA turned the whole column character.
#
# Usage:  Rscript test_paste_numeric_na.R [--dev]
#   --dev   test BSkyMultipleEditDataGrid from this repo's R/GridOperations.R instead of the installed package
# The last line says RESULT: PASS or RESULT: FAIL. On Windows, R crashes on exit once BlueSky is loaded,
# so read the RESULT line rather than the exit status.

suppressMessages(library(BlueSky))
# The paste path calls readr's locale() unqualified; the app attaches readr at startup, so do the same
suppressMessages(library(readr))

args <- commandArgs(trailingOnly = TRUE)
scriptDir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))

if ("--dev" %in% args) {
	# Take the function from the source file and run it inside the BlueSky namespace so its helpers resolve
	exprs <- parse(file.path(scriptDir, "..", "..", "R", "GridOperations.R"), encoding = "UTF-8")
	def <- Filter(function(e) is.call(e) && as.character(e[[1]]) %in% c("<-", "=") &&
	                          identical(as.character(e[[2]]), "BSkyMultipleEditDataGrid"), exprs)
	if (length(def) != 1) stop("BSkyMultipleEditDataGrid not found in R/GridOperations.R")
	editGrid <- eval(def[[1]][[3]], envir = asNamespace("BlueSky"))
	cat("Testing BSkyMultipleEditDataGrid from R/GridOperations.R\n")
} else {
	editGrid <- BlueSky::BSkyMultipleEditDataGrid
	cat("Testing BSkyMultipleEditDataGrid from the installed BlueSky package", as.character(packageVersion("BlueSky")), "\n")
}

# Writes `data` (one column, as the grid's undo sends it) or `clipboardText` (as a paste sends it)
# into rows 2-4 of column x of a 5-row dataset whose column x starts as `start`.
# Returns the column afterwards and the function's return code (1 = column class changed).
runEdit <- function(start, data = NULL, clipboardText = NULL) {
	.GlobalEnv$pn_test <- data.frame(x = start, y = 1:5)
	code <- if (is.null(clipboardText)) {
		editGrid(startRow = 2, startCol = 1, noOfRows = 3, noOfCols = 1, data = data, dataSetNameOrIndex = "pn_test")
	} else {
		editGrid(startRow = 2, startCol = 1, noOfRows = 3, noOfCols = 1, data = NA, dataSetNameOrIndex = "pn_test",
		         clipboardText = clipboardText)
	}
	list(x = .GlobalEnv$pn_test$x, code = code)
}

num <- c(1.5, 2.5, 3.5, 4.5, 5.5)
int <- 1:5
cases <- list(
	# name, starting column, how it is written, expected class, expected column
	list("numeric: undo restores an NA",          num, list(data = c("7.5", NA, "8.5")),   "numeric",   c(1.5, 7.5, NA, 8.5, 5.5)),
	list("numeric: the text NA",                  num, list(data = c("7.5", "NA", "8.5")), "numeric",   c(1.5, 7.5, NA, 8.5, 5.5)),
	list("numeric: a blank cell",                 num, list(data = c("7.5", "", "8.5")),   "numeric",   c(1.5, 7.5, NA, 8.5, 5.5)),
	list("numeric: a cell of spaces",             num, list(data = c("7.5", "  ", "8.5")), "numeric",   c(1.5, 7.5, NA, 8.5, 5.5)),
	list("numeric: all missing",                  num, list(data = c(NA, NA, NA)),         "numeric",   c(1.5, NA, NA, NA, 5.5)),
	list("integer: undo restores an NA",          int, list(data = c("7", NA, "8")),       "integer",   c(1L, 7L, NA, 8L, 5L)),
	list("integer: decimals widen to numeric",    int, list(data = c("7.5", NA, "8")),     "numeric",   c(1, 7.5, NA, 8, 5)),
	list("numeric: real text makes it character", num, list(data = c("7.5", "abc", NA)),  "character", c("1.5", "7.5", "abc", NA, "5.5")),
	list("numeric: paste with NA in the clipboard", num, list(clipboardText = "7.5\nNA\n8.5\n"), "numeric", c(1.5, 7.5, NA, 8.5, 5.5))
)

failed <- 0
for (cs in cases) {
	name <- cs[[1]]; how <- cs[[3]]; wantClass <- cs[[4]]; want <- cs[[5]]
	run <- tryCatch(
		{ invisible(capture.output(r <- runEdit(cs[[2]], data = how$data, clipboardText = how$clipboardText))); r },
		error = function(e) list(x = paste("error:", conditionMessage(e)), code = NA))
	ok <- identical(class(run$x)[1], wantClass) && isTRUE(all.equal(run$x, want, check.attributes = FALSE))
	if (!ok) failed <- failed + 1
	cat(sprintf("%-4s %-41s got %s [%s]\n", if (ok) "ok" else "FAIL", name, class(run$x)[1],
	            paste(ifelse(is.na(run$x), "NA", run$x), collapse = ", ")))
}

cat(sprintf("\n%d of %d checks passed\n", length(cases) - failed, length(cases)))
cat(if (failed) "RESULT: FAIL\n" else "RESULT: PASS\n")
quit(status = if (failed) 1 else 0)
