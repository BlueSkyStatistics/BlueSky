# Tests BSkyMakeColumnNumericNew (Make Numeric) in every locale of TestDatasets/CSV/MakeNumeric (issues #1875, #1886).
# For each locale it switches R's LC_MONETARY (the only setting Make Numeric reads), loads that locale's CSV,
# runs Make Numeric on every column and compares the result with expected_results.csv.
#
# Usage:  Rscript test_make_numeric_locales.R [--dev] [--datasets=path/to/TestDatasets] [--locales=de-DE,fr-FR]
#   --dev        test BSkyMakeColumnNumericNew from this repo's R/column_properties.r instead of the installed package
#   --datasets   the TestDatasets repo (default: the TestDatasets folder next to the BlueSky repo)
#   --locales    only these locales (default: all)
#   --ctype      also switch LC_CTYPE (the character set), e.g. --ctype=Spanish_Spain.1252 as on a Spanish machine
# The last line says RESULT: PASS or RESULT: FAIL. Exit status 1 on failure where R exits cleanly; on Windows,
# R crashes on exit once BlueSky is loaded, so read the RESULT line there. Locale names are Windows names; on macOS/Linux de-DE is tried as de_DE.UTF-8.

suppressMessages(library(BlueSky))

args <- commandArgs(trailingOnly = TRUE)
argValue <- function(name, default) {
	hit <- grep(paste0("^--", name, "="), args, value = TRUE)
	if (length(hit)) sub(paste0("^--", name, "="), "", hit[1]) else default
}
scriptDir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
testDatasets <- argValue("datasets", file.path(scriptDir, "..", "..", "..", "TestDatasets"))
dataDir <- file.path(normalizePath(testDatasets, mustWork = TRUE), "CSV", "MakeNumeric")
onlyLocales <- argValue("locales", "")
# The app's R on a Spanish or German Windows machine runs with a Windows-1252 character set
# (LC_CTYPE=Spanish_Spain.1252), not UTF-8 as Rscript does. --ctype=Spanish_Spain.1252 tests that way
ctype <- argValue("ctype", "")
if (nzchar(ctype)) {
	if (!nzchar(suppressWarnings(Sys.setlocale("LC_CTYPE", ctype)))) stop("R cannot switch LC_CTYPE to '", ctype, "'")
	cat("LC_CTYPE:", Sys.getlocale("LC_CTYPE"), "\n")
}

if ("--dev" %in% args) {
	# Take the function from the source file and run it inside the BlueSky namespace so its helpers resolve
	exprs <- parse(file.path(scriptDir, "..", "..", "R", "column_properties.r"), encoding = "UTF-8")
	def <- Filter(function(e) is.call(e) && as.character(e[[1]]) %in% c("<-", "=") &&
	                          identical(as.character(e[[2]]), "BSkyMakeColumnNumericNew"), exprs)
	if (length(def) != 1) stop("BSkyMakeColumnNumericNew not found in R/column_properties.r")
	makeNumeric <- eval(def[[1]][[3]], envir = asNamespace("BlueSky"))
	cat("Testing BSkyMakeColumnNumericNew from R/column_properties.r\n")
} else {
	makeNumeric <- BlueSky::BSkyMakeColumnNumericNew
	cat("Testing BSkyMakeColumnNumericNew from the installed BlueSky package", as.character(packageVersion("BlueSky")), "\n")
}

# BSkyFunctionInit() looks 10 frames up the call stack, as it would be when called from the app
callDeep <- function(n, f) if (n == 0) f() else callDeep(n - 1, f)

runMakeNumeric <- function(values) {
	.GlobalEnv$mn_test <- data.frame(x = values, stringsAsFactors = FALSE)
	BSkyLoadRefresh("mn_test")
	warn <- character(0)
	withCallingHandlers(
		callDeep(12, function() makeNumeric("x", "mn_test")),
		warning = function(w) { warn <<- c(warn, conditionMessage(w)); invokeRestart("muffleWarning") })
	list(result = .GlobalEnv$mn_test$x, warning = paste(warn, collapse = " "))
}

rLocaleName <- function(loc) {
	if (loc == "C" || .Platform$OS.type == "windows") return(loc)
	paste0(sub("-", "_", loc), ".UTF-8")
}

expected <- read.csv(file.path(dataDir, "expected_results.csv"), colClasses = "character", encoding = "UTF-8")
if (nzchar(onlyLocales)) expected <- expected[expected$locale %in% strsplit(onlyLocales, ",")[[1]], ]
if (!nrow(expected)) stop("No expected results to test")

savedMonetary <- Sys.getlocale("LC_MONETARY")
results <- list()
notes <- character(0)

for (loc in unique(expected$locale)) {
	rows <- expected[expected$locale == loc, ]
	name <- rLocaleName(loc)
	if (!nzchar(suppressWarnings(Sys.setlocale("LC_MONETARY", name)))) {
		notes <- c(notes, sprintf("%s: SKIPPED, R cannot switch to locale '%s' on this machine", loc, name))
		next
	}

	# Report when this machine's separators differ from the ones the dataset was written for (e.g. on macOS)
	lc <- Sys.localeconv()
	codes <- function(s) if (nzchar(s)) sprintf("U+%04X", utf8ToInt(enc2utf8(s))) else "none"
	if (loc != "C" && (enc2utf8(lc[["mon_decimal_point"]]) != rows$decimal[1] || codes(lc[["mon_thousands_sep"]]) != rows$grouping[1])) {
		notes <- c(notes, sprintf("%s: this machine reports decimal '%s' and thousands %s; the dataset uses '%s' and %s",
		                          loc, lc[["mon_decimal_point"]], codes(lc[["mon_thousands_sep"]]), rows$decimal[1], rows$grouping[1]))
	}

	data <- read.csv(file.path(dataDir, rows$file[1]), sep = rows$field_sep[1], colClasses = "character",
	                 encoding = "UTF-8", na.strings = character(0), check.names = FALSE)

	for (i in seq_len(nrow(rows))) {
		r <- rows[i, ]
		input <- data[[r$column]]
		run <- runMakeNumeric(input)
		if (r$outcome == "converts") {
			want <- suppressWarnings(as.numeric(strsplit(r$expected_values, "|", fixed = TRUE)[[1]]))
			ok <- is.numeric(run$result) && identical(is.na(run$result), is.na(want)) &&
			      isTRUE(all.equal(run$result[!is.na(want)], want[!is.na(want)]))
			got <- if (is.numeric(run$result)) paste(run$result, collapse = "|") else paste("refused:", run$warning)
		} else {
			ok <- identical(run$result, input) && grepl("Conversion failed", run$warning, fixed = TRUE)
			got <- if (is.numeric(run$result)) paste(run$result, collapse = "|") else "refused"
		}
		results[[length(results) + 1]] <- data.frame(locale = loc, column = r$column, expected = r$outcome,
			expected_values = r$expected_values, got = got, pass = ok, stringsAsFactors = FALSE)
	}
}
invisible(Sys.setlocale("LC_MONETARY", savedMonetary))

results <- do.call(rbind, results)
failed <- results[!results$pass, ]

for (n in notes) cat("NOTE ", n, "\n", sep = "")
if (nrow(failed)) {
	cat("\nFAILED:\n")
	for (i in seq_len(nrow(failed))) with(failed[i, ], cat(sprintf("  %-6s %-17s expected %s %s, got %s\n",
		locale, column, expected, expected_values, got)))
}
byLocale <- tapply(results$pass, results$locale, function(p) sprintf("%d/%d", sum(p), length(p)))
cat("\nPassed per locale:\n")
print(noquote(byLocale))
cat(sprintf("\n%d of %d checks passed in %d locales\n", sum(results$pass), nrow(results), length(byLocale)))
# Read this line, not the exit status: with BlueSky loaded, R 4.4.3 on Windows crashes on exit (-1073741569)
cat(if (nrow(failed)) "RESULT: FAIL\n" else "RESULT: PASS\n")
quit(status = if (nrow(failed)) 1 else 0)
