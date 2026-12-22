# Writes the Make Numeric locale test datasets (issues #1875, #1886) into the TestDatasets repo:
#   TestDatasets/CSV/MakeNumeric/make_numeric_<locale>.csv   one file per locale, numbers written that locale's way
#   TestDatasets/CSV/MakeNumeric/expected_results.csv        what BSkyMakeColumnNumericNew must do with each column
#
# The separators are written down here (as Windows 11 reports them), not read from this machine, so the files
# are the same wherever they are generated. Expected results come from the rules below, never from running
# Make Numeric, so the test cannot pass just because the function agrees with itself.
#
# Usage:  Rscript generate_locale_datasets.R [path/to/TestDatasets]
#         (default: the TestDatasets folder next to the BlueSky repo)

args <- commandArgs(trailingOnly = TRUE)
scriptDir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))
testDatasets <- if (length(args) >= 1) args[1] else file.path(scriptDir, "..", "..", "..", "TestDatasets")
outDir <- file.path(normalizePath(testDatasets, mustWork = TRUE), "CSV", "MakeNumeric")
dir.create(outDir, recursive = TRUE, showWarnings = FALSE)

NBSP  <- "\u00a0"   # no-break space
NNBSP <- "\u202f"   # narrow no-break space
RSQ   <- "\u2019"   # right single quotation mark (Swiss apostrophe)

# locale, UI language it stands for, decimal point, thousands separator (LC_MONETARY on Windows 11)
locales <- read.table(header = TRUE, stringsAsFactors = FALSE, sep = "|", quote = "", text = paste(
	"locale|ui_language|decimal|grouping",
	"en-US|en|.|,", "en-GB|en|.|,", "en-IN|en|.|,",
	"de-DE|de|,|.", "de-AT|de|,|.", "de-CH|de|.|\u2019",
	"es-ES|es|,|.", "es-MX|es|.|,",
	"fr-FR|fr|,|\u202f", "fr-CA|fr|,|\u00a0", "fr-CH|fr|.|\u202f",
	"it-IT|it|,|.", "it-CH|it|.|\u2019",
	"pt-BR|pt|,|.", "pt-PT|pt|,|\u00a0",
	"ro-RO|ro|,|.", "tr-TR|tr|,|.",
	"ar-SA|ar|.|,", "ar-EG|ar|.|,",
	"ja-JP|ja|.|,", "ko-KR|ko|.|,", "zh-CN|zh_cn|.|,", "zh-TW|zh_tw|.|,",
	"pl-PL||,|\u00a0", "ru-RU||,|\u00a0", "sv-SE||,|\u00a0", "nl-NL||,|.",
	"C||.|,",   # no locale: Make Numeric falls back to . and , (a macOS app started from Finder)
	sep = "\n"), encoding = "UTF-8")

# Write x with decimal point d and thousands separator g (g = "" for no grouping)
fmt <- function(x, d, g) {
	vapply(x, function(v) {
		s <- format(abs(v), scientific = FALSE, trim = TRUE, drop0trailing = TRUE, nsmall = 0, digits = 15)
		parts <- strsplit(s, ".", fixed = TRUE)[[1]]
		int <- parts[1]
		if (nzchar(g) && nchar(int) > 3) {
			rev_int <- paste(rev(strsplit(int, "")[[1]]), collapse = "")
			groups <- regmatches(rev_int, gregexpr(".{1,3}", rev_int))[[1]]
			int <- paste(rev(strsplit(paste(groups, collapse = "\u0001"), "")[[1]]), collapse = "")
			int <- gsub("\u0001", g, int, fixed = TRUE)
		}
		out <- if (length(parts) == 2) paste0(int, d, parts[2]) else int
		if (v < 0) paste0("-", out) else out
	}, character(1), USE.NAMES = FALSE)
}

isSpace <- function(g) g %in% c(" ", NBSP, NNBSP)
collapse <- function(x) paste(ifelse(is.na(x), "NA", format(x, scientific = FALSE, drop0trailing = TRUE, trim = TRUE, digits = 15)), collapse = "|")

grouped  <- c(1234567.89, 22471097, 0.5, -1234, 58169812)
plain    <- c(1234.56, 0.5, -3.25, 100, 7)
english  <- c("2,553", "1,262", "3,000", "45,120", "999")   # the #1875 / #1886 style: English thousands, no decimals

expected <- list()
for (i in seq_len(nrow(locales))) {
	L <- locales[i, ]; d <- L$decimal; g <- L$grouping
	other_d <- if (d == ",") "." else ","

	cols <- list(
		grouped          = fmt(grouped, d, g),
		plain            = fmt(plain, d, ""),
		space            = fmt(grouped, d, " "),
		nbsp             = fmt(grouped, d, NBSP),
		narrow_nbsp      = fmt(grouped, d, NNBSP),
		apostrophe       = fmt(grouped, d, "'"),
		apostrophe_curly = fmt(grouped, d, RSQ),
		missing          = c(fmt(1234, d, g), "", "   ", fmt(5678901, d, g), ""),
		misgrouped       = c(paste0("12", g, "34"), paste0("1", g, "234"), paste0("1", g, "23", g, "456"), "5", "7"),
		other_format     = c(fmt(1234.56, other_d, d), fmt(22471097, other_d, d), "5", "7", "9"),
		english_small    = english
	)

	# Expected outcome per column
	conv <- function(v) list(outcome = "converts", values = collapse(v))
	refused <- list(outcome = "refused", values = "")
	exp <- list(
		grouped = conv(grouped), plain = conv(plain), space = conv(grouped), nbsp = conv(grouped),
		narrow_nbsp = conv(grouped), apostrophe = conv(grouped), apostrophe_curly = conv(grouped),
		missing = conv(c(1234, NA, NA, 5678901, NA)),
		# Groups that are not 3 digits are refused. Spaces are removed before the grouping check, so locales that
		# group with a space cannot tell "12 34" from "1234" and convert it
		misgrouped = if (isSpace(g)) conv(c(1234, 1234, 123456, 5, 7)) else refused,
		# The opposite convention ("1.234,56" on an English machine) is refused, never misread
		other_format = refused,
		# "2,553" is a decimal where , is the decimal point, a thousand where , groups thousands,
		# and unreadable where it is neither (de-CH, it-CH, fr-CH)
		english_small = if (d == ",") conv(c(2.553, 1.262, 3, 45.12, 999))
		                else if (g == ",") conv(c(2553, 1262, 3000, 45120, 999)) else refused
	)

	fieldSep <- if (d == ",") ";" else ","   # what Excel uses for that region
	file <- paste0("make_numeric_", L$locale, ".csv")
	df <- data.frame(id = 1:5, cols, check.names = FALSE, stringsAsFactors = FALSE)
	con <- file(file.path(outDir, file), open = "wb")
	write.table(df, con, sep = fieldSep, quote = TRUE, row.names = FALSE, fileEncoding = "", eol = "\n")
	close(con)

	for (cn in names(exp)) {
		expected[[length(expected) + 1]] <- data.frame(
			locale = L$locale, ui_language = L$ui_language,
			decimal = d, grouping = sprintf("U+%04X", utf8ToInt(g)),
			file = file, field_sep = fieldSep, column = cn,
			outcome = exp[[cn]]$outcome, expected_values = exp[[cn]]$values, stringsAsFactors = FALSE)
	}
}

expected <- do.call(rbind, expected)
con <- file(file.path(outDir, "expected_results.csv"), open = "wb")
write.csv(expected, con, row.names = FALSE, fileEncoding = "", eol = "\n")
close(con)
cat("Wrote", nrow(locales), "datasets and", nrow(expected), "expected results to", outDir, "\n")
