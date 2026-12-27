# Tests BSkyPseudoR2: pseudo R-squared for glm, polr and multinom models, with and without weights.
# A model fitted with frequency weights must give the same six values as the same model fitted to one
# row per case. Before the fix (pscl::pR2), Cox-Snell (r2ML) and Nagelkerke (r2CU) were 1.0000 for the
# Logistic Regression dialog on Titanic with Freq as weights. Without weights the values must match pscl::pR2.
#
# Usage:  Rscript test_pseudo_r2.R [--dev]
#   --dev   test BSkyPseudoR2 from this repo's R/BSkyPseudoR2.R instead of the installed package
# The last line says RESULT: PASS or RESULT: FAIL. On Windows, R crashes on exit once BlueSky is loaded,
# so read the RESULT line rather than the exit status.

suppressMessages(library(BlueSky))
suppressMessages(library(MASS))
suppressMessages(library(nnet))
hasPscl <- suppressMessages(requireNamespace("pscl", quietly = TRUE))

args <- commandArgs(trailingOnly = TRUE)
scriptDir <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])))

if ("--dev" %in% args) {
	# Load the functions from the source file into the BlueSky namespace's environment
	env <- new.env(parent = asNamespace("BlueSky"))
	sys.source(file.path(scriptDir, "..", "..", "R", "BSkyPseudoR2.R"), envir = env)
	pseudoR2 <- env$BSkyPseudoR2
	cat("Testing BSkyPseudoR2 from R/BSkyPseudoR2.R\n")
} else {
	pseudoR2 <- BlueSky::BSkyPseudoR2
	cat("Testing BSkyPseudoR2 from the installed BlueSky package", as.character(packageVersion("BlueSky")), "\n")
}

failures <- 0
check <- function(what, ok) {
	cat(if (isTRUE(ok)) "ok  " else "FAIL", what, "\n")
	if (!isTRUE(ok)) failures <<- failures + 1
}
same <- function(a, b, tol = 1e-6) isTRUE(all.equal(unname(as.numeric(a)), unname(as.numeric(b)), tolerance = tol))
quiet <- function(expr) { out <- utils::capture.output(value <- expr); list(value = value, printed = out) }
expand <- function(d, w) d[rep(seq_len(nrow(d)), d[[w]]), setdiff(names(d), w)]

# 1. The Logistic Regression dialog's model on Titanic, weighted by Freq, exactly as the dialog writes it
Titanic <- as.data.frame(datasets::Titanic)
m <- glm(Survived ~ Class + Sex + Age, weights = Titanic$Freq, family = binomial(link = "logit"), na.action = na.exclude,
         data = stats::na.omit(Titanic[, c("Class", "Sex", "Age", "Survived", "Freq")]))
long <- glm(Survived ~ Class + Sex + Age, family = binomial(link = "logit"), data = expand(Titanic, "Freq"))
r <- quiet(pseudoR2(m))
rl <- pseudoR2(long)
check("Titanic, weighted: same as one row per person", same(r$value, rl))
check("Titanic, weighted: Cox-Snell is 0.2244", same(r$value[["r2ML"]], 0.2244, tol = 1e-3))
check("Titanic, weighted: Nagelkerke is 0.3135", same(r$value[["r2CU"]], 0.3135, tol = 1e-3))
check("Titanic, weighted: McFadden is 0.2020", same(r$value[["McFadden"]], 0.2020, tol = 1e-3))
check("Titanic, weighted: n is 2201 people", attr(r$value, "n") == 2201)
check("prints nothing", length(r$printed) == 0)

# 2. Unweighted models: the same as pscl::pR2
if (hasPscl) {
	pscl <- function(model) suppressMessages(quiet(pscl::pR2(model))$value)
	m2 <- glm(am ~ wt + hp, family = binomial, data = mtcars)
	check("mtcars logistic, no weights: same as pscl::pR2", same(pseudoR2(m2), pscl(m2)))
	mt <- mtcars; mt$wt[c(3, 7)] <- NA
	m3 <- glm(am ~ wt + hp, family = binomial, data = mt, na.action = na.exclude)
	check("missing values with na.exclude: same as pscl::pR2", same(pseudoR2(m3), pscl(m3)))
	m4 <- glm(mpg ~ wt + hp, family = gaussian, data = mtcars)
	check("gaussian glm (dispersion counted): same as pscl::pR2", same(pseudoR2(m4), pscl(m4)))
	m5 <- glm(carb ~ wt + hp, family = poisson, data = mtcars)
	check("poisson glm: same as pscl::pR2", same(pseudoR2(m5), pscl(m5)))
	p1 <- polr(Sat ~ Infl + Type + Cont, data = expand(housing, "Freq"), Hess = TRUE)
	check("polr, no weights: same as pscl::pR2", same(pseudoR2(p1), pscl(p1)))
	mn1 <- quiet(multinom(Sat ~ Infl + Type + Cont, data = expand(housing, "Freq")))$value
	check("multinom, no weights: same as pscl::pR2", same(pseudoR2(mn1), pscl(mn1), tol = 1e-5))
} else {
	cat("skip pscl comparisons: pscl is not installed\n")
}

# 3. A binomial model given as successes and failures (trials are the weights)
agg <- aggregate(cbind(yes = Survived == "Yes", no = Survived == "No") ~ Class + Sex + Age, data = expand(Titanic, "Freq"), FUN = sum)
mb <- glm(cbind(yes, no) ~ Class + Sex + Age, family = binomial, data = agg)
rb <- pseudoR2(mb)
check("successes and failures: G2 and Cox-Snell as for one row per person", same(rb[c("G2", "r2ML")], rl[c("G2", "r2ML")]))
check("successes and failures: n is 2201 trials", attr(rb, "n") == 2201)
# (pscl::pR2 can't refit this model: its refit loses the yes and no columns)
mb0 <- glm(cbind(yes, no) ~ 1, family = binomial, data = agg)
check("successes and failures: McFadden from the model's own log-likelihoods", same(rb[["McFadden"]], 1 - as.numeric(logLik(mb)) / as.numeric(logLik(mb0))))

# 4. polr and multinom with frequency weights (MASS::housing, Freq)
pw <- polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing, Hess = TRUE)
pl <- polr(Sat ~ Infl + Type + Cont, data = expand(housing, "Freq"), Hess = TRUE)
check("polr, weighted: same as one row per case", same(pseudoR2(pw), pseudoR2(pl), tol = 1e-5))
mw <- quiet(multinom(Sat ~ Infl + Type + Cont, weights = Freq, data = housing))$value
ml <- quiet(multinom(Sat ~ Infl + Type + Cont, data = expand(housing, "Freq")))$value
rw <- quiet(pseudoR2(mw))
check("multinom, weighted: same as one row per case", same(rw$value, pseudoR2(ml), tol = 1e-4))
check("multinom: prints nothing (no fitting trace)", length(rw$printed) == 0)

# 5. Weights that aren't whole numbers: still computed, with a warning
mtw <- mtcars; mtw$w <- seq(0.5, 2, length.out = nrow(mtw))
mf <- suppressWarnings(glm(am ~ wt, family = binomial, data = mtw, weights = w))
warnings <- character(0)
invisible(withCallingHandlers(pseudoR2(mf), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }))
check("non-integer weights: warns that they are treated as frequency weights", any(grepl("frequency weights", warnings)))
warnings <- character(0)
invisible(withCallingHandlers(pseudoR2(m), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") }))
check("whole-number weights: no warning", length(warnings) == 0)

cat(sprintf("\nRESULT: %s (%d failure%s)\n", if (failures == 0) "PASS" else "FAIL", failures, if (failures == 1) "" else "s"))
