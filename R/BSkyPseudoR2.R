############################################################################################
# Pseudo R-squared measures for a fitted model: the six values pscl::pR2 gives (llh, llhNull,
# G2, McFadden, r2ML, r2CU), with the number of cases taken from the model's weights.
#
# For a glm, pscl::pR2 takes the number of cases from nobs(), which counts the rows with a
# non-zero weight. When the glm is fitted with frequency weights (each row stands for `weight`
# cases, like Freq in the Titanic table), that is far too few, and Cox-Snell (r2ML) and
# Nagelkerke (r2CU) come out near 1: 1.0000 for Survived ~ Class + Sex + Age on Titanic, where
# the right values are 0.2244 and 0.3135. Here a glm's number of cases is the sum of its prior
# weights (the number of rows when it has none). McFadden only uses the two log-likelihoods,
# so it is the same either way. polr (MASS) and multinom (nnet), the other models the Pseudo
# R-squared dialog lists, already count their weights in logLik(), so they keep that count.
#
# A binomial glm given as cbind(successes, failures) keeps pscl's log-likelihood, which includes
# the binomial coefficients: G2 and Cox-Snell are the same as for one row per case, McFadden and
# Nagelkerke are not (as with pscl::pR2).
#
# Prints nothing (pscl::pR2 prints "fitting null model for pseudo-r2").
#
# model  a fitted model
# Returns a named numeric vector: llh, llhNull, G2, McFadden, r2ML, r2CU. Its "n" attribute is
# the number of cases used.
############################################################################################
BSkyPseudoR2 <- function(model)
{
	llh = as.numeric(stats::logLik(model))
	llhNull = BSkyNullLogLik(model)
	n = BSkyCaseCount(model)

	G2 = -2 * (llhNull - llh)
	McFadden = 1 - llh / llhNull
	r2ML = 1 - exp(-G2 / n)
	r2ML.max = 1 - exp(2 * llhNull / n)
	r2CU = r2ML / r2ML.max

	out = c(llh = llh, llhNull = llhNull, G2 = G2, McFadden = McFadden, r2ML = r2ML, r2CU = r2CU)
	attr(out, "n") = n
	out
}

# Log-likelihood of the intercept-only model, fitted to the same cases with the same weights.
BSkyNullLogLik <- function(model)
{
	if (inherits(model, "glm"))
	{
		# Refit from what the model kept (response, weights, offset), not from the data: the data or
		# a weights expression such as Titanic$Freq may have changed or no longer line up with it.
		y = model$y
		fit = stats::glm.fit(x = matrix(1, nrow = length(y), ncol = 1, dimnames = list(NULL, "(Intercept)")),
		                     y = y, weights = model$prior.weights, offset = model$offset,
		                     family = model$family, intercept = TRUE)
		# As logLik.glm: the rank, plus one for a dispersion parameter, minus half the AIC
		p = fit$rank
		if (model$family$family %in% c("gaussian", "Gamma", "inverse.gaussian")) p = p + 1
		return(p - fit$aic / 2)
	}

	# polr, multinom and other models: run the model's own call again with only an intercept, where
	# the model was fitted (model.frame() on a multinom model loses its data, so pscl's way of
	# refitting fails when it has weights). capture.output: multinom prints its fitting trace.
	nullCall = stats::update(model, . ~ 1, evaluate = FALSE)
	nullModel = NULL
	utils::capture.output(nullModel <- eval(nullCall, environment(stats::formula(model))))
	as.numeric(stats::logLik(nullModel))
}

# The number of cases the model was fitted to: for a glm the sum of its prior weights, otherwise
# the count logLik() reports (which polr and multinom already weight).
BSkyCaseCount <- function(model)
{
	isGlm = inherits(model, "glm")
	w = if (isGlm) model$prior.weights
	    else if (inherits(model, "multinom")) model$weights
	    else if (is.data.frame(model$model)) model$model[["(weights)"]]
	    else NULL
	if (!is.null(w)) w = w[!is.na(w)]
	if (length(w) > 0 && any(abs(w - round(w)) > 1e-8))
	{
		warning("Pseudo R-squared treats the weights as frequency weights (how many cases each row stands for), but some weights are not whole numbers. With survey or sampling weights, Cox-Snell and Nagelkerke R-squared are not meaningful.", call. = FALSE)
	}
	if (isGlm) sum(w) else stats::nobs(stats::logLik(model))
}
