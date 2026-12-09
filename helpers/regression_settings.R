## Regression helpers shared by main_analysis.R and robustness.R.
## Load at the top of a script with: source("helpers/regression_settings.R")

library(data.table)


# Heteroskedasticity-robust (HC1) variance matrix of a regression's coefficients (the same
# as Stata's ", robust"). Works for weighted regressions too: each observation's score is
# multiplied by its weight.
robust_vcov <- function(reg) {
	X <- model.matrix(reg)
	u <- residuals(reg)
	w <- weights(reg)
	if (is.null(w)) {
		w <- rep(1, nrow(X))
	}
	n <- nrow(X)
	k <- ncol(X)
	bread <- solve(crossprod(X * sqrt(w)))
	meat <- crossprod(X * (w * u))
	vcov_hc1 <- bread %*% meat %*% bread * n / (n - k)
	return(vcov_hc1)
}

# Indicator terms that equal 1 for a single observation (e.g. an origin group with one
# person). Their residual is zero by construction, so HC1 understates their standard error:
# it is not reported, and they are left out of joint tests.
singleton_terms <- function(reg) {
	X <- model.matrix(reg)
	is_indicator <- apply(X, 2, function(x) all(x %in% c(0, 1)))
	singletons <- colnames(X)[is_indicator & colSums(X) == 1]
	return(singletons)
}

# Coefficient table like summary(reg)$coefficients, with HC1 standard errors, t-values and
# p-values (t distribution, residual degrees of freedom). Singleton terms get NA.
robust_coefs <- function(reg) {
	V <- robust_vcov(reg)
	b <- coef(reg)
	se <- sqrt(diag(V))
	se[names(b) %in% singleton_terms(reg)] <- NA
	t_value <- b / se
	p_value <- 2 * pt(-abs(t_value), reg$df.residual)
	coefs <- cbind(Estimate = b, "Std. Error" = se, "t value" = t_value, "Pr(>|t|)" = p_value)
	return(coefs)
}

# Robust (HC1) Wald F-test that several coefficients are all zero, with q numerator and
# residual degrees of freedom. Singleton terms are left out.
robust_wald <- function(reg, terms) {
	V <- robust_vcov(reg)
	b <- coef(reg)
	terms <- setdiff(terms, singleton_terms(reg))
	q <- length(terms)
	f_stat <- as.numeric(t(b[terms]) %*% solve(V[terms, terms]) %*% b[terms]) / q
	p_value <- pf(f_stat, q, reg$df.residual, lower.tail = FALSE)
	return(list(f = f_stat, p = p_value, q = q))
}

# Two-stage least squares with one endogenous variable and one instrument, with HC1
# standard errors. controls: the right-hand side shared by both stages, as text (e.g.
# "origin_factor + factor(cohort_decade)"). Rows with a missing value in any variable are
# dropped, and so are fixed-effect columns with nobody in them (e.g. an origin group with no
# women). Returns the coefficient on the endogenous variable, its SE, p-value, residual
# degrees of freedom, and N.
iv_2sls <- function(data, y, endogenous, instrument, controls) {
	needed <- c(y, endogenous, instrument)
	data <- data[complete.cases(data[, ..needed])]
	X <- model.matrix(as.formula(paste("~", endogenous, "+", controls)), data = data)
	Z <- model.matrix(as.formula(paste("~", instrument, "+", controls)), data = data)
	keep <- colnames(X) != endogenous & colSums(abs(X)) > 0
	Z <- Z[, c(instrument, colnames(X)[keep])]
	X <- X[, c(endogenous, colnames(X)[keep])]
	outcome <- data[[y]]

	# beta = (Z'X)^-1 Z'y; residuals use the actual (not predicted) endogenous variable
	ZX_inverse <- solve(crossprod(Z, X))
	beta <- ZX_inverse %*% crossprod(Z, outcome)
	u <- as.numeric(outcome - X %*% beta)

	n <- nrow(X)
	k <- ncol(X)
	meat <- crossprod(Z * u)
	V <- ZX_inverse %*% meat %*% t(ZX_inverse) * n / (n - k)

	estimate <- beta[1, 1]
	se <- sqrt(V[1, 1])
	p_value <- 2 * pt(-abs(estimate / se), n - k)
	return(list(estimate = estimate, se = se, p = p_value, df = n - k, n = n))
}

# Coefficients for the text and tables: three decimals, with a proper minus sign in LaTeX
# (not a hyphen), in text or math
format_coef <- function(x) {
	printed <- sprintf("%.3f", x)
	printed <- sub("^-", "\\\\ensuremath{-}", printed)
	return(printed)
}

# p-values: two decimals, or "<0.01"
format_p <- function(p) {
	if (p < 0.01) {
		return("\\ensuremath{<}0.01")
	}
	return(sprintf("%.2f", p))
}
