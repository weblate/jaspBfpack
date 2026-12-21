# jaspBfpack Changelog

> **HOW TO READ AND UPDATE THIS CHANGELOG:**
> 
> This document follows a modified [Keep a Changelog](https://keepachangelog.com/) format adapted for the R/JASP ecosystem. Releases are listed in reverse chronological order (newest first).
> As an example see [jaspModuleTemplate](https://github.com/jasp-stats/jaspModuleTemplate/blob/master/NEWS.md)
> * **Adding New Changes (For Contributors):** All new commits should be logged at the very top of the file under the `# jaspModuleTemplate (development version)` header. Place your bullet point under the appropriate category (`## Added`, `## Fixed`, etc.). 
> * **Issue References:** Please reference the relevant GitHub Issue (if any) at the end of your line (e.g., `([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)`). 
> * **Format Categories:** >   * **Added:** New template features, QML examples, or build tools.
>   * **Changed:** Updates to default configurations, boilerplate code, or dependencies. 
>   * **Fixed:** Bug fixes in the build pipeline, R wrappers, or QML layouts.
>   * **Deprecated / Removed:** Outdated template components or legacy code.


---

# jaspBfpack (development version)

## Added
* Added `inst/Upgrades.qml`: `.jasp` files saved with older module versions keep their settings for the renamed options `manualHypothesisBfTable`, `standardHypothesisBfTable` (all analyses), `covariates` (linear and logistic regression), and `pairs` (paired samples t-test).
* Added unit tests built from example `.jasp` files (`tests/testthat/jaspfiles/`), covering correlation, ANOVA, and linear regression analyses.

## Changed
* Updated BFpack to 1.6.3 and bain to 0.2.12 in `renv.lock` and required these minimum versions in `DESCRIPTION`. BFpack 1.6.3 does not declare that it needs bain >= 0.2.12; with an older bain, hypothesis tests fail with `could not find function "escape_wholeword"`.
* Correlation with covariates: BFpack fixed the covariance matrix of the regression coefficients in `cor_test()`. This changes the posterior of the correlations and the Bayes factors, more so when the covariates are strongly related to the dependent variables (e.g. Pr(H0) 0.730 to 0.710 in the bmi_with_pa example).
* Hypotheses with a nonzero boundary (e.g. `b > -.5`): the default prior location is now placed on the common boundary of the constrained hypotheses, which changes the Bayes factors (e.g. posterior model probability 0.555 to 0.631 in the logistic regression test). Hypotheses without a common boundary point now give a warning instead of an error.
* Interaction terms in the manual hypotheses legend show `:` instead of `___X___`.

## Fixed
* The standard Bayes factor table for variances and the multivariate t-test now negates the log Bayes factor for the reverse comparison. Through 0.97.2.5 it showed the reciprocal of the logarithm.
* The three-hypothesis table now retains log Bayes factors of 1 and explains that 0 marks the best hypothesis.
* The manual hypotheses table now keeps posterior probabilities between 0 and 1 on the log scale. Through 0.97.2.5 it displayed their logarithms as probabilities.
* The multivariate t-test now rejects linearly dependent outcomes. Versions through 0.97.2.1 could report posterior probability 1 for the alternative with duplicate outcomes.
* The paired t-test now reports an error when all paired differences are equal. Versions through 0.97.2.1 could show undefined posterior probabilities.
* The multivariate t-test no longer shows an iteration count for Bayes factors. This setting had no effect on the results.
* Forms with two standard hypotheses no longer try to display a missing third label.
* Binary logistic regression now stops when the fit perfectly separates the outcomes or fails to converge. Versions through 0.97.2.1 could report misleading support for a zero slope in these cases.
* Regression and (M)AN(C)OVA now treat column names such as `Score (alt)` as literal names in model formulas. Earlier versions could interpret these names as function calls.
* The equal-variance independent samples t-test now uses the specified test value for standard posterior probabilities and Bayes factors. Through 0.97.2.5 it always tested zero. Estimates and manual hypotheses still refer to the original difference.
* Welch's t-test now compares all three standard hypotheses. Through 0.97.2.5 the Bayes factor table showed empty cells or zeros on the log scale.
* Correlation: with more than one covariate, the covariate columns were moved to the end by comparing the column names with the covariates element-wise (`==` recycling) instead of with `%in%`. Depending on the entry order this could permute the covariate columns among themselves. The variables never moved. Covariate order only changes results within Monte Carlo error.
* The grouping variable (correlation, independent samples t-test, variances) was validated with the type of the first variable. A grouping variable with more than two levels was rejected with "Number of factor levels is ≠ 2" when the first variable was nominal.



---

# jaspModuleTemplate 0.2.0
## Added
* Added NEWS.md
* Added workflow to remind users to update their `NEWS.md`.
* Added workflow to auto-bump version when user does not do so.

---

# jaspModuleTemplate 0.1.0

## Added
* Initial examples to showcase JASP module development

## Changed
* Use best practices for checking input ([Issue #19](https://github.com/jasp-stats/jaspModuleTemplate/issues/19)).
* The main results table now defaults to displaying 95% Confidence Intervals for effect sizes.

## Fixed
* Remove deprecated dependencies from qml files ([Issue #14](https://github.com/jasp-stats/jaspModuleTemplate/issues/14)).
