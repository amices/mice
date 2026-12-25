# mice 3.20.4.9000

### Breaking changes

* **Factor levels keep their order in the imputation model.**
  `mice.impute.logreg()`, `mice.impute.polyreg()`, `mice.impute.polr()` and
  `mice.impute.mnar.logreg()` sorted the levels of unordered factors
  alphabetically. Two methods gave unexpected results if the levels were
  in a different order, e.g. `yes`, `no`. In `mnar.logreg`, the shift `ums`
  applied to the wrong level, so it worked in the opposite direction. In
  `polr`, an unordered factor with levels `low`, `mid`, `high` was modelled
  in the order `high`, `low`, `mid`. Imputations will differ from previous
  versions for unordered factors with levels that are not in alphabetical
  order. For `logreg` and `polyreg`, the distribution of the imputations is
  essentially the same.

### New features

* **Approximate Bayesian bootstrap for predictive mean matching.**
  `mice.impute.pmm()` gains the argument `abb`. With `abb = TRUE`, each
  imputation bootstraps the observed cases, both to estimate the regression
  weights and as donors. This accounts for the uncertainty about the donors,
  which otherwise leads to confidence intervals that are too narrow if there
  are many missing values and few predictors (#757, #758). The default
  `abb = FALSE` produces the same imputations as before. Set for one variable
  by `blots = list(bmi = list(abb = TRUE))`. See `?mice.impute.pmm` for when
  to use it.

### Bug fixes

* **Residual standard deviation in `norm.nob` and `norm.boot`.**
  `mice.impute.norm.nob()` and `mice.impute.norm.boot()` counted the intercept
  twice in the residual degrees of freedom, so the imputations varied slightly
  too much. With `n` observed values and `n - 2` predictors, the imputations
  were infinite. Imputations by these methods will differ from previous
  versions, mainly if there are few observed values.

* **Spaces in `ums`.** Methods `mnar.norm` and `mnar.logreg` failed if the
  argument `ums` contained spaces, as in `"-3 + 2 * chl"`. Spaces are now
  ignored.
  
* **Zero weights in `D3()`.** For weighted `lm()` and Gaussian `glm()`
  models with some weights equal to 0, `D3()` returned `NaN` for the test
  statistic and the p-value. Cases with zero weight now do not contribute to
  the likelihood, as in `logLik.lm()`, so the result equals that of the
  models fitted without those cases. Thanks to Mehmet Taha Eser (#835, #838).

* **Negative adjusted R² in `pool.r.squared()`.** With `adjusted = TRUE`,
  `pool.r.squared()` lost the sign when transforming back, so a negative
  pooled adjusted R² was reported as positive, and the limits of the
  confidence interval could be in the wrong order. This completes the fix in
  #700. Also, the lower limit of R² could be larger than the estimate. It is
  now set to 0. Thanks to Mehmet Taha Eser (#834, #837).

* **Degrees of freedom per term in `pool.table()`.** If the column
  `df.residual` differed between terms, `pool.table()` used the value of the
  first row for all terms. The degrees of freedom, p-values and confidence
  intervals of the other terms were then wrong. `pool()` is not affected.
  `pool.table()` now uses the value of each term, and gives an error if
  `df.residual` differs between the imputations of one term. Thanks to
  Mehmet Taha Eser (#833, #836).

* **Two-level imputation with a singular model.** `mice.impute.2l.lmer()` drew
  the random effects from the wrong distribution if `lmer()` gave a singular
  fit, e.g. if the slopes do not vary between clusters. The imputations then
  varied too little between clusters, especially in clusters without observed
  data. In a simulation, the standard deviation between such clusters was about
  4 times too small. Models with only a random intercept are not affected.

* **Passive imputation of a new column.** With `data$bmi <- NA` and a passive
  method such as `"~ I(wgt / hgt^2)"`, `complete()` returned `TRUE` instead of
  the calculated values. This happened because a column with only `NA` is
  logical. The column now gets the type of the calculated values.

* **Formulas with a dot or without intercept.** `mice()` silently used the wrong
  predictors for some formulas in the argument `formulas`. Formulas like
  `bmi ~ . - hyp` and `bmi ~ .^2` were changed into `bmi ~ .`, so `hyp` was
  not removed, and interactions were not added. In formulas without
  an intercept, like `bmi ~ 0 + chl` or `bmi ~ chl - 1`, the first column
  of the design matrix, here `chl`, was dropped. Such formulas now include the
  intercept. Imputations for these formulas will differ from
  previous versions.

* `mice()` no longer stops if both `blocks` and `formulas` are specified and a
  formula contains a dot, or if a formula contains a dot or imputes a variable
  and the data have names like `body mass`.

# mice 3.20.4

### Breaking changes

* **Categorical and tree methods now incorporate parameter uncertainty.**
  `mice.impute.polyreg()`, `mice.impute.polr()`, `mice.impute.lda()` and
  `mice.impute.cart()` used the same fitted model in every imputation, so
  the imputations varied too little. These methods now fit the model to a
  bootstrap sample of the observed cases. Imputations will differ from
  previous versions. For `polyreg` and `polr`, the bootstrap leaves out the
  augmented records, so a rare category cannot disappear from the model.
  Set `bootstrap = FALSE` for the old behaviour, e.g. by
  `blots = list(age = list(bootstrap = FALSE))`.

  The table gives the coverage of the 95% confidence interval in a
  simulation with and without the bootstrap (600 replications, `n = 100`,
  `m = 20`, 50% of the outcome missing at random given a complete covariate).
  The mean is the proportion of the first category, or the mean of a numeric
  outcome. The slope is from a linear regression of the covariate on the
  indicator of the first category, or of a numeric outcome on the covariate.

  | Method           | Mean, without | Mean, with | Slope, without | Slope, with |
  |------------------|--------------:|-----------:|---------------:|------------:|
  | `polyreg`        |         0.938 |      0.955 |          0.903 |       0.938 |
  | `polr`           |         0.933 |      0.957 |          0.945 |       0.965 |
  | `lda`            |         0.923 |      0.945 |          0.908 |       0.948 |
  | `cart` (factor)  |         0.892 |      0.963 |          0.870 |       0.957 |
  | `cart` (numeric) |         0.902 |      0.967 |          0.810 |       0.910 |

  The coverage for the slope of numeric `cart` remains below 0.95 because the
  slope is biased towards zero, both with and without the bootstrap.

* `augment()` no longer skips data augmentation when there is exactly one
  missing value. This changes imputations by `logreg`, `mnar.logreg`,
  `polyreg` and `polr` for variables with one missing value, and prevents
  extreme estimates under perfect prediction.

### Bug fixes

* `mice.impute.polyreg()` and `mice.impute.polr()` swapped the two
  probabilities for an outcome with two categories when there was exactly one
  value to impute.

* `mice.impute.lda()` assigned wrong labels if the outcome had a category
  without observations.

* `mice.impute.polr()` failed if there were no predictors.

# mice 3.20.3

### New features

* **`mice.impute.smc()`: substantive-model-compatible imputation of a
  block.** The new block method `"smc"` imputes the incomplete outcome
  and covariates of a substantive model by SMC-FCS
  (Bartlett et al., 2015) inside the Gibbs sampler of `mice()`, by one call of
  `smcfcs::smcfcs.cycle()` per iteration, while other variables are
  imputed by ordinary methods, e.g. `pmm`. The substantive model is the
  block's formula in `formulas`, e.g.
  `formulas = list(smc = y ~ x1 + I(x1^2) + x2)`, and the block must hold
  exactly its incomplete variables. Further arguments go in `blots`:
  `smtype` (`"lm"`, `"logistic"`, `"brlogistic"`, `"poisson"`,
  `"coxph"` or `"compet"`), `smmethod`, `auxiliary`, `predictorMatrix`
  and `rjlimit`. Auxiliary variables are used only when listed in
  `auxiliary`. Rejection sampling failures are written to
  `loggedEvents`. The method is called `smc` because `miceadds` has its
  own `mice.impute.smcfcs()`. Requires `smcfcs` 2.1.0 or later.
  Designed with Jonathan Bartlett.

### Changes for block methods

* **`blots` now reach block methods.** The entries of `blots[[block]]` are
  passed to a block method (a method with a `format` argument, such as
  `jomoImpute` or `panImpute`), as `?mice` documents. Before, they reached
  only univariate methods and were silently dropped for block methods.
  Code that set `blots` for a block with `jomoImpute` or `panImpute` now
  passes these arguments to `mitml`, which changes its results. A `blots`
  entry that names an argument mice itself sets (`data`, `formula`, `type`,
  `format`, ...) gives an error.

* **Block methods can get the completed data and keep a state.** A block
  method with an `r` argument gets the completed data, with the current
  imputations in the missing cells, together with `r`, and also `where`
  and `ignore` if it has these arguments. A block method with a `block`
  argument gets the names of the variables in its block. A block method
  with a `cycleState` argument keeps a state per block and chain: it gets
  `NULL`
  in the first iteration and the state it returned (as attribute
  `"cycleState"`) afterwards. The `mids` object has a new field
  `cycleState`, so `mice.mids()` continues the state, also with
  `future = TRUE`. `ibind()` joins the states, and `rbind()`, `cbind()`
  and `filter.mids()` keep them. Failure counts in the state
  (`rjFailCount`, `flexsurvFailCount`) are written to `loggedEvents`.
  Block methods without these arguments behave as before. This prepares
  for a block method that calls `smcfcs::smcfcs.cycle()`.

# mice 3.20.2

### Breaking changes

* **Every block gets an imputation method, also a block without missing
  data.** `make.method()` and `mice()` now give the default method for its
  type to a block without cells to impute, e.g. `age = "pmm"` for
  `nhanes`, and keep a method that the user specifies for such a block.
  Before, these blocks got the empty method `""`. `mice()` does not call
  the method of a block without cells to impute, so imputations do not
  change. Whether a block is imputed follows from `where`, as for the rows
  of `predictorMatrix`. The empty method `""` now means that the block
  should not be imputed. Code that uses `method != ""` to find the imputed
  variables should use `nimp(imp$where, imp$blocks) > 0` instead.
  `mice()` no longer warns about a type mismatch for the method of a block
  without cells to impute, e.g. `polr` for the complete numeric `age` in
  `nhanes` (#602).

### Minor changes

* **Date and time variables.** `Date`, `POSIXct` and `difftime` variables
  get `pmm` and are imputed as numbers, and keep their class, time zone and
  units. Before, `mice()` stopped with an error on an incomplete `Date`
  variable (#602).
* **Character variables.** `make.method()` gives the empty method to a
  variable of a type that `mice()` cannot impute, such as character. Its
  missing values stay `NA` and are written to `loggedEvents`, with the
  advice to convert the variable to a factor or a number. A character
  variable that is removed as a predictor is now logged as `"character"`
  instead of `"constant"` (#602).
* `mice.mids(newdata = ...)` adds a block that was complete in the
  training data and has missing values in `newdata` to the
  `visitSequence`, also when the user specified a `visitSequence` without
  it. Before, its missing values in `newdata` were not imputed by the
  model. The method of such a block, also a passive one, is used (#602).
* The keywords `visitSequence = "roman"` and `"arabic"` keep the blocks
  without cells to impute, as `NULL`, `"monotone"` and `"revmonotone"`
  already did. `"roman"` now gives the same `visitSequence` as the
  default `NULL`, as `?mice` says. `mice()` does not impute these blocks,
  so imputations do not change, but `mice.mids(newdata = ...)` needs them
  when `newdata` has missing values in such a block. `?mice` now describes
  the default `NULL` and what each keyword does (#818).

### Bug fixes

* `visitSequence` with the name of a single block, e.g.
  `visitSequence = "bmi"`, gave the error "'arg' should be one of
  "roman", ...". A single string is now taken as a keyword only if it is
  not the name of a block (#818).
* A `POSIXct` or `POSIXlt` predictor no longer makes `mice()` stop. As
  seconds since 1970 (about 1e9), a date-time that varies by minutes or
  hours was almost collinear with the intercept, so the predictor matrix
  could not be inverted, even for complete date-time columns. Date-time
  predictors now enter the imputation model centered at their mean, which
  changes only the intercept, so imputations that worked before are the
  same up to rounding. `Date` and `difftime` predictors are not changed.
  The warning "Data contain POSIX date-time columns" is removed (#817).
* `cbind()` of a `mids` object and a data frame with one column, e.g.
  `cbind(imp, data.frame(z = 1:25))`, added the column once for every row,
  as `z`, `z.1`, ..., `z.24`. It now adds one column `z`. A single value,
  as in `cbind(imp, 7)`, is still recycled (#816).

# mice 3.20.1

### Minor changes

* `with()` now accepts a formula stored in a variable, as in
  `f <- bmi ~ age; with(imp, lm(f))`. Before, `lm()` looked up the
  variables of `f` in the environment where `f` was created, not in the
  completed data, and failed or silently used other data. As for a
  formula with a dot (#265), `with()` adds `data = .mice.data` when the
  top-level call has such a formula and no `data` argument (#814).

### Bug fixes

* Fixes `mice.mids()` mixing up the rows of `chainMean` and `chainVar`
  when the blocks list the variables in another order than the data, as
  in `blocks = list(a = c("bmi", "chl"), "hyp")` for `nhanes`. Rows then
  showed the chain of another variable or `NA`, and `plot()` of the
  continued object could fail. The rows now hold all columns of the data
  in data order, as after `mice()`. The imputations were not affected
  (#815).
* `remove.lindep()` drops the predictors when only one usable outcome
  observation remains, so that the sampler uses an intercept-only fit
  (#803, #812). Thanks @M-Colley
* `md.pattern()` no longer fails on data with one row, e.g.
  `md.pattern(nhanes[2, ])` (#805, #808). Thanks @M-Colley
* `ampute()` no longer fails when `freq` is longer than the number of
  patterns; it now keeps the first `nrow(patterns)` frequencies (#806,
  #810). Thanks @M-Colley
* `ampute()` keeps `type` and `odds` of each pattern aligned when it
  removes patterns containing only ones (#807, #811). Thanks @M-Colley
* `flux()` and `fluxplot()` with `local` return one row for each variable
  in `local`. Before, `pobs` and `fico` covered all columns of the data,
  so their values did not line up with the other statistics, and the plot
  labels were wrong (#813). Thanks @chenyangsu
* The internal `barnard.rubin()` recycles a single `dfcom` over all
  terms. Before, it returned the degrees of freedom of the first term
  only. `pool()` and `pool.scalar()` were not affected (#804, #809).
  Thanks @M-Colley

# mice 3.20.0

### Major changes

* **Parallel imputation inside `mice()`**. With `mice(..., future = TRUE)`,
  each of the `m` chains of the Gibbs sampler runs over all iterations as a
  separate future on the plan set by the user, e.g. `plan(multisession)`,
  `plan(future.mirai::mirai_multisession)` or a cluster. `mice()` never
  sets or changes the plan. The results are combined into one `mids`
  object, including `chainMean`, `chainVar` and `loggedEvents`. Each chain
  gets its own random number stream, so results are reproducible with
  `seed` and do not depend on the number of workers, but they differ from
  `future = FALSE`. The default `future = FALSE` is the classic sequential
  sampler and is unchanged. User-defined imputation methods (e.g.
  `mice.impute.mymethod()` in the global environment) and the global
  objects used in `post` are sent to the workers. With `print = TRUE`,
  `mice()` reports the plan and the number of workers. The `mids` object
  has two new fields: `future` (a list with `plan`, `workers` and `pid`)
  and `chainSeed` (the state of the random number stream of each chain).
  `mice.mids()` gains the argument `future`. By default, an object created
  with `future = TRUE` continues as futures, with the same result as one
  `mice()` call with all iterations. `rbind()`, `cbind()`,
  `filter.mids()` and `ibind()` keep the new fields. Thanks
  @HenrikBengtsson for advice (#735, #736). Requires `future` and
  `future.apply`. See the vignettes
  [Parallel imputation](https://amices.org/mice/articles/parallel.html)
  and [Parallel imputation: benchmarks](https://amices.org/mice/articles/parallel-benchmark.html).

* **Progress reporting** through the `progressr` package. `mice()` and
  `mice.mids()` signal one step after each iteration of each chain
  (`m * maxit` steps), both sequentially and with `future = TRUE`. Enable
  it with `progressr::with_progress(mice(...))` or
  `progressr::handlers(global = TRUE)`. Nothing is shown without a
  handler, and the imputations do not change. Based on the idea in #750
  by Joshua Carpenter (see also #516, #551, #565).

* **`D3()` now follows Meng and Rubin (1992) exactly.** The deviance of the
  constrained models is evaluated with all parameters fixed at their
  pooled values, including the nuisance parameters: the residual variance
  in `lm` and gaussian `glm`, and the variance components in `lmer`
  models. Models fitted by REML are refitted by ML. For these classes
  `D3()` gives the same result as `mitml::testModels(method = "D3")`.
  Previously, `D3()` re-estimated the nuisance parameters, which inflated
  the statistic somewhat. For other model classes `D3()` keeps the
  previous approach. `D3()` now warns when the statistic is negative,
  e.g. under separation in logistic regression.

* **Adds `mice.impute.svm()`** for imputing binary variables in
  high-dimensional data by Support Vector Machines combined with
  bootstrapping (#751, #752). Contributed @mtakahashi123

* **Adds the `random.effects` argument to `mice.impute.2l.bin()`** with
  options `"laplace"` (default), `"eb"` and `"marginal"`, implementing the
  FCS-GLM distinction between sporadic and systematic missingness of
  Audigier et al. (2018). Also vectorises the imputation loop (#686). The
  new vignette `random-effects-2l-bin` discusses the three strategies.

* **Fewer hard dependencies.** `glmnet` and `mitml` move from `Imports` to
  `Suggests`. They are only needed by the `lasso` methods, `D1()`, `D2()`,
  `mice.impute.panImpute()` and `mice.impute.jomoImpute()`, which ask to
  install them on demand. This removes about 30 packages from the
  installation of `mice`, including `foreach`, `jomo`, `pan`, `lme4`,
  `haven` and `readr`. Requires R 4.1.0 or later, which `broom`, `dplyr`
  and `tidyr` already required. Removes the unused `cpp11` entry from
  `LinkingTo`. `MASS` moves from `Suggests` to `Imports`, because
  `mice.impute.polr()`, `fluxplot()` and the `2l.bin` and `2l.lmer` methods
  call it directly. `MASS` was formerly installed through `mitml`.

* **Better prediction intervals in `predict_mi()`.** Prediction intervals
  are now quantiles of the mixture of t-distributions over the imputations,
  found by bisection. Intervals from Rubin's rules with a normal
  approximation may be miscalibrated when predictors are missing, because
  the predictive distribution need not be normal, even in large samples.
  A new diagnostic signals when the Monte Carlo share of the predictive
  variance exceeds 2% for more than 5% of the cases, and recommends more
  imputations. New arguments: `probs` (quantiles of the pooled predictive
  distribution), `nsamples` (draws from it) and `iterations` (bisection
  steps).

* **`D2()` pools statistical tests** of class `htest`, such as
  `with(imp, chisq.test(...))` and `with(imp, fisher.test(...))`.
  Chi-squared statistics (e.g. `chisq.test()`, `mcnemar.test()`,
  `kruskal.test()`) are pooled with their degrees of freedom. For other
  tests, such as `fisher.test()`, the p-values are converted into
  chi-squared statistics with `df` degrees of freedom (new argument,
  default 1). `pool()` on such results points to `D2()` (#508).

* **`with()` accepts dot formulas**, such as
  `with(imp, glm(hyp ~ ., family = binomial))`. If the top-level call has a
  formula with a dot and no `data` argument, and calls a function with a
  `data` argument, `with()` adds `data = .mice.data`, the completed data
  set. Other expressions are evaluated as before (#265).

* **Implements `ifdo()`** for conditional post-processing in the `post`
  argument, e.g. `post["Ozone"] <- "ifdo(c(Ozone < 1, Ozone > 200), c(1, 200))"`,
  as in section 6.4.6 of *Flexible Imputation of Missing Data*. Before,
  `ifdo()` was a stub that printed "not yet implemented" and left the
  imputations unchanged (#43).

* **Factor cluster variables.** The cluster variable of two-level methods
  (code `-2` in `predictorMatrix`) can now be a factor. `mice()` passes it
  to the method as integer codes and leaves the data unchanged, so
  `complete()` returns the factor (#657).

* Adds the article [Codes in the predictor matrix](https://amices.org/mice/articles/predictor-codes.html),
  with the codes that the imputation methods in mice, miceadds, micemd and
  mitml read from the predictor matrix (#594).

### Breaking changes

* **PMM results change for tied predicted values.** Fixes miscalibrated
  donor selection in `matchindex()`, the default PMM matching engine since
  mice 3.11.8, when many target cases share the same (or nearly the same)
  predicted value, e.g. intercept-only models, models with few categorical
  predictors, or heavily rounded outcomes. Ties were broken once per
  imputed dataset, so all tied target cases drew from the same small set
  of donors. This inflated the between-imputation variance and gave too
  wide confidence intervals. Ties are now broken independently for each
  target case. **Affected versions:** mice 3.11.8 through 3.19.11. To
  reproduce earlier results, install that version, e.g.
  `remotes::install_version("mice", version = "3.19.0")` (#757, #236).

* The confidence interval columns of `summary(pool(fit), conf.int = TRUE)`,
  `summary.mipo()` and `pool.table()` are named `conf.low` and `conf.high`
  (broom convention) instead of `2.5 %` and `97.5 %`. Duplicate CI columns
  in `summary.mipo()` are removed (#719).

* The `D3` statistics and p-values for `lm`, gaussian `glm` and `lmer`
  models change (see above).

* `mice.mids()` with `newdata` now inherits the imputation methods from
  the `mids` object instead of re-initializing them, so that training and
  deployment imputation models behave the same (#753, #777). A variable that had
  no missing values in the training data has method `""`. If `newdata` has
  missing values in such a variable, `mice.mids()` assigns the default
  method for its type and says so in a message. Without this, the missing
  values stayed `NA`, and could also leave other variables `NA` when used
  as a predictor. A method `""` that the user set is kept. See the
  vignette [Imputing new data](https://amices.org/mice/articles/newdata.html).
* Fixes an error "Length of method differs from number of blocks" in
  `mice.mids()` with `newdata` when the model was trained with `formulas`
  or `blocks` that do not cover all variables.

* The internal logging object is renamed from `state` to `.mice.state`
  (#527). Extension packages whose `mice.impute.*` functions call
  `mice:::updateLog()` outside the Gibbs sampler of `mice()` will no
  longer find the logging state.

* The `mipo` class no longer inherits from `data.frame`. The new
  `as.data.frame.mipo()` returns `summary()`, which repairs
  `knitr::kable()` and `rmarkdown::paged_table()` on `mipo` objects (#733).

* **`remove.lindep()` results change.** Fixes the removal of more than
  one linearly dependent predictor: after the first removal, the
  correlation matrix was not reduced, so the loop could drop an independent
  predictor and keep a rank-deficient set. The bug dates back to at
  least 2018. Imputations can change for data in which the predictors of
  a variable have two or more linear dependencies. Thanks @bitowaqr
  (#785, #786).

* `remove.lindep()` now also removes predictors with a correlation of
  -0.99 or lower with the outcome, as it already did for 0.99 or higher.
  Imputations can change for data with such predictors.

* **`ampute(..., bycases = FALSE)` results change.** Fixes the conversion
  from the proportion of missing cells to the proportion of incomplete
  cases for patterns with different numbers of missing variables, which
  did not match the documented meaning of `freq`. Amputations with such
  patterns now have less missing data than in mice 3.19.0, and some
  feasible requests that were refused now work. Thanks @bitowaqr (#787,
  #788).

* `predict_mi(interval = "confidence")` uses the residual degrees of
  freedom of the fitted model in the Barnard-Rubin adjustment, instead of
  an infinite sample size. Confidence intervals become somewhat wider and
  `df` smaller; standard errors are unchanged.

* `quickpred()` now selects predictors for variables without missing data
  in the same way as for other variables, instead of setting their rows to
  zero, consistent with `make.predictorMatrix()`. Imputations do not
  change with the default `where`. If `where` asks to impute observed
  values, these variables now get predictors instead of an intercept-only
  model (#602).

* `mice()` now stops early for a character cluster variable, with advice
  to convert it by `as.integer(factor(x))`, and for a cluster variable
  with missing values that has an imputation method, because mice cannot
  impute cluster membership. Before, these failed later or imputed
  meaningless cluster codes (#657).

### Minor changes

* `mice()` and `mice.mids()` gain the argument `print`, which replaces
  `printFlag` as the recommended way to silence the iteration history,
  e.g. `mice(nhanes, print = FALSE)`. Set the default with
  `options(mice.print = FALSE)`. `printFlag` and `options(mice.printFlag)`
  keep working; if both `print` and `printFlag` are given, `printFlag`
  takes precedence.
* Errors in an imputation method or a `post` statement now report where
  the sampler stopped, e.g. `mice() stopped at iteration 3, imputation 2,
  variable 'bmi' (method 'pmm')`, followed by the original message. The
  error has class `mice_sampler_error` with fields `iteration`,
  `imputation`, `variable`, `method`, `post` and `parent`.
* `post` expressions can use the new variable `chain`, the imputation
  number, e.g. `imp[[j]][, i] <- imp[[j]][, i] + delta[chain]`.
* `method = "rf"` caps the number of threads of `ranger` and `literanger`
  at `parallelly::availableCores()`, so that futures do not compete for
  cores and scheduler limits (Slurm, containers) are respected. A thread
  count set by the user takes precedence. `num.threads` and `n_thread` are
  now also used for prediction. The imputations do not change.
* `futuremice()` determines the number of cores by
  `parallelly::availableCores(omit = 1, max = m)`, which works on a
  single-core machine, and restores the `future` plan that was active
  before the call instead of resetting it to `sequential` (#735).
  Thanks @HenrikBengtsson. Requires `parallelly` 1.45.0 or later.
* `parlmice()` no longer changes the RNG kind of the session to
  `L'Ecuyer-CMRG`.
* `mice()` warns when the data contain `POSIXct` or `POSIXlt` columns,
  which can make the predictor matrix near-singular, and `estimice()`
  gives an informative error when the ridge-penalised `solve()` fails
  (#746).
* Reformats the R source with the Air formatter, and adds `air.toml` and
  `codecov.yml` (#721, #778).
* Cleans up the testthat suite, and gives every `test_that()` label a
  stable `<FUNCTION>-<NNN>` ID (e.g. `BARNARD-RUBIN-001`) for comparison
  with other implementations. Tests that compare separate `mice()` runs
  use `expect_equal()`, as MKL is not bitwise reproducible.
* Fixes math rendering in the documentation and the link to the `mcar()`
  reference (#769). Thanks @saikrishna488
* Updates bibliography entries.
* `remove.lindep()` now writes every predictor that it removes to
  `loggedEvents`. Before, removals were silent when at most one predictor
  was left, e.g. when a predictor was a copy of the outcome (#306).
* `mice()` writes to `loggedEvents` each variable that it imputes from a
  row in `predictorMatrix` without any predictor, i.e. by an
  intercept-only model (#602).
* `mice()` writes the number of missing values of a cluster variable
  without an imputation method to `loggedEvents`. The rows with a missing
  cluster are not imputed by the methods that use it (#657).
* The `loggedEvents` entry for a ridge penalty on (nearly) multi-collinear
  predictors is now one line, "ridge penalty applied: predictors (nearly)
  multi-collinear". The old message contained line breaks, printed as
  `\n` (#669).
* `mice()` stops early with "Imputation method(s) not found" if there is
  no function `mice.impute.<method>()` for a requested method.
* `mice.impute.quadratic()` stops with a clear message for a factor
  outcome in `quad.outcome`. The documentation states that the method
  assumes a linear model for the outcome, and points to the smcfcs package
  for binary outcomes (#575).
* `pool.scalar()` gains the argument `dfcom`, with default `n - k`; set
  `dfcom = df.residual(fit)` to get the degrees of freedom of `pool()`.
  The documentation explains that `k` counts all parameters of the model,
  including the variance parameters of a mixed model (#483).

### Bug fixes

* Fixes a bug where an argument in `...` that partially matched an
  argument of the internal sampler shifted the positional arguments, so
  that the value of `printFlag` reached the imputation methods. This
  silently changed imputations, e.g. `rf` used one tree instead of
  `ntree`, in particular with `futuremice(..., print = FALSE)`.
* Fixes `pool()` returning `dfcom = 1` for `clmm` models from `ordinal`,
  which gave wrong degrees of freedom, p-values and confidence intervals
  (#748).
* Fixes `barnard.rubin()` returning only the first element for vector `b`
  and `dfcom = Inf`.
* Fixes "invalid factor level" warnings in `mice.impute.midastouch()` for
  factors with non-default levels (#738).
* Fixes `dim(X) must have a positive length` in `mice.impute.polr()`,
  `mice.impute.lda()` and `mice.impute.polyreg()` with one missing value
  (#684).
* Fixes `$ operator is invalid for atomic vectors` when the data or the
  global environment contains a variable named `state` (#527).
* Fixes a crash in the chain statistics when the data contain character
  variables (#601).
* Preserves logical variables in `complete()` (#764, #765). Thanks
  @dajiaohuang
* Fixes a bug in `mcar()` (#762, #763).
* Fixes `ampute(run = FALSE)` (#732).
* Fixes `2l.lmer` and `2l.bin` when `mice()` gets extra arguments for
  other methods, such as a global `ridge`. These reached `lme4::lmer()` and
  `lme4::glmer()`, which stopped, so the imputations stayed at their
  starting values. Imputations change for users who combined these methods
  with extra arguments. Thanks @acpuchades (#792).
* Fixes the error "Target variables do not contain any missing data" of
  `jomoImpute` and `panImpute` for a block with one variable that has the
  name of that variable (#379).
* Fixes `D3()` for weighted gaussian `glm` models, which counted the
  weights twice in the residual variance. Thanks @bitowaqr (#783, #784).
* Fixes crashes of `2l.norm` and `2l.lmer` on rows with a missing cluster
  variable; they now skip these rows, as `2l.pan` and `2l.bin` did (#657).
* Fixes the draws of `polyreg`, `polr` and `lda`, and random slopes in
  `2l.bin()`, in the development versions. mice 3.19.0 is not affected.
  Thanks @bitowaqr (#779, #780, #781, #782).

# mice 3.19.0

### Major changes

* Added `predict_mi()` to generate predictions from models fitted on
  multiply imputed datasets. The function pools predictions across
  imputations using Rubin’s rules, and can return point predictions
  or prediction intervals at a specified confidence level.  

  Typical workflow:
  1. Fit a model separately on each completed dataset.
  2. Call `predict_mi()` with the list of models and the corresponding
     new data (per imputation).
  3. Obtain either pooled predictions (`pool = TRUE`) or per-imputation
     predictions (`pool = FALSE`).

  This functionality makes it easier to evaluate predictive performance
  on test sets while correctly accounting for imputation uncertainty. 
  
  Contributed: @fdvanleeuwen, @thomvolker (#720)

* Adds a correction for the Barnard-Rubin degrees of freedom calculation
  that provides stabler results for small samples and zero within-imputation 
  variance. Contributed: @frederikfabriciusbjerre (#726)


### Minor changes

* Adds fallback for `lmer` objects in `pool()` without requiring `broom.mixed`.
  Contributed: @anya-decarlo (#728) 

* Explicitly load `toenail` data from the `mice` package to avoid `lme4` conflict. Contributed: @bbolker (#730)

# mice 3.18.0

### Major changes

* **Fixed a long-standing issue in the internal `augment()` function that affected ordered factors** (#713). 

  Previously, `augment()` would:

  1. Convert ordered factors into unordered ones, and  
  2. Reorder their levels alphabetically, ignoring the user-specified order.

  The old behavior could degrade imputation quality for ordinal outcomes when using the `"polr"` method, potentially causing model convergence issues or increased noise in imputations. 
  
  The issue did not affect methods for unordered factors (`"logreg"`, `"polyreg"`, `"mnar.logreg"`), where level order is inconsequential. 

  Thanks to @mmansolf for identifying the problem and suggesting a fix. The updated `augment()` now 
correctly preserves the `ordered` class and level order of factor variables.

* **`mice` will now automatically move all passive variables to the end of the `visitSequence` for passive methods used without a user-specified `visitSequence`.**
This change in behavior ensures greater consistency at the end of each iteration.

  The new behavior works well for simple cases. However, for more complex situations — especially when passive variables depend on other passive variables — it is recommended to manually specify a `visitSequence` that updates each passive variable immediately after one of its right-hand side predictors changes. (#699)

* **Adds the `calltype` argument to `mice()` for mixing `predictorMatrix` and `formulas` specifications** per variable-block. The `calltype` argument allows the user to specify some variables (or blocks of variables) by the `formulas` argument, and other variables by `predictorMatrix` argument. (Note: This argument was called `modeltype` in version 3.17.1). 

  `calltype` is a character vector of `length(blocks)` elements that indicates how the imputation model is specified. Entries can one of two values: `"pred"` or `"formula"`. If `calltype = "pred"`, the predictors of the imputation model for the block are specified by the corresponding row of the `predictorMatrix`. If `calltype = "formula"` the imputation model is specified by relevant entry in `formulas`. The default depends on the presence of the `formulas` argument. If `formulas` is present, then `mice()` sets `calltype = "formula"` for any block for which a `formula` is specified. Otherwise, `calltype = "pred"`.

* **Introduces an optimized `matchindex` C++ function** to improve speed of predictive mean matching (#695)

### Minor changes

* Updates security dependabot to `dawidd6/action-download-artifact@v9`
* Allow for negative adjusted R2 in `pool.r.squared()` (#700)
* Combines and updates tests for `lasso.select.norm()` and `lasso.norm()` into one file `test-mice.impute.lasso.norm.R`
* Combines and updates tests for `lasso.select.logreg()` and `lasso.logreg()` into one file `test-mice.impute.lasso.logreg.R`
* Adds support for roxygen markdown documentation

### Bug fixes

* Adds a patch to resolve a problem - introduced in `mice 3.17.0` - with the `dfcom` argument of `pool(..., dfcom = .., )` (#689, #706, #707)
* Fix sequence mismatch between `method` and `formulas` (#698)

# mice 3.17.0

### Major changes

* **Imputing categorical data by predictive mean matching**. Predictive mean matching (PMM) is the default method of `mice()` for imputing numerical variables, but it has long been possible to impute factors. This enhancement introduces better support to work with categorical variables in PMM. The **former system** translated factors into integers by `ynum <- as.integer(f)`. However, the order of integers in `ynum` may have no sensible interpretation for an unordered factor. The **new system** quantifies `ynum` and could yield better results because of higher $R^2$. The method calculates the canonical correlation between `y` (as dummy matrix) and a linear combination of imputation model predictors `x`. The algorithm then replaces each category of `y` by a single number taken from the first canonical variate. After this step, the imputation model is fitted, and the predicted values from that model are extracted to function as the similarity measure for the matching step.

* The method works for both ordered and unordered factors. No special precautions are taken to ensure monotonicity between the category numbers and the quantifications, so the method should be able to preserve quadratic and other non-monotone relations of the predicted metric. It may be beneficial to remove very sparsely filled categories, for which there is a new `trim` argument. All you have to use the new technique is specify to `mice(..., method = "pmm", ...)`. Both numerical and categorical variables will then be imputed by PMM.

* Potential advantages are:
  - Simpler and faster than fitting a generalised linear model, e.g., logistic regression or the proportional odds model;
  - Should be insensitive to the order of categories;
  - No need to solve problems with perfect prediction;
  - Should inherit the good statistical properties of predictive mean matching.

* Note that we still lack solid evidence for these claims. (#576). Contributed @stefvanbuuren

* **New system-independent method for pooling**: This version introduces a new function `pool.table()` that takes a tidy table of parameter estimates stemming from `m` repeated analyses. The input data must consist of three columns (parameter name, estimate, standard error) and a specification of the degrees of freedom of the model fitted to the complete data. The `pool.table()` function outputs 14 pooled statistics in a tidy form. The primary use of `pool.table()` is to support parameter pooling for techiques that have no `tidy()` or `glance()` methods, either within `R` or outside `R`. The `pool.table()` function also allows for a novel workflows that 1) break apart the traditional `pool()` function into a data-wrangling part and a parameters-reducing part, and 2) does not necessarily depend on classed R objects. (#574). Contributed @stefvanbuuren

* **literanger**: Adds support for the `literanger` package for `rf` imputation that is about twice as fast as `ranger` (#648). Thanks @stephematician for the contribution.

### Breaking changes

* The `complete(..., action = "long", ...)` command puts the columns named `".imp"` and `".id"` in the last two positions of the long data (instead of first two positions).  In this way, the columns of the imputed data will have the same positions as in the original data, which is more user-friendly and easier to work with. Note that any existing code that assumes that variables `".imp"` and `".id"` are in columns 1 and 2 will need to be modified. The advice is to modify the code using the variable names `".imp"` and `".id"`. If you want the old behaviour, specify the argument `order = "first"`. (#569). Contributed @stefvanbuuren

* Drops support for S4. Convert S4-related code to S3. Syntax `as(df, "mids")` is deprecated. Use `as.mids(df)` instead.

### Minor changes

* Adds support for the `dots` argument to `ranger::ranger(...)` in `mice.impute.rf()` (#563). Contributed @edbonneville
* Prepares for the deprecation of the `blocks` argument at various places
* Removes the need for `blocks` in `initialize_chain()`
* In `rbind()`, when formulas are concatenated and duplicate names are found, also rename the duplicated variables in formulas by their new name
* Solves problem with the package documentation link
* Simplifies `NEWS.md` formatting to get correct version sequence on CRAN and in-package NEWS
* Initialize single-variables blocks in `make.method()` in a more efficient way (resolves #672)
* Prevent `as.mids()` from filling the `imp` object for complete variables
* Defines S3 class constructors for `mids`, `mads`, `mira` and `mipo` objects

### Bug fixes

* Fixes the "large logo" problem. (#574). Contributed @hanneoberman
* Patches a bug in `complete()` that auto-repeated imputed values into cells that should NOT be imputed (occurred as a special case of `rbind()`, where the first set of rows was imputed and the second was not).
* Replaces the internal variable `type` by the more informative `pred` (currently active row of `predictorMatrix`)
* Fixes a bug in `filter.mids()` that incorrectly removed empty components in the `imp` object
* Fixes a bug in `ibind()` that incorrectly used `length(blocks)` as the first dimension of the `chainMean` and `chainVar` objects
* Corrects the description `visitSequence`, `chainMean` and `chainVar` components of the `mids` object
* Fixes problems with zero predictors (#588)
* Fixes a problem with the `minpuc` argument in `quickpred()` (#634)
* Fixes `coef() not available on S4 object` when using with `lavaan` (#615, #616)
* Adds `.github/dependabot.yml` configuration to automate daily check (#598)
* Update documentation tags to `roxygen2 7.3.1` requirements
* Repairs lost braces in the documentation
* Fixes an installation problem when `Rprofile` prints to `stdout` on Fedora, R version 4.1.3 (#646, #647). Thanks @brookslogan for the fix.
* Fixes a bug during initialization of factor values
* Removes `methods` and `rlang` from `Depends`
* Removes export of non-user facing `ampute()` helpers
* Clears `\link` statements that do not pass CRAN checks


# mice 3.16.0

### Major changes

* Expands `futuremice()` functionality by allowing for external packages and user-written functions (#550). Contributed @thomvolker

* Adds GH issue templates `bug_report`, `feature_request` and `help_wanted` (#560). Contributed @hanneoberman

### Minor changes

* Removes documentation files for `rbind.mids()` and `cbind.mids()` to conform to CRAN policy
* Adds `mitml` and `glmnet` to imports so that test code conforms to `_R_CHECK_DEPENDS_ONLY=true` flag in `R CMD check`
* Initializes random number generator in `futuremice()` if there is no `.Random.seed` yet.
* Updates GitHub actions for package checking and site building
* Preserves user settings in `predictorMatrix` for case F by adding a `predictorMatrix` argument to `make.predictorMatrix()`
* Polishes `mice.impute.mpmm()` example code
* Adds support for non-syntactic variables names with backticks (#631)


### Bug fixes

* Adds proper support for factors to `mice.impute.2lonly.pmm()` (#555)
* Solves function naming problems for S3 generic functions `tidy()`, `update()`, `format()` and `sum()`
* Out-comments and weeds example&test code to silence `R CMD check` with `_R_CHECK_DEPENDS_ONLY=true`
* Fixes small bug in `futuremice()` that throws an error when the number of cores is not specified, but the number of available cores is greater than the number of imputations.
* Solves a bug in `mice.impute.mpmm()` that changed the column order of the data

# mice 3.15.0

### Major changes

* Adds a function `futuremice()` with support for parallel imputation using the `future` package (#504). Contributed @thomvolker, @gerkovink

* Adds multivariate predictive mean matching `mice.impute.mpmm()`. (#460). Contributed @Mingyang-Cai

* Adds `convergence()` for convergence evaluation (#484). Contributed @hanneoberman

* Reverts the internal seed behaviour back to `mice 3.13.10` (#515). #432 introduced new local seed in response to #426. However, various issues arose with this facility (#459, #492, #502, #505). This version restores the old behaviour using global `.Random.seed`. Contributed @gerkovink 

* Adds a `custom.t` argument to `pool()` that allows the advanced user to specify a custom rule for calculating the total variance $T$. Contributed @gerkovink

* Adds new argument `exclude` to `mice.impute.pmm()` that excludes a user-specified vector of values from matching. Excluded values will not appear in the imputations. Since the observed values are not imputed, the user-specified values are still being used to fit the imputation model (#392, #519). Contributed @gerkovink

### Minor changes

* Styles all `.R` and `.Rmd` files
* Makes post-processing assignment consistent with lines 85/86 in `sampler.R` (#511)
* Edit test broken on R<4 (#501). Contributed @MichaelChirico
* Adds support for models reporting contrasts rather than terms (#498). Contributed @LukasWallrich
* Applies edits to autocorrelation function (#491). Contributed @hanneoberman
* Changes p-value calculation to more robust alternative (#494). Contributed @AndrewLawrence
* Uses `inherits()` to check on class membership
* Adds decprecation notices to `parlmice()`
* Adapt `prop`, `patterns` and `weights` matrices for pattern with only 1's
* Adds warning when patterns cannot be generated (#449, #317, #451)
* Adds warning on the order of model terms in `D1()` and `D2()` (#420)
* Adds example code to fit model on train data and apply to test data to `mice()`
* Adds example code on synthetic data generation and analysis in `make.where()`
* Adds testfile `test-mice.impute.rf.R`(#448)

### Bug fixes

* Replaces `.Random.seed` reads from the `.GlobalEnv` by `get(".Random.seed", envir = globalenv(), mode = "integer", inherits = FALSE)`
* Repairs capitalisation problems with `lastSeedValue` variable name
* Solves `x$lastSeedValue` problem in `cbind.mids()` (#502)
* Fixes problems with `ampute()`
* Preserves stochastic nature of `mice()` by smarter random seed initialisation (#459)
* Repairs a `drop = FALSE` buglet in `mice.impute.rf()` (#447, #448)
* @str-amg reported that the new dependency on `withr` package should have version 2.4.0  (published in January 2021) or higher. Versions `withr 2.3.0` and before may give `Error: object 'local_seed' is not exported by 'namespace:withr'`. Either update manually, or install the patched version `mice 3.14.1` from GitHub. (#445). NOTE: `withr` is no longer needed in `mice 3.15.0`

# mice 3.14.0

### Major changes

* Adds four new univariate functions using the lasso for automatic variable selection. Contributed by @EdoardoCostantini (#438). 

  - `mice.impute.lasso.norm()` for lasso linear regression
  - `mice.impute.lasso.logreg()` for lasso logistic regression
  - `mice.impute.lasso.select.norm()` for lasso selector + linear regression
  - `mice.impute.lasso.select.logreg()` for lasso selector + logistic regression

* Adds Jamshidian && Jalal's non-parametric MCAR test, `mice::MCAR()` and associated plot method. Contributed by @cjvanlissa (#423).

* Adds two new functions `pool.syn()` and `pool.scalar.syn()` that specialise pooling estimates from synthetic data. The `"reiter2003"` pooling rule assumes that synthetic data were created from complete data. Thanks Thom Volker (#436).

* By default, `mice.impute.rf()` now uses the faster `ranger` package as back-end instead of `randomForest` package. If you want the old behaviour specify the `rfPackage = "randomForest"` argument to the `mice(...)` call. Contributed @prockenschaub (#431).

### Minor changes

* Avoids changing the global `.Random.seed` (#426, #432) by implementing `withr::local_preserve_seed()` and `withr::local_seed()`. This change provides stabler behavior in complex scripts. The change does not appear to break reproducibility when `mice()` was run with a seed. Nevertheless, if you run into a reproducibility problem, install `mice 3.13.12` or before.
* Improves the imputation of parabolic data in `mice.impute.quadratic()`, adds a parameter `quad.outcome` containing the name of the outcome variable in the complete-data model. Contributed @Mingyang-Cai, @gerkovink (#408)
* Generalises `pool()` so that it processes the parameters from all `gamlss` sub-models. Thanks Marcio Augusto Diniz (#406, #405)
* Uses the robust standard error estimate for pooling when `pool()` can extract `robust.se` from the object returned by `broom::tidy()` (#310)
* Replaces URL to jstatsoft with DOI
* Update reference to literature (#442)
* Informs the user that `pool()` cannot take a `mids` object (#433)
* Updates documentation for post-processing functionality (#387)
* Adds Rcpp necessities
* Solves a problem with "last resort" initialisation of factors (#410)
* Documents the "flat-line behaviour" of `mice.impute.2l.lmer()` to indicate a problem in fitting the imputation model (#385)
* Add reprex to test (#326)
* Documents that multivariate imputation methods do not support the `post` parameter (#326)

### Bug fixes

* Contains an emergency solution as `install.on.demand()` broke the standard CRAN workflow. mice 3.14.0 does not call `install.on.demand()` anymore for recommended packages. Also, `install.on.demand()` will not run anymore in non-interactive mode.
* Repairs an error in the `mice:::barnard.rubin()` function for infinite `dfcom`. Thanks @huftis (#441).
* Solves problem with `Xi <- as.matrix(...)` in `mice.impute.2l.lmer()` that occurred when a cluster contains only one observation (#384)
* Edits the `predictorMatrix` to a monotone pattern if `visitSequence = "monotone"` and `maxit = 1` (#316)
* Solves a problem with the plot produced by `md.pattern()` (#318, #323)
* Fixes the intercept in `make.formulas()` (#305, #324)
* Fixes seed when using `newdata` in `mice.mids()` (#313, #325)
* Solves a problem with row names of the `where` element created in `rbind()` (#319)
* Solves a bug in mnar imputation routine. Contributed by Margarita Moreno Betancur.

# mice 3.13.0

### Major changes

* Updated `mids2spss()` replaces the `foreign` by `haven` package. Contributed Gerko Vink (#291)

### Minor changes

* Repairs an error in `tests\testhat\test-D1.R` that failed on `mitml 0.4-0`
* Reverts `with.mids()` function to old version because the change in commit 4634094 broke downstream package `metafor` (#292)
* Solves a glitch in `mice.impute.rf()` in finding candidate donors (#288, #289)

# mice 3.12.0

### Major changes

* **Much faster predictive mean matching**. The new `matchindex` C function makes predictive mean matching **50 to 600 times faster**. 
The speed of `pmm` is now on par with normal imputation (`mice.impute.norm()`)
and with the `miceFast` package, without compromising on the statistical quality of 
the imputations. Thanks to Polkas <https://github.com/Polkas/miceFast/issues/10> and 
suggestions by Alexander Robitzsch. See #236 for more details.

* **New `ignore` argument to `mice()`**. This argument is a logical vector 
of `nrow(data)` elements indicating which rows are ignored when creating 
the imputation model. We may use the `ignore` argument to split the data 
into a training set (on which the imputation model is built) and a test 
set (that does not influence the imputation model estimates). The argument
is based on the suggestion in 
<https://github.com/amices/mice/issues/32#issuecomment-355600365>. See #32 for 
more background and techniques. Crafted by Patrick Rockenschaub

* **New `filter.mids()` function for `mids` objects**. New `filter.mids()` method that 
subsets a `mids` object (multiply-imputed data set).
The method accepts a logical vector of length `nrow(data)`, or an expression
to construct such a vector from the incomplete data. (#269). 
Crafted by Patrick Rockenschaub.

* **Breaking change:** The `matcher` algorithm in `pmm` has changed to `matchindex`
for speed improvements. If you want the old behavior, specify `mice(..., use.matcher = TRUE)`.

### Minor changes

* Corrected installation problem related to `cpp11` package (#286)
* Simplifies `with.mids()` by calling `eval_tidy()` on a quosure. Does not yet solve #265.
* Improve documentation for `pool()` and `pool.scalar()` (#142, #106, #190 and others)
* Makes `tidy.mipo` more flexible (#276)
* Solves a problem if `nelsonaalen()` gets a `tibble` (#272)
* Add explanation to how `NA`s can appear in the imputed data (#267)
* Add warning to `quickpred()` documentation (#268)
* Styles all sources files with styler
* Improves consistency in code and documentation
* Moves internally defined functions to global namespace
* Solves bug in internal `sum.scores()`
* Adds deprecated messages to `lm.mids()`, `glm.mids()`, `pool.compare()`
* Removes `.pmm.match()` and `expandcov()`
* Strips out all `return()` calls placed just before end-of-function
* Remove all trailing spaces
* Repairs a bug in the routine for finding the `printFlag` value (#258)
* Update URL's after transfer to organisation `amices`

# mice 3.11.0

### Major changes

* The Cox model does not return `df.residual`, which caused problematic behavior in the `D1()`, `D2()`, `D3()`, `anova()` and `pool()`. `mice` now extracts the relevant information from other parts of the objects returned by `survival::coxph()`, which solves long-standing issues with the integration of the Cox model (#246).

### Minor changes

* Adds missing `Rccp` dependency to work with `tidyr 1.1.1` (#248).
* Addresses warnings: `Non-file package-anchored link(s) in documentation object`.
* Updates on `ampute` documentation (#251).
* Ask user permission before installing a package from `suggests`.

# mice 3.10.0

### Major changes

* New functions `tidy.mipo()` and `glance.mipo()` return standardized output that conforms to `broom` specifications. Kindly contributed by Vincent Arel Bundock (#240).

### Minor changes

* Solves a problem with the `D3` testing script that produced an error on CRAN (#244).

# mice 3.9.0

### Major changes

* The `D3()` function in `mice` gave incorrect results. This version solves a problem in the calculation of the `D3`-statistic. See #226 and #228 for more details. The documentation explains why results from `mice::D3()` and `mitml::testModels()` may differ.

* The `pool()` function is now more forgiving when there is no `glance()` function (#233)

* It is possible to bypass `remove.lindep()` by setting `eps = 0` (#225)

### Minor changes

* Adds reference to Leacy's thesis
* Adds an example to the `plot.mids()` documentation

# mice 3.8.0

### Major changes 

* This version adds two new NARFCS methods for imputing data under the *Missing Not at Random (MNAR)* assumption. NARFCS is generalised version of the so-called $\delta$-adjustment method. Margarita Moreno-Betancur and Ian White kindly contributes the functions `mice.impute.mnar.norm()` and `mice.impute.mnar.logreg()`. These functions aid in performing sensitivity analysis to investigate the impact of different MNAR assumptions on the conclusion of the study. An alternative for MNAR is the older `mice.impute.ri()` function.

* Installation of `mice` is faster. External packages needed for imputation and analyses are now installed on demand. The number of dependencies as estimated by `rsconnect::appDepencies()` decreased from 132 to 83.

* The name clash with the `complete()` function of `tidyr` should no longer be a problem.

* There is now a more flexible `pool()` function that integrates better with the `broom` and `broom.mixed` packages.

### Bug fixes

* Deprecates `pool.compare()`. Use `D1()` instead (#220)
* Removes everything in `utils::globalVariables()`
* Prevents name clashes with `tidyr` by defining `complete.mids()` as an S3 method for the `tidyr::complete()` generic (#212)
* Extends the `pool()` function to deal with multiple sets of parameters. Currently supported keywords are: `term` (all `broom` functions), `component` (some `broom.mixed` functions) and `y.values` (for `multinom()` model) (#219)
* Adds a new `install.on.demand()` function for lighter installation
* Adds `toenail2` and remove dependency on `HSAUR3`
* Solves problem with `ampute` in extreme cases (#216)
* Solves problem with `pool` with `mgcv::gam` (#218)
* Adds `.gitattributes` for consistent line endings

# mice 3.7.0

* Solves a bug that made `polr()` always fail (#206)
* Aborts if one or more columns are a `data.frame` (#208)
* Update `mira-class` documentation (#207)
* Remove links to deprecated package `CALIBERrfimpute`
* Adds check on partial missing level-2 data to `2lonly.norm` and `2lonly.pmm`
* Change calculation of `a2` to elementwise division by a matrix of observations
* Extend documentation for `2lonly.norm` and `2lonly.pmm`
* Repair return value from `2lonly.pmm`
* Imputation method `2lonly.mean` now also works with factors
* Replace deprecated `imputationMethod` argument in examples by `method`
* More informative error message when stopped after pre-processing (#194)
* Updated URL's in DESCRIPTION
* Fix string matching in `check.predictorMatrix()` (#191)

# mice 3.6.0

* Copy `toenail` data from orphaned `DPpackage` package
* Remove `DPpackage`  from `Suggests` field in `DESCRIPTION` 
* Adds support for rotated names in `md.pattern()` (#170, #177)

# mice 3.5.0

* This version has some error fixes
* Fixes a bug in the sampler that ignored imputed values in variables outside the active block (#175, @alexanderrobitzsch)
* Adds a note to the documenation of `as.mids`() (#173)
* Removes a superfluous warning from process_mipo() (#92)
* Fixes an error in the degrees of freedom of the P-value calculation (#171)

# mice 3.4.0 

* Add a hex sticker to the mice package. Designed by Jaden M. Walters.
* Specify the R3.5.0 random generator in order to pass CRAN tests
* Remove test-fix.coef.R from tests
* Adds a rotate.names argument to md.pattern() (#154, #160)
* Fix to solve the name-matching problem (#156, #149, #147)
* Fix that removes the pre-check for existence of `mice.impute.xxx()` so that `mice::mice()` works as expected (#55)
* Solves a bug that crashed `mids2spss()`, thanks Edgar Schoreit (#149)
* Solves a problem in the routing logic (#149) causing that passive 
imputation was not done when no predictors were specified. No passive
imputation correctly will ignore any the specification of 
`predictorMatrix`.
* Implements an alternative solution for #93 and #96. Instead of skipping 
imputation of variables without predictors, `mice 3.3.1` will impute 
those variables using the intercept only
* Adds a routine contributed by Simon Grund that checks for deprecated 
arguments #137
* Improves the `nelsonaalen()` function for data where variables 
`time` or `status` have already been defined (#140), thanks matthieu-faron

# mice 3.3.0

* Solves bug in passive imputation (#130). *Warning: This bug may 
have caused invalid imputations in `mice 3.0.0` - `mice 3.2.0` under 
passive imputation.*
* Updates code to `broom 0.5.0` (#128)
* Solves problem with `mice.impute.2l.norm()` (#129)
* Use explicit foreign function calls in tests

# mice 3.2.0

* Skip tests for `mice.impute.2l.norm()` (#129)
* Skip tests for `D1()` (#128)
* Solve problem with `md.pattern` (#126)
* Evades warning in `rbind` and `cbind` (#114)
* Solves `rbind` problem when `method` is a list (#113)
* More efficient use of `parlmice` (#109)
* Add `dfcom` argument to `pool()` (#105, #110)
* Updates to `parlmice` + bugfix (#107)

# mice 3.1.0

* New parallel functionality: `parlmice` (#104)
* Incorporate suggestion of @JoergMBeyer to `flux` (#102)
* Replace duplicate code by `estimice` (#101)
* Better checking for empty methods (#99)
* Remove problem with `parent.frame` (#98)
* Set empty method for complete data (#93)
* Add `NEWS.md`, `index.Rmd` and online package documentation
* Track `.R` instead of `.r`
* Patch issue with `updateLog` (#8, @alexanderrobitzsch)
* Extend README
* Repair issue `md.pattern` (#90)
* Repair check on `m` (#89)

# mice 3.0.0 
         
Version 3.0 represents a major update that implements the 
following features: 

1. `blocks`: The main algorithm iterates over blocks. A block is
    simply a collection of variables. In the common MICE algorithm each 
    block was equivalent to one variable, which - of course - is 
    the default; The `blocks` argument allows mixing univariate 
    imputation method multivariate imputation methods. The `blocks` 
    feature bridges two seemingly disparate approaches, joint modeling 
    and fully conditional specification, into one framework;

2. `where`: The `where` argument is a logical matrix of the same size 
    of `data` that specifies which cells should be imputed. This opens 
    up some new analytic possibilities;
    
3.  Multivariate tests: There are new functions `D1()`, `D2()`, `D3()`
    and `anova()` that perform multivariate parameter tests on the 
    repeated analysis from on multiply-imputed data;

4. `formulas`: The old `form` argument has been redesign and is now 
    renamed to `formulas`. This provides an alternative way to specify
    imputation models that exploits the full power of R's native 
    formula's. 

5.  Better integration with the `tidyverse` framework, especially 
    for packages `dplyr`, `tibble` and  `broom`;
   
6.  Improved numerical algorithms for low-level imputation function. 
    Better handling of duplicate variables.

7.  Last but not least: A brand new edition AND online version of
    [Flexible Imputation of Missing Data. Second Edition.](https://stefvanbuuren.name/fimd/)


# mice 2.46.9

* simplify code for `mids` object in `mice` (thanks stephematician) (#61)
* simplify code in `rbind.mids` (thanks stephematician) (#59)
* repair bug in `pool.compare()` in handling factors (#60)
* fixed bug in `rbind.mids` in handling `where` (#59)
* add new arguments to `as.mids()`, add `as()`
* update contact info
* resolved problem `cart` not accepting a matrix (thanks Joerg Drechsler)
* Adds generalized `pool()` to list of models
* Switch to 3-digit versioning
* Date: 2017-12-08

# mice 2.46

* Allow for capitals in imputation methods
* Date: 2017-10-22

# mice 2.45

* Reorganized vignettes to land on GitHUB pages
* Date: 2017-10-21

# mice 2.44

* Code changes for robustness, style and efficiency (Bernie Gray)
* Date: 2017-10-18

# mice 2.43

* Updates the `ampute` function and vignettes (Rianne Schouten)
* Date: 2017-07-20

# mice 2.42

* Rename `mice.impute.2l.sys` to `mice.impute.2l.lmer`
* Date: 2017-07-11

# mice 2.41

* Add new feature: `where`argument to mice
* Add new `wy` argument to imputation functions
* Add `mice.impute.2l.sys()`, author Shahab Jolani
* Update with many simplifications and code enhancements
* Fixed broken `cbind()` function
* Fixed Bug that made the pad element disappear from `mids` object
* Date: 2017-07-10

# mice 2.40

* Fixed integration with `lattice` package
* Updates colors in `xyplot.mads`
* Add support for factors in `mice.impute.2lonly.pmm()`
* Create more robust version of as.mids()
* Update of `ampute()` by Rianne Schouten
* Fix timestamp problem by rebuilding vignette using R 3.4.0.
* Date: 2017-07-07

# mice 2.34

* Update to roxygen 6.0.1
* Stylistic changes to `mice` function (thanks Ben Ogorek)
* Calls to `cbind.mids()` replaced by calls to `cbind()`
* Date:  2017-04-24

# mice 2.31

* Add link to `miceVignettes` on github (thanks Gerko Vink)
* Add package documentation
* Add `README` for GitHub
* Add new ampute functions and vignette (thanks Rianne Schouten)
* Rename `ccn` --> `ncc`, `icn` --> `nic`
* Change helpers `cc()`, `ncc()`, `cci()`, `ic()`, `nic()` and `ici()` use `S3` dispatch
* Change issues tracker on Github - add BugReports URL #21
* Fixed `multinom` MaxNWts type fix in `polyreg` and `polr` #9
* Fix checking of nested models in `pool.compare` #12
* Fix `as.mids` if names not same as all columns #11
* Fix extension for `glmer` models #5
* Date: 2017-02-23

# mice 2.29

* Add `midastouch`: predictive mean matching for small samples (thanks Philip Gaffert, Florian Meinfelder)
* Date: 2016-10-05

# mice 2.28

* Repaired dots problem in `rpart` call
* Date: 2016-10-05

# mice 2.27

* Add `ridge` to `2l.norm()`
* Remove `.o` files
* Date: 2016-07-27

# mice 2.25

* Fix `as.mids()` bug that crashed `miceadds::mice.1chain()`
* Date: 2015-11-09

# mice 2.23

* Update of example code on /doc
* Remove lots of dependencies, general cleanup 
* Fix `impute.polyreg()` bug that bombed if there were no predictors (thanks Jan Graffelman)
* Fix `as.mids()` bug that gave incorrect $m$ (several users)
* Fix `pool.compare()` error for `lmer` object (thanks Claudio Bustos)
* Fix error in `mice.impute.2l.norm()` if just one `NA` (thanks Jeroen Hoogland)
* Date: 2015-11-04

# mice 2.22

* Add about six times faster predictive mean matching
* `pool.scalar()` now can do Barnard-Rubin adjustment
* `pool()` now handles class `lmerMod` from the `lme4` package
* Added automatic bounds on donors in `.pmm.match()` for safety
* Added donors argument to `mice.impute.pmm()` for increased visibility
* Changes default number of trees in `mice.impute.rf()` from 100 to 10 (thanks Anoop Shah) 
* `long2mids()` deprecated. Use `as.mids()` instead
* Put `lattice` back into DEPENDS to find generic `xyplot()` and friends
* Fix error in `2lonly.pmm` (thanks Alexander Robitzsch, Gerko Vink, Judith Godin)
* Fix number of imputations in `as.mids()` (thanks Tommy Nyberg, Gerko Vink)
* Fix colors to `mdc()` in example `mice.impute.quadratic()`
* Fix error in `mice.impute.rf()` if just one `NA` (thanks Anoop Shah)
* Fix error in `summary.mipo()` when `names(x$qbar)` equals `NULL` (thanks Aiko Kuhn)
* Fix improper testing in `ncol()` in `mice.impute.2lonly.mean()` 
* Date: 2014-06-11

# mice 2.21

* FIXED:     compilation problem in match.cpp on solaris CC 
* Date: 02-05-2014 SvB

# mice 2.20

* ADDED:     experimental fastpmm() function using Rcpp
* FIXED:     fixes to mice.impute.cart() and mice.impute.rf() (thanks Anoop Shah)
* Date: 02-02-2014 SvB

# mice 2.19

* ADDED:     mice.impute.rf() for random forest imputation (thanks Lisa Doove)
* CHANGED:  default number of donors in mice.impute.pmm() changed from 3 to 5.
         Use mice(..., donors = 3) to get the old behavior.
* CHANGED:  speedup in .norm.draw() by using crossprod() (thanks Alexander Robitzsch)
* CHANGED:  speedup in .imputation.level2() (thanks Alexander Robitzsch)
* FIXED:     define MASS, nnet, lattice as imports instead of depends
* FIXED:     proper handling of rare case in remove.lindep() that removed all predictors (thanks Jaap Brand)
* Date: 21-01-2014 SvB

# mice 2.18

* ADDED:     as.mids() for converting long format in a mids object (thanks Gerko Vink)
* FIXED:     mice.impute.logreg.boot() now properly exported (thanks Suresh Pujar)
* FIXED:     two bugs in rbind.mids() (thanks Gerko Vink)
* Date: 31-07-2013 SvB

# mice 2.17

* ADDED:     new form argument to mice() to specify imputation models using forms (contributed Ross Boylan)
* FIXED:     with.mids(), is.mids(), is.mira() and is.mipo() exported
* FIXED:     eliminated errors in the documentation of pool.scalar()
* FIXED:     error in mice.impute.ri() (thanks Shahab Jolani)
* Date: 10-05-2013 SvB

# mice 2.16

* ADDED:     random indicator imputation by mice.impute.ri() for nonignorable models (thanks Shahab Jolani)
* ADDED:     workhorse functions .norm.draw() and .pmm.match() are exported
* FIXED:     bug in 2.14 and 2.15 in mice.impute.pmm() that produced an error on factors
* FIXED:     bug that crashed R when the class variable was incomplete (thanks Robert Long)
* FIXED:     bug in 2l.pan and 2l.norm by convert a class factor to integer (thanks Robert Long)
* FIXED:     warning eliminated caused by character variables (thanks Robert Long)
* Date: 27-04-2013 SvB

# mice 2.15

* CHANGED:  complete reorganization of documentation and source files
* ADDED:     source published on GitHub.com
* ADDED:     new imputation method mice.impute.cart() (thanks Lisa Doove)
* FIXED:     calculation of degrees of freedom in pool.compare() (thanks Lorenz Uhlmann)
* FIXED:     error in DESCRIPTION file (thanks Kurt Hornik)
* Date: 02-04-2013 SvB

# mice 2.14

* ADDED:     mice.impute.2l.mean() for imputing class means at level 2
* ADDED:     sampler(): new checks of degrees of freedom per variable at iteration 1
* ADDED:     function check.df() to throw a warning about low degrees of freedom
* FIXED:     tolower() added in "2l" test in sampler()
* FIXED:     conversion of factors that have other roles (multilevel) in padModel()
* FIXED:     family argument in call to glm() in glm.mids() (thanks Nicholas Horton)
* FIXED:     .norm.draw(): evading NaN imputed values by setting df in rchisq() to a minimum of 1
* FIXED:     bug in mice.df() that prevented the classic Rubin df calculation (thanks Jean-Batiste Pingaul)
* FIXED:     bug fixed in mice.impute.2l.norm() (thanks Robert Long)
* CHANGED:  faster .pmm.match2() from version 2.12 renamed to default .pmm.match()
* Date: 11-03-2013 / SvB

# mice 2.13

* ADDED:     new multilevel functions 2l.pan(), 2lonly.norm(), 2lonly.pmm() (contributed by Alexander Robitzsch)
* ADDED:     new quadratic imputation function: quadratic() (contributed by Gerko Vink)
* ADDED:     pmm2(), five times faster than pmm()
* ADDED:     new argument data.init in mice() for initialization (suggested by Alexander Robitzsch)
* ADDED:     mice() now accepts pmm as method for (ordered) factors
* ADDED:     warning and a note to 2l.norm() that advises to use type=2 for the predictors
* FIXED:     bug that chrashed plot.mids() if there was only one incomplete variable (thanks Dennis Prangle)
* FIXED:     bug in sample() in .pmm.match() when donor=1 (thanks Alexander Robitzsch)
* FIXED:     bug in sample() in mice.impute.sample()
* FIXED:     fixed '?data' bug in check.method()
* REMOVED: 	 wp.twin(). Now available from the AGD package
* Date: 03-07-2012 / SvB

# mice 2.12

* UPDATE:    version for launch of Flexible Imputation of Missing Data (FIMD)
* ADDED:     code fimd1.r-fim9.r to inst/doc for calculating solutions in FIMD
* FIXED:     more robust version of supports.transparent() (thanks Brian Ripley)
* ADDED:     auxiliary functions ifdo(), long2mids(), appendbreak(), extractBS(), wp.twin()
* ADDED:     getfit() function
* ADDED:     datasets: tbc, potthoffroy, selfreport, walking, fdd, fdgs, pattern1-pattern4, mammalsleep
* FIXED:     as.mira() added to namespace
* ADDED:  	 functions flux(), fluxplot() and fico() for missing data patterns
* ADDED:     function nelsonaalen() for imputing survival data
* CHANGED:  rm.whitespace() shortened
* FIXED:     bug in pool() that crashed on nonstandard behavior of survreg() (thanks Erich Studerus)
* CHANGED:  pool() streamlined, warnings about incompatibility in lengths of coef() and vcov()
* FIXED:     mdc() bug that ignored transparent=FALSE argument, now made visible
* FIXED:     bug in md.pattern() for >32 variables (thanks Sascha Vieweg, Joshua Wiley)
* Date: 25-03-2012 / SvB

# mice 2.11

* UPDATE: definite reference to JSS paper
* ADDED:     rm.whitespace() to do string manipulation (thanks Gerko Vink)
* ADDED:     function mids2mplus() to export data to Mplus (thanks Gerko Vink)
* CHANGED:  plot.mids() changed into trellis version
* ADDED:     code used in JSS-paper
* FIXED:     bug in check.method() (thanks Gerko Vink)
* Date: 21-11-2011 / SvB

# mice 2.10

* FIXED:  arguments dec and sep in mids2spss (thanks Nicole Haag)
* FIXED:  bug in keyword "monotone" in mice() (thanks Alain D)
* Date: 14-09-2011 / SvB

# mice 2.9

* FIXED:   appropriate trimming of ynames and xnames in Trellis plots
* FIXED:   exported: spss2mids(), mice.impute.2L.norm()
* ADDED:   mice.impute.norm.predict(), mice.impute.norm.boot(), mice.impute.logreg.boot()
* ADDED:   supports.transparent() to detect whether .Device can do semi-transparent colors
* FIXED:   stringr package is now properly loaded
* ADDED:   trellis version of plot.mids()
* ADDED:   automatic semi-transparancy detection in mdc()
* FIXED:   documentation of mira class (thanks Sandro Tsang)
* Date: 31-08-2011 / SvB

# mice 2.8

* FIXED:   bug fixed in find.collinear() that bombed when only one variable was left
* Date: 24-03-2011 / SvB

# mice 2.7

* CHANGED: check.data(), remove.lindep(): fully missing variables are imputed if allow.na=TRUE (Alexander Robitzsch)
* FIXED:   bug in check.data(). Now checks collinearity in predictors only (Alexander Robitzsch)
* CHANGED: abbreviations of arguments eliminated to evade linux warnings
* Date: 16-03-2011 / SvB

# mice 2.6

* ADDED:   bwplot(), stripplot(), densityplot() and xyplot() for creating Trellis graphs
* ADDED:   function mdc() and mice.theme() for graphical parameters
* ADDED:   argument passing from mice() to lower-level functions (requested by Juned Siddique)
* FIXED:   erroneous rgamma() replaced by rchisq() in .norm.draw, lowers variance a bit for small n
* ADDED:   with.mids() extended to handle expression objects
* FIXED:   reporting bug in summary.mipo()
* CHANGED: df calculation in pool(), intervals may become slightly wider
* ADDED:   internal functions mice.df() and df.residual()
* FIXED:   error in rm calculation for "likelihood" in pool.compare()
* CHANGED: default ridge parameter changed
* Date: 03-03-2011 / SvB

# mice 2.5

* ADDED:   various stability enhancements and code clean-up
* ADDED:   find.collinear() function
* CHANGED: automatic removal of constant and collinear variables
* ADDED:   ridge parameter in .norm.draw() and .norm.fix()
* ADDED:   mice.impute.polr() for ordered factors
* FIXED:   chainMean and chainVar in mice.mids()
* FIXED:   iteration counter for mice.mids and sampler()
* ADDED:   component 'loggedEvents' to mids-object for logging actions
* REMOVED: annoying warnings about removed predictors
* ADDED:   updateLog() function
* CHANGED: smarter handling of model setup in mice()
* CHANGED: .pmm.match() now draws from the three closest donors
* ADDED:   mids2spss() for shipping a mids-object to SPSS
* FIXED:   change in summary.mipo() to work with as.mira()
* ADDED:   function mice.impute.2L.norm.noint()
* ADDED:   function as.mira()
* FIXED:   global assign() removed from mice.impute.polyreg()
* FIXED:   improved handling of factors by complete()
* FIXED:   improved labeling of nhanes2 data
* Date: 06-01-2011 / SvB

# mice 2.4

* ADDED:   pool() now supports class 'polr' (Jean-Baptiste Pingault)
* FIXED:   solved problem in mice.impute.polyreg when one of the variables was named y or x
* FIXED:   remove.lindep: intercept prediction bug
* ADDED:   version() function
* ADDED:   cc(), cci() and ccn() convenience functions
* Date: 17-10-2010 / SvB

# mice 2.3

* FIXED:   check.method: logicals are now treated as binary variables (Emmanuel Charpentier)
* FIXED:   complete: the NULL imputation case is now properly handled
* FIXED:   mice.impute.pmm: now creates between imputation variability for univariate predictor
* FIXED:   remove.lindep: returns 'keep' vector instead of data
* Date:    14-02-2010 / SvB

# mice 2.2

* ADDED:   pool() now supports class 'multinom' (Jean-Baptiste Pingault)
* FIXED:   bug fixed in check.data for data consisting of two columns (Rogier Donders, Thomas Koepsell)
* ADDED:   new function remove.lindep() that removes predictors that are (almost) linearly dependent
* FIXED:   bug fixed in pool() that produced an (innocent) warning message (Qi Zheng)
* Date:    13-01-2010 / SvB

# mice 2.1

* ADDED:   pool() now also supports class 'mer'
* CHANGED: nlme and lme4 are now only loaded if needed (by pool())
* FIXED:   bug fixed in mice.impute.polyreg() when there was one missing entry (Emmanuel Charpentier)
* FIXED:   bug fixed in plot.mids() when there was one missing entry (Emmanuel Charpentier)
* CHANGED: NAMESPACE expanded to allow easy access to function code
* FIXED:   mice() can now find mice.impute.xxx() functions in the .GlobalEnv
* Date:  14-09-2009 / SvB

# mice 2.0

* Major upgrade for JSS manuscript
* ADDED:   new functions cbind.mids(), rbind.mids(), ibind()
* ADDED:   new argument in mice(): 'post' in post-processing imputations
* ADDED:   new functions: pool.scaler(), pool.compare(), pool.r.squared()
* ADDED:	 new data: boys, popmis, windspeed
* FIXED:	 function summary.mipo all(object$df) command fixed
* REMOVED: data.frame.to.matrix replaced by the internal data.matrix function
* ADDED:   new imputation method mice.impute.2l.norm() for multilevel data
* CHANGED: pool now works for any class having a vcov() method
* ADDED:   with.mids() provides a general complete-data analysis
* ADDED:   type checking in mice() to ensure appropriate imputation methods
* ADDED:   warning added in mice() for constant predictors
* ADDED:   prevention of perfect prediction in mice.impute.logreg() and mice.impute.polyreg()
* CHANGED: mice.impute.norm.improper() changed into mice.impute.norm.nob()
* REMOVED: mice.impute.polyreg2() deleted
* ADDED:    new 'include' argument in complete()
* ADDED:    support for the empty imputation method in mice()
* ADDED:    new function md.pairs()
* ADDED:    support for intercept imputation
* ADDED:    new function quickpred()
* FIXED:   plot.mids() bug fix when number of variables > 5
* Date:  26-08-2009 / SvB, KO 	

# mice 1.21

* FIXED:   Stricter type checking on logicals in mice() to evade warnings.
* CHANGED: Modernization of all help files.
* FIXED:   padModel: treatment changed to contr.treatment
* CHANGED: Functions check.visitSequence, check.predictorMatrix, check.imputationMethod are now coded as local to mice()
* FIXED:   existsFunction in check.imputationMethod now works both under S-Plus and R
* Date: 15/3/2009

# mice 1.16

* FIXED: The impution function impute.logreg used convergence criteria that were too optimistic when fitting a GLM with glm.fit. Thanks to Ulrike Gromping.
* Date: 6/25/2007

# mice 1.15

* FIXED: In the lm.mids and glm.mids functions, parameters were not passed through to glm and lm.
* Date: 01/09/2006

# mice 1.14

* FIXED: Passive imputation works again. (Roel de Jong)
* CHANGED: Random seed is now left alone, UNLESS the argument "seed" is specified. This means that unless you
specify identical seed values, imputations of the same dataset will be different for multiple calls to mice. (Roel de Jong)
* FIXED:  (docs): Documentation for "impute.mean" (Roel de Jong)
* FIXED: Function 'summary.mids' now works (Roel de Jong)
* FIXED: Imputation function 'impute.polyreg' and 'impute.lda' should now work under R
* Date: 9/26/2005

# mice 1.13

* Changed function checkImputationMethod
* Date: Feb 6, 2004

# mice 1.12

* Maintainance, S-Plus 6.1 and R 1.8 unicode
* Date: January 2004

# mice 1.1

* R version (with help of Peter Malewski and Frank Harrell)
* Date: Feb 2001

# mice 1.0

* Original S-PLUS release
* Date: June 14 2000
