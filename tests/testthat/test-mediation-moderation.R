# medmod, jAMM and GAMLj analyses drawn with BetterGG's ggmediation(),
# ggcondindirect() and ggmoderation(). Each figure's statistics are compared with
# an independent reference: medmod itself (when installed), lavaan fitted with
# jAMM's estimation settings (ML with the Wishart likelihood, as jAMM's
# R/estimate.R calls lavaan), and lm() + emmeans for GAMLj's OLS model.

set.seed(5)
n <- 120
md <- data.frame(x = rnorm(n), w = rnorm(n), cv = rnorm(n))
md$m <- 0.5 * md$x + 0.3 * md$w * md$x + rnorm(n)
md$m2 <- 0.4 * md$x + 0.3 * md$m + rnorm(n)
md$y <- 0.4 * md$m + 0.2 * md$x + 0.25 * md$x * md$w + 0.2 * md$m2 + 0.1 * md$cv + rnorm(n)
md$y[4] <- NA

needs_bettergg <- function() {
  skip_if_not_installed("BetterGG", "0.2.5")
  skip_if_not_installed("lavaan")
}

stats_of <- function(env, object) attr(get(object, envir = env), "bettergg_stats")
row_of <- function(s, path) s[s$path == path, , drop = FALSE]

test_that("the new analyses are recognized only under their own package", {
  found <- function(code) inspect_code(code)$analyses
  expect_equal(found('medmod::med(data = d, dep = "y", med = "m", pred = "x")')[[1]]$status, "pending")
  expect_equal(found('jamm::jammGLM(data = d, dep = y, mediators = m)')[[1]]$package, "jamm")
  expect_equal(found('GAMLj3::gamlj_lm(formula = y ~ x * w, data = d)')[[1]]$status, "pending")
  # Unqualified med()/mod() are too common a name to be read as medmod.
  expect_length(found('mod(data = d, dep = "y", mod = "w", pred = "x")'), 0L)
  expect_equal(found('jmv::med(data = d, dep = "y", med = "m", pred = "x")')[[1]]$status, "unsupported")
  expect_equal(found('medmod::ANOVA(data = d, dep = "y", factors = "g")')[[1]]$status, "unsupported")
  expect_equal(found('medmod::foo(data = d)')[[1]]$status, "unsupported")
  names <- assign_analysis_names(found('medmod::med(data = d, dep = "y", med = "m", pred = "x")\nGAMLj3::gamlj_lm(formula = y ~ x * w, data = d)'), character())
  expect_equal(vapply(names, `[[`, "", "name"), c("mediation_1", "moderation_1"))
})

test_that("mediation and moderation need the BetterGG engine and say so", {
  r <- convert_code('medmod::med(data = d, dep = "y", med = "m", pred = "x")', engine = "ggplot2")
  expect_equal(r$analyses[[1]]$status, "unsupported")
  expect_true(any(grepl("BetterGG only", vapply(r$diagnostics, `[[`, "", "message"))))
})

test_that("medmod mediation: BetterGG's figure has medmod's estimates, SEs, intervals and p-values", {
  needs_bettergg()
  env <- run_generated('medmod::med(data = md, dep = "y", med = "m", pred = "x", ciWidth = 90)', md, engine = "bettergg")
  s <- stats_of(env, "mediation_1_bettergg")
  expect_true(file.exists(file.path(env$.work, "figures", "mediation_1-bettergg.png")))
  expect_equal(unique(s$conf.level), 0.90)
  expect_equal(unique(s$n), sum(complete.cases(md[c("x", "m", "y")])))
  # The model medmod fits (its R/med.b.R): y ~ c*x; m ~ a*x; y ~ b*m with lavaan's defaults.
  fit <- lavaan::sem("y ~ c*x\nm ~ a*x\ny ~ b*m\nab := a*b\ntotal := c + (a*b)", data = md)
  ref <- lavaan::parameterEstimates(fit, level = 0.90)
  pairs <- c(a1 = "a", b1 = "b", cp = "c", ind1 = "ab", total = "total")
  for (p in names(pairs)) {
    r <- ref[ref$label == pairs[[p]], ]
    expect_equal(unname(unlist(row_of(s, p)[c("est", "se", "ci.low", "ci.high", "p")])),
      unname(unlist(r[c("est", "se", "ci.lower", "ci.upper", "pvalue")])), tolerance = 1e-8, info = p)
  }
  skip_if_not_installed("medmod")
  mm <- medmod::med(data = md, dep = "y", med = "m", pred = "x", ci = TRUE, ciWidth = 90)$med$asDF
  expect_equal(row_of(s, "ind1")$est, mm$est[mm$effect == "Indirect"], tolerance = 1e-8)
  expect_equal(row_of(s, "ind1")$se, mm$se[mm$effect == "Indirect"], tolerance = 1e-8)
  expect_equal(row_of(s, "cp")$ci.low, mm$lower[mm$effect == "Direct"], tolerance = 1e-8)
  expect_equal(row_of(s, "total")$p, mm$p[mm$effect == "Total"], tolerance = 1e-8)
})

test_that("medmod bootstrap mediation keeps the resample count and percentile intervals, and notes the new draws", {
  r <- convert_code('medmod::med(data = d, dep = "y", med = "m", pred = "x", estMethod = "bootstrap", bootstrap = 2000)', engine = "bettergg")
  expect_match(r$text, "boot = 2000, ci.type = \"perc\"", fixed = TRUE)
  expect_true("bootstrap_redrawn" %in% vapply(r$diagnostics, `[[`, "", "code"))
  few <- convert_code('medmod::med(data = d, dep = "y", med = "m", pred = "x", estMethod = "bootstrap", bootstrap = 50)', engine = "bettergg")
  expect_equal(few$analyses[[1]]$status, "unsupported")
  expect_true(any(grepl("at least 100 bootstrap", vapply(few$diagnostics, `[[`, "", "message"))))
})

test_that("medmod moderation: the interaction estimate matches medmod; the lm() inference is a disclosed alternative", {
  needs_bettergg()
  r <- convert_code('medmod::mod(data = d, dep = "y", mod = "w", pred = "x")', engine = "bettergg")
  expect_equal(r$analyses[[1]]$mapping, "alternative_analysis")
  expect_true(any(grepl("lavaan (maximum likelihood, z tests", vapply(r$diagnostics, `[[`, "", "message"), fixed = TRUE)))
  env <- run_generated('medmod::mod(data = md, dep = "y", mod = "w", pred = "x")', md, engine = "bettergg")
  s <- stats_of(env, "moderation_1_bettergg")
  cc <- md[complete.cases(md[c("x", "w", "y")]), ]
  ols <- summary(lm(y ~ x * w, data = cc))$coefficients["x:w", ]
  expect_equal(s$est[1], unname(ols["Estimate"]), tolerance = 1e-10)
  expect_equal(s$se[1], unname(ols["Std. Error"]), tolerance = 1e-10)
  skip_if_not_installed("medmod")
  mm <- medmod::mod(data = md, dep = "y", mod = "w", pred = "x")$mod$asDF
  expect_equal(s$est[1], mm$est[mm$term == "x:w"], tolerance = 1e-8)
  # The disclosed difference is real: medmod's ML standard error is smaller than the OLS one.
  expect_lt(mm$se[mm$term == "x:w"], s$se[1])
})

# jAMM: lavaan with estimator ML and likelihood "wishart" on the same equations.
jamm_reference <- function(syntax, data, level = 0.95) {
  fit <- lavaan::sem(syntax, data = data, estimator = "ML", likelihood = "wishart")
  lavaan::parameterEstimates(fit, level = level)
}

test_that("jAMM simple mediation: estimates equal jAMM's; delta-method SEs differ only by the stated likelihood factor", {
  needs_bettergg()
  code <- 'jamm::jammGLM(data = md, dep = y, mediators = m, covs = x, mediatorsTerms = list(list("x")), modelTerms = list("m", "x"))'
  r <- convert_code(code, engine = "bettergg")
  expect_equal(r$analyses[[1]]$mapping, "alternative_analysis")
  expect_true(any(grepl("Wishart", vapply(r$diagnostics, `[[`, "", "message"))))
  env <- run_generated(code, md, engine = "bettergg")
  s <- stats_of(env, "mediation_1_bettergg")
  cc <- md[complete.cases(md[c("x", "m", "y")]), ]
  ref <- jamm_reference("m ~ a1*x\ny ~ cp*x + b1*m\nind1 := a1*b1", cc)
  factor <- sqrt((nrow(cc) - 1) / nrow(cc))
  for (p in c("a1", "b1", "cp", "ind1")) {
    expect_equal(row_of(s, p)$est, ref$est[ref$label == p], tolerance = 1e-8, info = p)
    expect_equal(row_of(s, p)$se, ref$se[ref$label == p] * factor, tolerance = 1e-6, info = p)
  }
})

test_that("jAMM parallel mediation with a predictor in every equation gives one figure per predictor", {
  needs_bettergg()
  code <- 'jamm::jammGLM(data = md, dep = y, mediators = vars(m, m2), covs = vars(x, cv), mediatorsTerms = list(list("x", "cv"), list("x", "cv")), modelTerms = list("m", "m2", "x", "cv"))'
  r <- convert_code(code, engine = "bettergg")
  expect_match(r$text, "model = \"parallel\"", fixed = TRUE)
  expect_match(r$text, "covariates = \"cv\"", fixed = TRUE)
  expect_match(r$text, "covariates = \"x\"", fixed = TRUE)
  expect_true(any(grepl("covariance of their residuals", vapply(r$diagnostics, `[[`, "", "message"))))
  env <- run_generated(code, md, engine = "bettergg")
  s <- stats_of(env, "mediation_1_bettergg_x")
  cc <- md[complete.cases(md[c("y", "m", "m2", "x", "cv")]), ]
  ref <- jamm_reference("m ~ a1*x + cv\nm2 ~ a2*x + cv\ny ~ cp*x + b1*m + b2*m2 + cv\nind1 := a1*b1\nind2 := a2*b2", cc)
  for (p in c("a1", "a2", "b1", "b2", "cp", "ind1", "ind2")) {
    expect_equal(row_of(s, p)$est, ref$est[ref$label == p], tolerance = 1e-8, info = p)
  }
  expect_s3_class(get("mediation_1_bettergg_cv", envir = env), "ggplot")
})

test_that("jAMM serial mediation from a formula maps to the serial model", {
  needs_bettergg()
  code <- 'jamm::jammGLM(formula = "m ~ x; m2 ~ x + m; y ~ m + m2 + x", data = md, ciType = "perc", bootN = 200)'
  r <- convert_code(code, engine = "bettergg")
  expect_match(r$text, "model = \"serial\"", fixed = TRUE)
  expect_match(r$text, "boot = 200, ci.type = \"perc\"", fixed = TRUE)
  env <- run_generated(code, md, engine = "bettergg")
  s <- stats_of(env, "mediation_1_bettergg")
  cc <- md[complete.cases(md[c("y", "m", "m2", "x")]), ]
  ref <- jamm_reference("m ~ a1*x\nm2 ~ a2*x + d21*m\ny ~ cp*x + b1*m + b2*m2\nind12 := a1*d21*b2", cc)
  for (p in c("a1", "a2", "d21", "b1", "b2", "cp", "ind12")) {
    expect_equal(row_of(s, p)$est, ref$est[ref$label == p], tolerance = 1e-8, info = p)
  }
})

test_that("jAMM moderated mediation (first stage) maps to ggcondindirect at jAMM's moderator values", {
  needs_bettergg()
  code <- 'jamm::jammGLM(data = md, dep = y, mediators = m, covs = vars(x, w), mediatorsTerms = list(list("x", "w", c("x", "w"))), modelTerms = list("m", "x"), mod_terms = list(list("w")), cvalue = 1.5)'
  env <- run_generated(code, md, engine = "bettergg")
  s <- stats_of(env, "mediation_1_bettergg")
  cc <- md[complete.cases(md[c("y", "m", "x", "w")]), ]
  # jAMM's moderator values (R/conditionalEffects.R): mean + c(-1, 0, 1) * cvalue * sd on the model rows.
  wv <- mean(cc$w) + c(-1, 0, 1) * 1.5 * sd(cc$w)
  expect_equal(s$w[s$path %in% c("cond1", "cond2", "cond3")], wv, tolerance = 1e-12)
  cc$xw <- cc$x * cc$w
  ref <- jamm_reference(paste0("m ~ a1*x + a2*w + a3*xw\ny ~ cp*x + b1*m\n",
    paste0("c", 1:3, " := (a1 + a3*", sprintf("%.17g", wv), ")*b1", collapse = "\n"), "\nindex := a3*b1"), cc)
  for (k in 1:3) expect_equal(row_of(s, paste0("cond", k))$est, ref$est[ref$label == paste0("c", k)], tolerance = 1e-8)
  expect_equal(row_of(s, "index")$est, ref$est[ref$label == "index"], tolerance = 1e-8)
})

test_that("jAMM models BetterGG cannot draw exactly are refused with the reason, never approximated", {
  refused <- function(code, pattern) {
    r <- convert_code(code, engine = "bettergg")
    expect_equal(r$analyses[[1]]$status, "unsupported", info = code)
    expect_true(any(grepl(pattern, vapply(r$diagnostics, `[[`, "", "message"), fixed = TRUE)), info = code)
  }
  # Moderator main effect in the outcome equation: not ggcondindirect()'s model.
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, covs = vars(x, w), mediatorsTerms = list(list("x", "w", c("x", "w"))), modelTerms = list("m", "x", "w"), mod_terms = list(list("w")))',
    "the source model has other terms")
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, factors = g, mediatorsTerms = list(list("g")), modelTerms = list("m", "g"))',
    "categorical predictors")
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, covs = x, mediatorsTerms = list(list("x")), modelTerms = list("m"))',
    "does not predict every mediator")
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, covs = x, mediatorsTerms = list(list("x")), modelTerms = list("m", "x"), ciType = "norm")',
    "no BetterGG equivalent")
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, covs = x, mediatorsTerms = list(list("x")), modelTerms = list("m", "x"), scaling = list(list(var = "x", type = "standardized")))',
    "rescaled")
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, covs = x, mediatorsTerms = list(list("x")), modelTerms = list("m", "x"), scaling = c(x = "clusterbasedcentered"))',
    "rescaled")
  # A covariate in the outcome equation only cannot be a BetterGG covariate (those enter every equation).
  refused('jamm::jammGLM(data = d, dep = y, mediators = m, covs = vars(x, cv), mediatorsTerms = list(list("x")), modelTerms = list("m", "x", "cv"))',
    "does not predict every mediator")
})

test_that("GAMLj simple slopes: ggmoderation reproduces the OLS interaction and GAMLj's simple slopes", {
  needs_bettergg()
  skip_if_not_installed("emmeans")
  code <- 'GAMLj3::gamlj_lm(formula = y ~ 1 + x + w + x:w + cv, data = md, simple_x = x, simple_mods = w, ccm_value = 2, ci_width = 90)'
  r <- convert_code(code, engine = "bettergg")
  expect_equal(r$analyses[[1]]$mapping, "equivalent")
  env <- run_generated(code, md, engine = "bettergg")
  s <- stats_of(env, "moderation_1_bettergg")
  cc <- md[complete.cases(md[c("y", "x", "w", "cv")]), ]
  fit <- lm(y ~ x * w + cv, data = cc)
  co <- summary(fit)$coefficients["x:w", ]
  expect_equal(s$est[1], unname(co["Estimate"]), tolerance = 1e-10)
  expect_equal(s$p[1], unname(co["Pr(>|t|)"]), tolerance = 1e-10)
  # GAMLj's conditioning (R/Datamatic.R): mean + c(-1, 0, 1) * ccm_value * sd.
  wv <- mean(cc$w) + c(-1, 0, 1) * 2 * sd(cc$w)
  tr <- as.data.frame(summary(emmeans::emtrends(fit, ~ w, var = "x", at = list(w = wv)), infer = TRUE, level = 0.90))
  slopes <- s[grepl("^simple slope", s$term), ]
  expect_equal(slopes$w, wv, tolerance = 1e-12)
  expect_equal(slopes$est, tr$x.trend, tolerance = 1e-10)
  expect_equal(slopes$ci.low, tr$lower.CL, tolerance = 1e-10)
  expect_equal(slopes$p, tr$p.value, tolerance = 1e-10)
})

test_that("GAMLj with case weights is refused at run time rather than drawn unweighted", {
  needs_bettergg()
  wd <- md
  attr(wd, "jmv-weights") <- runif(nrow(wd), 0.5, 2)
  env <- NULL
  expect_warning(env <- run_generated('GAMLj3::gamlj_lm(formula = y ~ x * w, data = wd)', wd, engine = "bettergg"),
    "Weighted GAMLj moderation mapping is unavailable")
  expect_false(exists("moderation_1_bettergg", envir = env, inherits = FALSE))
})

test_that("GAMLj models outside ggmoderation's structure are refused with the reason", {
  refused <- function(code, pattern) {
    r <- convert_code(code, engine = "bettergg")
    expect_equal(r$analyses[[1]]$status, "unsupported", info = code)
    expect_true(any(grepl(pattern, vapply(r$diagnostics, `[[`, "", "message"), fixed = TRUE)), info = code)
  }
  refused("GAMLj3::gamlj_lm(formula = y ~ x * w * cv, data = d)", "exactly one two-way interaction")
  refused("GAMLj3::gamlj_lm(formula = y ~ x + w, data = d)", "exactly one two-way interaction")
  refused('GAMLj3::gamlj_lm(formula = y ~ x * w, data = d, covs_scale = list(list(var = "x", type = "standardized")))', "rescaled")
  refused('GAMLj3::gamlj_lm(formula = y ~ x * w, data = d, se_method = "robust")', "se_method")
  refused('GAMLj3::gamlj_lm(formula = y ~ x * w, data = d, simple_x = cv, simple_mods = w)', "not those of the model")
  refused('GAMLj3::gamlj_lm(formula = y ~ g * w, data = d, factors = "g")', "predictor is categorical")
  # Review findings (Sonnet 5.5, 2026-12-18): intercept-free models, a categorical moderator
  # (its contrasts change the interaction estimate), nested terms.
  refused("GAMLj3::gamlj_lm(formula = y ~ 0 + x * w, data = d)", "no intercept")
  refused("GAMLj3::gamlj_lm(formula = y ~ x * w - 1, data = d)", "no intercept")
  refused('GAMLj3::gamlj_lm(dep = "y", covs = c("x", "w"), model_terms = list("x", "w", c("x", "w")), fixed_intercept = FALSE, data = d)', "no intercept")
  refused('GAMLj3::gamlj_lm(formula = y ~ x * g, data = d, factors = "g", simple_x = x)', "categorical moderator")
  refused('GAMLj3::gamlj_lm(formula = y ~ x * w, data = d, nested_terms = list("x"))', "nested model terms")
})

test_that("the diagram boxes and axes use the document's figure labels", {
  needs_bettergg()
  code <- 'medmod::med(data = md, dep = "y", med = "m", pred = "x")'
  expect_match(convert_code(code, engine = "bettergg")$text, "labels = figure_labels", fixed = TRUE)
  env <- run_generated(code, md, engine = "bettergg", style = list(label_text = list(m = "Trust score")))
  drawn <- unlist(lapply(ggplot2::ggplot_build(env$mediation_1_bettergg)$data, function(l) l$label))
  expect_true("Trust score" %in% drawn)
  expect_false("m" %in% drawn)
})

test_that("rows with a missing value in a declared but unused variable are dropped, as jAMM and GAMLj do", {
  needs_bettergg()
  zd <- md
  zd$z <- rnorm(nrow(zd))
  zd$z[1:10] <- NA
  env <- run_generated('jamm::jammGLM(data = zd, dep = y, mediators = m, covs = vars(x, z), mediatorsTerms = list(list("x")), modelTerms = list("m", "x"))', zd, engine = "bettergg")
  s <- stats_of(env, "mediation_1_bettergg")
  expect_equal(unique(s$n), sum(complete.cases(zd[c("y", "m", "x", "z")])))
  env <- run_generated('GAMLj3::gamlj_lm(dep = "y", covs = c("x", "w", "z"), model_terms = list("x", "w", c("x", "w")), data = zd)', zd, engine = "bettergg")
  s <- stats_of(env, "moderation_1_bettergg")
  expect_equal(unique(s$n), sum(complete.cases(zd[c("y", "x", "w", "z")])))
})

test_that("a formula variable that is categorical in the data is refused when the code runs", {
  needs_bettergg()
  gd <- md
  gd$w <- factor(ifelse(gd$w > 0, "hi", "lo"))
  expect_warning(run_generated("GAMLj3::gamlj_lm(formula = y ~ x * w, data = gd)", gd, engine = "bettergg"),
    "w is categorical, so GAMLj treats it as a factor")
  expect_warning(run_generated('jamm::jammGLM(formula = "m ~ w; y ~ m + w", data = gd)', gd, engine = "bettergg"),
    "w is categorical, so jAMM treats it as a factor")
})
