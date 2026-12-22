# Mediation and moderation: medmod (med, mod), jAMM (jammGLM) and GAMLj (gamlj_lm)
# drawn with BetterGG's ggmediation(), ggcondindirect() and ggmoderation().
#
# BetterGG refits each model from the data. A mapping is made only when the
# source model has exactly the structure the BetterGG function fits; any other
# structure is refused with a message that says what differs, and the source
# analysis is preserved. There is no ggplot2-only version of these figures. The
# figures take the document's figure_labels, so boxes and axes show the same
# labels as every other figure.

mediation_needs_bettergg <- function(ctx) {
  if (wants(ctx, "bettergg")) return(TRUE)
  stop("Mediation and moderation figures are drawn with BetterGG only; choose the BetterGG engine (or both).")
}

# A term as one sorted key: list("x", "w") and c("w", "x") are both "w:x".
term_key <- function(term) paste(sort(as.character(unlist(term))), collapse = ":")
term_keys <- function(terms) unique(vapply(terms, term_key, character(1)))

# Equations of a formula written as text ("m ~ x; y ~ m + x"), a formula, or a
# list of either. Read structurally: nothing is evaluated.
formula_equations <- function(expr) {
  pieces <- list()
  add_text <- function(text) {
    for (s in trimws(strsplit(text, "[;\r\n]+")[[1]])) if (nzchar(s)) {
      parsed <- tryCatch(parse(text = s, keep.source = FALSE), error = function(e) NULL)
      if (length(parsed) != 1L) stop("Could not read the model equation: ", s)
      pieces[[length(pieces) + 1L]] <<- parsed[[1]]
    }
  }
  items <- if (is.call(expr) && identical(expr[[1]], as.name("list"))) as.list(expr)[-1] else list(expr)
  for (item in items) {
    if (is.character(item) && length(item) == 1L) add_text(item)
    else if (is.call(item) && identical(item[[1]], as.name("~"))) pieces[[length(pieces) + 1L]] <- item
    else stop("The model formula must be written out as text or formulas.")
  }
  lapply(pieces, function(f) {
    if (!is.call(f) || !identical(f[[1]], as.name("~")) || length(f) != 3L || !is.symbol(f[[2]])) {
      stop("Each model equation needs one outcome: outcome ~ predictors.")
    }
    validate_formula_syntax(f)
    tt <- stats::terms(stats::as.formula(r_text(f), env = emptyenv()))
    labels <- attr(tt, "term.labels")
    list(lhs = as.character(f[[2]]), terms = term_keys(strsplit(labels, ":", fixed = TRUE)),
      intercept = attr(tt, "intercept") == 1L)
  })
}

# Numeric columns as BetterGG needs them; jamovi's value mapping replaces factor codes.
prep_model_columns <- function(ctx, numeric_vars, factor_vars = character(), declared = character(), formula_module = NULL) {
  prep_input(ctx)
  prep_columns(ctx, c(numeric_vars, factor_vars))
  if (!is.null(formula_module)) prep_refuse_categorical(ctx, numeric_vars, formula_module)
  prep_declared_rows(ctx, c(numeric_vars, factor_vars), declared)
  prep_numeric(ctx, numeric_vars)
  prep_factor(ctx, factor_vars)
}

# The module drops every row with a missing value in any variable the call names,
# used in the model or not (jAMM's and GAMLj's naOmit); keep the same rows.
prep_declared_rows <- function(ctx, model_vars, declared) {
  extra <- setdiff(unique(declared), model_vars)
  if (!length(extra)) return(invisible())
  prep_columns(ctx, extra)
  add_prep(ctx, paste0("# Rows: the source drops rows with a missing value in any variable it names, including ",
      paste(extra, collapse = ", "), "."),
    paste0(ctx$input, " <- ", ctx$input, "[stats::complete.cases(", ctx$input, "[", r_text(unique(c(model_vars, extra))), "]), , drop = FALSE]"))
}

# A model given as a formula takes each variable's type from the data: a categorical
# column there would be a factor in the module, which these figures cannot draw.
prep_refuse_categorical <- function(ctx, vars, module) {
  if (!length(vars)) return(invisible())
  add_prep(ctx, paste0("for (column in ", r_text(unique(vars)), ") {"),
    paste0("  if (is.factor(", ctx$input, "[[column]]) || is.character(", ctx$input, "[[column]])) stop(\"Column \", column, ",
      q(paste0(" is categorical, so ", module, " treats it as a factor; the BetterGG figure needs numeric variables. Keep the original analysis.")), ")"),
    "}")
}

# Moderator values: mean -/+ k SD (sample SD) or the median -/+ a percentile offset,
# on the rows the model uses; `digits` rounds them as the source module does.
prep_moderator_values <- function(ctx, w, model_vars, method = "mean_sd", k = 1, percent = 25) {
  values <- paste0(ctx$name, "_w_values")
  w_col <- paste0(ctx$name, "_w")
  expr <- if (method == "mean_sd") {
    paste0("mean(", w_col, ") + c(-1, 0, 1) * ", k, " * stats::sd(", w_col, ")")
  } else {
    paste0("as.numeric(stats::quantile(", w_col, ", c(", 0.5 - percent / 100, ", 0.5, ", 0.5 + percent / 100, ")))")
  }
  add_prep(ctx, paste0("# Moderator values at which the effects are drawn (", if (method == "mean_sd") paste0("mean and +/- ", k, " SD") else
      paste0("median and +/- ", percent, " percentiles"), " on the rows the model uses), as the source computes them."),
    paste0(w_col, " <- ", ctx$input, "[[", q(w), "]][stats::complete.cases(", ctx$input, "[", r_text(model_vars), "])]"),
    paste0(values, " <- ", expr))
  values
}

mediation_call <- function(ctx, object, x, m, y, covariates, model, boot, ci.type, ci, title = NULL) {
  c(paste0(object, " <- BetterGG::ggmediation("),
    paste0("  data = ", ctx$input, ", x = ", q(x), ", m = ", r_text(m), ", y = ", q(y), ","),
    if (length(covariates)) paste0("  covariates = ", r_text(covariates), ","),
    if (length(m) > 1L) paste0("  model = ", q(model), ","),
    paste0("  boot = ", boot, if (boot > 0) paste0(", ci.type = ", q(ci.type)), ", conf.level = ", ctx$level,
      ", ci = ", if (ci) "TRUE" else "FALSE", if (!is.null(title)) paste0(", title = ", q(title)), ","),
    "  labels = figure_labels", ")")
}

bootstrap_count <- function(n) {
  n <- as.integer(n)
  if (length(n) != 1L || is.na(n) || n < 100L) stop("BetterGG needs at least 100 bootstrap resamples; the source asks for ", n, ".")
  n
}

bootstrap_note <- function(ctx, boot) {
  if (boot > 0) add_note(ctx, paste0("The figure draws its own ", boot, " bootstrap resamples (seeded by figure_seed), so its ",
    "bootstrap intervals differ from jamovi's by resampling noise; the estimates are the same."),
    code = "bootstrap_redrawn", severity = "info")
}

# ---- medmod -----------------------------------------------------------------

map_medmod_med <- function(ctx) {
  a <- ctx$a
  mediation_needs_bettergg(ctx)
  dep <- arg_variable(a, "dep"); med <- arg_variable(a, "med"); pred <- arg_variable(a, "pred")
  if (length(dep) != 1L || length(med) != 1L || length(pred) != 1L) stop("medmod's mediation needs one outcome, one mediator and one predictor.")
  method <- arg_value(a, "estMethod", "standard")
  if (!method %in% c("standard", "bootstrap")) stop("Unknown medmod estimation method: ", method)
  boot <- if (method == "bootstrap") bootstrap_count(arg_value(a, "bootstrap", 1000)) else 0L
  prep_model_columns(ctx, c(dep, med, pred))
  ctx$describe <- paste0("the mediation model of ", pred, " on ", dep, " through ", med,
    " as a path diagram: paths a, b and c' and the indirect effect with ", 100 * ctx$level, "% ",
    if (boot > 0) "percentile bootstrap" else "delta-method", " intervals (lavaan, as medmod).")
  add_figure(ctx, "bettergg", mediation_call(ctx, paste0(ctx$name, "_bettergg"), pred, med, dep, character(), "parallel",
    boot, "perc", TRUE), paste0(ctx$name, "_bettergg"), paste0("Mediation of ", pred, " on ", dep, " through ", med, "."),
    packages = c("BetterGG", "lavaan"))
  ctx$mapping <- "equivalent"
  bootstrap_note(ctx, boot)
}

map_medmod_mod <- function(ctx) {
  a <- ctx$a
  mediation_needs_bettergg(ctx)
  dep <- arg_variable(a, "dep"); mod <- arg_variable(a, "mod"); pred <- arg_variable(a, "pred")
  if (length(dep) != 1L || length(mod) != 1L || length(pred) != 1L) stop("medmod's moderation needs one outcome, one moderator and one predictor.")
  prep_model_columns(ctx, c(dep, mod, pred))
  ctx$describe <- paste0("the effect of ", pred, " on ", dep, " at the mean and +/- 1 SD of ", mod,
    " with confidence bands, and the Johnson-Neyman interval.")
  code <- c(paste0(ctx$name, "_bettergg <- BetterGG::ggmoderation("),
    paste0("  data = ", ctx$input, ", x = ", q(pred), ", w = ", q(mod), ", y = ", q(dep), ", conf.level = ", ctx$level, ","),
    "  labels = figure_labels", ")")
  add_figure(ctx, "bettergg", code, paste0(ctx$name, "_bettergg"), paste0("Moderation of ", pred, " on ", dep, " by ", mod, "."),
    packages = c("BetterGG", "emmeans", "patchwork"))
  ctx$differs <- c(ctx$differs, "the interaction and simple slopes come from lm() with t tests; medmod uses lavaan (maximum likelihood, z tests).",
    "the axes are in the raw units; medmod's simple-slope plot centres the variables.")
  add_note(ctx, paste0("medmod fits the moderation with lavaan (maximum likelihood, z tests; simple slopes at the mean +/- 1 SD ",
    "with the maximum-likelihood variance). BetterGG's ggmoderation() fits the same regression with lm(): the interaction ",
    "estimate is the same; its standard error, p-value and the simple slopes (sample SD) differ slightly."))
}

# ---- jAMM ---------------------------------------------------------------------

# The model of a jammGLM() call: outcome, mediators and the terms of each equation.
jamm_model <- function(a) {
  if (!is.null(a$args$formula)) {
    eqs <- formula_equations(a$args$formula)
    lhs <- vapply(eqs, `[[`, character(1), "lhs")
    rhs_vars <- unique(unlist(lapply(eqs, function(e) unlist(strsplit(e$terms, ":", fixed = TRUE)))))
    dep <- arg_variable(a, "dep", setdiff(lhs, rhs_vars))
    if (length(dep) != 1L) stop("The jAMM formula needs exactly one outcome that predicts nothing else.")
    mediators <- arg_variable(a, "mediators", intersect(lhs, rhs_vars))
    terms_of <- function(v) { e <- eqs[lhs == v]; if (length(e) != 1L) stop("Give one equation for ", v, "."); e[[1]]$terms }
    med_terms <- lapply(mediators, terms_of)
    y_terms <- terms_of(dep)
    intercepts <- all(vapply(eqs, function(e) isTRUE(e$intercept), logical(1)))
  } else {
    intercepts <- TRUE
    dep <- arg_variable(a, "dep")
    mediators <- arg_variable(a, "mediators", character())
    mt <- arg_value(a, "mediatorsTerms", list())
    if (length(dep) != 1L || !length(mediators)) stop("jAMM needs one outcome and at least one mediator.")
    if (length(mt) != length(mediators)) stop("jAMM needs the terms of each mediator's equation (mediatorsTerms).")
    med_terms <- lapply(mt, term_keys)
    y_terms <- term_keys(arg_value(a, "modelTerms", list()))
  }
  all_vars <- unique(unlist(strsplit(c(unlist(med_terms), y_terms), ":", fixed = TRUE)))
  factors <- arg_variable(a, "factors", character())
  mods <- arg_value(a, "mod_terms", NULL) %||% arg_value(a, "moderatorsTerms", NULL)
  mods <- unique(as.character(unlist(mods)))
  declared <- c(dep, mediators, arg_variable(a, "covs", character()), factors)
  list(dep = dep, mediators = mediators, med_terms = med_terms, y_terms = y_terms,
    predictors = setdiff(all_vars, mediators), factors = factors, moderators = mods,
    declared = declared, formula = !is.null(a$args$formula), intercepts = intercepts)
}

jamm_refuse <- function(ctx, why) {
  unavailable(ctx, paste0("No BetterGG figure for this jAMM model: ", why))
  stop("This jAMM model has no BetterGG mapping: ", why)
}

map_jamm <- function(ctx) {
  a <- ctx$a
  mediation_needs_bettergg(ctx)
  model <- jamm_model(a)
  if (!model$intercepts) jamm_refuse(ctx, "an equation has no intercept (- 1 or 0 +); BetterGG's mediation figures fit one in every equation.")
  if (length(model$factors)) {
    jamm_refuse(ctx, "it has categorical predictors (BetterGG's mediation figures need numeric columns).")
  }
  scaling <- arg_value(a, "scaling", NULL)
  scaling <- if (is.list(scaling)) vapply(scaling, function(s) as.character(s$type %||% "centered"), character(1)) else as.character(scaling)
  if (any(!scaling %in% c("centered", "none"))) jamm_refuse(ctx, "some variables are rescaled (scaling, e.g. standardized); BetterGG's paths are in the raw units.")
  ci_type <- arg_value(a, "ciType", "standard")
  if (!ci_type %in% c("standard", "perc", "bca", "bca.simple", "none")) jamm_refuse(ctx, paste0("the interval type '", ci_type, "' has no BetterGG equivalent."))
  boot <- if (ci_type %in% c("standard", "none")) 0L else bootstrap_count(arg_value(a, "bootN", 1000))
  boot_type <- if (ci_type == "perc") "perc" else "bca.simple"
  if (ci_type == "bca") {
    ctx$differs <- c(ctx$differs, paste0("the source asks jAMM for the bias-corrected and accelerated bootstrap interval (bca); ",
      "the figure draws lavaan's bias-corrected interval without the acceleration (bca.simple)."))
    add_note(ctx, paste0("The source's interval type is \"bca\" (bias-corrected and accelerated); BetterGG offers the bias-corrected ",
      "interval without acceleration (\"bca.simple\"), so the figure's intervals are of that kind."), code = "interval_method")
  }
  interactions <- any(grepl(":", c(unlist(model$med_terms), model$y_terms), fixed = TRUE))
  if (interactions) map_jamm_moderated(ctx, model, boot, boot_type, ci_type != "none")
  else map_jamm_mediation(ctx, model, boot, boot_type, ci_type != "none")
  bootstrap_note(ctx, boot)
  if (ci_type == "none") ctx$differs <- c(ctx$differs, "jAMM computed no intervals; the figure hides them but still dashes paths whose delta-method interval includes 0.")
  ctx$differs <- c(ctx$differs, "standard errors use lavaan's normal likelihood; jAMM uses the Wishart likelihood.")
  add_note(ctx, paste0("jAMM estimates with lavaan's Wishart likelihood (standard errors use N - 1); BetterGG refits the same ",
    "model with the normal likelihood (N), so delta-method standard errors and intervals are slightly narrower ",
    "(by a factor of sqrt((N - 1) / N)); the estimates are the same.",
    if (!interactions && length(model$mediators) > 1L) " For parallel mediators BetterGG also estimates the covariance of their residuals, which jAMM fixes at zero; the total indirect effect's standard error can differ." else ""))
}

map_jamm_mediation <- function(ctx, model, boot, boot_type, ci) {
  med <- model$mediators
  k <- length(med)
  # Predictors in every equation can each be the focal predictor; the others are covariates.
  everywhere <- Reduce(intersect, c(model$med_terms, list(model$y_terms)))
  everywhere <- intersect(everywhere, model$predictors)
  others <- setdiff(model$predictors, everywhere)
  if (length(others)) jamm_refuse(ctx, paste0(paste(others, collapse = ", "), " does not predict every mediator and the outcome ",
    "(BetterGG's covariates enter every equation)."))
  if (!length(everywhere)) jamm_refuse(ctx, "no predictor has both a direct path and paths to the mediators.")
  if (!setequal(model$y_terms, c(everywhere, med))) jamm_refuse(ctx, "the outcome is not predicted by every mediator and predictor.")
  parallel <- all(vapply(model$med_terms, setequal, logical(1), everywhere))
  serial <- all(vapply(seq_len(k), function(j) setequal(model$med_terms[[j]], c(everywhere, med[seq_len(j - 1L)])), logical(1)))
  if (!parallel && !serial) jamm_refuse(ctx, "the mediators are neither all parallel nor a full serial chain in the order given.")
  type <- if (parallel) "parallel" else "serial"
  prep_model_columns(ctx, c(model$dep, med, everywhere), declared = model$declared,
    formula_module = if (model$formula) "jAMM")
  ctx$describe <- paste0("the ", if (k > 1L) paste0(type, " "), "mediation model of ", paste(everywhere, collapse = " and "),
    " on ", model$dep, " through ", paste(med, collapse = ", "), " as a path diagram with ", 100 * ctx$level, "% ",
    if (boot > 0) "bootstrap" else "delta-method", " intervals (lavaan, as jAMM).")
  for (x in everywhere) {
    covs <- setdiff(everywhere, x)
    object <- paste0(ctx$name, "_bettergg", if (length(everywhere) > 1L) paste0("_", safe_id(x)))
    add_figure(ctx, "bettergg", mediation_call(ctx, object, x, med, model$dep, covs, type, boot, boot_type, ci),
      object, paste0("Mediation of ", x, " on ", model$dep, " through ", paste(med, collapse = ", "),
        if (length(covs)) paste0(", controlling for ", paste(covs, collapse = ", ")), "."),
      suffix = if (length(everywhere) > 1L) x, packages = c("BetterGG", "lavaan"))
  }
  ctx$mapping <- "alternative_analysis"
}

map_jamm_moderated <- function(ctx, model, boot, boot_type, ci) {
  a <- ctx$a
  if (length(model$mediators) != 1L) jamm_refuse(ctx, "BetterGG's ggcondindirect() draws moderated mediation with one mediator.")
  m <- model$mediators
  inter <- unique(c(grep(":", model$med_terms[[1]], value = TRUE, fixed = TRUE), grep(":", model$y_terms, value = TRUE, fixed = TRUE)))
  # The moderator: as declared (mod_terms), else the one variable in every interaction term.
  w <- if (length(model$moderators)) model$moderators else setdiff(Reduce(intersect, strsplit(inter, ":", fixed = TRUE)), m)
  if (length(w) != 1L) jamm_refuse(ctx, "BetterGG's ggcondindirect() needs exactly one moderator (name it in mod_terms).")
  if (w %in% model$factors) jamm_refuse(ctx, "the moderator is categorical; ggcondindirect() needs a numeric moderator.")
  key <- function(...) paste(sort(c(...)), collapse = ":")
  # Predictors with a path to the mediator and a direct path; the focal one interacts with w on path a.
  shared <- intersect(setdiff(model$med_terms[[1]], c(inter, w)), setdiff(model$y_terms, c(inter, w, m)))
  moderated_a <- Filter(function(v) key(v, w) %in% model$med_terms[[1]], shared)
  x <- if (length(moderated_a) == 1L) moderated_a else if (!length(moderated_a) && length(shared) == 1L) shared else
    jamm_refuse(ctx, "the focal predictor is not clear (ggcondindirect() needs one predictor with a direct path and a path to the mediator).")
  covs <- setdiff(shared, x)
  first <- key(x, w) %in% model$med_terms[[1]]
  second <- key(m, w) %in% model$y_terms
  path <- if (first && second) "both" else if (first) "a" else if (second) "b" else jamm_refuse(ctx, "no interaction with the moderator.")
  want_m <- c(x, covs, if (first) c(w, key(x, w)))
  want_y <- c(x, m, covs, if (second) c(w, key(m, w)))
  if (!setequal(model$med_terms[[1]], want_m) || !setequal(model$y_terms, want_y)) {
    jamm_refuse(ctx, paste0("ggcondindirect() fits ", m, " ~ ", paste(want_m, collapse = " + "), " and ", model$dep, " ~ ",
      paste(want_y, collapse = " + "), "; the source model has other terms (for example the moderator's main effect in the other equation)."))
  }
  method <- arg_value(a, "simpleScale", "mean_sd")
  if (!method %in% c("mean_sd", "percent")) jamm_refuse(ctx, paste0("the moderator setting '", method, "' is not supported."))
  vars <- c(model$dep, m, x, w, covs)
  prep_model_columns(ctx, vars, declared = model$declared, formula_module = if (model$formula) "jAMM")
  values <- prep_moderator_values(ctx, w, vars, method, k = as.numeric(arg_value(a, "cvalue", 1)),
    percent = as.numeric(arg_value(a, "percvalue", 25)))
  ctx$describe <- paste0("the conditional indirect effect of ", x, " on ", model$dep, " through ", m, " at three values of ", w,
    " (", if (method == "mean_sd") "mean and +/- SD" else "median and percentiles", ", as jAMM), with ", 100 * ctx$level, "% ",
    if (boot > 0) "bootstrap" else "delta-method", " intervals, and the index of moderated mediation.")
  code <- c(paste0(ctx$name, "_bettergg <- BetterGG::ggcondindirect("),
    paste0("  data = ", ctx$input, ", x = ", q(x), ", m = ", q(m), ", y = ", q(model$dep), ", w = ", q(w), ", path = ", q(path), ","),
    if (length(covs)) paste0("  covariates = ", r_text(covs), ","),
    paste0("  w.values = ", values, ", boot = ", boot, if (boot > 0) paste0(", ci.type = ", q(boot_type)),
      ", conf.level = ", ctx$level, ", ci = ", if (ci) "TRUE" else "FALSE", ","), "  labels = figure_labels", ")")
  add_figure(ctx, "bettergg", code, paste0(ctx$name, "_bettergg"),
    paste0("Indirect effect of ", x, " on ", model$dep, " through ", m, " conditional on ", w, "."), packages = c("BetterGG", "lavaan"))
  ctx$mapping <- "alternative_analysis"
}

# ---- GAMLj ------------------------------------------------------------------

map_gamlj_moderation <- function(ctx) {
  a <- ctx$a
  mediation_needs_bettergg(ctx)
  refuse <- function(why) {
    unavailable(ctx, paste0("No BetterGG figure for this GAMLj model: ", why))
    stop("This GAMLj model has no BetterGG mapping: ", why)
  }
  formula <- !is.null(a$args$formula)
  if (formula) {
    eq <- formula_equations(a$args$formula)
    if (length(eq) != 1L) refuse("give one model formula.")
    dep <- eq[[1]]$lhs
    terms <- eq[[1]]$terms
    if (!eq[[1]]$intercept) refuse("the model has no intercept; ggmoderation() fits one.")
  } else {
    dep <- arg_variable(a, "dep")
    terms <- term_keys(arg_value(a, "model_terms", list()))
  }
  if (!isTRUE(arg_value(a, "fixed_intercept", TRUE))) refuse("the model has no intercept; ggmoderation() fits one.")
  if (length(arg_value(a, "nested_terms", NULL))) refuse("nested model terms (a model comparison) have no BetterGG equivalent.")
  factors <- arg_variable(a, "factors", character())
  inter <- grep(":", terms, value = TRUE, fixed = TRUE)
  if (length(inter) != 1L || length(strsplit(inter, ":", fixed = TRUE)[[1]]) != 2L) refuse("ggmoderation() draws a model with exactly one two-way interaction.")
  pair <- strsplit(inter, ":", fixed = TRUE)[[1]]
  chosen <- arg_variable(a, "simple_x", NULL) %||% arg_variable(a, "plot_x", NULL)
  x <- chosen %||% pair[1]
  w <- arg_variable(a, "simple_mods", NULL) %||% arg_variable(a, "plot_z", NULL) %||% setdiff(pair, x)
  if (length(x) != 1L || length(w) != 1L || !setequal(c(x, w), pair)) refuse("the simple effects are not those of the model's interaction.")
  if (!all(pair %in% terms)) refuse("the interaction's main effects are not in the model.")
  covs <- setdiff(terms, c(pair, inter))
  if (x %in% factors) refuse("the predictor is categorical; ggmoderation() draws slopes of a numeric predictor.")
  # A categorical moderator or covariate is coded by GAMLj's contrasts, which the interaction estimate depends on.
  if (any(c(w, covs) %in% factors)) refuse("a categorical moderator or covariate is coded by GAMLj's contrasts; ggmoderation() uses numeric variables.")
  checks <- list(se_method = "standard", dep_scale = "none", ci_method = "wald", scale_missing = "complete")
  for (opt in names(checks)) {
    value <- arg_value(a, opt, checks[[opt]])
    if (!identical(value, checks[[opt]])) refuse(paste0(opt, " = '", value, "' has no BetterGG equivalent."))
  }
  scale <- arg_value(a, "covs_scale", NULL)
  scale <- if (is.list(scale)) stats::setNames(vapply(scale, function(s) as.character(s$type), character(1)),
    vapply(scale, function(s) as.character(s$var), character(1))) else scale
  if (any(!scale[intersect(names(scale), c(x, w, covs))] %in% c("centered", "none"))) {
    refuse("a variable is rescaled (covs_scale); ggmoderation() uses the raw units.")
  }
  conditioning <- arg_value(a, "covs_conditioning", "mean_sd")
  if (!conditioning %in% c("mean_sd", "percent")) refuse(paste0("the conditioning '", conditioning, "' is not supported."))
  vars <- c(dep, x, w, covs)
  prep_model_columns(ctx, vars, declared = c(dep, arg_variable(a, "covs", character()), factors),
    formula_module = if (formula) "GAMLj")
  prep_refuse_weights(ctx, "GAMLj moderation")
  values <- prep_moderator_values(ctx, w, vars, conditioning, k = as.numeric(arg_value(a, "ccm_value", 1)),
    percent = as.numeric(arg_value(a, "ccp_value", 25)))
  ctx$differs <- c(ctx$differs, "GAMLj rounds the moderator values to three decimals; the lines here are at the unrounded values, so a simple slope can differ by up to 0.0005 times the interaction coefficient.",
    if (is.null(chosen)) paste0("the source asked for no simple slopes; the figure shows ", x, " as the predictor and ", w, " as the moderator (swap x and w in the code for the other view)."))
  ctx$describe <- paste0("the simple slopes of ", x, " on ", dep, " at three values of ", w, " (as GAMLj) with confidence bands, and the Johnson-Neyman interval.")
  code <- c(paste0(ctx$name, "_bettergg <- BetterGG::ggmoderation("),
    paste0("  data = ", ctx$input, ", x = ", q(x), ", w = ", q(w), ", y = ", q(dep), ","),
    if (length(covs)) paste0("  covariates = ", r_text(covs), ","),
    paste0("  w.values = ", values, ", conf.level = ", ctx$level, ","), "  labels = figure_labels", ")")
  add_figure(ctx, "bettergg", code, paste0(ctx$name, "_bettergg"), paste0("Simple slopes of ", x, " on ", dep, " by ", w, "."),
    packages = c("BetterGG", "emmeans", "patchwork"))
  ctx$mapping <- "equivalent"
}
