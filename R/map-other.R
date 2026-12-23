# Descriptives, categorical tables, correlations, regressions, reliability.

# One-sample t-test (and gghistostats): histogram with the test value.
map_histogram <- function(ctx) {
  a <- ctx$a
  if (ctx$fn == "gghistostats") {
    x <- arg_variable(a, "x")
    if (length(x) != 1L) stop("gghistostats needs one x column.")
    prep_input(ctx)
    prep_columns(ctx, x)
    prep_numeric(ctx, x)
    ctx$describe <- paste0("the distribution of ", x, " with its centre marked.")
    if (wants(ctx, "ggplot2")) {
      code <- recipe("recipe_histostats", data = ctx$input, x = x, name = ctx$name, type = arg_value(a, "type", "parametric"),
        stats = ctx$stats, test.value = arg_value(a, "test.value", 0), conf.level = ctx$level,
        # the direction of the test and the trimming of a robust test, as the source plot had them
        alternative = arg_value(a, "alternative", "two.sided"), tr = arg_value(a, "tr", 0.2),
        binwidth = arg_value(a, "binwidth"), xlab = arg_text(ctx, "xlab", x), title = arg_text(ctx, "title"))
      add_figure(ctx, "ggplot2", code, paste0(ctx$name, "_plot"), paste0("Distribution of ", x, "."),
        packages = if (ctx$stats) "statsExpressions")
    }
    return(add_bettergg_source(ctx))
  }
  vars <- arg_variable(a, "vars")
  test_value <- as.numeric(arg_value(a, "testValue", 0))
  students <- isTRUE(arg_value(a, "students", TRUE))
  wilcoxon <- isTRUE(arg_value(a, "wilcoxon", FALSE))
  type <- if (!students && wilcoxon) "nonparametric" else "parametric"
  if (!students && !wilcoxon && ctx$stats) {
    add_note(ctx, "No statistics are drawn: the source requests no test (students and wilcoxon are both off).", code = "statistics_not_shown")
    ctx$stats <- FALSE
  }
  if (ctx$stats && students && wilcoxon) {
    ctx$differs <- c(ctx$differs, "jamovi's table also lists the Wilcoxon signed-rank test, which the figure does not show.")
  }
  hypothesis <- arg_value(a, "hypothesis", "dt")
  alternative <- switch(hypothesis, gt = "greater", lt = "less", "two.sided")
  prep_input(ctx)
  prep_columns(ctx, vars)
  prep_refuse_weights(ctx, "one-sample t-test")
  prep_numeric(ctx, vars)
  listwise_differs(ctx, length(vars))
  ctx$describe <- paste0("the distribution of each outcome with its ", if (type == "parametric") "mean" else "median",
    " marked; the test value is ", test_value, ".")
  if (ctx$stats) ctx$differs <- c(ctx$differs, if (type == "parametric")
    "the subtitle gives Hedges' g; jamovi reports Cohen's d." else "the subtitle is the Wilcoxon signed-rank test.")
  for (i in seq_along(vars)) {
    v <- vars[i]
    fig <- if (length(vars) > 1L) paste0(ctx$name, "_", i) else ctx$name
    suffix <- if (length(vars) > 1L) v
    caption <- paste0("Distribution of ", v, " (test value ", test_value, ").")
    if (wants(ctx, "ggplot2")) {
      code <- recipe("recipe_histostats", data = ctx$input, x = v, name = fig, type = type,
        stats = ctx$stats, test.value = test_value, alternative = alternative, conf.level = ctx$level)
      add_figure(ctx, "ggplot2", code, paste0(fig, "_plot"), caption, suffix = suffix,
        packages = if (ctx$stats) "statsExpressions")
    }
    if (wants(ctx, "bettergg")) {
      code <- c(paste0(fig, "_bettergg <- BetterGG::gghistostats("),
        paste0("  data = ", ctx$input, ", x = ", r_sym(v), ", test.value = ", test_value, ", type = ", q(type),
          ", alternative = ", q(alternative), ","),
        paste0("  conf.level = ", ctx$level, ", results.subtitle = ", if (ctx$stats) "TRUE" else "FALSE", ", bf.message = FALSE"), ")")
      add_figure(ctx, "bettergg", code, paste0(fig, "_bettergg"), caption, suffix = suffix, packages = "BetterGG")
    }
  }
}

# Descriptives: a histogram for numeric variables, a pie for categories.
map_descriptives <- function(ctx) {
  a <- ctx$a
  vars <- arg_variable(a, "vars")
  split <- arg_variable(a, "splitBy", character())
  formula_expr <- a$args$formula
  if (!is.null(formula_expr)) {
    # jamovi syntax: formula = a + b ~ g:h (variables ~ split), or ~ a + b
    validate_formula_syntax(formula_expr)
    if (!is.call(formula_expr) || !identical(formula_expr[[1]], as.name("~"))) stop("Use a ~ formula.")
    if (length(formula_expr) == 3L) {
      vars <- all.vars(formula_expr[[2]])
      split <- all.vars(formula_expr[[3]])
    } else vars <- all.vars(formula_expr[[2]])
  }
  if (!length(vars)) stop("No descriptive variables supplied.")
  prep_input(ctx)
  prep_columns(ctx, c(vars, split))
  w <- prep_weights(ctx)
  prep_labelled_to_factor(ctx, c(vars, split))
  weight_column <- paste0(ctx$name, "_case_weight")
  refuse_generated_column(weight_column, c(vars, split))
  add_prep(ctx, paste0(ctx$input, "[[", q(weight_column), "]] <- ", w))
  panel <- NULL
  if (length(split)) {
    panel <- if (length(split) == 1L) split else paste(split, collapse = " / ")
    if (length(split) > 1L) refuse_generated_column(panel, c(vars, split))
    if (length(split) > 1L) {
      add_prep(ctx, paste0("# One panel per combination of ", paste(split, collapse = ", "), "."),
        paste0(ctx$input, "[[", q(panel), "]] <- interaction(", ctx$input, "[", r_text(split), "], sep = \" / \", drop = TRUE)"))
    }
  }
  ctx$describe <- paste0("for each variable, the proportion of 1s with Wilson intervals (0/1), a histogram ",
    "(other numbers), or ", if (length(split)) "stacked percentage bars (categories)" else
      "a pie chart (up to 8 unordered categories) or percentage bars (more, ordered or long-named categories)",
    " of the case-weighted counts", if (length(split)) paste0(", split by ", paste(split, collapse = " and ")) else "", ".")
  # jamovi's other plot types are drawn as the histogram/pie of the closest BetterGG plot (decision 6).
  other <- c(dens = "density", box = "box", violin = "violin", dot = "dot", qq = "Q-Q")
  requested <- other[vapply(names(other), function(o) isTRUE(arg_value(a, o, FALSE)), logical(1))]
  if (length(requested)) {
    ctx$differs <- c(ctx$differs, paste0("the source asked jamovi for ", paste(requested, collapse = ", "),
      " plots; jmv2gg draws the histogram (or pie/bar chart) of BetterGG's gghistostats style instead."))
  }
  for (i in seq_along(vars)) {
    v <- vars[i]
    fig <- if (length(vars) > 1L) paste0(ctx$name, "_", i) else ctx$name
    suffix <- if (length(vars) > 1L) v
    column <- paste0(ctx$input, "[[", q(v), "]]")
    numeric_test <- paste0("is.numeric(", column, ")")
    binary_test <- paste0(numeric_test, " && any(!is.na(", column, ")) && all(", column, " %in% c(0, 1, NA))")
    # Bars instead of a pie for an ordered variable, more than 8 categories or a category name over 40 characters.
    bars_test <- function(prefix) c(paste0(prefix, "_categories <- levels(factor(", column, "))"),
      paste0("if (is.ordered(", column, ") || length(", prefix, "_categories) > 8L || any(nchar(", prefix,
        "_categories) > 40L)) {"))
    if (wants(ctx, "ggplot2")) {
      proportion <- recipe("recipe_proportion", data = ctx$input, x = v, group = panel, name = fig, weights = weight_column)
      histo <- recipe("recipe_histostats", data = ctx$input, x = v, name = fig, weights = weight_column, facet = panel)
      categories <- if (is.null(panel)) {
        c(bars_test(fig),
          indent(recipe("recipe_freqbars", data = ctx$input, x = v, name = fig, weights = weight_column)),
          "} else {",
          indent(recipe("recipe_piestats", data = ctx$input, x = v, name = fig, weights = weight_column, max_labels = 12)),
          "}")
      } else {
        recipe("recipe_barstats", data = ctx$input, x = v, y = panel, name = fig, weights = weight_column)
      }
      code <- c("# 0/1 values: proportion of 1s; other numbers: histogram; categories: bars or pie.",
        paste0("if (", binary_test, ") {"), indent(proportion),
        paste0("} else if (", numeric_test, ") {"), indent(histo), "} else {", indent(categories), "}")
      add_figure(ctx, "ggplot2", code, paste0(fig, "_plot"), paste0("Distribution of ", v, "."), suffix = suffix)
    }
    if (wants(ctx, "bettergg")) {
      bd <- paste0(fig, "_bettergg")
      code <- c("# 0/1 values: proportion of 1s; other numbers: histogram; categories: bars or pie.",
        paste0("if (", binary_test, ") {"),
        paste0("  ", bd, " <- BetterGG::ggproportion(data = ", ctx$input, ", x = ", r_sym(v), ")"),
        paste0("} else if (", numeric_test, ") {"),
        paste0("  ", bd, " <- BetterGG::gghistostats(data = ", ctx$input, ", x = ", r_sym(v),
          ", results.subtitle = FALSE, bf.message = FALSE)"),
        "} else {",
        indent(bars_test(bd)),
        paste0("    ", bd, " <- BetterGG::ggfreqbars(data = ", ctx$input, ", x = ", r_sym(v), ")"),
        "  } else {",
        paste0("    ", bd, " <- BetterGG::ggpiestats("),
        paste0("      data = ", ctx$input, ", x = ", r_sym(v), ", results.subtitle = FALSE, bf.message = FALSE,"),
        "      palette = \"ggsci::default_nejm\"",
        "    ) +",
        "      ggplot2::guides(fill = ggplot2::guide_legend(ncol = 4, byrow = TRUE)) +",
        "      ggplot2::theme(legend.position = \"bottom\")",
        "  }",
        "}")
      add_figure(ctx, "bettergg", code, bd, paste0("Distribution of ", v, " (BetterGG)."), suffix = suffix, packages = "BetterGG")
    }
  }
  if (wants(ctx, "bettergg")) {
    # Case weights live on the data (jamovi's attribute), so conversion cannot know whether there are any.
    add_note(ctx, paste(c("If the data carry jamovi case weights, the BetterGG descriptive plot does not apply them.",
      if (length(split)) "It pools the splitBy groups; the ggplot2 figure keeps them."), collapse = " "))
  }
}

# The figure code adds a column to its copy of the data (the case weights, the panel of two
# split variables). If the analysis itself uses a column of that name, the added one would
# replace it and the figure would show the wrong values.
refuse_generated_column <- function(column, used) {
  if (column %in% used) {
    stop("The analysis uses a column named ", column, ", the name the figure code gives a column it adds; ",
      "rename that column in the data and the analysis.")
  }
}

# Contingency tables and proportion tests: stacked bars or pies.
map_categorical <- function(ctx) {
  a <- ctx$a
  fn <- ctx$fn
  if (fn %in% c("ggbarstats", "ggpiestats")) return(map_gg_categorical(ctx))
  rows <- arg_variable(a, "rows", arg_variable(a, "var", arg_variable(a, "vars")))
  cols <- arg_variable(a, "cols", character())
  counts <- arg_variable(a, "counts", character())
  layers <- arg_variable(a, "layers", character())
  formula_expr <- a$args$formula
  if (!is.null(formula_expr)) {
    # jamovi syntax: contTables(formula = [counts] ~ rows:cols[:layers]),
    # propTestN(formula = ~ var), propTest2(formula = ~ a + b)
    validate_formula_syntax(formula_expr)
    if (!is.call(formula_expr) || !identical(formula_expr[[1]], as.name("~"))) stop("Use a ~ formula.")
    rhs <- all.vars(formula_expr[[length(formula_expr)]])
    # a counts argument given by name wins over the formula's left side, as in jmv
    if (length(formula_expr) == 3L && !length(counts)) counts <- all.vars(formula_expr[[2]])
    if (fn %in% c("contTables", "contTablesPaired")) {
      rows <- rhs[1]
      cols <- rhs[2]
      layers <- rhs[-(1:2)]
      if (anyNA(c(rows, cols))) stop("Use one rows and one cols variable per contingency table.")
    } else rows <- rhs
  }
  if (!length(rows)) stop("Categorical plot needs row variables.")
  if (fn %in% c("contTables", "contTablesPaired") && (length(rows) != 1L || length(cols) != 1L))
    stop("Use one rows and one cols variable per contingency table.")
  if (length(layers) > 1L) stop("Figures cover one layer variable.")
  prep_input(ctx)
  prep_columns(ctx, c(rows, cols, counts, layers))
  # jmv::contTables() ignores case weights once it has a counts variable;
  # contTablesPaired() and propTestN() multiply the two, as the figure does.
  counts_only <- fn == "contTables" && length(counts) > 0L
  w <- if (counts_only) paste0(ctx$name, "_weights") else prep_weights(ctx)
  if (counts_only) add_prep(ctx, "# The counts variable gives the cases; jamovi then ignores case weights.",
    paste0(w, " <- rep(1, nrow(", ctx$input, "))"))
  prep_factor(ctx, c(rows, cols, layers))
  weight_column <- paste0(ctx$name, "_case_weight")
  refuse_generated_column(weight_column, c(rows, cols, counts, layers))
  add_prep(ctx, paste0(ctx$input, "[[", q(weight_column), "]] <- ", w))
  weighted_test <- paste0("any(", w, " != 1)")
  paired <- fn == "contTablesPaired"
  stats_ok <- ctx$stats && !length(layers)
  if (ctx$stats && length(layers)) add_note(ctx, "Statistics are not drawn on layered tables.", code = "statistics_not_shown")
  ratio <- arg_value(a, "ratio")
  if (stats_ok && fn == "propTestN" && length(ratio) && length(unique(ratio)) > 1L) {
    add_note(ctx, "No statistics are drawn: the source tests unequal expected proportions; see jamovi's table.",
      code = "statistics_not_shown")
    stats_ok <- FALSE
  }
  if (ctx$stats && stats_ok) {
    ctx$differs <- c(ctx$differs, switch(fn,
      contTables = paste("the subtitle is Pearson's chi-squared test with Cramer's V computed as jamovi does",
        "(without the bias correction ggbarstats applies, and without an interval)."),
      contTablesPaired = "the subtitle is McNemar's test.",
      propTest2 = "the subtitle is a chi-squared goodness-of-fit test; jamovi's propTest2 uses a binomial test.",
      propTestN = "the subtitle tests equal proportions, as the source does."))
    if (!counts_only) add_note(ctx, paste("Only if the data carry jamovi case weights: the figure then shows weighted percentages",
      "and no statistics (see jamovi's table). Unweighted data get the statistics."),
      code = "case_weights", severity = "info")
  }
  if (ctx$stats && stats_ok && fn == "contTables") {
    asked <- c(if (isTRUE(arg_value(a, "chiSqCorr", FALSE))) "the chi-squared test with continuity correction",
      if (isTRUE(arg_value(a, "likeRat", FALSE))) "the likelihood-ratio test",
      if (isTRUE(arg_value(a, "fisher", FALSE))) "Fisher's exact test")
    pearson <- isTRUE(arg_value(a, "chiSq", TRUE))
    if (length(asked) || !pearson) {
      add_note(ctx, paste0("The figure's subtitle is Pearson's chi-squared test without continuity correction",
        if (!pearson) ", which the source switches off (chiSq = FALSE)" else "",
        if (length(asked)) paste0("; the source asks jamovi for ", paste(asked, collapse = " and "),
          ", which the figure does not show") else "", ". Report the test from jamovi's table."), code = "test_not_shown")
    }
  }
  two_way <- length(cols) == 1L
  for (i in seq_along(rows)) {
    r <- rows[i]
    fig <- if (length(rows) > 1L) paste0(ctx$name, "_", i) else ctx$name
    suffix <- if (length(rows) > 1L) r
    caption <- if (two_way) paste0(r, " within each level of ", cols, ".") else paste0("Proportions of ", r, ".")
    if (wants(ctx, "ggplot2")) {
      draw <- function(stats) {
        if (two_way) {
          recipe("recipe_barstats", data = ctx$input, x = r, y = cols, name = fig, counts = if (length(counts)) counts,
            stats = stats, paired = paired, weights = if (!stats) weight_column, facet = if (length(layers)) layers,
            cramers_v = "uncorrected")
        } else {
          recipe("recipe_piestats", data = ctx$input, x = r, name = fig, counts = if (length(counts)) counts,
            stats = stats, weights = if (!stats) weight_column, max_labels = 12)
        }
      }
      # Statistics need unweighted data; weighted data still get their (weighted) figure.
      code <- if (stats_ok) {
        c(paste0("if (", weighted_test, ") {"), indent(draw(FALSE)), "} else {", indent(draw(TRUE)), "}")
      } else draw(FALSE)
      add_figure(ctx, "ggplot2", code, paste0(fig, "_plot"), caption, suffix = suffix,
        packages = if (stats_ok) "statsExpressions")
    }
    if (wants(ctx, "bettergg")) {
      if (length(counts) || paired) {
        unavailable(ctx, "No faithful BetterGG mapping is provided for counts-weighted or paired categorical data. Keep the ggplot2 figure and the original inference.")
        next
      }
      bd <- paste0(fig, "_bettergg")
      code <- c(paste0(bd, " <- BetterGG::", if (two_way) "ggbarstats" else "ggpiestats", "("),
        paste0("  data = ", ctx$input, ", x = ", r_sym(r), if (two_way) paste0(", y = ", r_sym(cols)), ","),
        paste0("  results.subtitle = ", if (stats_ok) "TRUE" else "FALSE", ", bf.message = FALSE,"),
        paste0("  palette = if (nlevels(factor(", ctx$input, "[[", q(r), "]])) <= 8L) \"ggsci::default_nejm\" else \"palettesForR::Named\""),
        ")")
      add_figure(ctx, "bettergg", code, bd, caption, suffix = suffix, packages = "BetterGG")
    }
  }
  if (wants(ctx, "bettergg") && !length(counts) && !paired) {
    add_note(ctx, paste("BetterGG runs its own unweighted categorical test.",
      if (length(layers)) "It pools the source layers; the ggplot2 figure keeps them." else "",
      if (stats_ok && two_way) paste("Its Cramer's V is bias-corrected, so it is smaller than the V jamovi",
        "and the ggplot2 figure report, most visibly in small tables." ) else ""))
  }
}

map_gg_categorical <- function(ctx) {
  a <- ctx$a
  x <- arg_variable(a, "x")
  y <- arg_variable(a, "y", character())
  counts <- arg_variable(a, "counts", character())
  if (length(x) != 1L) stop("The plot needs one x column.")
  prep_input(ctx)
  prep_columns(ctx, c(x, y, counts))
  bar <- ctx$fn == "ggbarstats"
  if (bar && length(y) != 1L) stop("ggbarstats needs x and y columns.")
  # ratio = sets the expected shares of the source's tests (overall and within each bar);
  # the ggplot2 figure tests equal shares, so it draws no statistics for any other ratio.
  stats <- ctx$stats
  ratio <- tryCatch(arg_value(a, "ratio"), error = function(e) NA)
  if (stats && length(ratio) && (anyNA(ratio) || length(unique(ratio)) > 1L)) {
    if (wants(ctx, "ggplot2")) add_note(ctx, paste("The ggplot2 figure draws no statistics: the source tests the expected",
      "shares given in ratio =, and this figure only tests equal shares."), code = "statistics_not_shown")
    stats <- FALSE
  }
  # titles as the source gives them; without them the recipes use the column names
  text <- list(title = arg_text(ctx, "title"), legend.title = arg_text(ctx, "legend.title"),
    xlab = if (bar) arg_text(ctx, "xlab"))
  text <- text[!vapply(text, is.null, logical(1))]
  ctx$describe <- paste0("the percentage of each category of ", x, if (length(y)) paste0(" within ", y), ".")
  if (wants(ctx, "ggplot2")) {
    code <- if (bar) {
      do.call(recipe, c(list("recipe_barstats", data = ctx$input, x = x, y = y, name = ctx$name,
        counts = if (length(counts)) counts, stats = stats, conf.level = ctx$level,
        type = arg_value(a, "type", "parametric"), paired = isTRUE(arg_value(a, "paired", FALSE))), text))
    } else {
      do.call(recipe, c(list("recipe_piestats", data = ctx$input, x = x, y = if (length(y)) y, name = ctx$name,
        counts = if (length(counts)) counts, stats = stats, conf.level = ctx$level,
        type = arg_value(a, "type", "parametric"), paired = isTRUE(arg_value(a, "paired", FALSE)), max_labels = 12), text))
    }
    add_figure(ctx, "ggplot2", code, paste0(ctx$name, "_plot"), paste0("Proportions of ", x, "."),
      packages = if (stats) "statsExpressions")
  }
  add_bettergg_source(ctx)
}

# Correlation matrices (and partial correlations).
map_correlation <- function(ctx) {
  a <- ctx$a
  if (ctx$fn == "ggcorrmat") {
    vars <- arg_variable(a, "cor.vars", character())
    if (!length(vars)) stop("Give the correlated columns in cor.vars= for the figure.")
    prep_input(ctx)
    prep_columns(ctx, vars)
    # partial = <a computed value> may be TRUE, so it counts as partial
    partial <- !identical(tryCatch(arg_value(a, "partial", FALSE), error = function(e) NA), FALSE)
    if (partial) {
      # each cell of the source controls for every other variable; the ggplot2 matrix has no such
      # option and would draw ordinary correlations under the same title
      reason <- "The source asks for partial correlations (partial =), which the ggplot2 matrix cannot draw; use the BetterGG figure."
      if (!wants(ctx, "bettergg")) stop(reason)
      if (wants(ctx, "ggplot2")) add_note(ctx, reason, code = "ggplot2_mapping_unavailable")
    } else if (wants(ctx, "ggplot2")) {
      code <- recipe("recipe_corrmat", data = ctx$input, vars = vars, name = ctx$name, type = arg_value(a, "type", "parametric"),
        p.adjust.method = arg_value(a, "p.adjust.method", "holm"), sig.level = arg_value(a, "sig.level", 0.05),
        title = arg_text(ctx, "title"))
      add_figure(ctx, "ggplot2", code, paste0(ctx$name, "_plot"), "Correlation matrix.")
    }
    ctx$describe <- paste0("the ", if (partial) "partial " else "",
      "correlation matrix (lower triangle) with crosses on non-significant coefficients.")
    return(add_bettergg_source(ctx))
  }
  vars <- arg_variable(a, "vars")
  controls <- arg_variable(a, "controls", character())
  if (length(vars) < 2L) stop("Correlation visualization needs at least two variables.")
  if (ctx$fn == "corrPart" && !length(controls)) stop("Partial correlations need control variables.")
  if (ctx$fn == "corrPart" && !identical(arg_value(a, "type", "part"), "part")) stop("Semi-partial correlations are not drawn.")
  methods <- c(pearson = isTRUE(arg_value(a, "pearson", TRUE)), spearman = isTRUE(arg_value(a, "spearman", FALSE)),
    kendall = isTRUE(arg_value(a, "kendall", FALSE)))
  methods <- names(methods)[methods]
  if (!length(methods)) stop("No correlation method is selected.")
  if (length(controls) && "kendall" %in% methods) stop("Partial Kendall correlations are not drawn.")
  alternative <- switch(as.character(arg_value(a, "hypothesis", "corr")), pos = "greater", neg = "less", "two.sided")
  prep_input(ctx)
  prep_columns(ctx, c(vars, controls))
  prep_refuse_weights(ctx, "correlation")
  add_prep(ctx, "# jamovi's numeric values mapping; nominal columns without one stay undefined (empty cells).",
    paste0("for (column in ", r_text(c(vars, controls)), ") {"),
    paste0("  values <- ", ctx$input, "[[column]]"),
    "  if (!is.numeric(values)) {",
    "    mapped <- attr(values, \"values\", exact = TRUE)",
    if ("pearson" %in% methods && length(methods) == 1L) "    values <- if (is.null(mapped)) rep(NA_real_, length(values)) else mapped[as.integer(values)]"
    else "    values <- if (is.null(mapped)) as.numeric(values) else mapped[as.integer(values)]",
    "  }",
    paste0("  ", ctx$input, "[[column]] <- as.numeric(values)"),
    "}")
  ctx$describe <- paste0("the ", if (length(controls)) "partial " else "", "correlations of ", paste(vars, collapse = ", "),
    if (length(controls)) paste0(" controlling for ", paste(controls, collapse = ", ")) else "",
    " (pairwise complete cases), with a cross on each coefficient whose unadjusted p-value is .05 or more, as jamovi flags them.")
  for (m in methods) {
    fig <- if (length(methods) > 1L) paste0(ctx$name, "_", m) else ctx$name
    suffix <- if (length(methods) > 1L) m
    if (wants(ctx, "ggplot2")) {
      # cor.test's defaults (exact rank tests in small samples), as jmv uses them
      code <- recipe("recipe_corrmat", data = ctx$input, vars = vars, name = fig, method = m,
        controls = if (length(controls)) controls, p.adjust.method = "none", alternative = alternative, exact = NULL)
      add_figure(ctx, "ggplot2", code, paste0(fig, "_plot"), paste0(tools::toTitleCase(m), " correlations."), suffix = suffix)
    }
    if (wants(ctx, "bettergg")) {
      if (length(controls) || m == "kendall") {
        unavailable(ctx, "BetterGG's ggcorrmat() has no Kendall or partial-with-chosen-controls option; use the ggplot2 figure.")
        next
      }
      code <- c(paste0(fig, "_bettergg <- BetterGG::ggcorrmat("),
        paste0("  data = ", ctx$input, ", cor.vars = ", r_text(vars), ", type = ", q(if (m == "pearson") "parametric" else "nonparametric"), ","),
        "  p.adjust.method = \"none\"", ")")
      add_figure(ctx, "bettergg", code, paste0(fig, "_bettergg"), paste0(tools::toTitleCase(m), " correlations (BetterGG)."),
        suffix = suffix, packages = "BetterGG")
    }
  }
  if (wants(ctx, "bettergg")) add_note(ctx, paste0("BetterGG's ggcorrmat() computes its own correlation tests with the correlation package.",
    if (alternative != "two.sided") " Its tests are two-sided; the source's one-sided hypothesis is used in the ggplot2 figure only." else ""))
}

# The arguments ggstatsplot's ggcoefstats() (1.1.3) uses itself.
ggcoefstats_arguments <- c("x", "statistic", "conf.int", "conf.level", "digits", "exclude.intercept", "effectsize.type",
  "meta.analytic.effect", "meta.type", "bf.message", "sort", "xlab", "ylab", "title", "subtitle", "caption",
  "only.significant", "point.args", "errorbar.args", "vline", "vline.args", "stats.labels", "stats.label.color",
  "stats.label.args", "palette", "ggtheme")

# Logistic and linear regression (and ggcoefstats).
map_regression <- function(ctx) {
  a <- ctx$a
  fn <- ctx$fn
  name <- ctx$name
  if (fn == "ggcoefstats") {
    model <- a$args$x
    if (!is.symbol(model)) stop("Give ggcoefstats() a model object by name.")
    model <- as.character(model)
    ctx$describe <- paste0("the coefficients of the model ", model, " with their confidence intervals.")
    ctx$prep <- paste0("# The model ", model, " is used as it is.")
    # ggcoefstats() hands every argument it does not name to the function that computes the
    # coefficient table (vcov = robust standard errors, ci_method = another interval, ...)
    # (es.ci and es.conf.level are BetterGG's own)
    passed_on <- setdiff(names(a$args), c(ggcoefstats_arguments, "es.ci", "es.conf.level"))
    if (length(passed_on)) {
      reason <- paste0("ggcoefstats() has no argument with the full name ", paste(passed_on, collapse = ", "), ". Such an argument goes to the ",
        "coefficient table and can change its intervals and tests; the ggplot2 figure cannot follow that, use the BetterGG figure.")
      if (!wants(ctx, "bettergg")) stop(reason)
      if (wants(ctx, "ggplot2")) add_note(ctx, reason, code = "ggplot2_mapping_unavailable")
    } else if (wants(ctx, "ggplot2")) {
      code <- recipe("recipe_coefstats", model = model, name = name, ci = "profile", conf.level = ctx$level,
        intercept = !isTRUE(arg_value(a, "exclude.intercept", FALSE)), stats = ctx$stats,
        xlab = arg_text(ctx, "xlab"), ylab = arg_text(ctx, "ylab", "term"), title = arg_text(ctx, "title"))
      add_figure(ctx, "ggplot2", code, paste0(name, "_plot"), paste0("Coefficients of ", model, "."),
        packages = if (ctx$stats) "ggrepel")
    }
    if (wants(ctx, "bettergg")) {
      args <- a$args
      call <- as.call(c(list(call("::", as.name("BetterGG"), as.name("ggcoefstats"))), args))
      add_figure(ctx, "bettergg", paste0(name, "_bettergg <- ", r_text(call)), paste0(name, "_bettergg"),
        "BetterGG version of the source ggcoefstats() call.", suffix = "source", packages = "BetterGG")
      ctx$mapping <- "equivalent"
    }
    return(invisible())
  }
  logistic <- fn == "logRegBin"
  dv <- arg_variable(a, "dep")
  factors <- arg_variable(a, "factors", character())
  covs <- arg_variable(a, "covs", character())
  if (length(dv) != 1) stop("The regression needs one outcome.")
  blocks <- arg_value(a, "blocks")
  # jmv blocks are cumulative: the final model contains the terms of every block.
  terms <- if (length(blocks)) unique(unlist(blocks, recursive = FALSE)) else NULL
  rhs <- model_terms(terms, c(factors, covs))
  prep_input(ctx)
  # every column the model names, the ones only in blocks included
  prep_columns(ctx, c(dv, factors, covs, as.character(unlist(blocks))))
  prep_numeric(ctx, c(covs, if (!logistic) dv))
  prep_factor(ctx, c(if (logistic) dv, factors))
  for (ref in arg_value(a, "refLevels", list())) if (is.list(ref) && length(ref$var) == 1 && length(ref$ref) == 1) {
    add_prep(ctx, paste0(ctx$input, "[[", q(ref$var), "]] <- stats::relevel(factor(", ctx$input, "[[", q(ref$var), "]]), ref = ", q(ref$ref), ")"))
  }
  w <- prep_weights(ctx)
  formula <- paste(r_sym(dv), "~", rhs)
  if (logistic) {
    add_prep(ctx, paste0("if (nlevels(", ctx$input, "[[", q(dv), "]]) != 2L) stop(\"The logistic outcome must have exactly two levels.\")"),
      paste0("# Model: the jamovi-equivalent logistic regression ", formula, " (final block, with the case weights)."),
      paste0(name, "_model <- stats::glm(", formula, ", data = ", ctx$input, ", weights = ", w,
        ", family = stats::binomial(), na.action = stats::na.omit)"),
      paste0("if (!isTRUE(", name, "_model$converged) || any(!is.finite(stats::coef(", name, "_model)))) {"),
      "  stop(\"The logistic model did not converge or has coefficients that cannot be estimated.\")",
      "}")
  } else {
    add_prep(ctx, paste0("# Model: the jamovi-equivalent linear regression ", formula, " (final block, with the case weights)."),
      paste0(name, "_model <- stats::lm(", formula, ", data = ", ctx$input, ", weights = ", w, ", na.action = stats::na.omit)"))
  }
  ctx$describe <- if (logistic) paste0("the odds ratio of each predictor of ", dv, " (the intercept omitted) with its ", 100 * ctx$level,
    "% Wald confidence interval, as jamovi computes them, on a log scale.") else
    paste0("each regression coefficient for ", dv, " (the intercept omitted) with its ", 100 * ctx$level, "% t-based confidence interval, as jamovi.")
  if (logistic) ctx$differs <- c(ctx$differs, "odds ratios are shown (jamovi's table shows log-odds unless OR is ticked).")
  if (!logistic && isTRUE(arg_value(a, "stdEst", FALSE))) ctx$differs <- c(ctx$differs, "unstandardised coefficients are shown; the source also requested standardised estimates.")
  caption <- paste0(if (logistic) "Odds ratios" else "Coefficients", " predicting ", dv, ".")
  if (wants(ctx, "ggplot2")) {
    code <- recipe("recipe_coefstats", model = paste0(name, "_model"), name = name, ci = if (logistic) "wald" else "t",
      conf.level = ctx$level, exponentiate = logistic, intercept = FALSE, stats = ctx$stats, readable_terms = TRUE)
    add_figure(ctx, "ggplot2", code, paste0(name, "_plot"), caption, packages = if (ctx$stats) "ggrepel")
  }
  if (wants(ctx, "bettergg")) {
    code <- c(paste0(name, "_bettergg <- BetterGG::ggcoefstats("),
      paste0("  x = ", name, "_model, conf.level = ", ctx$level, ", exclude.intercept = TRUE,"),
      paste0("  stats.labels = ", if (ctx$stats) "TRUE" else "FALSE", ", bf.message = FALSE"), ")")
    add_figure(ctx, "bettergg", code, paste0(name, "_bettergg"), paste(caption, "(BetterGG)"), packages = "BetterGG")
    add_note(ctx, if (logistic) "BetterGG's ggcoefstats() shows log-odds with intervals from the parameters package; the ggplot2 figure shows jamovi's Wald intervals as odds ratios." else
      "BetterGG's ggcoefstats() uses its own coefficient extraction; compare with the ggplot2 figure.")
  }
}

map_scatter <- function(ctx) {
  a <- ctx$a
  x <- arg_variable(a, "x")
  y <- arg_variable(a, "y")
  if (length(x) != 1L || length(y) != 1L) stop("Scatterplots need explicit x and y columns.")
  prep_input(ctx)
  prep_columns(ctx, c(x, y))
  prep_numeric(ctx, c(x, y))
  ctx$describe <- paste0("each observation of ", x, " and ", y, " with the linear fit and its confidence band, and both distributions on the margins.")
  if (wants(ctx, "ggplot2")) {
    code <- recipe("recipe_scatterstats", data = ctx$input, x = x, y = y, name = ctx$name,
      type = arg_value(a, "type", "parametric"), stats = ctx$stats, conf.level = ctx$level,
      tr = if (substr(arg_value(a, "type", "parametric"), 1, 1) == "r") arg_value(a, "tr", 0.2) else 0.2, # robust test only
      marginal = !identical(arg_value(a, "marginal", TRUE), FALSE),
      xlab = arg_text(ctx, "xlab", x), ylab = arg_text(ctx, "ylab", y), title = arg_text(ctx, "title"))
    add_figure(ctx, "ggplot2", code, paste0(ctx$name, "_plot"), paste0(y, " against ", x, "."),
      packages = c("ggside", if (ctx$stats) "statsExpressions"))
  }
  add_bettergg_source(ctx)
}

map_reliability <- function(ctx) {
  a <- ctx$a
  items <- arg_variable(a, "vars")
  reverse <- arg_variable(a, "revItems", character())
  if (length(items) < 2L) stop("Reliability needs at least two items.")
  prep_input(ctx)
  prep_columns(ctx, items)
  prep_refuse_weights(ctx, "reliability")
  prep_numeric(ctx, items)
  ctx$describe <- paste0("the responses to each item and each item's correlation with the sum of the other items",
    if (length(reverse)) paste0(" (", paste(reverse, collapse = ", "), " reverse-scored as jamovi does)") else "",
    "; complete rows only, as jamovi.")
  caption <- "Item responses and item-rest correlations."
  if (wants(ctx, "ggplot2")) {
    code <- recipe("recipe_reliability", data = ctx$input, items = items, reverse = if (length(reverse)) reverse,
      name = ctx$name, stats = ctx$stats)
    add_figure(ctx, "ggplot2", code, paste0(ctx$name, "_plot"), caption, packages = c("patchwork", "ggdist"))
  }
  if (wants(ctx, "bettergg")) {
    code <- c(paste0(ctx$name, "_bettergg <- BetterGG::ggreliability("),
      paste0("  data = ", ctx$input, ", items = ", r_text(items), ", reverse = ", if (length(reverse)) r_text(reverse) else "NULL", ","),
      paste0("  stats = ", if (ctx$stats) "TRUE" else "FALSE"), ")")
    add_figure(ctx, "bettergg", code, paste0(ctx$name, "_bettergg"), caption, packages = "BetterGG")
  }
}
