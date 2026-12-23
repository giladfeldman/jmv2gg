# Regressions from the December 2026 review: source options that were dropped
# without a note, text from the source that reached generated code or Markdown
# as more than text, and figure files or columns that replaced one another.
conv <- function(code, engine = "both", style = list(), ...) {
  convert_code(code, engine = engine, style = style, figures = list(dpi = 72, width = 3, height = 2), ...)
}
messages_of <- function(result) vapply(result$diagnostics, function(d) d$message, character(1))
codes_of <- function(result) vapply(result$diagnostics, function(d) d$code, character(1))
# the generated code without its comment lines: the header repeats the source call, so a
# search of the whole result finds every option of the source whatever the figure does
code_lines <- function(source, engine = "ggplot2", style = list()) {
  lines <- strsplit(generated_code(source, engine = engine, style = style), "\n", fixed = TRUE)[[1]]
  paste(lines[!grepl("^\\s*#", lines)], collapse = "\n")
}
status_of <- function(result) vapply(result$analyses, function(a) a$status, character(1))

test_that("D1: a line break in a column name never starts a line of generated code", {
  name <- "y\njmv2gg_marker <- TRUE\n#"
  quoted <- encodeString(name, quote = "\"")
  sources <- c(
    paste0("jmv::ANOVA(data = d, dep = ", quoted, ", factors = \"g\")"),
    paste0("jmv::ttestIS(data = d, vars = ", quoted, ", group = \"g\")"),
    paste0("jmv::ttestPS(data = d, pairs = list(list(i1 = ", quoted, ", i2 = \"x\")))"),
    paste0("jmv::descriptives(data = d, vars = \"x\", splitBy = c(", quoted, ", \"g\"))"),
    paste0("jmv::contTables(data = d, rows = ", quoted, ", cols = \"g\")"),
    paste0("jmv::corrMatrix(data = d, vars = c(", quoted, ", \"x\"))"),
    paste0("jmv::anovaOneW(data = d, deps = ", quoted, ", group = \"g\")"),
    paste0("jmv::reliability(data = d, vars = c(", quoted, ", \"x\"))")
  )
  for (source in sources) for (engine in c("ggplot2", "bettergg")) {
    result <- conv(source, engine = engine)
    if (result$status == "failed") next
    parsed <- parse(text = result$text, keep.source = FALSE)
    expect_false("jmv2gg_marker" %in% all.names(parsed), info = paste(engine, substr(source, 1, 30)))
  }
  # at least the ANOVA converts, so the check above is not empty
  expect_identical(conv(sources[1], engine = "bettergg")$status, "complete")
})

test_that("D2: figure notes in a converted document are one line each, without raw HTML", {
  rmd <- paste(c("```{r}",
    "jmv::anovaRM(data = d, rm = list(list(label = \"cond\", levels = c(\"a\", \"b\"))),",
    "  rmCells = list(list(measure = \"m1\", cell = \"a\"), list(measure = \"m2\", cell = \"b\"),",
    "    list(measure = \"x\\n\\n<b id=marker>raw</b>\", cell = \"zzz\")))",
    "```"), collapse = "\n")
  result <- convert_rmd(rmd, engine = "bettergg")
  lines <- strsplit(result$text, "\n", fixed = TRUE)[[1]]
  expect_false(any(grepl("^<b id=marker>", lines)))
  expect_false(any(grepl("<b id=marker>", lines[grepl("^> \\*\\*Figure note", lines)], fixed = TRUE)))
})

test_that("D3: the risk scan reads chunk headers as code and closes a chunk only with its own fence", {
  doc <- function(...) paste(c(...), collapse = "\n")
  expect_true(scan_rmd_risks(doc("```{r, fig.cap=webr::eval_js(\"1\")}", "1", "```"))$refused)
  expect_true(scan_rmd_risks(doc("````{r}", "x <- 1", "```", "webr::eval_js(\"1\")", "````"))$refused)
  # unchanged: an ordinary document has no findings, an ordinary refusal still refuses
  plain <- scan_rmd_risks(doc("```{r setup, include=FALSE}", "x <- 1", "```", "", "~~~{r}", "y <- 2", "~~~"))
  expect_false(plain$refused)
  expect_length(plain$findings, 0L)
  expect_identical(plain$chunks, 2L)
  expect_true(scan_rmd_risks(doc("```{r}", "webr::eval_js(\"1\")", "```"))$refused)
})

test_that("D4: an unnamed argument past the known positions is refused, not dropped", {
  result <- conv("jmv::descriptives(d, \"y\", \"group\")")
  expect_identical(status_of(result), "unsupported")
  expect_match(paste(messages_of(result), collapse = " "), "not read by position")
  named <- conv("jmv::descriptives(d, \"y\", splitBy = \"group\")")
  expect_identical(status_of(named), "converted")
  expect_match(named$text, "\"group\"", fixed = TRUE)
  expect_identical(status_of(conv("jmv::ttestIS(d, \"y\", \"g\")")), "converted")
})

test_that("D5: emMeans for some factors only is named as a difference", {
  some <- conv("jmv::ANOVA(data = d, dep = \"y\", factors = c(\"g\", \"h\", \"k\"), emMeans = ~g:h)", engine = "ggplot2")
  expect_match(gsub("\n#\\s+", " ", some$text), "marginal means of some factors only")
  all_cells <- conv("jmv::ANOVA(data = d, dep = \"y\", factors = c(\"g\", \"h\"), emMeans = ~g:h)", engine = "ggplot2")
  expect_false(grepl("some factors only", gsub("\n#\\s+", " ", all_cells$text)))
  listed <- conv("jmv::ANOVA(data = d, dep = \"y\", factors = c(\"g\", \"h\"), emMeans = list(\"g\"))", engine = "ggplot2")
  expect_match(gsub("\n#\\s+", " ", listed$text), "marginal means of some factors only")
  none <- conv("jmv::ANOVA(data = d, dep = \"y\", factors = c(\"g\", \"h\"))", engine = "ggplot2")
  expect_false(grepl("some factors only", gsub("\n#\\s+", " ", none$text)))
})

test_that("D6: contingency tests the figure does not show are named", {
  stats <- list(stats = TRUE)
  corrected <- conv("jmv::contTables(data = d, rows = \"a\", cols = \"b\", chiSqCorr = TRUE)", engine = "ggplot2", style = stats)
  expect_true("test_not_shown" %in% codes_of(corrected))
  expect_match(paste(messages_of(corrected), collapse = " "), "continuity correction")
  fisher <- conv("jmv::contTables(data = d, rows = \"a\", cols = \"b\", chiSq = FALSE, fisher = TRUE)", engine = "ggplot2", style = stats)
  expect_match(paste(messages_of(fisher), collapse = " "), "Fisher's exact test")
  expect_match(paste(messages_of(fisher), collapse = " "), "chiSq = FALSE", fixed = TRUE)
  plain <- conv("jmv::contTables(data = d, rows = \"a\", cols = \"b\")", engine = "ggplot2", style = stats)
  expect_false("test_not_shown" %in% codes_of(plain))
  off <- conv("jmv::contTables(data = d, rows = \"a\", cols = \"b\", chiSqCorr = TRUE)", engine = "ggplot2")
  expect_false("test_not_shown" %in% codes_of(off))
})

test_that("D7: a source that requests no test gets no statistics; a second test is named", {
  stats <- list(stats = TRUE)
  none <- conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\", students = FALSE, welchs = FALSE, mann = FALSE)", engine = "ggplot2", style = stats)
  expect_true("statistics_not_shown" %in% codes_of(none))
  expect_false(grepl("two_sample_test", none$text, fixed = TRUE))
  none_bgg <- conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\", students = FALSE, welchs = FALSE, mann = FALSE)", engine = "bettergg", style = stats)
  expect_match(none_bgg$text, "results.subtitle = FALSE", fixed = TRUE)
  both <- conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\", students = FALSE, welchs = TRUE, mann = TRUE)", engine = "ggplot2", style = stats)
  expect_match(gsub("\n#\\s+", " ", both$text), "also lists the Mann-Whitney test")
  paired_none <- conv("jmv::ttestPS(data = d, pairs = list(list(i1 = \"y\", i2 = \"x\")), students = FALSE, wilcoxon = FALSE)", engine = "ggplot2", style = stats)
  expect_true("statistics_not_shown" %in% codes_of(paired_none))
  paired_both <- conv("jmv::ttestPS(data = d, pairs = list(list(i1 = \"y\", i2 = \"x\")), students = TRUE, wilcoxon = TRUE)", engine = "ggplot2", style = stats)
  expect_match(gsub("\n#\\s+", " ", paired_both$text), "also lists the Wilcoxon signed-rank test")
  one_none <- conv("jmv::ttestOneS(data = d, vars = \"y\", students = FALSE, wilcoxon = FALSE)", engine = "ggplot2", style = stats)
  expect_true("statistics_not_shown" %in% codes_of(one_none))
  usual <- conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\")", engine = "ggplot2", style = stats)
  expect_false("statistics_not_shown" %in% codes_of(usual))
  expect_match(usual$text, "two_sample_test", fixed = TRUE)
  oneway <- conv("jmv::anovaOneW(data = d, deps = \"y\", group = \"g\", welchs = FALSE, fishers = FALSE)", engine = "ggplot2", style = stats)
  expect_false(grepl("Fisher's ANOVA design", oneway$text, fixed = TRUE))
})

test_that("D8: a jAMM equation without an intercept is refused; bca is named as bca.simple", {
  free <- conv("jamm::jammGLM(formula = \"m ~ x - 1; y ~ m + x - 1\", data = d)", engine = "bettergg")
  expect_identical(status_of(free), "unsupported")
  expect_match(paste(messages_of(free), collapse = " "), "no intercept")
  usual <- conv("jamm::jammGLM(formula = \"m ~ x; y ~ m + x\", data = d)", engine = "bettergg")
  expect_identical(status_of(usual), "converted")
  bca <- conv("jamm::jammGLM(formula = \"m ~ x; y ~ m + x\", data = d, ciType = \"bca\", bootN = 1000)", engine = "bettergg")
  expect_true("interval_method" %in% codes_of(bca))
  expect_match(bca$text, "ci.type = \"bca.simple\"", fixed = TRUE)
  expect_false("interval_method" %in% codes_of(conv("jamm::jammGLM(formula = \"m ~ x; y ~ m + x\", data = d, ciType = \"perc\", bootN = 1000)", engine = "bettergg")))
})

test_that("D9: two columns never share a figure file", {
  result <- conv("jmv::ttestIS(data = d, vars = c(\"a b\", \"a-b\"), group = \"g\")", engine = "bettergg")
  files <- vapply(result$manifest$plots, function(p) p$filename, character(1))
  expect_length(files, 2L)
  expect_identical(anyDuplicated(files), 0L)
  # names that do not clash keep their file names
  plain <- conv("jmv::ttestIS(data = d, vars = c(\"a\", \"b\"), group = \"g\")", engine = "bettergg")
  expect_identical(vapply(plain$manifest$plots, function(p) p$filename, character(1)),
    c("figures/ttest_1-bettergg-a.png", "figures/ttest_1-bettergg-b.png"))
})

test_that("D10: an analysis column named like a column the figure code adds is refused", {
  weight <- conv("jmv::descriptives(data = d, vars = \"descriptives_1_case_weight\", hist = TRUE)", engine = "ggplot2")
  expect_identical(status_of(weight), "unsupported")
  expect_match(paste(messages_of(weight), collapse = " "), "the figure code gives a column it adds")
  panel <- conv("jmv::descriptives(data = d, vars = \"g / h\", splitBy = c(\"g\", \"h\"), hist = TRUE)", engine = "ggplot2")
  expect_identical(status_of(panel), "unsupported")
  expect_identical(status_of(conv("jmv::descriptives(data = d, vars = \"y\", splitBy = c(\"g\", \"h\"), hist = TRUE)", engine = "ggplot2")), "converted")
})

test_that("D11: a variable named only in modelTerms or blocks must be a column of the data", {
  set.seed(14)
  d <- data.frame(y = rnorm(30), x = rnorm(30), g = factor(rep(c("a", "b", "c"), 10)))
  z <- rnorm(30)
  assign("z", z, envir = globalenv())
  on.exit(rm("z", envir = globalenv()), add = TRUE)
  expect_warning(run_generated("jmv::linReg(data = d, dep = \"y\", covs = \"x\", blocks = list(list(\"x\", \"z\")))", d),
    "Column\\(s\\) not found: z")
  expect_match(generated_code("jmv::ANOVA(data = d, dep = \"y\", factors = \"g\", modelTerms = list(\"g\", c(\"g\", \"zz\")))"),
    "setdiff(c(\"y\", \"g\", \"zz\")", fixed = TRUE)
  # a complete model is drawn as before
  env <- run_generated("jmv::linReg(data = d, dep = \"y\", covs = \"x\", blocks = list(list(\"x\")))", d)
  expect_true(any(vapply(ls(env), function(n) inherits(get(n, env), "ggplot"), logical(1))))
})

test_that("D12: a converted document lists its figure labels like converted code", {
  rmd <- paste(c("```{r}", "jmv::ANOVA(data = d, dep = \"y\", factors = \"g\")", "```"), collapse = "\n")
  expect_identical(convert_rmd(rmd)$manifest$labels, conv("jmv::ANOVA(data = d, dep = \"y\", factors = \"g\")")$manifest$labels)
  expect_length(convert_rmd(rmd)$manifest$labels, 2L)
})

test_that("D13: label options that would merge categories, or that name no figure column, are reported", {
  expect_error(conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\")",
    style = list(level_text = list(g = list(ctrl = "Control", control = "Control")))), "same label")
  typo <- conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\")", style = list(label_text = list(trust_scor = "Trust")))
  expect_true("label_not_used" %in% codes_of(typo))
  expect_match(paste(messages_of(typo), collapse = " "), "trust_scor")
  fine <- conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\")",
    style = list(label_text = list(y = "Outcome"), level_text = list(g = list(a = "Group A", b = "Group B"))))
  expect_false("label_not_used" %in% codes_of(fine))
})

test_that("D14: a one-sided jamovi correlation says that the BetterGG figure is two-sided", {
  one <- conv("jmv::corrMatrix(data = d, vars = c(\"v\", \"w\"), hypothesis = \"pos\")")
  expect_match(paste(messages_of(one), collapse = " "), "two-sided; the source's one-sided hypothesis")
  two <- conv("jmv::corrMatrix(data = d, vars = c(\"v\", \"w\"))")
  expect_false(grepl("one-sided", paste(messages_of(two), collapse = " "), fixed = TRUE))
})

test_that("D15: the direction and the trimming of a gghistostats source reach the ggplot2 figure", {
  stats <- list(stats = TRUE)
  one <- conv("ggstatsplot::gghistostats(data = d, x = v, test.value = 1, alternative = \"greater\", type = \"robust\", tr = 0.1)",
    engine = "ggplot2", style = stats)
  expect_identical(status_of(one), "converted")
  expect_match(one$text, "alternative = \"greater\"", fixed = TRUE)
  expect_match(one$text, "tr = 0.1,", fixed = TRUE)
  usual <- conv("ggstatsplot::gghistostats(data = d, x = v, test.value = 1)", engine = "ggplot2", style = stats)
  expect_match(usual$text, "alternative = \"two.sided\"", fixed = TRUE)
  expect_match(usual$text, "tr = 0.2,", fixed = TRUE)
  # the number on the figure is the one-sided p of the source plot
  set.seed(3)
  d <- data.frame(v = rnorm(40))
  env <- run_generated("ggstatsplot::gghistostats(data = d, x = v, test.value = -0.3, alternative = \"greater\")", d, style = stats)
  expect_equal(env$histostats_1_test$p.value[[1]], stats::t.test(d$v, mu = -0.3, alternative = "greater")$p.value)
  two <- run_generated("ggstatsplot::gghistostats(data = d, x = v, test.value = -0.3)", d, style = stats)
  expect_equal(two$histostats_1_test$p.value[[1]], stats::t.test(d$v, mu = -0.3)$p.value)
})

test_that("D16: miss = \"listwise\" with several outcomes is named as a difference", {
  flat <- function(result) gsub("\n#\\s+", " ", result$text)
  note <- "the source sets miss = \"listwise\""
  expect_match(flat(conv("jmv::ttestIS(data = d, vars = c(\"y\", \"x\"), group = \"g\", miss = \"listwise\")", engine = "ggplot2")), note, fixed = TRUE)
  expect_match(flat(conv("jmv::ttestOneS(data = d, vars = c(\"y\", \"x\"), miss = \"listwise\")", engine = "ggplot2")), note, fixed = TRUE)
  expect_match(flat(conv("jmv::ttestPS(data = d, pairs = list(list(i1 = \"y\", i2 = \"x\"), list(i1 = \"y\", i2 = \"z\")), miss = \"listwise\")", engine = "ggplot2")), note, fixed = TRUE)
  expect_match(flat(conv("jmv::anovaOneW(data = d, deps = c(\"y\", \"x\"), group = \"g\", miss = \"listwise\")", engine = "ggplot2")), note, fixed = TRUE)
  # one outcome: listwise and per-analysis are the same rows; the default is per analysis
  expect_no_match(flat(conv("jmv::ttestIS(data = d, vars = \"y\", group = \"g\", miss = \"listwise\")", engine = "ggplot2")), note, fixed = TRUE)
  expect_no_match(flat(conv("jmv::ttestIS(data = d, vars = c(\"y\", \"x\"), group = \"g\")", engine = "ggplot2")), note, fixed = TRUE)
  expect_no_match(flat(conv("jmv::ttestIS(data = d, vars = c(\"y\", \"x\"), group = \"g\", miss = \"perAnalysis\")", engine = "ggplot2")), note, fixed = TRUE)
})

test_that("D17: a partial correlation matrix is not drawn as an ordinary one", {
  source <- "ggstatsplot::ggcorrmat(data = d, cor.vars = c(\"x\", \"y\", \"z\"), partial = TRUE)"
  both <- conv(source)
  expect_match(both$text, "BetterGG::ggcorrmat(", fixed = TRUE)
  expect_false(grepl("utils::combn(", both$text, fixed = TRUE))
  expect_match(paste(messages_of(both), collapse = " "), "partial correlations", fixed = TRUE)
  expect_identical(status_of(conv(source, engine = "ggplot2")), "unsupported")
  # a value only known when the code runs may be TRUE
  expect_identical(status_of(conv(sub("TRUE", "flag", source), engine = "ggplot2")), "unsupported")
  expect_identical(status_of(conv(sub("TRUE", "flag", source), engine = "bettergg")), "converted")
  for (usual in c("", ", partial = FALSE")) {
    code <- code_lines(paste0("ggstatsplot::ggcorrmat(data = d, cor.vars = c(\"x\", \"y\", \"z\"), title = \"Scales\"", usual, ")"))
    expect_match(code, "utils::combn(", fixed = TRUE)
    expect_match(code, "title = \"Scales\"", fixed = TRUE)
  }
})

test_that("D18: a bar or pie source with unequal expected shares gets no test of equal shares", {
  stats <- list(stats = TRUE)
  d <- data.frame(x = rep(c("a", "b"), c(30, 70)), g = rep(c("u", "v"), 50))
  # the source plot tests 30/70 against .3/.7 (p = 1); equal shares would give p < .001
  expect_equal(stats::chisq.test(c(30, 70), p = c(.3, .7))$p.value, 1)
  for (source in c("ggstatsplot::ggpiestats(data = d, x = x, ratio = c(0.3, 0.7))",
    "ggstatsplot::ggbarstats(data = d, x = x, y = g, ratio = c(0.3, 0.7))")) {
    result <- conv(source, engine = "ggplot2", style = stats)
    expect_true("statistics_not_shown" %in% codes_of(result), info = source)
    env <- run_generated(source, d, style = stats)
    expect_false(any(grepl("_test$|_bar_tests$|_subtitle$", ls(env))), info = source)
  }
  # equal shares are the usual test
  env <- run_generated("ggstatsplot::ggpiestats(data = d, x = x, ratio = c(0.5, 0.5))", d, style = stats)
  expect_equal(env$piestats_1_test$p.value[[1]], stats::chisq.test(c(30, 70))$p.value)
})

test_that("D19: the interval level and the titles of a ggstatsplot source reach the ggplot2 figure", {
  stats <- list(stats = TRUE)
  d <- data.frame(x = rep(c("a", "b"), c(30, 70)), g = rep(c("u", "v"), 50))
  env <- run_generated("ggstatsplot::ggpiestats(data = d, x = x, conf.level = 0.99)", d, style = stats)
  expect_equal(env$piestats_1_test$conf.level[[1]], 0.99)
  usual <- run_generated("ggstatsplot::ggpiestats(data = d, x = x)", d, style = stats)
  expect_equal(usual$piestats_1_test$conf.level[[1]], 0.95)
  bars <- run_generated("ggstatsplot::ggbarstats(data = d, x = x, y = g, xlab = \"Group\", legend.title = \"Answer\", title = \"Shares\", conf.level = 0.99)",
    d, style = stats)
  expect_equal(bars$barstats_1_test$conf.level[[1]], 0.99)
  bars <- code_lines("ggstatsplot::ggbarstats(data = d, x = x, y = g, xlab = \"Group\", legend.title = \"Answer\", title = \"Shares\")")
  for (text in c("\"Group\"", "\"Answer\"", "\"Shares\"")) expect_match(bars, text, fixed = TRUE)
  scatter <- code_lines("ggstatsplot::ggscatterstats(data = d, x = v, y = w, type = \"robust\", tr = 0.1)", style = stats)
  expect_match(scatter, "tr = 0.1,", fixed = TRUE)
  coefs <- code_lines("ggstatsplot::ggcoefstats(x = fit, xlab = \"Slope\", ylab = \"Predictor\", title = \"Model\")")
  for (text in c("\"Slope\"", "\"Predictor\"", "\"Model\"")) expect_match(coefs, text, fixed = TRUE)
})

test_that("D20: a computed or empty title does not stop a conversion", {
  sources <- c(
    "ggstatsplot::ggbarstats(data = d, x = x, y = g, title = my_title)",
    "ggstatsplot::ggpiestats(data = d, x = x, legend.title = paste(\"A\", \"B\"))",
    "ggstatsplot::ggbetweenstats(data = d, x = g, y = v, ylab = my_title)",
    "ggstatsplot::ggwithinstats(data = d, x = g, y = v, title = my_title)",
    "ggstatsplot::gghistostats(data = d, x = v, xlab = my_title)",
    "ggstatsplot::ggscatterstats(data = d, x = v, y = w, title = my_title)",
    "ggstatsplot::ggcorrmat(data = d, cor.vars = c(\"v\", \"w\"), title = my_title)",
    "ggstatsplot::ggcoefstats(x = fit, xlab = my_title)")
  for (source in sources) {
    for (engine in c("both", "bettergg")) expect_identical(status_of(conv(source, engine = engine)), "converted", info = paste(engine, source))
    expect_true("label_not_used" %in% codes_of(conv(source, engine = "ggplot2")), info = source)
    # the BetterGG figure is the source call, which keeps the expression
    expect_false("label_not_used" %in% codes_of(conv(source, engine = "bettergg")), info = source)
  }
  empty <- conv("ggstatsplot::ggcoefstats(x = fit, ylab = NULL, title = NULL)", engine = "ggplot2")
  expect_identical(status_of(empty), "converted")
  expect_false("label_not_used" %in% codes_of(empty))
})

test_that("D21: counts and case weights are combined as jamovi combines them", {
  # Checked against jmv 2.8.0: contTables() ignores case weights once it has a counts variable;
  # contTablesPaired() and propTestN() multiply the two.
  d <- data.frame(a = c("p", "q", "p", "q"), b = c("p", "p", "q", "q"), n = c(10, 20, 30, 40))
  attr(d, "jmv-weights") <- c(2, 1, 1, 3)
  cells <- function(code, style = list()) {
    e <- suppressWarnings(run_generated(code, d, style = style))
    as.data.frame(e[[grep("_cells$", ls(e), value = TRUE)[1]]])
  }
  for (stats in c(FALSE, TRUE)) {
    table <- cells("jmv::contTables(data = d, rows = \"a\", cols = \"b\", counts = \"n\")", list(stats = stats))
    expect_equal(table$counts[order(table$b, table$a)], c(10, 20, 30, 40), info = paste("statistics", stats))
  }
  formula <- cells("jmv::contTables(formula = n ~ a:b, data = d)")
  expect_equal(formula$counts[order(formula$b, formula$a)], c(10, 20, 30, 40))
  # a counts argument given by name wins over the left side of the formula
  d$one <- 1
  both <- cells("jmv::contTables(formula = one ~ a:b, data = d, counts = \"n\")")
  expect_equal(both$counts[order(both$b, both$a)], c(10, 20, 30, 40))
  # the statistics are drawn, from the counts alone
  drawn <- suppressWarnings(run_generated("jmv::contTables(data = d, rows = \"a\", cols = \"b\", counts = \"n\")", d, style = list(stats = TRUE)))
  expect_equal(drawn$table_1_test$statistic[[1]], stats::chisq.test(matrix(c(10, 20, 30, 40), 2), correct = FALSE)$statistic[[1]])
  # without counts the case weights are used, and the siblings keep the product
  weights <- cells("jmv::contTables(data = d, rows = \"a\", cols = \"b\")")
  expect_equal(weights$counts[order(weights$b, weights$a)], c(2, 1, 1, 3))
  paired <- cells("jmv::contTablesPaired(data = d, rows = \"a\", cols = \"b\", counts = \"n\")")
  expect_equal(paired$counts[order(paired$b, paired$a)], c(20, 20, 30, 120))
  one <- cells("jmv::propTestN(data = d, var = \"a\", counts = \"n\")")
  expect_equal(one$counts[order(one$a)], c(50, 140))
  codes <- function(code) vapply(convert_code(code, engine = "ggplot2", style = list(stats = TRUE))$diagnostics, `[[`, "", "code")
  expect_false("case_weights" %in% codes("jmv::contTables(data = d, rows = \"a\", cols = \"b\", counts = \"n\")"))
  expect_true("case_weights" %in% codes("jmv::contTables(data = d, rows = \"a\", cols = \"b\")"))
})

test_that("D22: robust errors or another interval in ggcoefstats are not drawn as the ordinary ones", {
  for (extra in c("vcov = \"HC3\"", "ci_method = \"wald\"")) {
    source <- paste0("ggstatsplot::ggcoefstats(x = fit, ", extra, ")")
    both <- conv(source)
    expect_identical(status_of(both), "converted", info = extra)
    expect_match(both$text, "BetterGG::ggcoefstats(", fixed = TRUE)
    expect_true("ggplot2_mapping_unavailable" %in% codes_of(both), info = extra)
    expect_false(grepl("coefstats_1_table", both$text, fixed = TRUE), info = extra)
    expect_identical(status_of(conv(source, engine = "ggplot2")), "unsupported", info = extra)
    expect_identical(status_of(conv(source, engine = "bettergg")), "converted", info = extra)
  }
  usual <- conv("ggstatsplot::ggcoefstats(x = fit, conf.level = 0.9, exclude.intercept = TRUE, sort = \"none\")",
    engine = "ggplot2")
  expect_identical(status_of(usual), "converted")
  expect_match(usual$text, "coefstats_1_table", fixed = TRUE)
  # BetterGG's own arguments do not reach the coefficient table
  own <- conv("BetterGG::ggcoefstats(x = fit, es.ci = FALSE, es.conf.level = 0.95)", engine = "ggplot2")
  expect_identical(status_of(own), "converted")
  # every argument ggcoefstats() names itself still converts
  skip_if_not_installed("ggstatsplot")
  expect_setequal(ggcoefstats_arguments, setdiff(names(formals(ggstatsplot::ggcoefstats)), "..."))
})
