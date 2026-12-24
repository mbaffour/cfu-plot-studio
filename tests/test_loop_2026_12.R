# December 2026 improvement-loop tests (0.4.2). Run from the project root:
#   Rscript tests/test_loop_2026_12.R
#
# One section per finding in LOOP-2026-12.md. Every expected number is worked
# out here from base R or by hand, or taken from another package, never read
# back out of the app. Exits non-zero on failure.

suppressPackageStartupMessages({library(shiny); library(ggplot2); library(dplyr); library(tidyr)})
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style.json"))

fails <- 0
ok <- function(label, cond, detail = "") {
  if (isTRUE(cond)) cat(sprintf("  PASS  %s\n", label))
  else { fails <<- fails + 1; cat(sprintf("  FAIL  %s   %s\n", label, paste(detail, collapse = " "))) }
}
# An error inside a check is a failure of that check, not the end of the run.
check <- function(label, expr, detail = "") {
  r <- tryCatch(isTRUE(expr), error = function(e) { detail <<- conditionMessage(e); FALSE })
  ok(label, r, detail)
}
near <- function(a, b, tol = 1e-9) length(a) == length(b) && all(abs(a - b) < tol)

app_lines <- readLines("app.R", warn = FALSE)
eval(parse(text = paste(app_lines[1:(grep("^ui <- fluidPage", app_lines)[1] - 1)], collapse = "\n")),
     envir = globalenv())
app <- shiny::as.shiny.appobj(source("app.R", local = new.env())$value)

tmp_file <- function(lines, ext = ".csv") { f <- tempfile(fileext = ext); writeLines(lines, f); f }
tmp_csv <- function(d) { f <- tempfile(fileext = ".csv"); write.csv(d, f, row.names = FALSE); f }

# Every setting the page would send on a fresh start.
base_settings <- list(
  table_layout = "auto", csv_format = "auto", lod_mode = "exclude", lod_value = 1, lod_rule = "lod",
  plot_mode = "combined", comparison = "auto", stats_method = "welch", p_adjust = "BH", p_adjust_scope = "global",
  label_kind = "stars", show_ns = TRUE, show_points = TRUE, variation_display = "errorbar",
  bar_color_mode = "group", chart_geom = "bar", y_mode = "log10", error_type = "SD", y_min = 0, y_max = NA,
  show_method_caption = TRUE, show_subtitle = TRUE, hide_subtitle_no_stats = TRUE, show_n_labels = TRUE,
  plot_theme = "classic", bar_orientation = "vertical", legend_position = "top", plot_title = "",
  plot_subtitle = "Stars show BH-adjusted comparisons: ns, * q<0.05, ** q<0.01, *** q<0.001",
  x_label = "Treatment", y_label = "CFU/mL", legend_title = "", treatment_unit = "", time_unit = "min",
  append_treatment_unit = FALSE, append_time_unit = TRUE, size_mode = "total", size_units = "in",
  download_width = 8.2, download_height = 4.8, download_dpi = 150, jitter_seed = 1, canvas_mode = "off",
  font_size = 11, x_angle = 35, ppt_editable = TRUE
)
# Run `code` in the real server with a table uploaded and its columns mapped.
drive <- function(d, mapping, settings, code) {
  code <- substitute(code); caller <- parent.frame()
  f <- if (is.character(d)) d else tmp_csv(d)
  set <- modifyList(base_settings, settings)
  eval(bquote(shiny::testServer(app, {
    session$setInputs(file = list(datapath = .(f), name = "sheet.csv"))
    do.call(session$setInputs, .(set))
    do.call(session$setInputs, .(mapping))
    .dat <- cfu_data()
    session$setInputs(samples = levels(.dat$sample), times = levels(.dat$time_min),
                      single_sample = levels(.dat$sample)[1], single_time = levels(.dat$time_min)[1],
                      control_concentration = levels(.dat$concentration_label)[1])
    .(code)
  })), caller)
}
MAP <- list(col_sample = "Sample", col_conc = "Treatment", col_time = "Time", col_rep = "Replicate",
            col_bio_rep = "__same__", col_cfu = "CFU")
prep <- function(d, bio = "Replicate", ...) {
  prep_cfu_data(d, list(sample = "Sample", concentration = "Treatment", time = "Time", replicate = "Replicate",
                        bio_replicate = bio, cfu = "CFU"), "", "min", FALSE, TRUE, ...)
}
one_line <- function(p) gsub("\\s+", " ", p$labels$caption %||% "")

# ===========================================================================
cat("\n-- CFU-R1-01: the decimal mark is read off the cells --\n")
# ===========================================================================
read_cells <- function(delim, cells, ...) {
  q <- if (delim == ",") paste0('"', cells, '"') else cells
  read_cfu_csv(tmp_file(c(paste("Sample", "CFU", sep = delim), paste(LETTERS[seq_along(cells)], q, sep = delim))), ...)
}
cases <- list(
  list("semicolon, point decimals", ";", c("1.5E+08", "2.5"), c(1.5e8, 2.5)),
  list("semicolon, long point decimals", ";", c("2.5", "1234567.8"), c(2.5, 1234567.8)),
  list("semicolon, comma decimals", ";", c("1,5E+08", "2,5"), c(1.5e8, 2.5)),
  list("tab, comma decimals", "\t", c("1,5E+08", "150,5"), c(1.5e8, 150.5)),
  list("tab, point decimals", "\t", c("1.5E+08", "150.5"), c(1.5e8, 150.5)),
  list("comma, quoted comma decimals", ",", c("1,5E+08", "2,5E+08"), c(1.5e8, 2.5e8)),
  list("comma, quoted thousands", ",", c("1,234,567", "1,234"), c(1234567, 1234)),
  list("semicolon, point thousands", ";", c("1.234.567", "1.234"), c(1234567, 1234)),
  list("both marks, comma last", ";", c("1.234,5", "12"), c(1234.5, 12)),
  list("both marks, point last", ",", c("1,234.5", "12"), c(1234.5, 12)),
  list("three digits with an exponent", ";", c("1.234E+08", "2.500E+07"), c(1.234e8, 2.5e7))
)
for (k in cases) {
  r <- tryCatch(read_cells(k[[2]], k[[3]]), error = function(e) NULL)
  ok(k[[1]], is.numeric(r$CFU) && near(r$CFU / k[[4]], rep(1, length(k[[4]]))), format(r$CFU))
}
r <- read_cells(";", c("1,5E+08", "TNTC", "1.234.567"))
ok("a count column with TNTC in it keeps its comma decimals", near(suppressWarnings(as.numeric(r$CFU))[c(1, 3)], c(1.5e8, 1234567)), r$CFU)
r <- read_cfu_csv(tmp_file(c("Sample;CFU;Dose", "A;1,5E+08;0.5", "B;2,5E+08;0.1")))
ok("each column is read with its own mark", near(r$CFU, c(1.5e8, 2.5e8)) && near(r$Dose, c(.5, .1)))

imp <- import_cfu_file(tmp_file(c("Sample;CFU", "A;1.5E+08", "B;2,5E+08")), "mixed.csv")
ok("a column with both marks is refused in one sentence that shows the cells",
   !imp$ok && grepl("mixes decimal points and decimal commas", imp$message) && grepl("1.5E+08", imp$message, fixed = TRUE) &&
     grepl("2,5E+08", imp$message, fixed = TRUE), imp$message)
imp <- import_cfu_file(tmp_file(c("Sample;CFU", "A;1.5E+08", "B;2.5E+08")), "p.csv")
check("the banner says a semicolon file was read with a decimal point",
      any(grepl("decimal point.*semicolon-separated", import_sentences(imp$info))), import_sentences(imp$info))
check("the manifest record and the bundle README carry the mark",
      identical(import_record(imp$info)$decimal_mark, "point") &&
        any(grepl("Decimal mark: +point", import_record_lines(import_record(imp$info)))))
imp <- import_cfu_file(tmp_file(c("Sample;CFU", "A;1.234", "B;2.345")), "a.csv")
check("a cell that can be read two ways is pointed out", any(grepl("can be read two ways and was read as 1234", import_sentences(imp$info))))
imp <- import_cfu_file(tmp_file(c("Sample,CFU", "A,7.123", "B,6.981")), "l.csv")
check("an ordinary comma file gets no extra sentence", length(import_sentences(imp$info)) == 0 && near(imp$data$CFU, c(7.123, 6.981)))
imp <- import_cfu_file(tmp_file(c("Sample;CFU", "A;1.5E+08", "B;2.5E+08")), "p.csv", csv_format = "semicolon")
check("choosing the semicolon dialect by hand does not bring the tenfold error back", near(imp$data$CFU, c(1.5e8, 2.5e8)))

# ===========================================================================
cat("\n-- CFU-R1-02: bars, error bars and Summary count biological replicates --\n")
# ===========================================================================
# Three cultures, four plates each. The culture means are 7.00, 7.20 and 6.85
# by construction, so the answers are base R on those three numbers.
offs <- c(-.06, -.02, .02, .06); cultures <- c(7, 7.2, 6.85)
plated <- bind_rows(lapply(c(ctl = 0, trt = -2), function(shift) {
  tibble(Culture = rep(1:3, each = 4), Replicate = rep(1:4, 3), log = rep(cultures, each = 4) + rep(offs, 3) + shift)
}), .id = "Treatment") %>% mutate(Sample = "S", Time = 0, CFU = 10^log)
want <- list(mean = mean(cultures), sd = sd(cultures), sem = sd(cultures) / sqrt(3), ci = qt(.975, 2) * sd(cultures) / sqrt(3))
ok("the known answers are the ones in the report", near(c(want$sd, want$sem, want$ci), c(0.1755942, 0.1013794, 0.4362002), 1e-6))
drive(plated, modifyList(MAP, list(col_bio_rep = "Culture")), list(plot_mode = "sample_time", error_type = "95% CI", show_ns = TRUE), {
  s <- current_summary() %>% filter(concentration_label == "ctl")
  ok("the bar is the mean of the culture means", near(s$mean_y, want$mean))
  ok("SD, SEM and the 95% CI are over three cultures",
     near(c(s$sd_y, s$sem_y, s$err_y), c(want$sd, want$sem, want$ci)), c(s$sd_y, s$sem_y, s$err_y))
  ok("n is 3, and the 12 wells are still known", s$n == 3 && s$n_bio == 3 && s$n_wells == 12)
  t <- summary_for_export() %>% filter(concentration_label == "ctl")
  ok("summary.csv says the same", t$n == 3 && t$n_technical_measurements == 12 &&
       near(c(t$mean_log10_cfu, t$sd_log10_cfu, t$sem_log10_cfu), c(want$mean, want$sd, want$sem)))
  cap <- one_line(current_plot())
  ok("the caption keeps the well count", grepl("n = 3 biological replicates per group (12 technical measurements", cap, fixed = TRUE), cap)
  qa <- figure_qa()
  ok("Figure QA quotes the same n", grepl("n = 3 for every group", qa$details[qa$check == "Replicate n on figure"]))
  st <- current_stats()
  bars <- current_summary()
  ok("the drawn difference is the tested difference",
     near(diff(bars$mean_y), st$estimate_log10_difference), c(diff(bars$mean_y), st$estimate_log10_difference))
  ok("every plate is still drawn as a point", nrow(plot_data()) == 24)
})
# 6 + 1 + 1 plates: the over-plated culture used to pull the bar to 7.5.
uneven <- bind_rows(
  tibble(Treatment = "ctl", Culture = c(rep(1, 6), 2, 3), log = c(rep(8, 6), 6, 6)),
  tibble(Treatment = "trt", Culture = 1:3, log = c(6.1, 6, 6.2))
) %>% mutate(Sample = "S", Time = 0, Replicate = row_number(), CFU = 10^log)
drive(uneven, modifyList(MAP, list(col_bio_rep = "Culture")), list(plot_mode = "sample_time"), {
  b <- current_summary()
  ok("unequal plating does not move the bar", near(b$mean_y, c(mean(c(8, 6, 6)), 6.1)), b$mean_y)
  ok("and the bars differ by what the test reports", near(b$mean_y[2] - b$mean_y[1], current_stats()$estimate_log10_difference))
})
# A well that names no culture is in no test, so it is in no bar either.
unl <- plated; unl$Culture[1] <- NA
drive(unl, modifyList(MAP, list(col_bio_rep = "Culture")), list(plot_mode = "sample_time"), {
  ok("an unlabelled well is counted in the caption, not in the bar",
     current_summary()$n_wells[1] == 11 && grepl("1 measurement(s) with no biological replicate label", one_line(current_plot()), fixed = TRUE))
})
one_row <- prep(tibble(Sample = "S", Treatment = rep(c("a", "b"), each = 3), Time = 0, Replicate = rep(1:3, 2), CFU = c(3e7, 5e7, 4e7, 1e5, 3e5, 2e5)))
ok("one row per replicate: figure and table summaries are untouched, to the last bit",
   identical(figure_summary(one_row, "combined", "log10", "SD"), plot_summary(one_row, "combined", "log10", "SD")) &&
     identical(table_summary(one_row), summary_cfu(one_row)))
lodd <- plated; lodd$CFU[1:2] <- 0
drive(lodd, modifyList(MAP, list(col_bio_rep = "Culture")), list(plot_mode = "sample_time", lod_mode = "substitute", lod_value = 100), {
  ok("LOD wells are counted as wells", current_summary()$n_lod_substituted[1] == 2 && summary_for_export()$n_lod_substituted[1] == 2)
})

# ===========================================================================
cat("\n-- CFU-R1-03: every label over its own bar, in its own facet --\n")
# ===========================================================================
set.seed(4)
grid3 <- expand.grid(Replicate = 1:3, Treatment = c("0", "50", "100"), Sample = c("A", "B", "C"), Time = c(0, 120), stringsAsFactors = FALSE)
grid3$CFU <- 10^(8 - (grid3$Time / 120) * c(A = .2, B = 1.5, C = 3)[grid3$Sample] * as.numeric(grid3$Treatment) / 50 + rnorm(nrow(grid3), 0, .1))
text3 <- transform(grid3, Treatment = c("0" = "none", "50" = "ATc - low", "100" = "ATc - high")[Treatment])
gap3 <- grid3[!(grid3$Sample == "B" & grid3$Treatment == "50"), ]     # a missing bar moves its neighbours
fig_in <- modifyList(base_settings, list(comparison = "sample"))
run_tests <- function(dat, cmp, m, ctl) {
  if (is_emmeans_method(m)) run_contrast(dat, cmp, "BH", ctl, "global", emmeans_adjust_for(m))
  else run_groupwise_t_tests(dat, cmp, "BH", "global", ctl, m)
}
problems <- character(0); placed <- 0
for (dn in c("numeric", "text", "gap")) {
  full <- prep(list(numeric = grid3, text = text3, gap = gap3)[[dn]])
  for (pm in c("combined", "sample_both", "sample_time")) {
    dat <- switch(pm, combined = full, sample_both = droplevels(filter(full, sample == "C")),
                  sample_time = droplevels(filter(full, sample == "C", time_min == "120 min")))
    ctl <- levels(dat$concentration_label)[1]
    sm <- plot_summary(dat, pm, "log10", "SD")
    for (cmp in c("sample", "time", "concentration_vs_control")) for (m in c("welch", "wilcoxon", "emmeans", "emmeans_tukey", "emmeans_dunnett")) {
      tag <- paste(dn, pm, cmp, m)
      st <- suppressMessages(run_tests(dat, cmp, m, ctl))
      if (!"p.value" %in% names(st)) next
      an <- tryCatch(annotation_data(st, sm, cmp, pm, "stars", TRUE, "log10"), error = function(e) conditionMessage(e))
      if (is.character(an)) { problems <- c(problems, paste(tag, an)); next }
      testable <- sum(st$pair_rank == 1 & is.finite(st$p.value))
      if (nrow(an) == 0 && testable > 0) { problems <- c(problems, paste(tag, "drew no label")); next }
      if (nrow(an) != testable) problems <- c(problems, paste(tag, nrow(an), "labels for", testable, "tests"))
      if (nrow(an) == 0) next
      placed <- placed + nrow(an)
      where <- paste(if (pm == "combined") an$time_min, round(an$x_pos, 6))
      if (any(duplicated(where))) problems <- c(problems, paste(tag, "overprinted"))
      if (!all(is.finite(an$x_pos)) || !all(is.finite(an$y))) problems <- c(problems, paste(tag, "no position"))
      if (pm == "combined" && !all(as.character(an$time_min) %in% levels(dat$time_min))) problems <- c(problems, paste(tag, "facet not in the data"))
      # Against the bars ggplot actually draws, not the app's own arithmetic.
      if (cmp == "concentration_vs_control" || (cmp == "time" && pm == "combined")) {
        p <- make_cfu_plot(dat, sm, an, pm, "log10", "SD", fig_in)
        b <- suppressWarnings(ggplot_build(p)); bars <- b$data[[1]]
        lay <- b$layout$layout
        lab_panel <- if (pm == "combined") lay$PANEL[match(as.character(an$time_min), as.character(lay$time_min))] else rep(lay$PANEL[1], nrow(an))
        on_bar <- mapply(function(pn, x) any(bars$PANEL == pn & abs((bars$xmin + bars$xmax) / 2 - x) < 1e-6), lab_panel, an$x_pos)
        if (!isTRUE(all(on_bar))) problems <- c(problems, paste(tag, "label is not over a bar"))
        if (nrow(lay) != (if (pm == "combined") 2 else 1)) problems <- c(problems, paste(tag, "extra panel"))
      }
    }
  }
}
ok(sprintf("%d labels over the whole matrix: none missing, overprinted, off its bar or in an invented facet", placed),
   length(problems) == 0 && placed > 100, paste(head(problems, 8), collapse = " | "))

d3 <- prep(text3)
em <- run_contrast(d3, "sample", "BH", "none", "global", "none")
ok("emmeans rows carry the pair they compare, ranked as in the t tests",
   identical(em$contrast[em$pair_rank == 1], rep("A - B", 6)) && all(em$numerator %in% c("A", "B")) && setequal(em$pair_rank, 1:3))
cell_mean <- function(s, tr, tm) mean(d3$log10_cfu[d3$sample == s & d3$concentration_label == tr & d3$time_min == tm])
ok("and numerator minus denominator is the estimate's sign and size",
   near(em$estimate, mapply(function(a, b, tr, tm) cell_mean(a, tr, tm) - cell_mean(b, tr, tm),
                            em$numerator, em$denominator, as.character(em$concentration_label), as.character(em$time_min)), 1e-8))
ed <- run_contrast(prep(grid3), "concentration_vs_control", "BH", "0", "global", "dunnettx")
ok("numeric doses are named as doses in the table", all(ed$contrast %in% c("50 - 0", "100 - 0")), unique(ed$contrast))
ev <- run_contrast(d3, "time", "BH", "none", "global", "none")
ok("time contrasts are earlier minus later, as in the t tests",
   all(ev$contrast == "0 min - 120 min") && near(ev$estimate, mapply(function(s, tr) cell_mean(s, tr, "0 min") - cell_mean(s, tr, "120 min"),
                                                                  as.character(ev$sample), as.character(ev$concentration_label)), 1e-8))
# Each label stands on the bar it belongs to, not on the tallest one nearby.
vs <- run_groupwise_t_tests(d3, "concentration_vs_control", "BH", "global", "none", "welch")
sm <- plot_summary(d3, "combined", "log10", "SD"); an <- annotation_data(vs, sm, "concentration_vs_control", "combined", "stars", TRUE, "log10")
top <- mapply(function(s, tr, tm) sm$ymax[sm$sample == s & sm$concentration_label == tr & sm$time_min == tm], an$sample, as.character(an$concentration_label), an$time_min)
ok("a label's height comes from its own bar", near(an$y, unname(top) + 0.45))
drive(text3, MAP, list(comparison = "concentration_all"), {
  ok("all treatment pairs: the caption says none is marked", grepl("no treatment pair is marked on the plot", one_line(current_plot()), fixed = TRUE))
})
drive(text3, MAP, list(comparison = "time"), {
  ok("time in the faceted figure: the caption says what each label compares",
     grepl("each label sits over the 120 min bar and compares it with the same sample and treatment at 0 min", one_line(current_plot()), fixed = TRUE))
})

# ===========================================================================
cat("\n-- CFU-R1-04: the caption and subtitle name the test that ran --\n")
# ===========================================================================
cap_sub <- NULL
grab <- quote({ p <- current_plot(); cap_sub <<- list(cap = one_line(p), sub = p$labels$subtitle) })
eval(bquote(drive(text3, MAP, list(), .(grab))))
ok("defaults: Welch, BH and the usual subtitle", grepl("Welch t-test on log10(CFU); Benjamini-Hochberg FDR correction", cap_sub$cap, fixed = TRUE) &&
     identical(cap_sub$sub, base_settings$plot_subtitle), unlist(cap_sub))
eval(bquote(drive(text3, MAP, list(stats_method = "emmeans_dunnett", p_adjust = "holm"), .(grab))))
ok("Dunnett on a sample comparison is reported as what ran", !grepl("Dunnett", cap_sub$cap) && grepl("Holm correction", cap_sub$cap) &&
     grepl("Holm-adjusted", cap_sub$sub), unlist(cap_sub))
eval(bquote(drive(text3, MAP, list(p_adjust = "none"), .(grab))))
ok("no correction: the subtitle does not claim BH", grepl("uncorrected.*p<0.05", cap_sub$sub) && !grepl("BH", cap_sub$sub), cap_sub$sub)
eval(bquote(drive(text3, MAP, list(stats_method = "emmeans_tukey"), .(grab))))
ok("Tukey: caption and subtitle agree", grepl("Tukey HSD", cap_sub$cap) && grepl("Tukey HSD", cap_sub$sub), unlist(cap_sub))
eval(bquote(drive(text3, MAP, list(p_adjust = "none", plot_subtitle = "My own words, BH-adjusted"), .(grab))))
ok("text the user typed is left alone", identical(cap_sub$sub, "My own words, BH-adjusted"))
eval(bquote(drive(text3[text3$Sample == "A", ], MAP, list(), .(grab))))
ok("one sample: no test is claimed", !grepl("t-test", cap_sub$cap) && grepl("no statistical test could be run", cap_sub$cap) && is.null(cap_sub$sub), unlist(cap_sub))
eval(bquote(drive(text3, MAP, list(plot_mode = "survival", stats_method = "emmeans_tukey", comparison = "sample",
                                   surv_baseline = "0 min", surv_readout = "120 min", surv_scale = "log10", surv_match_replicates = FALSE), {
  .(grab)
  ok("the manifest records the test that ran", identical(manifest_payload()$statistics_run$stats_method, "welch"))
  ok("the ANOVA note no longer claims a Tukey family", !grepl("Tukey", current_anova()$pairwise_family[1]))
  script <- tempfile(fileext = ".R"); writeLines(reproducible_script(), script)
  env <- new.env(); old <- setwd(tempdir()); on.exit(setwd(old), add = TRUE)
  suppressWarnings(source(script, local = env)); setwd(old)
  ok("recreate_figure.R writes the same caption and subtitle",
     identical(env$p$labels$caption, current_plot()$labels$caption) && identical(env$p$labels$subtitle, current_plot()$labels$subtitle))
})))
ok("survival with Tukey chosen: the caption says Welch on the survival ratio",
   grepl("Welch t-test on the log10 survival ratio; Benjamini-Hochberg", cap_sub$cap, fixed = TRUE) && !grepl("Tukey|emmeans", cap_sub$cap), cap_sub$cap)
eval(bquote(drive(text3, MAP, list(error_type = "IQR"), .(grab))))
ok("IQR: the caption calls the drawn centre a mean", grepl("centres show the mean", cap_sub$cap, ignore.case = TRUE) && !grepl("median", cap_sub$cap), cap_sub$cap)
zero <- text3; zero$CFU[1] <- 0
eval(bquote(drive(zero, MAP, list(lod_mode = "substitute", lod_value = 100, lod_rule = "half"), .(grab))))
ok("LOD/2: the caption does not say the well sits at the LOD", grepl("set to half of it", cap_sub$cap), cap_sub$cap)

# ===========================================================================
cat("\n-- CFU-R1-06: 'All treatment pairs' with a strain that has one treatment --\n")
# ===========================================================================
part <- text3[text3$Sample == "A" | text3$Treatment == "none", ]
r <- tryCatch(run_groupwise_t_tests(prep(part), "concentration_all", "BH", "global", "none", "welch"), error = function(e) conditionMessage(e))
ok("the strains that can be tested are", is.data.frame(r) && nrow(r) == 6 && all(r$sample == "A"), if (is.character(r)) r)
alone <- text3[(text3$Sample == "A" & text3$Treatment == "none") | (text3$Sample == "B" & text3$Treatment != "none" & text3$Treatment != "ATc - low"), ]
r <- tryCatch(run_groupwise_t_tests(prep(alone), "concentration_all", "BH", "global", "none", "welch"), error = function(e) list(message = conditionMessage(e)))
ok("nothing to pair at all is a sentence, not an error", grepl("no treatment pair to test", r$message[1]), r$message[1])

# ===========================================================================
cat("\n-- CFU-R1-05: the time unit in the column header --\n")
# ===========================================================================
heads <- list("Time (h)" = "h", "Time_h" = "h", "Hours" = "h", "Time [min]" = "min", "Minutes" = "min", "Timepoint (days)" = "d",
              "TimeHours" = "h", "Time" = NULL, "Times" = NULL, "Timepoint" = NULL, "Strain" = NULL)
got <- lapply(names(heads), time_header_unit)
ok("units are read from the headers that name one, and only from those", identical(got, unname(heads)), names(heads)[!mapply(identical, got, unname(heads))])
timed <- function(head) { d <- grid3[grid3$Sample != "C", ]; d$Time <- d$Time / 5; names(d)[names(d) == "Time"] <- head; d }
drive(timed("Time (h)"), modifyList(MAP, list(col_time = "Time (h)")), list(), {
  ok("'Time (h)' is labelled in h", identical(levels(cfu_data()$time_min), c("0 h", "24 h")), levels(cfu_data()$time_min))
  ok("and the banner says so", any(grepl("labelled in h, read from the header 'Time (h)'", import_notes()$text, fixed = TRUE)), import_notes()$text)
  session$setInputs(time_unit = "h")
  ok("still h once the box shows it", identical(levels(cfu_data()$time_min), c("0 h", "24 h")))
  session$setInputs(time_unit = "hours")
  ok("a unit typed afterwards wins", identical(levels(cfu_data()$time_min), c("0 hours", "24 hours")))
  session$setInputs(time_unit = "min")
  ok("even one that contradicts the header, with a note", identical(levels(cfu_data()$time_min), c("0 min", "24 min")) &&
       any(grepl("Check the time unit", import_notes()$text)), import_notes()$text)
})
drive(timed("Time (h)"), modifyList(MAP, list(col_time = "Time (h)")), list(time_unit = "days"), {
  ok("a unit typed before the upload is never overridden", identical(levels(cfu_data()$time_min), c("0 days", "24 days")))
})
drive(timed("Time"), MAP, list(), {
  ok("a header with no unit keeps min and says it was assumed", identical(levels(cfu_data()$time_min)[2], "24 min") &&
       any(grepl("names no unit; times are labelled in min", import_notes()$text)))
})

# ===========================================================================
cat("\n-- CFU-R1-07: one picker per strain, whatever its punctuation --\n")
# ===========================================================================
clash <- c("MG1655+", "MG1655-", "MG1655 ", "MG1655.", "WT", "\u0394lacZ", "\u0394lacY")
for (f in c("sample_colour_input_id", "time_colour_input_id", "bar_color_input_id")) {
  ids <- get(f)(clash)
  ok(paste(f, "gives every name its own valid id"), !any(duplicated(ids)) && all(make.names(ids) == ids), ids)
}
ok("a plain name keeps the id it had", identical(sample_colour_input_id("WT"), "samplecol_WT"))
pm <- grid3; pm$Sample <- c(A = "MG1655+", B = "MG1655-", C = "WT")[pm$Sample]
drive(pm, MAP, list(), {
  do.call(session$setInputs, setNames(list("#123456"), sample_colour_input_id("MG1655-")))
  m <- key_mapping()$values
  ok("recolouring MG1655- recolours MG1655- in the figure and its key",
     toupper(m[["MG1655-"]]) == "#123456" && toupper(m[["MG1655+"]]) != "#123456" && grepl("MG1655- \\(", legend_text()))
})

# ===========================================================================
cat("\n-- CFU-R1-09: JSON that is not a preset --\n")
# ===========================================================================
json <- function(txt) jsonlite::read_json(tmp_file(txt, ".json"), simplifyVector = TRUE)
for (txt in c("[1,2,3]", "42", "{}", '"text"', '{"settings":[1]}', '{"settings":3}', '[{"a":1}]', '{"other":1}'))
  check(paste(txt, "is refused"), is.null(settings_from_json(json(txt))))
check("a preset, and a bare settings object, are accepted",
      identical(settings_from_json(json('{"settings":{"font_size":12}}'))$font_size, 12L) && identical(settings_from_json(json('{"font_size":12}'))$font_size, 12L))
drive(grid3, MAP, list(), {
  for (txt in c("[1,2,3]", "42")) session$setInputs(preset_file = list(datapath = tmp_file(txt, ".json"), name = "x.json"))
  ok("loading one leaves the session and the figure alone", inherits(current_plot(), "ggplot") && is.null(last_applied_settings()))
})
Sys.setenv(CFU_PAPER_STYLE = tmp_file("[1,2,3]", ".json"))
r <- tryCatch({ shiny::testServer(app, { session$flushReact(); session$elapse(10); bad_status <<- paper_style_status() }); TRUE }, error = function(e) conditionMessage(e))
ok("a damaged paper style no longer stops the app at start", isTRUE(r) && grepl("damaged", bad_status), c(r, bad_status))
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style.json"))

cat(sprintf("\n%s\n", if (fails == 0) "ALL LOOP 2026-12 TESTS PASSED" else sprintf("%d LOOP 2026-12 TEST(S) FAILED", fails)))
if (fails > 0) quit(status = 1)
