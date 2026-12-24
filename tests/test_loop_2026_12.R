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
cat("\n-- CFU-R1-08 / CFU-R1-11: rebuilt controls keep the choice in force --\n")
# ===========================================================================
picked <- function(html, id) {
  doc <- xml2::read_html(as.character(html))
  node <- xml2::xml_find_first(doc, sprintf("//select[@id='%s']", id))
  if (inherits(node, "xml_missing")) xml2::xml_attr(xml2::xml_find_first(doc, sprintf("//input[@id='%s']", id)), "value")
  else xml2::xml_attr(xml2::xml_find_all(node, ".//option[@selected]"), "value")
}
drive(grid3, MAP, list(), {
  output$filter_ui
  session$setInputs(samples = c("A", "C"), times = "120 min")
  session$setInputs(time_unit = "h")
  h <- output$filter_ui$html
  ok("typing a unit keeps the sample and timepoint selection", identical(picked(h, "samples"), c("A", "C")) && identical(picked(h, "times"), "120 h"),
     c(picked(h, "samples"), picked(h, "times")))
  session$setInputs(times = "120 h", plot_mode = "survival")
  ok("so does changing the plot mode", identical(picked(output$filter_ui$html, "samples"), c("A", "C")))
  session$setInputs(plot_mode = "combined", y_max = 12)
  session$setInputs(plot_mode = "sample_both")
  ok("the y limits stay when the axis is the same", identical(picked(output$axis_limit_ui$html, "y_max"), "12"))
  session$setInputs(y_mode = "raw_log_axis")
  ok("and are not carried to an axis in other units", !identical(picked(output$axis_limit_ui$html, "y_max"), "12"))
  session$setInputs(y_mode = "log10", plot_mode = "combined", samples = levels(cfu_data()$sample))
  d4 <- grid3; d4$Sample[d4$Sample == "C"] <- "D"
  session$setInputs(file = list(datapath = tmp_csv(d4), name = "other.csv"))
  ok("a new file starts with everything selected", identical(picked(output$filter_ui$html, "samples"), c("A", "B", "D")))
})
ok("a selection of everything stays everything when a level appears",
   identical(kept_choice(c("A", "B"), c("B", "A"), c("A", "B", "C"), "x", TRUE), c("A", "B", "C")))
survival_preset <- tempfile(fileext = ".json")
jsonlite::write_json(list(settings = list(plot_mode = "survival", surv_scale = "percent", surv_baseline = "30 min", surv_readout = "120 min",
                                          surv_match_replicates = TRUE, y_min = -4, y_max = 1)), survival_preset, auto_unbox = TRUE)
three_times <- bind_rows(grid3, transform(grid3[grid3$Time == 0, ], Time = 30))
drive(three_times, MAP, list(), {
  output$filter_ui; output$axis_limit_ui
  session$setInputs(preset_file = list(datapath = survival_preset, name = "p.json"))
  session$setInputs(plot_mode = "survival")
  f <- output$filter_ui$html; a <- output$axis_limit_ui$html
  ok("a survival preset reaches the rebuilt controls: baseline, scale, limits",
     identical(picked(f, "surv_baseline"), "30 min") && identical(picked(a, "surv_scale"), "percent") &&
       identical(c(picked(a, "y_min"), picked(a, "y_max")), c("-4", "1")), c(picked(f, "surv_baseline"), picked(a, "surv_scale"), picked(a, "y_min")))
  ok("and replicate matching, which moves the p values", grepl('id="surv_match_replicates"[^>]*checked', f))
  session$setInputs(surv_baseline = "30 min", surv_readout = "120 min", surv_scale = "percent", surv_match_replicates = TRUE)
  z <- output$download_all; ex <- tempfile(); dir.create(ex); utils::unzip(z, exdir = ex)
  pre <- jsonlite::read_json(file.path(ex, "plot_preset.json"))$settings
  ok("the bundle's preset carries the colours by name", all(c("sample_palette", "time_palette") %in% names(pre)) && setequal(names(pre$sample_palette), c("A", "B", "C")))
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

# ===========================================================================
cat("\n-- CFU-R1-12: the colour registry holds the user's names only --\n")
# ===========================================================================
f3 <- tmp_csv(grid3)
shiny::testServer(app, {
  do.call(session$setInputs, base_settings)
  session$setInputs(col_sample = "Group", col_conc = "Treatment", col_time = "Timepoint", col_rep = "Replicate", col_bio_rep = "__same__", col_cfu = "CFU")
  ok("the demo colours its strains blue and vermillion", identical(unname(colour_registry()$samples), okabe_ito[1:2]))
  session$setInputs(file = list(datapath = f3, name = "g.csv")); do.call(session$setInputs, MAP)
  reg <- colour_registry()
  ok("the first uploaded strain is blue, and the demo's names are gone", identical(names(reg$samples), c("A", "B", "C")) && identical(unname(reg$samples), okabe_ito[1:3]), names(reg$samples))
  before <- unname(reg$times)
  for (u in c("h", "ho", "hou", "hour", "hours")) session$setInputs(time_unit = u)
  reg <- colour_registry()
  ok("typing a unit letter by letter leaves two timepoints, in their own colours", identical(names(reg$times), c("0 hours", "120 hours")) && identical(unname(reg$times), before), names(reg$times))
})

# ===========================================================================
cat("\n-- CFU-R1-13: a click lands where it was made --\n")
# ===========================================================================
click <- function(x, y, left) list(coords_img = list(x = x, y = y), range = list(left = left, right = left + 200, top = 50, bottom = 350))
at <- click_in_panels(click(720, 125, 520), panel = 3, n_panels = 3, gap = 10)     # panels at 100, 310, 520; right edge 720
ok("the right edge of the last of three panels is 1, not 0.5", near(c(at$x, at$y), c(1, 0.75)))
at <- click_in_panels(click(410, 350, 310), panel = 2, n_panels = 3, gap = 10)
ok("the middle of the middle panel is 0.5", near(c(at$x, at$y), c(0.5, 0)))
ok("one panel works as before", near(unlist(click_in_panels(click(200, 200, 100))), c(0.5, 0.5)))

# ===========================================================================
cat("\n-- CFU-R1-14: emmeans results carry an interval and n --\n")
# ===========================================================================
set.seed(9)
one_way <- tibble(Sample = "S", Time = 0, Treatment = rep(c("a", "b", "c"), c(4, 3, 5)), Replicate = 1:12, CFU = 10^(rep(c(8, 7, 5), c(4, 3, 5)) + rnorm(12, 0, .15)))
ow <- prep(one_way)
tk <- run_contrast(ow, "concentration_all", "BH", "a", "global", "tukey")
ref <- TukeyHSD(aov(log10_cfu ~ concentration_label, ow))$concentration_label     # b-a, c-a, c-b
ok("Tukey intervals and p values equal base R's TukeyHSD", near(tk$estimate, -unname(ref[, "diff"]), 1e-8) &&
     near(tk$conf.low, -unname(ref[, "upr"]), 1e-4) && near(tk$conf.high, -unname(ref[, "lwr"]), 1e-4) && near(tk$p.value, unname(ref[, "p adj"]), 1e-4))
ok("each side's n is there", identical(tk$n_a, c(4L, 4L, 3L)) && identical(tk$n_b, c(3L, 5L, 5L)))
ok("the fold-change interval is the same one back-transformed", near(tk$fold_change_low / 10^tk$conf.low, rep(1, 3)) && all(grepl("simultaneous", tk$interval)))
plain <- run_contrast(ow, "concentration_all", "BH", "a", "global", "none")
fit <- lm(log10_cfu ~ concentration_label, ow); s <- sigma(fit)
ok("unadjusted intervals equal the pooled-variance formula",
   near(plain$conf.high - plain$estimate, qt(.975, 9) * s * sqrt(1 / c(4, 4, 3) + 1 / c(3, 5, 5)), 1e-8) && all(grepl("one comparison at a time", plain$interval)))
dn <- run_contrast(ow, "concentration_vs_control", "BH", "a", "global", "dunnettx")
ok("Dunnett intervals agree with their own p values", all((dn$conf.low > 0 | dn$conf.high < 0) == (dn$p.value < 0.05)) && all(dn$n_b == 4L))

# ===========================================================================
cat("\n-- CFU-R1-15: an empty selection says what to do --\n")
# ===========================================================================
drive(grid3, MAP, list(), {
  session$setInputs(samples = NULL)
  r <- tryCatch(current_plot(), error = function(e) conditionMessage(e))
  ok("no sample", identical(r, "Choose at least one sample."), r)
  session$setInputs(samples = "A", times = NULL)
  r <- tryCatch(current_plot(), error = function(e) conditionMessage(e))
  ok("no timepoint", identical(r, "Choose at least one timepoint."), r)
})

# ===========================================================================
cat("\n-- CFU-R1-16: PowerPoint keeps the figure's size --\n")
# ===========================================================================
sl <- list(width = 10, height = 7.5)
ok("8.2 x 4.8 in goes on at 8.2 x 4.8, centred", identical(lapply(slide_placement(8.2, 4.8, sl), round, 6), list(left = .9, top = 1.35, width = 8.2, height = 4.8, scale = 1)))
big <- slide_placement(20, 10, sl)
ok("a larger figure is scaled in proportion", near(c(big$width, big$height), c(10, 5)) && near(big$scale, .5))
if (requireNamespace("officer", quietly = TRUE)) drive(grid3, MAP, list(), {
  ex <- tempfile(); dir.create(ex); utils::unzip(output$download_pptx, exdir = ex)
  xml <- paste(readLines(file.path(ex, "ppt/slides/slide1.xml"), warn = FALSE), collapse = "")
  ok("the slide XML says so", grepl('<a:off x="822960" y="1234440"/><a:ext cx="7498080" cy="4389120"/>', gsub("\\s*(<a:(ext|off))", "\\1", xml), fixed = TRUE))
})

# ===========================================================================
cat("\n-- CFU-R1-20: Dunn's test --\n")
# ===========================================================================
# Reference values: rstatix 1.1.0, dunn_test(v ~ g, p.adjust.method = "none").
dunn <- tibble(g = rep(c("ctl", "low", "mid", "high"), c(4, 3, 4, 3)), v = c(8, 7.9, 8.1, 8, 7.2, 7.4, 7.2, 6.1, 6.3, 6, 6.2, 4, 4.5, 4))
dd <- prep(tibble(Sample = "S", Time = 0, Treatment = dunn$g, Replicate = 1:14, CFU = 10^dunn$v))
dt <- run_groupwise_t_tests(dd, "concentration_all", "none", "global", "ctl", "dunn")
ref <- list("ctl - low" = c(1.099074429586, 0.271735602257), "ctl - mid" = c(2.374272128799, 0.0175835858811), "ctl - high" = c(3.297223288758, 0.000976458387675),
            "low - mid" = c(1.099074429586, 0.271735602257), "low - high" = c(2.056179979038, 0.0397651713453), "mid - high" = c(1.099074429586, 0.271735602257))
ok("z and p equal rstatix's, ties included", setequal(dt$contrast, names(ref)) &&
     near(dt$statistic, vapply(ref[dt$contrast], `[`, 0, 1), 1e-9) && near(dt$p.value, vapply(ref[dt$contrast], `[`, 0, 2), 1e-9))
vs <- run_groupwise_t_tests(dd, "concentration_vs_control", "holm", "global", "ctl", "dunn")
ok("against the control the ranks are still pooled over every group", near(sort(vs$p.value), sort(c(0.271735602257, 0.0175835858811, 0.000976458387675)), 1e-9) &&
     near(vs$q.value, p.adjust(vs$p.value, "holm")))
ok("the omnibus beside it is Kruskal-Wallis", near(run_anova(dd, "dunn")$statistic, signif(unname(kruskal.test(v ~ g, dunn)$statistic), 4)))
eval(bquote(drive(text3, MAP, list(stats_method = "dunn", comparison = "concentration_vs_control"), .(grab))))
ok("and the caption names it", grepl("Dunn's test (normal approximation) on log10(CFU); Benjamini-Hochberg", cap_sub$cap, fixed = TRUE), cap_sub$cap)

# ===========================================================================
cat("\n-- CFU-R1-22, 23, 24: counts below the LOD, tick labels, alt text --\n")
# ===========================================================================
low <- grid3[grid3$Sample == "A", ]; low$CFU[1:3] <- c(20, 100, 0)
drive(low, MAP, list(lod_mode = "substitute", lod_value = 100), {
  qa <- figure_qa(); row <- qa[qa$check == "Counts below the limit of detection", ]
  ok("a counted 20 under an LOD of 100 is pointed out, once", nrow(row) == 1 && row$status == "Review" && grepl("^1 well has a count above zero but below", row$details), row$details)
  ok("and left as counted", 20 %in% cfu_data()$cfu)
})
drive(low, MAP, list(), ok("with no LOD set there is nothing to point out", !"Counts below the limit of detection" %in% figure_qa()$check))
ok("half-log ticks read 0.316x and 31.6%", identical(survival_scale_labeller("fold")(c(-.5, 0, 1)), c("0.316x", "1x", "10x")) &&
     identical(survival_scale_labeller("percent")(c(-.5, 0, -3)), c("31.6%", "100%", "0.1%")))
drive(grid3, MAP, list(plot_title = "Phage kill"), ok("the preview's alt text names the figure and its groups",
     grepl("Phage kill", output$cfu_plot$alt) && grepl("A (blue", output$cfu_plot$alt, fixed = TRUE), output$cfu_plot$alt))

# ===========================================================================
cat("\n-- CFU-R1-10, 17, 18: the page and the launcher --\n")
# ===========================================================================
page_env <- new.env(); invisible(source("app.R", local = page_env))
page <- as.character(htmltools::renderTags(page_env$ui)$html)
ok("the sidebar is in collapsible sections with the data open", lengths(regmatches(page, gregexpr("<details", page))) >= 10 && grepl("<details class=\"side-section\" open", page))
ok("no menu names the timepoints of one experiment", !grepl("0 min vs 120 min", page, fixed = TRUE) && grepl("Between timepoints", page, fixed = TRUE))
launcher <- paste(readLines("run_app.R", warn = FALSE), collapse = "\n")
ok("svglite, car and systemfonts are listed", grepl('"svglite"', launcher) && grepl("car +=", launcher) && grepl("systemfonts +=", launcher))

# ===========================================================================
cat("\n-- CFU-R1-01, 02, 03, 04, 08: checks added after the outside read --\n")
# ===========================================================================
# A wide decimal-comma sheet with repeated sample headers, one column holding TNTC.
wide <- import_cfu_file(tmp_file(c("Time (min);EV;EV;mut75;mut75", "0;1,5E+08;2,5E+08;1,2E+08;TNTC", "60;4,1E+08;3.900.000;3,5E+05;2,9E+05")), "wide.csv")
long <- wide$data; long$CFU <- suppressWarnings(as.numeric(long$CFU))
ok("repeated headers: every cell of every column is read with its own mark",
   near(sort(long$CFU[long$Sample == "EV"]) / sort(c(1.5e8, 2.5e8, 4.1e8, 3.9e6)), rep(1, 4)) &&
     near(sort(long$CFU[long$Sample == "mut75"]) / sort(c(1.2e8, 3.5e5, 2.9e5)), rep(1, 3)), long$CFU)
# Dunnett against a control in the middle of the dose order.
for (adj in c("dunnettx", "none")) {
  mid <- run_contrast(prep(grid3), "concentration_vs_control", "BH", "50", "global", adj)
  g <- prep(grid3); cm <- function(s, tr, tm) mean(g$log10_cfu[g$sample == s & g$concentration_label == tr & g$time_min == tm])
  ok(paste("a control that is not the first level keeps sign and size,", adj),
     all(mid$denominator == "50") && setequal(mid$numerator, c("0", "100")) &&
       near(mid$estimate, mapply(function(s, tr, tm) cm(s, tr, tm) - cm(s, "50", tm), as.character(mid$sample), mid$numerator, as.character(mid$time_min)), 1e-8))
}
blank <- tibble(Sample = "S", Treatment = rep(c("a", "b"), c(4, 3)), Time = 0, Replicate = c("1", "2", "3", "", "1", "2", "3"),
                CFU = 10^c(8, 8.2, 8.1, 6, 5, 5.1, 5.2))
drive(blank, MAP, list(plot_mode = "sample_time"), {
  ok("a row with a blank replicate label is out of the bar, as it is out of the test",
     near(current_summary()$mean_y[1], 8.1) && near(current_stats()$estimate_log10_difference, -3) && current_summary()$n[1] == 3)
})
surv <- list(plot_mode = "survival", comparison = "sample", surv_baseline = "0 min", surv_readout = "120 min", surv_scale = "log10", surv_match_replicates = TRUE)
eval(bquote(drive(text3, MAP, surv, .(grab))))
ok("matched replicates: the caption names a paired t-test", grepl("paired t-test on the log10 survival ratio; Benjamini", cap_sub$cap, fixed = TRUE) && !grepl("Welch", cap_sub$cap), cap_sub$cap)
# Matching replicates across strains is a claim about one experiment. A preset
# carries it; a paper style, or the next file, must not.
matched <- function(html) grepl('id="surv_match_replicates"[^>]*checked', html)
match_json <- tmp_file('{"settings":{"surv_match_replicates":true,"font_size":12}}', ".json")
Sys.setenv(CFU_PAPER_STYLE = match_json)
drive(text3, MAP, list(), {
  session$flushReact(); applied <- last_applied_settings()
  session$setInputs(plot_mode = "survival")
  ok("a paper style is applied without ticking replicate matching", identical(applied$font_size, 12L) && is.null(applied$surv_match_replicates) && !matched(output$filter_ui$html))
})
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style.json"))
drive(text3, MAP, list(), {
  session$setInputs(preset_file = list(datapath = match_json, name = "p.json"))
  session$setInputs(file = list(datapath = tmp_csv(transform(text3, Sample = paste0(Sample, "x"))), name = "next.csv"))
  session$setInputs(plot_mode = "survival")
  ok("nor does a preset loaded for the previous file tick it for the next", !matched(output$filter_ui$html))
})

# ===========================================================================
cat("\n-- CFU-V1-03: a unit the app read itself is not saved as a style --\n")
# ===========================================================================
style_file <- tempfile(fileext = ".json")
style_unit <- function() jsonlite::read_json(style_file)$settings$time_unit
Sys.setenv(CFU_PAPER_STYLE = style_file)
drive(timed("Time (h)"), modifyList(MAP, list(col_time = "Time (h)")), list(), {
  # The page answers updateTextInput() by sending the box back; testServer has no page.
  session$setInputs(time_unit = "h")
  session$setInputs(paper_style_save = 1)
  ok("h read from 'Time (h)' is not in the paper style", file.exists(style_file) && is.null(style_unit()), style_unit())
  ok("nor in a preset", is.null(jsonlite::read_json(output$download_preset)$settings$time_unit))
  ex <- tempfile(); dir.create(ex); utils::unzip(output$download_all, exdir = ex)
  ok("nor in the bundle's preset", is.null(jsonlite::read_json(file.path(ex, "plot_preset.json"))$settings$time_unit))
  ok("the manifest still records it", identical(jsonlite::read_json(file.path(ex, "analysis_manifest.json"))$settings$time_unit, "h"))
})
# The next session, with that style in force and a file in minutes, then one with no unit.
for (k in list(c("Time (min)", "0 min", "24 min"), c("Time", "0 min", "24 min"), c("Time (h)", "0 h", "24 h"))) {
  drive(timed(k[1]), modifyList(MAP, list(col_time = k[1])), list(), {
    session$flushReact()
    u <- last_applied_settings()$time_unit
    if (!is.null(u)) session$setInputs(time_unit = u)      # what the page would send back
    ok(paste0("the next file, headed '", k[1], "', is labelled ", k[3]), identical(levels(cfu_data()$time_min), k[-1]), levels(cfu_data()$time_min))
  })
}
unlink(style_file)
drive(timed("Time"), modifyList(MAP, list(col_time = "Time")), list(), {
  session$setInputs(time_unit = "days", paper_style_save = 1)
  ok("a unit the user typed is still saved", identical(style_unit(), "days"), style_unit())
})
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style.json"))

# ===========================================================================
cat("\n-- CFU-V1-01: Tukey is not named where Sidak ran --\n")
# ===========================================================================
vs <- suppressMessages(run_contrast(ow, "concentration_vs_control", "BH", "a", "global", "tukey"))
raw_p <- run_contrast(ow, "concentration_vs_control", "none", "a", "global", "none")$p.value
ok("against a control the p values are Sidak's, 1-(1-p)^2, as before", near(vs$p.value, 1 - (1 - raw_p)^2, 1e-9), vs$p.value)
ok("the test column names Sidak and a note says why",
   all(grepl("Sidak", vs$test) & !grepl("Tukey", vs$test) & grepl("Tukey HSD covers all pairs", vs$message)) && all(vs$emmeans_adjust == "sidak"), c(vs$test, vs$message))
all_pairs <- run_contrast(ow, "concentration_all", "BH", "a", "global", "tukey")
ok("all pairs are still Tukey's, and called so", near(sort(all_pairs$p.value), sort(unname(ref_tukey <- TukeyHSD(aov(log10_cfu ~ concentration_label, ow))$concentration_label[, "p adj"])), 1e-4) &&
     all(grepl("Tukey HSD", all_pairs$test)) && all(is.na(all_pairs$message)))
two <- droplevels(filter(ow, concentration_label != "c"))
one_pair <- suppressMessages(run_contrast(two, "concentration_vs_control", "BH", "a", "global", "tukey"))
ok("one treatment and a control: no family to adjust, so p equals TukeyHSD's",
   near(one_pair$p.value, unname(TukeyHSD(aov(log10_cfu ~ concentration_label, two))$concentration_label[, "p adj"]), 1e-6))
gone <- run_contrast(ow, "concentration_vs_control", "BH", "zzz", "global", "tukey")
ok("a control that is not in the data is still said in a sentence", identical(gone$message, "The selected control treatment is not present in the data."), names(gone))
rel <- NULL
eval(bquote(drive(text3, MAP, list(stats_method = "emmeans_tukey", comparison = "concentration_vs_control"),
                  { .(grab); rel <<- list(current_anova()$pairwise_family[1], reproducible_script(), manifest_payload()$statistics_run) })))
ok("the manifest names Sidak as the test that ran", identical(rel[[3]]$stats_method, "emmeans_sidak"), unlist(rel[[3]]))
ok("caption, subtitle and the ANOVA note say Sidak", grepl("Sidak", cap_sub$cap) && grepl("Stars show Sidak-adjusted comparisons: ns, * p<0.05", cap_sub$sub, fixed = TRUE) &&
     grepl("reports Sidak-adjusted contrasts", rel[[1]]) && !any(grepl("Tukey", unlist(cap_sub))), c(unlist(cap_sub), rel[[1]]))
ok("and so does the figure the exported script draws", {
  dir <- tempfile(); dir.create(dir); writeLines(c(rel[[2]], "writeLines(c(p$labels$caption, p$labels$subtitle), 'labels.txt')"), file.path(dir, "f.R"))
  old <- setwd(dir); system2(file.path(R.home("bin"), "Rscript"), "f.R", stdout = FALSE, stderr = FALSE); setwd(old)
  got <- if (file.exists(file.path(dir, "labels.txt"))) paste(readLines(file.path(dir, "labels.txt")), collapse = " ") else ""
  grepl("Sidak", got) && !grepl("Tukey", got)
})

# ===========================================================================
cat("\n-- CFU-V1-06: Dunn's test needs three groups --\n")
# ===========================================================================
six <- c(7, 7.2, 6.85, 6.6, 6.8, 6.45)
two_groups <- function(v) prep(tibble(Sample = "A", Time = 0, Treatment = rep(c("ctl", "trt"), each = 3), Replicate = rep(1:3, 2), CFU = 10^v))
orders <- utils::combn(6, 3, simplify = FALSE)
starred <- vapply(orders, function(i) {
  r <- run_groupwise_t_tests(two_groups(c(sort(six)[i], sort(six)[-i])), "concentration_vs_control", "none", "global", "ctl", "dunn")
  any(is.finite(r$p.value)) || !grepl("three or more groups", r$message) || !grepl("Wilcoxon", r$message)
}, logical(1))
ok("3 versus 3: none of the 20 orderings is tested, and the row says what to use", length(starred) == 20 && !any(starred))
ok("Wilcoxon on the same data gives the exact p, 0.1", near(run_groupwise_t_tests(two_groups(c(1, 2, 3, 4, 5, 6)), "concentration_vs_control", "none", "global", "ctl", "wilcoxon")$p.value, 0.1))
pair_only <- grid3[grid3$Treatment != "100" & grid3$Time == 120 & grid3$Sample == "C", ]
eval(bquote(drive(pair_only, MAP, list(stats_method = "dunn", comparison = "concentration_vs_control"), {
  .(grab)
  ok("the figure carries no star", nrow(current_annotation()) == 0, nrow(current_annotation()))
})))
ok("the caption says no test ran and why", grepl("no statistical test was run: Dunn's test needs three or more groups in a panel", cap_sub$cap, fixed = TRUE) &&
     !grepl("correction", cap_sub$cap) && is.null(cap_sub$sub), unlist(cap_sub))
uneven_panels <- grid3[grid3$Time == 120 & !(grid3$Sample == "A" & grid3$Treatment == "100"), ]
eval(bquote(drive(uneven_panels, MAP, list(stats_method = "dunn", comparison = "concentration_vs_control"), {
  .(grab)
  s <- current_stats(); a <- s[s$sample == "A", ]; b <- s[s$sample != "A", ]
  ok("a panel with three groups is tested beside one with two, and corrected on its own", all(is.na(a$p.value)) && all(is.finite(b$p.value)) &&
       near(b$q.value, p.adjust(b$p.value, "BH")))
})))
ok("and the caption says the two-group panel is untested", grepl("Dunn's test (normal approximation) on log10(CFU)", cap_sub$cap, fixed = TRUE) &&
     grepl("panels with two groups are not tested", cap_sub$cap), cap_sub$cap)
ok("a small-n row says the p value is an approximation", all(grepl("normal approximation, rough with fewer than five", dt$message)), dt$message)

# ===========================================================================
cat("\n-- CFU-V1-02, 04, 05: only counts are read as counts --\n")
# ===========================================================================
sheet <- function(sep, cells, head = "CFU", treat = rep("t", length(cells)), sample = rep("A", length(cells))) {
  if (sep == ",") cells <- paste0('"', cells, '"')
  import_cfu_file(tmp_file(c(paste("Sample", "Treatment", "Time", "Replicate", head, sep = sep),
                             paste(sample, treat, "0", seq_along(cells), cells, sep = sep))), "s.csv")
}
counts <- function(imp, col = "CFU") mapped_roles(imp$data, list(sample = "Sample", concentration = "Treatment", time = "Time", replicate = "Replicate", cfu = col))$cfu
tntc <- rep("TNTC", 4)
mostly_text <- list(
  list("semicolon, 1,5E+08", ";", c("1,5E+08", "2,5E+07"), c(1.5e8, 2.5e7)), list("tab, 1,5E+08", "\t", "1,5E+08", 1.5e8),
  list("semicolon, 1.5E+08", ";", "1.5E+08", 1.5e8), list("comma, 1,400,000", ",", c("1,400,000", "2,000,000"), c(1.4e6, 2e6)),
  list("semicolon, 1.234.567", ";", "1.234.567", 1234567), list("semicolon, 15.000 and 12.000", ";", c("15.000", "12.000"), c(15000, 12000))
)
for (k in mostly_text) {
  imp <- sheet(k[[2]], c(k[[3]], tntc)); v <- counts(imp)
  ok(paste("mostly TNTC,", k[[1]]), near(v[seq_along(k[[4]])] / k[[4]], rep(1, length(k[[4]]))) && all(is.na(v[-seq_along(k[[4]])])), v)
}
ok("the reading is the same whichever side has the majority",
   identical(counts(sheet(";", c("15.000", "12.000", "TNTC"))), counts(sheet(";", c("15.000", "12.000", tntc)))[1:3]))
ok("a cell that can be read two ways is pointed out beside a TNTC majority",
   any(grepl("Check the column 'CFU': '15.000' can be read two ways and was read as 15000", import_sentences(imp$info))), import_sentences(imp$info))
imp <- sheet(";", c("1,5E+08", "2.5E+08", tntc))
ok("two marks beside a TNTC majority are refused", !imp$ok && grepl("mixes decimal points and decimal commas", imp$message), imp$message)
# A header that says nothing, chosen by hand in the column menu.
imp <- sheet(";", c("15.000", "12.000", tntc), head = "Result"); map5 <- list(sample = "Sample", cfu = "Result")
ok("a mostly-text column chosen by hand is read, and pointed out, the same way", near(counts(imp, "Result")[1:2], c(15000, 12000)) &&
     any(grepl("'15.000' can be read two ways", import_sentences(imp$info, map5))) && !any(grepl("two ways", import_sentences(imp$info))), import_sentences(imp$info, map5))
imp <- sheet(";", c("1.5", "2,5", tntc), head = "Result")
refusal <- tryCatch({ counts(imp, "Result"); "" }, error = conditionMessage)
ok("or refused in the same sentence", imp$ok && grepl("'Result' mixes decimal points and decimal commas", refusal), refusal)
drive(tmp_file(c("Sample;Treatment;Time;Replicate;CFU", "A;PBS;0;1;TNTC", "A;PBS;0;2;TNTC", "A;PBS;0;3;TNTC", "A;phage;0;1;15.000", "A;phage;0;2;12.000")), MAP, list(), {
  ok("in the app: plotted as 15000 and 12000, three rows counted as not numbers, QC the same",
     near(cfu_data()$cfu, c(15000, 12000)) && dropped_rows()$non_numeric == 3 && raw_qc_summary(raw_data(), column_mapping())$value[2] == 3)
})
# Names are names, whatever they look like.
for (sep in c(";", "\t")) {
  where <- if (sep == ";") "semicolon file:" else "tab file:"
  imp <- sheet(sep, c("1e8", "2e8", "3e8", "4e8"), sample = c("7.002", "WT", "7.011", "7,5"), treat = c("10,000", "1.500", "0,5", "PBS"))
  ok(paste(where, "sample and treatment names stay as written"), isTRUE(imp$ok) && identical(as.character(imp$data$Sample), c("7.002", "WT", "7.011", "7,5")) &&
       identical(as.character(imp$data$Treatment), c("10,000", "1.500", "0,5", "PBS")), c(imp$message, imp$data$Sample, imp$data$Treatment))
  imp <- sheet(sep, c("1e8", "2e8", "3e8"), sample = c("7.002", "WT", "7.011"), treat = c("10,000", "1,000", "PBS"))
  ok(paste(where, "names that look like thousands too, with nothing in the banner"), isTRUE(imp$ok) && identical(as.character(imp$data$Sample), c("7.002", "WT", "7.011")) &&
       identical(as.character(imp$data$Treatment), c("10,000", "1,000", "PBS")) && !any(grepl("Sample|Treatment", import_sentences(imp$info))), c(imp$data$Sample, imp$data$Treatment, import_sentences(imp$info)))
}
notes <- import_cfu_file(tmp_file(c("Sample;Treatment;Time;Replicate;CFU;Notes", "A;c;0;1;1,5E+08;1.5", "A;c;0;2;2,5E+08;2,5")), "n.csv")
ok("a column the figure does not use cannot refuse the file", isTRUE(notes$ok) && near(counts(notes), c(1.5e8, 2.5e8)) && identical(as.character(notes$data$Notes), c("1.5", "2,5")), notes$message)
dose <- import_cfu_file(tmp_file(c("Sample;Dose;CFU", "A;0.5;1e8", "A;0,5;2e8")), "n.csv")
ok("a dose column with both marks still is: 0.5 and 0,5 would be two doses", !dose$ok && grepl("'Dose' mixes", dose$message), dose$message)

# ===========================================================================
cat("\n-- CFU-V2-03: reading the decimal mark column by column, not cell by cell --\n")
# ===========================================================================
# The rule as it was first written, one cell at a time. The whole-column version
# must say the same of every cell.
one_cell <- function(x) {
  z <- regmatches(x, regexec("^[+-]?([0-9.,]*)([eE][+-]?[0-9]+)?$", x))[[1]]
  if (length(z) == 0 || !grepl("[0-9]", z[2])) return(NA_character_)
  body <- z[2]; ch <- strsplit(body, "")[[1]]
  dots <- sum(ch == "."); commas <- sum(ch == ",")
  if (dots + commas == 0) return("")
  if (dots > 0 && commas > 0) {
    last <- tail(ch[ch %in% c(".", ",")], 1)
    return(if (sum(ch == last) > 1) NA_character_ else last)
  }
  mark <- if (dots > 0) "." else ","
  if (dots + commas > 1) return(if (grepl("^[0-9]{1,3}([.,][0-9]{3})+$", body)) setdiff(c(".", ","), mark) else NA_character_)
  if (nzchar(z[3]) || !grepl("^[1-9][0-9]{0,2}[.,][0-9]{3}$", body)) mark else paste0("?", mark)
}
cell_by_cell <- function(x) { x <- trimws(x); x[is.na(x)] <- ""; vapply(x, one_cell, "", USE.NAMES = FALSE) }
short <- unlist(lapply(1:4, function(k) do.call(paste0, expand.grid(rep(list(c("0", "5", ".", ",", "E", "-", "T")), k), stringsAsFactors = FALSE))))
set.seed(20261224)
longer <- replicate(8000, paste(sample(c(0:9, 0:9, ".", ".", ",", ",", "E", "-"), sample(5:13, 1), TRUE), collapse = ""))
odd <- c(NA, "", " 1,5 ", "\t12", "TNTC", "1.234", "12.345", "0.125", "1,234,567", "1.234.567", "1.234,5", "1,234.5", "1.5e+08", "1,234E5", "<100", "+7", "-.")
cells <- c(short, longer, odd)
ok(sprintf("%d cells: every short one, random longer ones and odd ones, are read as before", length(cells)), length(cells) > 10000 &&
     identical(decimal_mark_evidence(cells), cell_by_cell(cells)), head(cells[!mapply(identical, decimal_mark_evidence(cells), cell_by_cell(cells))]))
ok("each kind of answer is among them", setequal(unique(cell_by_cell(cells)), c(NA, "", ".", ",", "?.", "?,")))
ok("an empty column is an empty answer", identical(decimal_mark_evidence(character(0)), character(0)))
# As a ratio, because the machine's own speed does not matter. It was 7 to 9 times when written.
many <- sprintf("%.5E", 10^runif(20000, 5, 9))
cpu <- function(expr) sum(system.time(expr)[1:2])
slow <- cpu(cell_by_cell(many)); fast <- min(replicate(3, cpu(decimal_mark_evidence(many))))
ok("20,000 different counts take less than a third of the time", fast < slow / 3, c(slow, fast))

# ===========================================================================
cat("\n-- CFU-V2-04: what is said when Dunn's test did not run, and of Wilcoxon --\n")
# ===========================================================================
tied <- run_groupwise_t_tests(two_groups(c(7, 7, 7.3, 6, 6.3, 6.5)), "concentration_vs_control", "none", "global", "ctl", "wilcoxon")
ok("with ties Wilcoxon's p is an approximation, so the refusal does not call it exact without saying so",
   grepl("normal approximation", tied$message) && !grepl("exact for two groups", DUNN_NEEDS_THREE) && grepl("unless values are tied", DUNN_NEEDS_THREE), DUNN_NEEDS_THREE)
dunn_note <- NULL
note_grab <- quote({
  ex <- tempfile(); dir.create(ex); utils::unzip(output$download_all, exdir = ex)
  dunn_note <<- list(csv = unique(read.csv(file.path(ex, "anova.csv"))$pairwise_family), tab = output$omnibus_relationship$html)
})
eval(bquote(drive(pair_only, MAP, list(stats_method = "dunn", comparison = "concentration_vs_control"), .(note_grab))))
ok("only two-group panels: anova.csv and the ANOVA tab say no test was reported, and why",
   length(dunn_note$csv) == 1 && all(grepl("reports no test: Dunn's test needs three or more groups in a panel", unlist(dunn_note))) && !any(grepl("reports Dunn's test", unlist(dunn_note))), unlist(dunn_note))
eval(bquote(drive(uneven_panels, MAP, list(stats_method = "dunn", comparison = "concentration_vs_control"), .(note_grab))))
ok("one panel with three groups is enough for them to describe Dunn's test", all(grepl("reports Dunn's test, the rank-based post-hoc", unlist(dunn_note))), unlist(dunn_note))

# ===========================================================================
cat("\n-- CFU-V2-01: in a wide table a sample that is mostly TNTC is still a sample --\n")
# ===========================================================================
# What every row of the long table should be, written out by hand from the sheet.
as_read <- function(lines, layout = "auto", ext = ".csv") {
  f <- if (is.character(lines)) tmp_file(lines, ext) else lines$file
  imp <- import_cfu_file(f, paste0("w", ext), layout = layout)
  if (!isTRUE(imp$ok)) return(paste("refused:", imp$message))
  m <- mapped_roles(imp$data, imp$roles)
  paste(m$sample, m$concentration, m$time, ifelse(is.na(m$cfu), "-", format(m$cfu, scientific = FALSE, trim = TRUE)), sep = "|")
}
same_rows <- function(got, want) identical(sort(got), sort(want))
rows_wt <- c("WT||0|150000000", "WT||0|250000000", "WT||60|15000000", "WT||60|25000000")
rows_ko <- c("KO||0|2500000", "KO||0|-", "KO||60|-", "KO||60|-")
sheets <- list(
  "semicolon, decimal comma" = c("Time (min);WT;KO", "0;1,5E+08;2,5E+06", "0;2,5E+08;TNTC", "60;1,5E+07;TNTC", "60;2,5E+07;TNTC"),
  "comma, decimal point" = c("Time (min),WT,KO", "0,1.5E+08,2.5E+06", "0,2.5E+08,TNTC", "60,1.5E+07,TNTC", "60,2.5E+07,TNTC"),
  "tab" = c("Time (min)\tWT\tKO", "0\t1.5E+08\t2.5E+06", "0\t2.5E+08\tTNTC", "60\t1.5E+07\tTNTC", "60\t2.5E+07\tTNTC"),
  "other words for a plate not counted" = c("Time (min),WT,KO", "0,1.5E+08,2.5E+06", "0,2.5E+08,n.d.", "60,1.5E+07,>300", "60,2.5E+07,too many to count"))
for (k in names(sheets)) for (layout in c("auto", "wide_samples")) {
  got <- as_read(sheets[[k]], layout)
  ok(paste0(k, ", layout ", layout, ": WT and KO, cell for cell"), same_rows(got, c(rows_wt, rows_ko)), got)
}
if (requireNamespace("writexl", quietly = TRUE)) {
  x <- tempfile(fileext = ".xlsx")
  writexl::write_xlsx(data.frame(`Time (min)` = c(0, 0, 60, 60), WT = c(1.5e8, 2.5e8, 1.5e7, 2.5e7), KO = c("2500000", "TNTC", "TNTC", "TNTC"), check.names = FALSE), x)
  got <- as_read(list(file = x), ext = ".xlsx")
  ok("Excel too", same_rows(got, c(rows_wt, rows_ko)), got)
} else cat("  SKIP  Excel: writexl is not installed\n")
said <- import_sentences(import_cfu_file(tmp_file(sheets[[1]]), "w.csv")$info)
ok("the banner names the decimal comma once, not once per sample", sum(grepl("decimal comma", said)) == 1, said)
got <- as_read(c("Time (min),WT,KO", "0,1.5E+08,TNTC", "60,1.5E+07,TNTC"))
ok("a strain that was never countable is a sample with no counts, not the sample names", same_rows(got, c("WT||0|150000000", "WT||60|15000000", "KO||0|-", "KO||60|-")), got)
got <- as_read(c("Treatment,WT,KO", "PBS,1.5E+08,2.5E+06", "phage,2.5E+08,TNTC", "phage,1.5E+07,TNTC"))
ok("beside a treatment column", same_rows(got, c("WT|PBS||150000000", "WT|phage||250000000", "WT|phage||15000000", "KO|PBS||2500000", "KO|phage||-", "KO|phage||-")), got)
got <- as_read(c("Strain,Rep 1,Rep 2,Rep 3", "WT,1.5E+08,2.5E+08,TNTC", "KO,1.5E+06,2.5E+06,TNTC", "mut,1.5E+05,2.5E+05,3.5E+05"))
ok("a replicate column that is mostly TNTC is a replicate, not the treatment", same_rows(got, c("WT|||150000000", "WT|||250000000", "WT|||-", "KO|||1500000", "KO|||2500000", "KO|||-", "mut|||150000", "mut|||250000", "mut|||350000")), got)
got <- as_read(c("Time (min),Vector,KO", "0,12,1.5E+08", "0,TNTC,2.5E+08", "60,15,1.5E+07", "60,TNTC,2.5E+07"))
ok("a strain called Vector counted as 12, TNTC, 15, TNTC is a sample too", sum(grepl("^Vector", got)) == 4 && sum(grepl("^KO", got)) == 4 && "Vector||60|15" %in% got, got)
got <- as_read(c("Time (min),Vector,KO", "0,12,1.5E+08", "0,14,2.5E+08", "60,15,1.5E+07", "60,TNTC,2.5E+07"))
ok("also with one TNTC among small counts", same_rows(got, c("Vector||0|12", "Vector||0|14", "Vector||60|15", "Vector||60|-", "KO||0|150000000", "KO||0|250000000", "KO||60|15000000", "KO||60|25000000")), got)
got <- as_read(c("Time (min),WT,KO", "0,1.5E+08,12", "0,2.5E+08,12", "0,3.5E+08,TNTC", "60,1.5E+07,30", "60,2.5E+07,30", "60,3.5E+07,TNTC"))
ok("small counts that repeat, beside a TNTC, are a sample and not a replicate column", same_rows(got[grepl("^KO", got)], c("KO||0|12", "KO||0|12", "KO||0|-", "KO||60|30", "KO||60|30", "KO||60|-")) && length(got) == 12, got)
got <- as_read(c("Strain,CFU 1,CFU 2,CFU 3", "WT,1.5E+08,2.5E+08,TNTC", "KO,1.5E+06,2.5E+06,TNTC"))
ok("CFU 1, CFU 2 and a CFU 3 of only TNTC are three replicates", same_rows(got, c("WT|||150000000", "WT|||250000000", "WT|||-", "KO|||1500000", "KO|||2500000", "KO|||-")), got)
got <- as_read(c("Time (min);WT;KO", "0;1,5E+08;2,5E+06", "0;2,5E+08;2.5E+06", "60;1,5E+07;TNTC", "60;2,5E+07;TNTC", "60;2,5E+07;TNTC"))
ok("one that uses both decimal marks is refused, not drawn", length(got) == 1 && grepl("^refused: The column 'KO' mixes", got), got)
# Tables that are long stay long, with the same columns in the same roles.
stays <- list(c("Strain,Result", "WT,1.5E+08", "WT,TNTC", "KO,TNTC", "KO,TNTC"), c("Bug,Time,Value,Remark", "EV,0,1.5E+08,TNTC", "mut,0,2.5E+08,ND"),
              c("Sample,Treatment,Time,CFU", "WT,PBS,0,1.5E+08", "WT,phage,0,TNTC", "KO,phage,0,TNTC"))
want <- list(c("Strain", ""), c("Bug", "Value"), c("Sample", "CFU"))
for (k in seq_along(stays)) {
  imp <- import_cfu_file(tmp_file(stays[[k]]), "l.csv")
  ok(paste("still long:", stays[[k]][1]), identical(imp$info$layout, "long") && identical(c(imp$roles$sample, imp$roles$cfu), want[[k]]), c(imp$info$layout, imp$roles$sample, imp$roles$cfu))
}
drive(tmp_file(sheets[[1]]), list(col_sample = "Sample", col_conc = "__none__", col_time = "Time (min)", col_rep = "Replicate", col_cfu = "CFU"), list(plot_mode = "combined"), {
  ok("in the app: WT and KO are the samples, KO at 2.5e6, and three wells are counted as not numbers",
     identical(levels(cfu_data()$sample), c("WT", "KO")) && near(cfu_data()$cfu[cfu_data()$sample == "KO"], 2.5e6) && dropped_rows()$non_numeric == 3, levels(cfu_data()$sample))
})

# ===========================================================================
cat("\n-- CFU-V3-04: numbered isolates or passages with one ND are not a sample --\n")
# ===========================================================================
# The app cannot tell which column is what, so it asks: the CFU column is left to choose.
numbered <- list(
  list(c("Isolate,Time,Value", "1,0,1.5E+08", "2,0,1.6E8", "ND,0,1.4E8", "1,60,1.5E+07", "2,60,1.6E7", "ND,60,1.4E7"), c("", "")),
  list(c("Time,Passage,Value", "0,1,1.5E+08", "0,2,1.6E8", "0,ND,1.4E8", "60,1,1.5E+07", "60,2,1.6E7", "60,ND,1.4E7"), c("", "")),
  list(c("Isolate,Treatment,Value", "1,PBS,1.5E+08", "2,PBS,1.6E8", "ND,PBS,1.4E8", "1,phage,1.5E+07", "2,phage,1.6E7", "ND,phage,1.4E7"), c("Treatment", "")))
for (k in numbered) {
  imp <- import_cfu_file(tmp_file(k[[1]]), "l.csv")
  got <- c(imp$info$layout, imp$roles$sample, imp$roles$cfu)
  ok(paste0(k[[1]][1], ": the app asks for the CFU column, as in 0.4.1"), identical(got, c("long", k[[2]])), got)
}
got <- as_read(c("Strain,Time,Value", "1,0,1.5E+08", "2,0,1.6E+08", "ND,0,1.4E+08", "1,60,1.5E+07", "2,60,1.6E+07", "ND,60,1.4E+07"))
ok("under the header Strain they are the sample names, as in 0.4.1", same_rows(got, c("1||0|150000000", "2||0|160000000", "ND||0|140000000", "1||60|15000000", "2||60|16000000", "ND||60|14000000")), got)
got <- as_read(c("Time (min),Vector,KO", "0,12,1.5E+08", "0,ND,2.5E+08", "60,ND,1.5E+07", "60,ND,2.5E+07"))
ok("a column that is mostly ND is still a sample", same_rows(got, c("Vector||0|12", "Vector||0|-", "Vector||60|-", "Vector||60|-", "KO||0|150000000", "KO||0|250000000", "KO||60|15000000", "KO||60|25000000")), got)

# ===========================================================================
cat("\n-- CFU-V2-02: the n row has its own space when there is no treatment column --\n")
# ===========================================================================
# Read off the exported SVG: the baseline of the n row, and the top of whatever text
# comes next below the axis, in points.
no_treatment <- data.frame(Sample = rep(c("A", "B"), each = 7), Time = rep(c(0, 0, 0, 60, 60, 60, 60), 2),
                           Replicate = rep(c(1:3, 1:4), 2), CFU = signif(10^(8 + sin(1:14) / 4), 3))
n_row_gap <- function(settings, d = no_treatment, mapping = modifyList(MAP, list(col_conc = "__none__"))) {
  svg <- NULL
  eval(bquote(drive(.(d), .(mapping), .(settings), {
    ex <- tempfile(); dir.create(ex); utils::unzip(output$download_all, exdir = ex)
    svg <<- readLines(file.path(ex, "figure.svg"), warn = FALSE)
  })))
  svg <- paste(svg, collapse = "\n")
  height <- as.numeric(sub(".*viewBox='[0-9.]+ [0-9.]+ [0-9.]+ ([0-9.]+)'.*", "\\1", svg))
  tags <- regmatches(svg, gregexpr("<text x='[^>]*>[^<]*</text>", svg))[[1]]
  y <- as.numeric(sub(".* y='([0-9.]+)'.*", "\\1", tags)); size <- as.numeric(sub(".*font-size: ([0-9.]+)px.*", "\\1", tags))
  words <- gsub("<[^>]*>", "", tags); is_n <- words %in% c("3", "4")
  # Also text on the same line: a caption the row is printed over.
  below <- (y - 0.72 * size)[!is_n & y > min(y[is_n]) - max(size[is_n])]
  list(n = words[is_n], to_text = if (length(below) > 0) min(below) - max(y[is_n]) else Inf, to_edge = height - max(y[is_n]))
}
for (k in list(list("all defaults", list()), list("no caption", list(show_method_caption = FALSE)), list("large text", list(font_size = 18)),
               list("upright labels", list(x_angle = 0)), list("both timepoints side by side", list(plot_mode = "sample_both")),
               list("a typed axis title", list(x_label = "Strain")))) {
  g <- n_row_gap(k[[2]])
  ok(paste0(k[[1]], ": the n row is on the page and clear of the text below it"), setequal(g$n, c("3", "4")) && g$to_text > 2 && g$to_edge > 2, unlist(g))
}

cat(sprintf("\n%s\n", if (fails == 0) "ALL LOOP 2026-12 TESTS PASSED" else sprintf("%d LOOP 2026-12 TEST(S) FAILED", fails)))
if (fails > 0) quit(status = 1)
