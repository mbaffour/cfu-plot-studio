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

cat(sprintf("\n%s\n", if (fails == 0) "ALL LOOP 2026-12 TESTS PASSED" else sprintf("%d LOOP 2026-12 TEST(S) FAILED", fails)))
if (fails > 0) quit(status = 1)
