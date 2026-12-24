# Data loading test (0.4.1). Run from the project root:
#   Rscript tests/test_data_loading.R
#
# The app used to load only a LONG table that had all five roles. This suite
# covers the sheet as it is actually kept: wide tables (samples or replicates
# in columns, replicate blocks stacked under each other), Excel workbooks,
# title rows above the header, and files with no treatment, time or replicate
# column. The fixtures in tests/fixtures/ have the shapes that failed in the
# browser on 2026-11-25; every value in them is synthetic.
#
# Part A calls the import helpers directly. Part B drives the real server with
# shiny::testServer the way the browser does: the column menus are set from the
# app's own guesses, a menu that is not shown is not sent, and every output is
# read. A condition of class shiny.silent.error is "not ready" (req) or a plain
# sentence (validate); anything else is a raw R error and fails the suite.
# Exits non-zero on failure.

suppressPackageStartupMessages({library(shiny); library(ggplot2); library(dplyr); library(tidyr)})
# Never pick up a paper style saved beside app.R: it would restyle the fixtures.
Sys.setenv(CFU_PAPER_STYLE = file.path(tempdir(), "no_paper_style.json"))

fails <- 0
ok <- function(label, cond, detail = "") {
  if (isTRUE(cond)) cat(sprintf("  PASS  %s\n", label))
  else { fails <<- fails + 1; cat(sprintf("  FAIL  %s   %s\n", label, detail)) }
}
skip <- function(label, why) cat(sprintf("  PASS  (skipped) %s: %s\n", label, why))

fx <- function(name) file.path("tests", "fixtures", name)
work <- file.path(tempdir(), paste0("dataloading_", as.integer(runif(1, 1, 1e9))))
dir.create(work, recursive = TRUE, showWarnings = FALSE)
rscript <- file.path(R.home("bin"), "Rscript")

app_lines <- readLines("app.R", warn = FALSE)
eval(parse(text = paste(app_lines[1:(grep("^ui <- fluidPage", app_lines)[1] - 1)], collapse = "\n")),
     envir = globalenv())
app_env <- new.env()
app <- shiny::as.shiny.appobj(source("app.R", local = app_env)$value)

have_xl <- requireNamespace("readxl", quietly = TRUE)
have_writexl <- requireNamespace("writexl", quietly = TRUE)

# What reading an expression gave: "ok", "wait" (req), "message: ..." (validate)
# or "ERROR: ..." for anything that is not a shiny.silent.error.
outcome <- function(expr) {
  tryCatch({ force(expr); "ok" }, error = function(e) {
    if (inherits(e, "shiny.silent.error")) {
      m <- conditionMessage(e)
      if (nzchar(m)) paste("message:", m) else "wait"
    } else paste("ERROR:", conditionMessage(e))
  })
}
is_raw_error <- function(x) grepl("^ERROR:", x)
is_message <- function(x) grepl("^message:", x)
cat("\n-- 0. the test can tell a raw error from a sentence --\n")
ok("stop() is a raw error", is_raw_error(outcome(stop("boom"))))
ok("a tibble size error is a raw error", is_raw_error(outcome(tibble::tibble(a = 1:24, b = character(0)))))
ok("validate() is a sentence", identical(outcome(validate(need(FALSE, "say why"))), "message: say why"))
ok("req() is not ready", identical(outcome(req(FALSE)), "wait"))

LONG_FIXTURES <- c("dummy_cfu_example.csv", "cfu_long_phage.csv", "cfu_minimal.csv",
                   "cfu_counts_sheet.csv", "cfu_two_cols.tsv", "cfu_title_rows.csv")
WIDE_FIXTURES <- c("cfu_wide.csv" = "wide_samples", "cfu_w_stacked_blocks.csv" = "wide_samples",
                   "cfu_w_samples_as_cols.csv" = "wide_samples", "cfu_w_reps_as_cols.csv" = "wide_reps",
                   "od_sheet_stacked_blocks.csv" = "wide_samples")
XL_FIXTURES <- c("cfu_long.xlsx" = "long", "od_sheet_stacked_blocks.xlsx" = "wide_samples")
ALL_FIXTURES <- c(LONG_FIXTURES, names(WIDE_FIXTURES), if (have_xl) names(XL_FIXTURES))

# ===========================================================================
# A. The import helpers
# ===========================================================================
cat("\n-- A1. the layout is detected (D3) --\n")
for (f in LONG_FIXTURES) {
  r <- import_cfu_file(fx(f))
  ok(sprintf("%-32s is read as a long table", f), isTRUE(r$ok) && identical(r$info$layout, "long"),
     paste(r$info$layout, r$message))
}
for (f in names(WIDE_FIXTURES)) {
  r <- import_cfu_file(fx(f))
  ok(sprintf("%-32s is read as %s", f, WIDE_FIXTURES[[f]]),
     isTRUE(r$ok) && identical(r$info$layout, WIDE_FIXTURES[[f]]), paste(r$info$layout, r$message))
}

# Long tables with the header sets the other suites use, and long tables whose
# header does not name the measurement at all. None may be taken for wide.
long_table <- function(headers, kinds) {
  grid <- expand.grid(r = 1:3, t = c(0, 120), d = c(0, 10), s = c("WT", "mutant"), stringsAsFactors = FALSE)
  set.seed(7)
  cols <- lapply(kinds, function(k) switch(
    k,
    s = grid$s, d = grid$d, t = grid$t, r = grid$r,
    v = signif(10^runif(nrow(grid), 5, 8), 3),          # the measurement
    x = paste0("run", grid$r),                           # an extra text column
    n = seq_len(nrow(grid)),                             # an extra numeric id
    c = sample(20:300, nrow(grid), replace = TRUE)       # colonies on a plate
  ))
  out <- as.data.frame(cols, stringsAsFactors = FALSE)
  f <- tempfile(tmpdir = work, fileext = ".csv")
  writeLines(c(paste(headers, collapse = ","),
               do.call(paste, c(out, sep = ","))), f)
  f
}
long_cases <- list(
  list(h = c("Sample", "inducer_concentration", "Time", "Replicate", "CFU"), k = c("s", "d", "t", "r", "v")),
  list(h = c("Group", "Treatment", "Timepoint", "Replicate", "CFU"), k = c("s", "d", "t", "r", "v")),
  list(h = c("ID", "Sample", "inducer_concentration", "Time", "Replicate", "CFU"), k = c("n", "s", "d", "t", "r", "v")),
  list(h = c("strain", "iptg_uM", "time_min", "rep", "cfu_per_mL"), k = c("s", "d", "t", "r", "v")),
  list(h = c("Strain Name", "IPTG (uM)", "Time (min)", "Bio Rep", "CFU/mL"), k = c("s", "d", "t", "r", "v")),
  list(h = c("experiment", "date", "sample", "replicate", "dilution_exponent", "dilution_factor",
             "volume_uL", "colonies", "flag", "cfu_per_ml"), k = c("x", "x", "s", "r", "d", "d", "t", "c", "x", "v")),
  list(h = c("Strain", "Dilution", "Colonies", "Volume plated (mL)"), k = c("s", "d", "c", "d")),
  list(h = c("Strain", "Rep", "Value"), k = c("s", "r", "v")),
  list(h = c("strain", "iptg_uM", "time_min", "rep", "value"), k = c("s", "d", "t", "r", "v")),
  list(h = c("Strain", "Phage", "Time (min)", "Rep", "Titer"), k = c("s", "x", "t", "r", "v")),
  list(h = c("Bug", "Hours", "N", "Result"), k = c("s", "t", "r", "v")),
  list(h = c("A", "B", "C", "D", "E"), k = c("s", "x", "t", "r", "v"))
)
for (case in long_cases) {
  r <- import_cfu_file(long_table(case$h, case$k))
  ok(sprintf("long, never wide: %s", paste(case$h, collapse = " | ")),
     isTRUE(r$ok) && identical(r$info$layout, "long") && identical(names(r$data), case$h),
     paste(r$info$layout, r$message))
}

# Small tables written out by hand: which way each shape is read.
layout_of <- function(...) {
  f <- tempfile(tmpdir = work, fileext = ".csv")
  writeLines(c(...), f)
  r <- import_cfu_file(f)
  if (isTRUE(r$ok)) r$info$layout else paste("not read:", r$message)
}
ok("a Treatment column beside sample columns is samples in columns",
   identical(layout_of("Treatment,EV,gp75", "none,1.2E+08,1.3E+08", "CCCP,9.5E+07,3.5E+05"), "wide_samples"))
f_rowlab <- file.path(work, "rowlabels.csv")
writeLines(c(",EV,gp75", "0,1.2E+08,1.3E+08", "60,4.1E+08,3.5E+05"), f_rowlab)
r <- import_cfu_file(f_rowlab)
ok("an unnamed first column of times is the row labels of a wide table, not a third sample",
   identical(r$info$layout, "wide_samples") && identical(unique(r$data[[r$roles$sample]]), c("EV", "gp75")) &&
     identical(r$data[[r$roles$cfu]], c(1.2e8, 4.1e8, 1.3e8, 3.5e5)) &&
     identical(as.numeric(r$data[[r$roles$concentration]]), c(0, 60, 0, 60)),
   paste(r$info$layout, paste(names(r$data), collapse = "|"), paste(unlist(r$roles), collapse = ",")))
f_rownum <- file.path(work, "rownumbers.csv")
writeLines(c("\"\",Time,EV,gp75", "1,0,1.2E+08,1.3E+08", "2,60,4.1E+08,3.5E+05", "3,0,1.4E+08,1.5E+08", "4,60,4.4E+08,4.1E+05"), f_rownum)
r <- import_cfu_file(f_rownum)
ok("a first column that only numbers the rows (write.csv) does not hide the stacked replicates",
   identical(r$info$layout, "wide_samples") && r$info$reshape$replicates == 2 && identical(names(r$data), c("Time", "Sample", "Replicate", "CFU")),
   paste(r$info$layout, r$info$reshape$text))
f_sterile <- file.path(work, "sterile.csv")
writeLines(c("EV,gp75", "1.2E+08,0", "1.4E+08,0", "1.1E+08,0"), f_sterile)
r <- import_cfu_file(f_sterile)
ok("a sterilised sample (a column of zeros) is still a sample in a column",
   identical(r$info$layout, "wide_samples") && identical(r$data$CFU, c(1.2e8, 1.4e8, 1.1e8, 0, 0, 0)), paste(r$info$layout))
ok("'CFU 1, CFU 2, CFU 3' beside strain names is replicates in columns",
   identical(layout_of("Strain,CFU 1,CFU 2,CFU 3", "MG1655,1.2E+08,1.4E+08,1.1E+08", "gp75,3.5E+05,4.1E+05,2.9E+05"), "wide_reps"))
ok("'1, 2, 3' beside strain names is replicates in columns",
   identical(layout_of("Strain,1,2,3", "MG1655,1.2E+08,1.4E+08,1.1E+08", "gp75,3.5E+05,4.1E+05,2.9E+05"), "wide_reps"))
ok("'Rep 1, Rep 2' with the strain repeated down the rows is one row per plate, so long",
   identical(layout_of("Strain,Rep 1,Rep 2", "MG1655,1,120", "MG1655,2,140", "gp75,1,35", "gp75,2,41"), "long"))
ok("'R1, T4' beside strain names are two names, not a numbered set, so long",
   identical(layout_of("Strain,R1,T4", "MG1655,1.2E+08,1.4E+08", "gp75,3.5E+05,4.1E+05"), "long"))
ok("'Colonies' and 'CFU/mL' side by side is an ordinary long sheet",
   identical(layout_of("Strain,Colonies,CFU/mL", "MG1655,120,1.2E+08", "gp75,35,3.5E+05"), "long"))
ok("one sample column beside a time column is samples in columns",
   identical(layout_of("Time (min),MG1655", "0,1.2E+08", "60,4.1E+08"), "wide_samples"))
# The two ways the header rule could go wrong, each with the table that tempts it.
ok("a text column whose header says nothing, beside two columns of numbers, stays long",
   identical(layout_of("Bug,Weight,Result", "a,1.5,2.5e6", "a,1.7,3.1e6", "b,2.2,4e5", "b,2.4,5e5"), "long"))
ok("so does an unexplained text column beside what may be sample columns (Table layout is the way in)",
   identical(layout_of("Media,EV,gp75", "LB,1.2E+08,1.3E+08", "M9,9.5E+07,3.5E+05"), "long"))
f_vector <- file.path(work, "vector.csv")
writeLines(c("Time,Vector,gp75", "0,1.2e8,1.3e8", "60,4.1e8,3.5e5", "0,1.4e8,1.5e8", "60,4.4e8,4.1e5"), f_vector)
r <- import_cfu_file(f_vector)
ok("a sample called 'Vector' in a wide table is a sample, not a column of sample ids",
   identical(r$info$layout, "wide_samples") && identical(unique(r$data$Sample), c("Vector", "gp75")) &&
     identical(r$data$CFU[r$data$Sample == "Vector"], c(1.2e8, 4.1e8, 1.4e8, 4.4e8)) && r$info$reshape$replicates == 2,
   paste(r$info$layout, paste(unlist(r$roles), collapse = ",")))
ok("also when the cells are colony counts",
   identical(layout_of("Time,Vector,gp75", "0,120,130", "60,41,35", "0,140,150", "60,44,41"), "wide_samples"))
ok("numeric strain ids under 'Strain' beside 'Rep 1, Rep 2, Rep 3' are still replicates in columns",
   identical(layout_of("Strain,Rep 1,Rep 2,Rep 3", "1,1.2e8,1.4e8,1.1e8", "2,3.5e5,4.1e5,2.9e5"), "wide_reps"))
ok("numeric sample ids beside a replicate and an unnamed measurement column stay long",
   identical(layout_of("Sample,Rep,Value", "1,1,1.2e8", "1,2,1.4e8", "2,1,3.5e5", "2,2,4.1e5"), "long"))
f_tntc <- file.path(work, "wide_tntc.csv")
writeLines(c("Time,EV,gp75", "0,1.2E+08,TNTC", "60,4.1E+08,3.5E+05", "0,1.4E+08,", "60,4.4E+08,4.1E+05"), f_tntc)
r <- import_cfu_file(f_tntc)
ok("in a wide table TNTC stays a row with no count, and a blank cell is no row at all",
   identical(r$info$layout, "wide_samples") && nrow(r$data) == 7 && sum(is.na(r$data$CFU)) == 1 &&
     r$info$reshape$blank_cells == 1 && identical(r$data$CFU[r$data$Sample == "EV"], c(1.2e8, 4.1e8, 1.4e8, 4.4e8)),
   paste(nrow(r$data), sum(is.na(r$data$CFU))))

cat("\n-- A2. reshaped values equal the source cells (D3) --\n")
# An independent reading of the source: every cell as text, header in row 1.
source_grid <- function(path) {
  g <- utils::read.csv(path, header = FALSE, colClasses = "character", check.names = FALSE,
                       fileEncoding = "UTF-8-BOM", strip.white = TRUE)
  list(header = trimws(unlist(g[1, ], use.names = FALSE)), body = g[-1, , drop = FALSE])
}
# Expected long rows from a samples-in-columns grid: one per filled value cell.
expect_samples <- function(path, id_cols) {
  g <- source_grid(path)
  vals <- setdiff(seq_along(g$header), id_cols)
  rows <- list()
  for (j in vals) for (i in seq_len(nrow(g$body))) {
    cell <- g$body[i, j]
    if (is.na(cell) || !nzchar(cell)) next
    rows[[length(rows) + 1]] <- data.frame(
      id = if (length(id_cols) > 0) paste(g$body[i, id_cols], collapse = "|") else "",
      sample = g$header[j], value = as.numeric(cell), stringsAsFactors = FALSE)
  }
  out <- do.call(rbind, rows)
  out[order(out$id, out$sample, out$value), ]
}
got_samples <- function(r, id_names) {
  d <- as.data.frame(r$data)
  out <- data.frame(
    id = if (length(id_names) > 0) do.call(paste, c(lapply(d[id_names], function(x) format(x, trim = TRUE)), sep = "|")) else "",
    sample = d[[r$roles$sample]], value = d[[r$roles$cfu]], stringsAsFactors = FALSE)
  out[order(out$id, out$sample, out$value), ]
}
same_cells <- function(a, b) {
  nrow(a) == nrow(b) && identical(a$sample, b$sample) && identical(a$value, b$value) &&
    identical(as.numeric(a$id), as.numeric(b$id))
}

r <- import_cfu_file(fx("cfu_wide.csv"))
d <- as.data.frame(r$data)
ok("cfu_wide: every value cell arrives, none invented",
   same_cells(expect_samples(fx("cfu_wide.csv"), 1), got_samples(r, "Time (min)")))
at60 <- d[d$`Time (min)` == 60 & d$Sample == "MG1655 + gp75", ]
ok("cfu_wide: MG1655 + gp75 at 60 min is 3.5E+05, 4.1E+05, 2.9E+05 in replicate order",
   identical(at60$CFU[order(at60$Replicate)], c(3.5e5, 4.1e5, 2.9e5)), paste(at60$CFU, collapse = ", "))
ok("cfu_wide: repeated column names are replicates 1-3 of two samples",
   identical(sort(unique(d$Sample)), c("MG1655", "MG1655 + gp75")) &&
     all(table(d$Sample, d$`Time (min)`) == 3) && setequal(d$Replicate, 1:3))
ok("cfu_wide: the banner says what was done",
   identical(r$info$reshape$text,
             "Read as a wide table: 2 samples in columns, 3 replicates from repeated column names, 'Time (min)' kept as a column."),
   r$info$reshape$text)
ok("cfu_wide: the roles are assigned to the reshaped columns",
   identical(unlist(r$roles), c(sample = "Sample", concentration = NONE_COLUMN, time = "Time (min)",
                                replicate = "Replicate", cfu = "CFU")),
   paste(unlist(r$roles), collapse = ", "))

r <- import_cfu_file(fx("cfu_w_stacked_blocks.csv"))
d <- as.data.frame(r$data)
ok("stacked blocks: every value cell arrives, none invented",
   same_cells(expect_samples(fx("cfu_w_stacked_blocks.csv"), 1), got_samples(r, "Time")))
ok("stacked blocks: each restart of Time is one replicate",
   identical(d$CFU[d$Sample == "gp75" & d$Time == 60][order(d$Replicate[d$Sample == "gp75" & d$Time == 60])],
             c(3.5e5, 4.1e5, 2.9e5)) &&
     identical(d$CFU[d$Sample == "EV" & d$Time == 0][order(d$Replicate[d$Sample == "EV" & d$Time == 0])],
               c(1.2e8, 1.4e8, 1.1e8)))
ok("stacked blocks: 3 samples x 2 times x 3 replicates",
   nrow(d) == 18 && all(table(d$Sample, d$Time) == 3) &&
     identical(unique(d$Sample), c("EV", "gp75", "gp75 + CCCP")))
ok("stacked blocks: Time is kept as the time column", identical(r$roles$time, "Time") && is.numeric(d$Time))

r <- import_cfu_file(fx("cfu_w_samples_as_cols.csv"))
d <- as.data.frame(r$data)
ok("samples as columns: every value cell arrives, none invented",
   same_cells(expect_samples(fx("cfu_w_samples_as_cols.csv"), integer(0)), got_samples(r, character(0))))
ok("samples as columns: each row is a replicate",
   identical(d$CFU[d$Sample == "MG1655 + gp75 + CCCP"], c(9.5e7, 8.1e7, 7.7e7)) &&
     identical(as.integer(d$Replicate[d$Sample == "MG1655"]), 1:3))
ok("samples as columns: no id column, so no treatment and no time",
   identical(r$roles$concentration, NONE_COLUMN) && identical(r$roles$time, NONE_COLUMN))

r <- import_cfu_file(fx("cfu_w_reps_as_cols.csv"))
d <- as.data.frame(r$data)
g <- source_grid(fx("cfu_w_reps_as_cols.csv"))
want <- do.call(rbind, lapply(seq_len(nrow(g$body)), function(i) data.frame(
  Strain = g$body[i, 1], Replicate = g$header[-1], CFU = as.numeric(unlist(g$body[i, -1])),
  stringsAsFactors = FALSE)))
ok("replicates as columns: every cell is its row's sample and its column's replicate",
   identical(d$Strain, want$Strain) && identical(d$Replicate, want$Replicate) && identical(d$CFU, want$CFU))
ok("replicates as columns: rows are samples",
   identical(r$roles$sample, "Strain") && identical(r$roles$replicate, "Replicate") &&
     identical(unique(d$Strain), c("MG1655", "MG1655 + gp75", "MG1655 + gp75 + CCCP")))

od_sheet <- "od_sheet_stacked_blocks.csv"
r <- import_cfu_file(fx(od_sheet))
d <- as.data.frame(r$data)
g <- source_grid(fx(od_sheet))
n_cells <- nrow(g$body) * 3
n_blank <- sum(is.na(as.matrix(g$body[, -1])) | !nzchar(as.matrix(g$body[, -1])))
ok("stacked OD sheet (BOM, CRLF, blank cells): every filled cell arrives",
   same_cells(expect_samples(fx(od_sheet), 1), got_samples(r, "Time")), paste(nrow(d), "rows"))
ok("stacked OD sheet: blank cells are missing plates, not zeros",
   nrow(d) == n_cells - n_blank && !any(d$CFU == 0) && !anyNA(d$CFU) &&
     identical(as.integer(r$info$reshape$blank_cells), as.integer(n_blank)),
   paste(nrow(d), n_cells, n_blank, r$info$reshape$blank_cells))
ok("stacked OD sheet: three stacked blocks are three replicates", setequal(d$Replicate, 1:3) && r$info$reshape$replicates == 3)
raw_bytes <- readBin(fx(od_sheet), "raw", file.size(fx(od_sheet)))
ok("stacked OD sheet: the fixture still has its byte-order mark, CRLF line ends and trailing blank cells",
   identical(as.integer(raw_bytes[1:3]), c(0xEFL, 0xBBL, 0xBFL)) && sum(raw_bytes == as.raw(0x0D)) == nrow(g$body) + 1 &&
     n_blank > 0 && identical(g$header[-1], c("Host", "Host + phage A", "Host + phage B")),
   paste(n_blank, sum(raw_bytes == as.raw(0x0D))))
tail_n <- table(d$Time[d$Sample == "Host + phage B"])
ok("stacked OD sheet: where the blocks stop at different reads, n falls 3, 2, 1 and then the sample is absent",
   identical(as.integer(tail_n), c(3L, 3L, 3L, 3L, 3L, 3L, 2L, 1L)) && identical(names(tail_n), as.character(seq(0, 70, by = 10))),
   paste(tail_n, collapse = ","))
ok("stacked OD sheet: a sample that stops being read early has fewer rows, not zeros",
   sum(d$Sample == "Host + phage B") == sum(d$Sample == "Host") - n_blank && all(table(d$Sample[d$Sample == "Host"], d$Time[d$Sample == "Host"]) == 3))
ok("stacked OD sheet: the byte-order mark is not part of a column name", identical(names(d)[1], "Time"), names(d)[1])

cat("\n-- A3. n per group is the number of replicates (D3) --\n")
for (f in c("cfu_wide.csv", "cfu_w_stacked_blocks.csv", "cfu_w_samples_as_cols.csv", "cfu_w_reps_as_cols.csv")) {
  r <- import_cfu_file(fx(f))
  m <- lapply(r$roles, function(z) if (identical(z, NONE_COLUMN)) NA_character_ else z)
  m$bio_replicate <- m$replicate
  p <- prep_cfu_data(r$data, m, "", "min", FALSE, TRUE)
  s <- summary_cfu(p)
  ok(sprintf("%-28s n = 3 in every group, counted as biological replicates", f),
     nrow(s) > 0 && all(s$n == 3) && all(s$n_biological_replicates == 3), paste(s$n, collapse = ","))
}

cat("\n-- A4. title rows above the header (D5) --\n")
r <- import_cfu_file(fx("cfu_title_rows.csv"))
ok("two lines above the header are skipped", isTRUE(r$ok) && identical(r$info$skipped_lines, 2L), paste(r$info$skipped_lines))
ok("the header row is the real one", identical(names(r$data), c("Strain", "Treatment", "Rep", "CFU")),
   paste(names(r$data), collapse = ", "))
ok("the data under it is intact", identical(as.numeric(r$data$CFU), c(1.2e8, 1.4e8, 3.5e5, 4.1e5)))
ok("the banner says how many lines were skipped",
   any(grepl("Skipped 2 lines above the header row", import_sentences(r$info, r$roles), fixed = TRUE)))
for (f in c("dummy_cfu_example.csv", "cfu_long_phage.csv", "cfu_wide.csv")) {
  ok(sprintf("%-24s has nothing above its header, and nothing is skipped", f),
     identical(import_cfu_file(fx(f))$info$skipped_lines, 0L))
}
# A title with no delimiter at all, then a wide table.
f_title <- file.path(work, "title_wide.csv")
writeLines(c("Plate counts 26 Nov", "", readLines(fx("cfu_w_stacked_blocks.csv"))), f_title)
r <- import_cfu_file(f_title)
ok("a title line with no commas above a wide table is skipped too",
   isTRUE(r$ok) && r$info$skipped_lines == 2 && identical(r$info$layout, "wide_samples") && nrow(r$data) == 18,
   paste(r$info$skipped_lines, r$info$layout, r$message))

# A title line with a comma in it splits into two cells and looks like a header.
title_case <- function(...) {
  f <- tempfile(tmpdir = work, fileext = ".csv")
  writeLines(c(...), f)
  r <- import_cfu_file(f)
  list(skip = r$info$skipped_lines, names = names(r$data), layout = r$info$layout, n = nrow(r$data), path = f)
}
long_rows <- c("Strain,Phage,Time,Rep,CFU", "MG1655,none,0,1,1.2E+08", "MG1655,none,0,2,1.4E+08",
               "MG1655,WT,0,1,3.5E+05", "MG1655,WT,0,2,4.1E+05")
x <- title_case("Plate counts, runs 3 and 4", "", long_rows)
ok("a title with an unquoted comma, a blank line, then the table: the title is skipped",
   identical(x$skip, 2L) && identical(x$names, c("Strain", "Phage", "Time", "Rep", "CFU")) && x$n == 4,
   paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("\"Plate counts, runs 3 and 4\"", "", long_rows)
ok("the same with the title quoted",
   identical(x$skip, 2L) && identical(x$names, c("Strain", "Phage", "Time", "Rep", "CFU")) && x$n == 4,
   paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("Plate counts, runs 3 and 4", long_rows)
ok("a comma title straight above a wider table (no blank line) is skipped: it has fewer cells than the rows",
   identical(x$skip, 1L) && identical(x$names, c("Strain", "Phage", "Time", "Rep", "CFU")) && x$n == 4,
   paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("Plate counts, runs 3 and 4", "", "Sample,CFU", "MG1655,1.2E+08", "MG1655,1.4E+08", "gp75,3.5E+05")
ok("a two-cell title above a two-column table, separated by a blank line, is skipped",
   identical(x$skip, 2L) && identical(x$names, c("Sample", "CFU")) && x$n == 3, paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("Counted 26 Nov, plate set B", "second line, also with a comma", "", long_rows)
ok("two title lines with commas are both skipped",
   identical(x$skip, 3L) && identical(x$names, c("Strain", "Phage", "Time", "Rep", "CFU")), paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("Sample,CFU", "MG1655,1.2E+08", "MG1655,1.4E+08", "gp75,3.5E+05")
ok("a plain two-column table has nothing skipped", identical(x$skip, 0L) && identical(x$names, c("Sample", "CFU")) && x$n == 3)
x <- title_case("Sample,CFU", "", "MG1655,1.2E+08", "MG1655,1.4E+08")
ok("a header followed by a blank line and then its data is still the header",
   identical(x$skip, 0L) && identical(x$names, c("Sample", "CFU")) && x$n == 2, paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("Strain,Rep,CFU", "MG1655,A,TNTC", "MG1655,B,1.4E+08", "gp75,A,3.5E+05")
ok("a header whose first data row has no number in it is still the header",
   identical(x$skip, 0L) && identical(x$names, c("Strain", "Rep", "CFU")) && x$n == 3)
x <- title_case("Strain,Rep,CFU", "MG1655,1,1.2E+08,recount,", "MG1655,2,1.4E+08,,", "gp75,1,3.5E+05,,")
ok("a header with fewer cells than its data rows is still the header", identical(x$skip, 0L) && identical(x$names[1:3], c("Strain", "Rep", "CFU")),
   paste(x$skip, paste(x$names, collapse = "|")))
x <- title_case("Name,Colour", "", "A,red", "B,blue")
ok("a table with no numbers anywhere is left as it is", identical(x$skip, 0L) && identical(x$names, c("Name", "Colour")))
x <- title_case("Growth, three blocks", "", readLines(fx("cfu_w_stacked_blocks.csv")))
ok("a comma title above a wide table is skipped and the table still reshapes",
   identical(x$skip, 2L) && identical(x$layout, "wide_samples") && x$n == 18, paste(x$skip, x$layout, x$n))
for (f in c(LONG_FIXTURES[LONG_FIXTURES != "cfu_title_rows.csv"], names(WIDE_FIXTURES))) {
  ok(sprintf("%-32s nothing is skipped", f), identical(import_cfu_file(fx(f))$info$skipped_lines, 0L))
}

cat("\n-- A5. Excel (D4) --\n")
r <- import_cfu_file(fx("cfu_long.xlsx"), have_readxl = FALSE)
ok("without readxl an .xlsx gives one plain sentence",
   identical(r$ok, FALSE) && grepl("readxl", r$message) && grepl("install.packages", r$message), r$message %||% "")
f_zip <- file.path(work, "really_excel.csv")
file.copy(fx("cfu_long.xlsx"), f_zip, overwrite = TRUE)
r <- import_cfu_file(f_zip)
ok("an Excel file under a .csv name gives one plain sentence, not CSV garbage",
   identical(r$ok, FALSE) && grepl("Excel workbook or a zip archive", r$message, fixed = TRUE), r$message %||% "")
f_empty <- file.path(work, "empty.csv"); file.create(f_empty)
ok("an empty file says it is empty", grepl("is empty", import_cfu_file(f_empty)$message %||% ""))
f_utf16 <- file.path(work, "unicode_text.txt")
writeBin(c(as.raw(c(0xFF, 0xFE)), unlist(lapply(utf8ToInt("Sample\tCFU\nA\t100\n"), function(ch) as.raw(c(ch, 0))))), f_utf16)
r <- import_cfu_file(f_utf16)
ok("Excel's UTF-16 'Unicode Text' gives one plain sentence",
   identical(r$ok, FALSE) && grepl("UTF-16", r$message, fixed = TRUE) && grepl("CSV UTF-8", r$message, fixed = TRUE), r$message %||% "")
f_fake <- file.path(work, "not_excel.xlsx")
writeLines(c("Sample,CFU", "A,1e8"), f_fake)
if (have_xl) {
  r <- import_cfu_file(f_fake)
  ok("a text file under an .xlsx name gives one plain sentence",
     identical(r$ok, FALSE) && grepl("could not be opened as an Excel workbook", r$message, fixed = TRUE), r$message %||% "")
  for (f in names(XL_FIXTURES)) {
    r <- import_cfu_file(fx(f))
    ok(sprintf("%-32s is read as %s", f, XL_FIXTURES[[f]]),
       isTRUE(r$ok) && identical(r$info$layout, XL_FIXTURES[[f]]) && identical(r$info$source_kind, "excel"),
       paste(r$info$layout, r$message))
  }
  a <- import_cfu_file(fx("cfu_long.xlsx")); b <- import_cfu_file(fx("dummy_cfu_example.csv"))
  ok("cfu_long.xlsx holds the same table as dummy_cfu_example.csv",
     isTRUE(all.equal(as.data.frame(a$data), as.data.frame(b$data), check.attributes = FALSE)) &&
       identical(a$roles, b$roles))
  a <- import_cfu_file(fx("od_sheet_stacked_blocks.xlsx")); b <- import_cfu_file(fx(od_sheet))
  ok("the stacked OD workbook reshapes to the same long table as its CSV",
     isTRUE(all.equal(as.data.frame(a$data), as.data.frame(b$data), check.attributes = FALSE)))
} else {
  skip("the Excel fixtures", "readxl is not installed")
}
if (have_xl && have_writexl) {
  f_two <- file.path(work, "two_sheets.xlsx")
  writexl::write_xlsx(list(
    Notes = data.frame(V1 = c("Plates counted 26 Nov", NA, "Strain", "MG1655", "MG1655", "gp75", "gp75"),
                       V2 = c(NA, NA, "CFU", "120000000", "140000000", "350000", "410000"),
                       stringsAsFactors = FALSE),
    Second = data.frame(V1 = c("Strain", "EV", "EV"), V2 = c("Rep", "1", "2"), V3 = c("CFU/mL", "9", "11"),
                        stringsAsFactors = FALSE)
  ), f_two, col_names = FALSE)
  r <- import_cfu_file(f_two)
  ok("a workbook is read from its first sheet by default",
     isTRUE(r$ok) && identical(r$info$sheet, "Notes") && identical(r$info$sheets, c("Notes", "Second")), r$message %||% "")
  ok("title rows above the header are skipped in a sheet too",
     identical(r$info$skipped_lines, 2L) && identical(names(r$data), c("Strain", "CFU")) && nrow(r$data) == 4,
     paste(r$info$skipped_lines, paste(names(r$data), collapse = ",")))
  r2 <- import_cfu_file(f_two, sheet = "Second")
  ok("a named sheet is read when asked for",
     isTRUE(r2$ok) && identical(r2$info$sheet, "Second") && identical(names(r2$data), c("Strain", "Rep", "CFU/mL")))
  ok("a sheet name left over from another workbook falls back to the first sheet",
     identical(import_cfu_file(f_two, sheet = "No such sheet")$info$sheet, "Notes"))
  # A title spread over two cells, a blank row, then the table.
  f_xl_title <- file.path(work, "two_cell_title.xlsx")
  writexl::write_xlsx(list(
    Counts = data.frame(V1 = c("Plate counts", NA, "Strain", "MG1655", "MG1655", "gp75"),
                        V2 = c("runs 3 and 4", NA, "CFU", "120000000", "140000000", "350000"), stringsAsFactors = FALSE),
    Plain = data.frame(V1 = c("Sample", "MG1655", "gp75"), V2 = c("CFU", "120000000", "350000"), stringsAsFactors = FALSE),
    Offset = data.frame(V1 = c(NA, NA, "Sample", "MG1655", "gp75"), V2 = c(NA, NA, "CFU", "120000000", "350000"), stringsAsFactors = FALSE)
  ), f_xl_title, col_names = FALSE)
  r <- import_cfu_file(f_xl_title)
  ok("in a sheet, a title in two cells above a blank row and a two-column table is skipped",
     isTRUE(r$ok) && identical(r$info$skipped_lines, 2L) && identical(names(r$data), c("Strain", "CFU")) && nrow(r$data) == 3,
     paste(r$info$skipped_lines, paste(names(r$data), collapse = "|")))
  r <- import_cfu_file(f_xl_title, sheet = "Plain")
  ok("a plain two-column sheet has nothing skipped",
     identical(r$info$skipped_lines, 0L) && identical(names(r$data), c("Sample", "CFU")) && nrow(r$data) == 2)
  r <- import_cfu_file(f_xl_title, sheet = "Offset")
  ok("empty rows above a sheet's header are passed over without a sentence",
     identical(r$info$skipped_lines, 0L) && identical(names(r$data), c("Sample", "CFU")) && nrow(r$data) == 2,
     paste(r$info$skipped_lines, paste(names(r$data), collapse = "|")))
} else {
  skip("the two-sheet workbook", "readxl or writexl is not installed")
}
run_app <- readLines("run_app.R", warn = FALSE)
optional_block <- paste(run_app[grep("^OPTIONAL <- c\\(", run_app):length(run_app)], collapse = "\n")
required_block <- paste(run_app[grep("^REQUIRED <- c\\(", run_app):(grep("^OPTIONAL <- c\\(", run_app) - 1)], collapse = "\n")
ok("readxl is an OPTIONAL package in run_app.R, not a required one",
   grepl("readxl", optional_block, fixed = TRUE) && !grepl("readxl", required_block, fixed = TRUE))
ok("app.R does not attach readxl", !any(grepl("library\\(readxl\\)", app_lines)))

cat("\n-- A6. roles a file does not have (D2) --\n")
g <- guess_roles(import_cfu_file(fx("cfu_two_cols.tsv"))$data)
ok("Sample + CFU only: treatment, time and replicate are (none), not the first column",
   identical(unlist(g), c(sample = "Sample", concentration = NONE_COLUMN, time = NONE_COLUMN,
                          replicate = NONE_COLUMN, cfu = "CFU")), paste(unlist(g), collapse = ", "))
g <- guess_roles(import_cfu_file(fx("cfu_minimal.csv"))$data)
ok("Strain, Rep, CFU/mL: the replicate column is found, the other two are (none)",
   identical(unlist(g), c(sample = "Strain", concentration = NONE_COLUMN, time = NONE_COLUMN,
                          replicate = "Rep", cfu = "CFU/mL")), paste(unlist(g), collapse = ", "))
g <- guess_roles(import_cfu_file(fx("cfu_long_phage.csv"))$data)
ok("Strain, Phage, Time (min), Rep, CFU/mL: all five roles are found",
   identical(unlist(g), c(sample = "Strain", concentration = "Phage", time = "Time (min)",
                          replicate = "Rep", cfu = "CFU/mL")), paste(unlist(g), collapse = ", "))
g <- guess_roles(data.frame(Isolate = c("a", "b"), Reading = c(1e6, 2e6), check.names = FALSE))
ok("no header matches: the sample is the first non-numeric column, the CFU the only numeric one",
   identical(g$sample, "Isolate") && identical(g$cfu, "Reading"))
g <- guess_roles(data.frame(Isolate = c("a", "b"), X = c(1e6, 2e6), Y = c(3, 4), check.names = FALSE))
ok("two unnamed numeric columns: the CFU column is left for the user to choose", identical(g$cfu, ""))
g <- guess_roles(data.frame(One = c(1, 2), Two = c(3, 4)))
ok("no non-numeric column: the sample column is left for the user to choose", identical(g$sample, ""))
ok("guess_column still falls back to the first column when asked the old way",
   identical(guess_column(c("a", "b"), "zzz"), "a") && is.na(guess_column(c("a", "b"), "zzz", fallback = NA_character_)))

raw <- import_cfu_file(fx("cfu_two_cols.tsv"))$data
none_map <- list(sample = "Sample", concentration = NA_character_, time = NONE_COLUMN,
                 replicate = NULL, bio_replicate = NA_character_, cfu = "CFU")
p <- prep_cfu_data(raw, none_map, "", "min", TRUE, TRUE)
ok("no treatment and no time: one unlabelled level each, not NA and not an invented name",
   identical(levels(p$concentration_label), "") && identical(levels(p$time_min), "") && !anyNA(p$time_min))
ok("no replicate column: each row is its own replicate within its group",
   identical(as.character(p$replicate), c("1", "2", "1", "2")) &&
     all(summary_cfu(p)$n == 2) && all(qc_summary(p)$replicates == 2))
ok("and they are counted as technical, because the file does not say what a row is",
   !has_biological_replicates(p))
ok("a time unit is not appended to a timepoint that does not exist", !any(grepl("min", levels(p$time_min))))
p1 <- prep_cfu_data(import_cfu_file(fx("cfu_long_phage.csv"))$data,
                    list(sample = "Strain", concentration = "Phage", time = "Time (min)", replicate = NULL,
                         bio_replicate = NA_character_, cfu = "CFU/mL"), "", "min", FALSE, TRUE)
ok("a dropped plate leaves a gap in the numbering rather than renumbering the rest",
   identical(as.character(p1$replicate[p1$sample == "MG1655" & p1$concentration_raw == "N4 (MOI 1)" & p1$time_raw == "0"]),
             c("1", "2")) &&
     identical(as.character(p1$replicate[p1$sample == "MG1655 + gp75" & p1$concentration_raw == "N4 (MOI 1)" & p1$time_raw == "30"]),
               c("1", "2")))
q <- raw_qc_summary(raw, none_map)
ok("the source checks say a role has no column instead of counting an invented group",
   any(grepl("no treatment column", q$check)) && any(grepl("no time column", q$check)) &&
     q$value[grepl("no time column", q$check)] == 0)
e <- tryCatch(prep_cfu_data(raw, list(sample = "Sample", concentration = "Strain", time = "Timepoint",
                                      replicate = "Replicate", bio_replicate = "Replicate", cfu = "CFU")),
              error = function(e) conditionMessage(e))
ok("a mapping naming columns the table lacks is refused in a sentence, not a tibble size error",
   is.character(e) && grepl("not in this table", e) && !grepl("compatible sizes", e), paste(e, collapse = " "))

cat("\n-- A7. a table that is not a CFU table (D6) --\n")
f_text <- file.path(work, "not_cfu.csv")
writeLines(c("Name,Colour", "A,red", "B,blue"), f_text)
r <- import_cfu_file(f_text)
ok("a table of text reads, with the CFU column left unassigned", isTRUE(r$ok) && identical(r$roles$cfu, ""))
m <- unassigned_roles_message(names(r$data), "CFU")
ok("the sentence names the columns found, what is needed and the role that is missing",
   grepl("'Name', 'Colour'", m, fixed = TRUE) && grepl("sample names", m) && grepl("counts", m) &&
     grepl("assigned as the CFU column", m, fixed = TRUE), m)
m <- no_rows_message(r$data, list(sample = "Name", concentration = NA, time = NA, replicate = NA, cfu = "Colour"))
ok("a CFU column with no positive numbers is named, with an example cell",
   grepl("'Colour'", m, fixed = TRUE) && grepl("'red'", m, fixed = TRUE), m)
m <- no_rows_message(data.frame(S = c("a", "b"), CFU = c(0, 0)),
                     list(sample = "S", concentration = NA, time = NA, replicate = NA, cfu = "CFU"))
ok("a CFU column of zeros points at the limit of detection", grepl("limit of detection", m) && grepl("'0'", m, fixed = TRUE), m)
for (lay in c("wide_samples", "wide_reps")) {
  r <- import_cfu_file(f_text, layout = lay)
  ok(sprintf("a layout set by hand that cannot fit (%s) says so in a sentence", lay),
     identical(r$ok, FALSE) && grepl("Table layout is set to", r$message, fixed = TRUE) &&
       grepl("Detect automatically", r$message, fixed = TRUE), r$message %||% "")
}

cat("\n-- A8. numbers are read exactly as before (D7) --\n")
# The 0.4.0 helpers (commit a84b5a1), pinned like the paper-style baseline. A
# clone without that history skips the comparison rather than failing.
OLD_COMMIT <- "a84b5a1"
old_app <- file.path(work, "app_0.4.0.R")
git <- tryCatch(suppressWarnings(system2("git", c("show", paste0(OLD_COMMIT, ":app.R")), stdout = old_app, stderr = FALSE)),
                error = function(e) 1L)
have_old <- identical(as.integer(git), 0L) && file.exists(old_app) && file.size(old_app) > 0
old <- new.env()
if (have_old) {
  old_lines <- readLines(old_app, warn = FALSE)
  eval(parse(text = paste(old_lines[1:(grep("^ui <- fluidPage", old_lines)[1] - 1)], collapse = "\n")), envir = old)
  ok("the 0.4.0 app.R is available from commit a84b5a1", identical(old$APP_VERSION, "0.4.0"))
} else {
  skip("comparisons with 0.4.0", "commit a84b5a1 is not in this clone")
}
old_raw <- function(path) {
  raw <- suppressMessages(old$read_cfu_csv(path, "auto"))
  names(raw) <- old$clean_names(names(raw))
  raw
}
f_num <- file.path(work, "numbers.csv")
writeLines(c("Sample,Treatment,Time,Replicate,CFU",
             "A,0,0,1,1.2E+08", "A,0,0,2,\"1,400,000\"", "A,0,0,3,TNTC", "A,0,0,4,",
             "A,0,0,5,3.5e5", "A,0,0,6,0", "A,0,0,7,2500000", "B,0,0,1,\" 4.1E+05 \""), f_num)
f_thousands <- file.path(work, "thousands.csv")
writeLines(c("Sample,Treatment,Time,Replicate,CFU",
             "A,0,0,1,\"1,200,000\"", "A,0,0,2,\"1,400,000\"", "B,0,0,1,\"350,000\"", "B,0,0,2,\"410,000\""), f_thousands)
f_semi <- file.path(work, "semi.csv")
writeLines(c("Sample;Treatment;Time;Replicate;CFU", "A;0;0;R1;1,5E+08", "A;0;0;R2;2,5E+08"), f_semi)
full_map <- list(sample = "Sample", concentration = "Treatment", time = "Time", replicate = "Replicate",
                 bio_replicate = "Replicate", cfu = "CFU")
r <- import_cfu_file(f_thousands)
ok("a column of thousands-separated counts is read as numbers",
   identical(as.numeric(r$data$CFU), c(1200000, 1400000, 350000, 410000)), paste(r$data$CFU, collapse = " "))
r <- import_cfu_file(f_semi)
ok("a decimal-comma file is read as numbers", identical(as.numeric(r$data$CFU), c(1.5e8, 2.5e8)) &&
     identical(r$info$csv_format, "semicolon"))
p <- prep_cfu_data(import_cfu_file(f_num)$data, full_map, "", "min", FALSE, TRUE)
ok("scientific notation is read, TNTC, blank and zero are dropped",
   all(c(1.2e8, 3.5e5, 2500000, 4.1e5) %in% p$cfu) && !any(p$cfu <= 0) && !anyNA(p$cfu), paste(p$cfu, collapse = " "))
if (have_old) {
  for (f in c(f_num, f_thousands, f_semi)) {
    new_raw <- import_cfu_file(f)$data
    if (identical(f, f_num)) {
      # Since 0.4.2 a thousands-separated count beside "TNTC" is a number too;
      # 0.4.0 and 0.4.1 dropped that plate. Everything else is as it was.
      ok("numbers.csv    1,400,000 beside TNTC is read, not dropped",
         identical(new_raw$CFU[2], "1400000") && 1400000 %in% prep_cfu_data(new_raw, full_map, "", "min", FALSE, TRUE)$cfu)
      new_raw$CFU[2] <- "1,400,000"
    }
    ok(sprintf("%-14s the table read is the one 0.4.0 read", basename(f)),
       identical(names(new_raw), names(old_raw(f))) &&
         identical(lapply(as.list(new_raw), unclass), lapply(as.list(old_raw(f)), unclass)))
    ok(sprintf("%-14s and the prepared data is identical", basename(f)),
       identical(as.data.frame(prep_cfu_data(new_raw, full_map, "", "min", FALSE, TRUE)),
                 as.data.frame(old$prep_cfu_data(old_raw(f), full_map, "", "min", FALSE, TRUE))))
  }
  for (f in LONG_FIXTURES[LONG_FIXTURES != "cfu_title_rows.csv"]) {
    new_raw <- import_cfu_file(fx(f))$data
    ok(sprintf("%-24s is the table 0.4.0 read, column for column", f),
       identical(names(new_raw), names(old_raw(fx(f)))) &&
         identical(lapply(as.list(new_raw), unclass), lapply(as.list(old_raw(fx(f))), unclass)))
  }
  # Repeated and blank headers in a LONG table get readr's names, as before.
  f_dup <- long_table(c("Sample", "Treatment", "Time", "Replicate", "CFU", "Notes", "Notes", ""),
                      c("s", "d", "t", "r", "v", "x", "x", "x"))
  ok("a long table with repeated and blank headers gets the names 0.4.0 gave it",
     identical(names(import_cfu_file(f_dup)$data), names(old_raw(f_dup))),
     paste(names(import_cfu_file(f_dup)$data), collapse = " | "))
}

cat("\n-- A9. the layout and the sheet belong to the data, not the style --\n")
ok("table_layout and excel_sheet are not plot settings",
   !any(c("table_layout", "excel_sheet", "csv_format") %in% plot_setting_ids))
ok("nor are the column menus", !any(grepl("^col_", plot_setting_ids)))
ok("slider_setting_ids is unchanged by this release",
   !any(c("table_layout", "excel_sheet") %in% slider_setting_ids))

# ===========================================================================
# B. The server, driven like the browser
# ===========================================================================
# Every static input at its UI default, read off the rendered page (as
# test_paper_style.R does), with a low DPI so the measuring devices stay small.
ui_defaults <- function(ui) {
  doc <- xml2::read_html(as.character(htmltools::renderTags(ui)$html))
  out <- list()
  for (n in xml2::xml_find_all(doc, "//input[@id]")) {
    id <- xml2::xml_attr(n, "id"); type <- xml2::xml_attr(n, "type"); cls <- xml2::xml_attr(n, "class")
    type <- if (is.na(type)) "" else type; cls <- if (is.na(cls)) "" else cls
    if (type %in% c("file", "button", "submit", "hidden", "radio")) next
    val <- if (grepl("js-range-slider", cls)) as.numeric(xml2::xml_attr(n, "data-from"))
      else if (type == "checkbox") !is.na(xml2::xml_attr(n, "checked"))
      else if (grepl("shiny-colour-input", cls)) xml2::xml_attr(n, "data-init-value")
      else if (type == "number") suppressWarnings(as.numeric(xml2::xml_attr(n, "value")))
      else { v <- xml2::xml_attr(n, "value"); if (is.na(v)) "" else v }
    out[[id]] <- val
  }
  for (n in xml2::xml_find_all(doc, "//select[@id]")) {
    opts <- xml2::xml_find_all(n, ".//option")
    sel <- opts[!is.na(xml2::xml_attr(opts, "selected"))]
    out[[xml2::xml_attr(n, "id")]] <- xml2::xml_attr(if (length(sel) > 0) sel[[1]] else opts[[1]], "value")
  }
  for (g in xml2::xml_find_all(doc, "//div[contains(@class, 'shiny-input-radiogroup')]")) {
    r <- xml2::xml_find_all(g, ".//input[@type='radio']")
    chk <- r[!is.na(xml2::xml_attr(r, "checked"))]
    out[[xml2::xml_attr(g, "id")]] <- xml2::xml_attr(if (length(chk) > 0) chk[[1]] else r[[1]], "value")
  }
  out
}
defaults <- ui_defaults(app_env$ui)
defaults$download_dpi <- 150
ok("the page has a file picker that accepts Excel",
   grepl("\\.xlsx", as.character(app_env$ui)) && grepl("\\.xls\"|\\.xls,|\\.xls&", as.character(app_env$ui)))
ok("Table layout is not a static input, so no preset or default-input list carries it",
   !("table_layout" %in% names(defaults)) && !("excel_sheet" %in% names(defaults)))

upload <- function(session, path, name = basename(path)) {
  session$setInputs(file = list(datapath = normalizePath(path), name = name))
}
# The column menus, set to what the app's own mapping menu selects.
map_from_guess <- function(session, roles) {
  session$setInputs(col_sample = roles$sample, col_conc = roles$concentration, col_time = roles$time,
                    col_rep = roles$replicate, col_bio_rep = "__same__", col_cfu = roles$cfu)
}
# The filter menus for one plot mode. A menu the page does not show is not sent.
set_mode <- function(session, d, mode) {
  sl <- levels(d$sample); tl <- levels(d$time_min)
  has_time <- !identical(tl, "")
  args <- switch(
    mode,
    combined = c(list(plot_mode = "combined", samples = sl, y_min = NA, y_max = NA), if (has_time) list(times = tl)),
    sample_both = c(list(plot_mode = "sample_both", single_sample = sl[1], y_min = NA, y_max = NA),
                    if (has_time) list(times = tl)),
    sample_time = c(list(plot_mode = "sample_time", single_sample = sl[1], y_min = NA, y_max = NA),
                    if (has_time) list(single_time = tl[1])),
    survival = c(list(plot_mode = "survival", y_min = NA, y_max = NA),
                 if (has_time && length(tl) >= 2) list(samples = sl, surv_scale = "log10",
                                                        surv_baseline = survival_time_levels(d)[1],
                                                        surv_readout = rev(survival_time_levels(d))[1],
                                                        surv_match_replicates = FALSE))
  )
  do.call(session$setInputs, args)
}
MODES <- c("combined", "sample_both", "sample_time", "survival")
OUTPUTS <- c("import_banner", "mapping_ui", "layout_ui", "sheet_ui", "data_status", "filter_ui", "control_ui", "cfu_plot",
             "axis_limit_ui", "canvas_hint", "sample_colour_ui", "time_colour_ui", "bar_color_ui",
             "figure_size_caption", "cleaned_table", "summary_table", "raw_qc_table", "replicate_qc_table",
             "stats_table", "assumption_table", "assumption_note", "omnibus_relationship", "anova_table",
             "figure_qa_table")
DOWNLOADS <- c("download_svg", "download_key_svg", "download_cleaned", "download_summary", "download_qc",
               "download_figure_qa", "download_stats", "download_anova", "download_assumptions",
               "download_manifest", "download_r_script", "download_preset")
svg_of <- function(p) {
  f <- tempfile(tmpdir = work, fileext = ".svg")
  ggsave(f, p, width = 7, height = 4.4, units = "in", device = "svg")
  f
}

# ---------------------------------------------------------------------------
cat("\n-- B1. a new file with the old file's mapping still in the menus (D1) --\n")
shiny::testServer(app, {
  do.call(session$setInputs, defaults)
  # The demo data, mapped.
  map_from_guess(session, import_result()$roles)
  d <- cfu_data()
  ok("the demo data loads and maps", nrow(d) == 36)
  set_mode(session, d, "combined")
  session$setInputs(control_concentration = levels(d$concentration_label)[1])
  ok("and draws", inherits(current_plot(), "ggplot"))

  upload(session, fx("cfu_long_phage.csv"))
  first <- outcome(cfu_data())
  ok("all five menus stale: cfu_data() waits instead of erroring", identical(first, "wait"), first)
  session$setInputs(col_sample = "Strain")
  one <- outcome(cfu_data())
  ok("one menu re-bound, four stale: cfu_data() still waits (the reported repro)", identical(one, "wait"), one)
  stale <- vapply(c(OUTPUTS, "legend_text_ui"), function(o) outcome(output[[o]]), character(1))
  ok("no output shows a raw R error while the mapping is stale", !any(is_raw_error(stale)),
     paste(names(stale)[is_raw_error(stale)], stale[is_raw_error(stale)], collapse = " ; "))
  ok("and none shows the tibble size error", !any(grepl("compatible sizes", stale)))
  for (expr in list(quote(current_plot()), quote(current_stats()), quote(figure_qa()), quote(manifest_payload()),
                    quote(lod_report()), quote(dropped_rows()), quote(legend_text()))) {
    o <- outcome(eval(expr))
    ok(sprintf("%-20s waits", deparse(expr)), identical(o, "wait"), o)
  }
  session$setInputs(col_conc = "Phage", col_time = "Time (min)")
  ok("three re-bound, two stale: still waiting", identical(outcome(cfu_data()), "wait"))
  session$setInputs(col_rep = "Rep", col_cfu = "CFU/mL")
  d <- cfu_data()
  ok("all five re-bound: the new file's data arrives", nrow(d) == 22 && identical(levels(d$sample), c("MG1655", "MG1655 + gp75")),
     paste(nrow(d)))
  # The filters still hold the demo data's sample and timepoint names.
  stale_filter <- outcome(current_plot())
  ok("filters still naming the old file's samples wait too, rather than 'No rows remain'",
     identical(stale_filter, "wait"), stale_filter)
  set_mode(session, d, "combined")
  session$setInputs(control_concentration = levels(d$concentration_label)[1])
  ok("the new file draws once its menus are bound", inherits(current_plot(), "ggplot"))

  # A stale biological-replicate menu is not ready either.
  session$setInputs(col_bio_rep = "Replicate")
  ok("a biological replicate column from the old file waits", identical(outcome(cfu_data()), "wait"))
  session$setInputs(col_bio_rep = "__same__")
  ok("and resolves when re-bound", identical(outcome(cfu_data()), "ok"))
})

# ---------------------------------------------------------------------------
cat("\n-- B2. every fixture, every plot mode, every output --\n")
EXPECT_N <- list("cfu_wide.csv" = 3L, "cfu_w_stacked_blocks.csv" = 3L, "cfu_w_samples_as_cols.csv" = 3L,
                 # One sample of the OD sheet stops being read after 7, 6 and 8 reads in
                 # its three blocks, so its last two timepoints have 2 and 1 replicates.
                 "cfu_w_reps_as_cols.csv" = 3L, "od_sheet_stacked_blocks.csv" = 1:3,
                 "od_sheet_stacked_blocks.xlsx" = 1:3, "dummy_cfu_example.csv" = 3L, "cfu_long.xlsx" = 3L,
                 "cfu_minimal.csv" = 3L, "cfu_counts_sheet.csv" = 3L, "cfu_two_cols.tsv" = 2L,
                 "cfu_title_rows.csv" = 2L, "cfu_long_phage.csv" = c(2L, 3L))
svg_bytes <- list()
for (f in ALL_FIXTURES) {
  cat(sprintf("   %s\n", f))
  shiny::testServer(app, {
    do.call(session$setInputs, defaults)
    upload(session, fx(f))
    res <- import_result()
    ok("  it is read", isTRUE(res$ok), res$message %||% "")
    map_from_guess(session, res$roles)
    ok("  the menus offer the long table's columns, already assigned",
       all(unlist(res$roles) %in% c(names(raw_data()), NONE_COLUMN)) &&
         identical(outcome(output$mapping_ui), "ok") &&
         all(vapply(setdiff(unlist(res$roles), NONE_COLUMN),
                    function(z) grepl(htmltools::htmlEscape(z), output$mapping_ui$html, fixed = TRUE), logical(1))))
    d <- cfu_data()
    session$setInputs(control_concentration = levels(d$concentration_label)[1])
    has_time <- !identical(levels(d$time_min), "")
    can_pair <- has_time && nlevels(d$time_min) >= 2 && !identical(res$roles$replicate, NONE_COLUMN)
    for (m in MODES) {
      set_mode(session, d, m)
      p <- outcome(current_plot())
      if (m == "survival" && !can_pair) {
        ok(sprintf("  %-11s says plainly why it cannot be drawn", m),
           is_message(p) && grepl("Paired survival", p) && !grepl("No rows remain", p), p)
        o <- vapply(c("summary_table", "stats_table", "figure_qa_table"),
                    function(z) outcome(output[[z]]), character(1))
        ok("              and the tables say the same thing", all(grepl("Paired survival", o)), paste(o, collapse = " | "))
        ok("              the filter panel says it once; the snapshot above the figure does not repeat it",
           grepl("Paired survival", output$filter_ui$html, fixed = TRUE) && !nzchar(output$data_status$html %||% ""))
      } else {
        svg <- if (identical(p, "ok")) tryCatch(svg_of(current_plot()), error = function(e) conditionMessage(e)) else p
        ok(sprintf("  %-11s builds a ggplot that renders to SVG", m),
           identical(p, "ok") && inherits(current_plot(), "ggplot") && file.exists(svg) &&
             file_looks_like(svg, "svg") && file.size(svg) > 2000, paste(p, svg))
        if (m == "combined") {
          ok("              n per group is the number of replicates",
             setequal(unique(current_summary()$n), EXPECT_N[[f]]),
             paste(sort(unique(current_summary()$n)), collapse = ","))
          b <- ggplot_build(current_plot())
          strips <- unique(as.character(b$layout$layout$time_min %||% character(0)))
          ok("              no facet strip is blank, NA or invented",
             if (has_time) setequal(strips, levels(droplevels(plot_data()$time_min))) else length(strips) == 0,
             paste(strips, collapse = ","))
          svg_bytes[[f]] <<- readBin(output$download_svg, "raw", 5e6)
        }
        txt <- outcome(legend_text())
        ok("              the legend key and its text starter are there",
           identical(txt, "ok") && nzchar(legend_text()) && identical(outcome(legend_key()), "ok") &&
             all(vapply(key_mapping()$entries$name, function(z) grepl(z, legend_text(), fixed = TRUE), logical(1))) &&
             all(nzchar(key_mapping()$entries$name)),
           paste(txt, tryCatch(legend_text(), error = function(e) "")))
      }
      seen <- vapply(c(OUTPUTS, if (!(m == "survival" && !can_pair)) DOWNLOADS),
                     function(o) outcome(output[[o]]), character(1))
      ok("              no output shows a raw R error", !any(is_raw_error(seen)),
         paste(names(seen)[is_raw_error(seen)], seen[is_raw_error(seen)], collapse = " ; "))
      inner <- vapply(list(quote(current_stats()), quote(current_anova()), quote(figure_qa()),
                           quote(manifest_payload()), quote(reproducible_script()), quote(lod_report()),
                           quote(current_assumptions()), quote(summary_for_export())),
                      function(e) outcome(eval(e)), character(1))
      ok("              nor any reactive behind them", !any(is_raw_error(inner)), paste(inner[is_raw_error(inner)], collapse = " ; "))
    }
    # The key placed on the figure, for the figure a file with missing roles draws.
    set_mode(session, d, "combined")
    session$setInputs(legend_key_on_figure = TRUE)
    ok("  the key can be placed on the figure",
       identical(outcome(current_plot()), "ok") && !is.null(legend_key_grob(current_plot(), dpi = 150)))
    session$setInputs(legend_key_on_figure = FALSE)

    mf <- manifest_payload()
    ok("  the manifest records how the file was read",
       identical(mf$import$table_layout, table_layout_label(res$info$layout)) &&
         identical(mf$import$lines_skipped_above_header, as.integer(res$info$skipped_lines)) &&
         identical(mf$import$file, f) && nzchar(mf$import$roles_set_to_none) && nzchar(mf$import$description))
    scr <- reproducible_script()
    ok("  and so does the header of the recreate script",
       grepl("# How the source file was read:", scr, fixed = TRUE) &&
         grepl(paste0("Table layout:   ", table_layout_label(res$info$layout)), scr, fixed = TRUE))
  })
}

cat("\n-- B3. what each file's banner and figure say --\n")
banner_of <- function(f, layout = NULL, sheet = NULL, name = basename(f)) {
  out <- NULL
  shiny::testServer(app, {
    do.call(session$setInputs, defaults)
    upload(session, f, name)
    if (!is.null(layout)) session$setInputs(table_layout = layout)
    if (!is.null(sheet)) session$setInputs(excel_sheet = sheet)
    res <- import_result()
    if (isTRUE(res$ok)) map_from_guess(session, res$roles)
    out <<- list(html = output$import_banner$html %||% "", ok = isTRUE(res$ok), roles = res$roles,
                 side = paste0(output$mapping_ui$html %||% "", output$filter_ui$html %||% "", output$control_ui$html %||% "",
                               output$data_status$html %||% ""),
                 cfu = outcome(cfu_data()), layout = res$info$layout, sheet = res$info$sheet,
                 mapping_ui = outcome(output$mapping_ui), plot = { session$setInputs(plot_mode = "combined"); outcome(current_plot()) })
  })
  out
}
b <- banner_of(fx("cfu_wide.csv"))
ok("cfu_wide: the banner says it was read wide, and where to change it",
   grepl("Read as a wide table: 2 samples in columns, 3 replicates from repeated column names, &#39;Time (min)&#39; kept as a column. Change it under Table layout.", b$html, fixed = TRUE) ||
     grepl("Read as a wide table: 2 samples in columns, 3 replicates from repeated column names, 'Time (min)' kept as a column. Change it under Table layout.", b$html, fixed = TRUE), b$html)
ok("cfu_wide: and that there is no treatment column", grepl("No treatment column", b$html, fixed = TRUE))
b <- banner_of(fx("cfu_title_rows.csv"))
ok("title rows: the banner says two lines were skipped", grepl("Skipped 2 lines above the header row", b$html, fixed = TRUE), b$html)
ok("title rows: and that there is no time column", grepl("No time column", b$html, fixed = TRUE))
b <- banner_of(fx("cfu_two_cols.tsv"))
ok("Sample + CFU: the banner names all three roles the file lacks",
   grepl("No treatment column", b$html, fixed = TRUE) && grepl("No time column", b$html, fixed = TRUE) &&
     grepl("No replicate column", b$html, fixed = TRUE), b$html)
b <- banner_of(fx("cfu_counts_sheet.csv"))
ok("counts sheet: it stays long, and the banner lists the columns it did not use",
   identical(b$layout, "long") && grepl("Not used:", b$html, fixed = TRUE) && grepl("Dilution", b$html, fixed = TRUE), b$html)
b <- banner_of(fx("dummy_cfu_example.csv"))
ok("a long file with all five roles has nothing to announce", !nzchar(b$html), b$html)

# A file that cannot be read: one sentence in the banner, no menus, no garbage.
b <- banner_of(f_zip)
ok("Excel under a .csv name: the banner carries the sentence",
   !b$ok && grepl("Excel workbook or a zip archive", b$html, fixed = TRUE), b$html)
ok("                         the figure area shows that sentence, not 'No rows remain' and not an error",
   is_message(b$cfu) && grepl("Excel workbook", b$cfu) && is_message(b$plot) && !grepl("No rows remain", b$plot) &&
     identical(b$mapping_ui, "ok"), paste(b$cfu, b$plot, b$mapping_ui))
ok("                         and the sidebar says it once, in the banner: no menus, no filters",
   !nzchar(b$side), b$side)
b <- banner_of(f_text)
ok("a table of text: the plot says which role is missing and what was found (D6)",
   is_message(b$plot) && grepl("Columns found: 'Name', 'Colour'", b$plot, fixed = TRUE) &&
     grepl("CFU column", b$plot, fixed = TRUE) && !grepl("No rows remain", b$plot), b$plot)
ok("                 and the banner carries the same sentence", grepl("does not look like a CFU table", b$html, fixed = TRUE), b$html)
ok("                 the column menus stay, so the role can be assigned",
   grepl("col_cfu", b$side, fixed = TRUE) && grepl("Choose a column", b$side, fixed = TRUE) &&
     !grepl("does not look like", b$side, fixed = TRUE))
f_wrong <- file.path(work, "wrong_cfu.csv")
writeLines(c("Strain,Notes,Reading", "A,cloudy,1e8", "A,clear,2e8", "B,cloudy,3e5"), f_wrong)
shiny::testServer(app, {
  do.call(session$setInputs, defaults)
  upload(session, f_wrong)
  map_from_guess(session, import_result()$roles)
  ok("an unnamed measurement column is still found as the only numeric one",
     identical(import_result()$roles$cfu, "Reading") && nrow(cfu_data()) == 3)
  session$setInputs(col_cfu = "Notes", plot_mode = "combined")
  p <- outcome(current_plot())
  ok("a CFU column of text is named, with one of its cells, instead of 'No rows remain' (D6)",
     is_message(p) && grepl("'Notes'", p, fixed = TRUE) && grepl("'cloudy'", p, fixed = TRUE) &&
       !grepl("No rows remain", p), p)
  seen <- vapply(OUTPUTS, function(o) outcome(output[[o]]), character(1))
  ok("and no output shows a raw R error", !any(is_raw_error(seen)), paste(seen[is_raw_error(seen)], collapse = " ; "))
})

cat("\n-- B4. Table layout set by hand, for every file --\n")
for (f in ALL_FIXTURES) {
  shiny::testServer(app, {
    do.call(session$setInputs, defaults)
    upload(session, fx(f))
    for (lay in c("long", "wide_samples", "wide_reps", "auto")) {
      session$setInputs(table_layout = lay)
      res <- import_result()
      if (isTRUE(res$ok)) map_from_guess(session, res$roles)
      d <- tryCatch(cfu_data(), error = function(e) NULL)
      if (!is.null(d)) {
        set_mode(session, d, "combined")
        session$setInputs(control_concentration = levels(d$concentration_label)[1])
      }
      seen <- c(vapply(c("import_banner", "mapping_ui", "data_status", "filter_ui", "cleaned_table", "summary_table",
                         "stats_table", "figure_qa_table"), function(o) outcome(output[[o]]), character(1)),
                plot = outcome(current_plot()))
      ok(sprintf("%-32s as %-12s gives a figure or a sentence, never an error", f, lay),
         !any(is_raw_error(seen)) && (identical(seen[["plot"]], "ok") || is_message(seen[["plot"]])) &&
           !grepl("No rows remain", seen[["plot"]]),
         paste(names(seen)[seen != "ok"], seen[seen != "ok"], collapse = " ; "))
      if (lay == "auto") ok("                                 back on automatic it draws again", identical(seen[["plot"]], "ok"), seen[["plot"]])
    }
  })
}
shiny::testServer(app, {
  do.call(session$setInputs, defaults)
  upload(session, fx("cfu_w_reps_as_cols.csv"))
  session$setInputs(table_layout = "wide_samples")
  ok("a layout set by hand is used", identical(import_result()$info$layout, "wide_samples") &&
       identical(import_result()$info$layout_how, "set by hand"))
  ok("and a leading column that is not time is kept as the treatment, not dropped",
     identical(import_result()$roles$concentration, "Strain"), import_result()$roles$concentration)
  upload(session, fx("dummy_cfu_example.csv"))
  ok("a new file starts from automatic detection again",
     identical(layout_choice(), "auto") && identical(import_result()$info$layout, "long") &&
       identical(import_result()$info$layout_how, "detected automatically"))
})

cat("\n-- B5. long files give the data 0.4.0 gave --\n")
same_as_old <- function(f, roles, old_map) {
  got <- NULL
  shiny::testServer(app, {
    do.call(session$setInputs, defaults)
    upload(session, fx(f))
    map_from_guess(session, import_result()$roles)
    got <<- list(guess = import_result()$roles, data = cfu_data())
  })
  want <- old$prep_cfu_data(old_raw(fx(f)), old_map,
                            treatment_unit = defaults$treatment_unit, time_unit = defaults$time_unit,
                            append_treatment_unit = isTRUE(defaults$append_treatment_unit),
                            append_time_unit = isTRUE(defaults$append_time_unit))
  list(got = got, want = want)
}
if (have_old) {
  x <- same_as_old("dummy_cfu_example.csv", NULL,
                   list(sample = "Group", concentration = "Treatment", time = "Timepoint", replicate = "Replicate",
                        bio_replicate = "Replicate", cfu = "CFU"))
  ok("dummy_cfu_example.csv: cfu_data() is identical to 0.4.0",
     identical(as.data.frame(x$got$data), as.data.frame(x$want)) && identical(x$got$data, x$want))
  x <- same_as_old("cfu_long_phage.csv", NULL,
                   list(sample = "Strain", concentration = "Phage", time = "Time (min)", replicate = "Rep",
                        bio_replicate = "Rep", cfu = "CFU/mL"))
  ok("cfu_long_phage.csv: cfu_data() is identical to 0.4.0 with the same five columns mapped",
     identical(as.data.frame(x$got$data), as.data.frame(x$want)) && identical(x$got$data, x$want))
  # 0.4.0 could not leave a role out; it mapped the missing ones to the first
  # column. The columns that do not depend on that choice must be unchanged.
  x <- same_as_old("cfu_minimal.csv", NULL,
                   list(sample = "Strain", concentration = "Strain", time = "Strain", replicate = "Rep",
                        bio_replicate = "Rep", cfu = "CFU/mL"))
  keep <- c("sample", "replicate", "bio_replicate", "cfu", "lod_substituted", "log10_cfu")
  ok("cfu_minimal.csv: sample, replicate and CFU are what 0.4.0 read",
     identical(as.data.frame(x$got$data)[keep], as.data.frame(x$want)[keep]))
  ok("cfu_minimal.csv: but treatment and time are one unlabelled group, not a copy of the sample",
     identical(levels(x$got$data$concentration_label), "") && identical(levels(x$got$data$time_min), "") &&
       nlevels(x$want$time_min) == 2)
}

cat("\n-- B6. Excel gives the figure the CSV gives (D4) --\n")
if (have_xl) {
  ok("cfu_long.xlsx renders byte for byte the SVG dummy_cfu_example.csv renders",
     length(svg_bytes[["cfu_long.xlsx"]]) > 2000 &&
       identical(svg_bytes[["cfu_long.xlsx"]], svg_bytes[["dummy_cfu_example.csv"]]))
  ok("the stacked OD workbook renders byte for byte the SVG its CSV renders",
     length(svg_bytes[["od_sheet_stacked_blocks.xlsx"]]) > 2000 &&
       identical(svg_bytes[["od_sheet_stacked_blocks.xlsx"]], svg_bytes[["od_sheet_stacked_blocks.csv"]]))
} else skip("the Excel figures", "readxl is not installed")
if (have_xl && have_writexl) {
  b <- banner_of(f_two)
  ok("a workbook with two sheets says which one was read",
     grepl("Notes", b$html, fixed = TRUE) && grepl("one of 2", b$html, fixed = TRUE) && identical(b$cfu, "ok"), b$html)
  b <- banner_of(f_two, sheet = "Second")
  ok("and reads the other one when the Sheet menu says so", identical(b$sheet, "Second") && identical(b$cfu, "ok"), b$cfu)
  shiny::testServer(app, {
    do.call(session$setInputs, defaults)
    upload(session, f_two)
    ok("the Sheet menu appears for a workbook with more than one sheet",
       grepl("excel_sheet", output$sheet_ui$html %||% "", fixed = TRUE) && grepl("Second", output$sheet_ui$html, fixed = TRUE))
    upload(session, fx("cfu_long.xlsx"))
    ok("and not for a workbook with one sheet, nor for a CSV", !grepl("excel_sheet", output$sheet_ui$html %||% "", fixed = TRUE))
  })
}

cat("\n-- B7. statistics, summary, QC and exports with roles missing (D2) --\n")
shiny::testServer(app, {
  do.call(session$setInputs, defaults)
  upload(session, fx("cfu_minimal.csv"))
  map_from_guess(session, import_result()$roles)
  d <- cfu_data()
  set_mode(session, d, "combined")
  st <- current_stats()
  ok("no treatment, no time: the two samples are compared directly",
     nrow(st) == 1 && identical(st$contrast, "MG1655 - MG1655 + gp75") && is.finite(st$p.value) &&
       st$n_a == 3 && st$n_b == 3, paste(names(st), collapse = ","))
  ok("the test counts three biological replicates a side", identical(st$unit_of_replication, "biological replicate"))
  want_p <- t.test(log10(c(1.2e8, 1.4e8, 1.1e8)), log10(c(3.5e5, 4.1e5, 2.9e5)))$p.value
  ok("and its p value is the Welch test on the six source cells", isTRUE(all.equal(st$p.value, want_p)),
     paste(st$p.value, want_p))
  sm <- summary_for_export()
  ok("the summary has one row per sample with n = 3 and an SD",
     nrow(sm) == 2 && all(sm$n == 3) && all(is.finite(sm$sd_log10_cfu)))
  ok("the QC table counts 3 replicates per group", all(qc_summary(cfu_data())$replicates == 3))
  an <- current_anova()
  ok("the omnibus table has a sample term", nrow(an) > 0 && any(grepl("sample", an$term)))
  p <- current_plot()
  b <- ggplot_build(p)
  ok("the figure has no facet and no x title naming a treatment",
     !("time_min" %in% names(b$layout$layout)) && is.null(p$labels$x), paste(p$labels$x))
  ok("the stars are drawn", nrow(current_annotation()) == 1)
  ok("the caption does not mention a timepoint or 'NA'", !grepl("NA", p$labels$caption %||% ""))
  session$setInputs(x_label = "Strain background")
  ok("an x title the user typed is kept", identical(current_plot()$labels$x, "Strain background"))
  session$setInputs(x_label = "Treatment")
  ok("no timepoint colour picker is offered for a timepoint with no name",
     identical(current_levels()$times, character(0)) && grepl("no time column", output$time_colour_ui$html))
  ok("no timepoint or control-treatment menu is offered",
     !grepl("times", output$filter_ui$html, fixed = TRUE) && !nzchar(output$control_ui$html %||% ""))
  # Other comparisons say what they need rather than failing.
  for (cmp in c("time", "concentration_vs_control", "concentration_all", "survival_vs_zero")) {
    session$setInputs(comparison = cmp)
    s <- current_stats()
    ok(sprintf("comparison '%s' explains itself in the table and the figure still builds", cmp),
       "message" %in% names(s) && nzchar(s$message[1]) && identical(outcome(current_plot()), "ok"))
  }
  session$setInputs(comparison = "auto")
  for (meth in c("student", "wilcoxon", "emmeans", "emmeans_tukey", "emmeans_dunnett")) {
    session$setInputs(stats_method = meth)
    ok(sprintf("statistics run with method '%s'", meth),
       identical(outcome(current_stats()), "ok") && nrow(current_stats()) >= 1 && identical(outcome(current_anova()), "ok") &&
         identical(outcome(current_plot()), "ok"))
  }
  session$setInputs(stats_method = "welch")
  # Per-bar colours key on what the file has.
  session$setInputs(bar_color_mode = "manual")
  ok("per-bar colour keys name the sample, not an empty treatment",
     identical(visible_bar_keys(), c("MG1655", "MG1655 + gp75")) && identical(outcome(current_plot()), "ok") &&
       identical(outcome(output$bar_color_ui), "ok"), paste(visible_bar_keys(), collapse = " | "))
  ok("and the legend text starter lists every bar of a figure coloured bar by bar",
     identical(key_mapping()$entries$name, c("MG1655", "MG1655 + gp75")) &&
       grepl("^MG1655 \\(.*; MG1655 \\+ gp75 \\(", legend_text()), legend_text())
  session$setInputs(bar_color_mode = "group")

  # The slide-by-slide and animated builds draw the same figure group by group.
  steps <- nrow(reveal_data(plot_data(), current_summary(), "combined")$groups)
  built <- vapply(seq_len(steps), function(i) outcome(ggplot_build(make_reveal_plot(
    plot_data(), current_summary(), "combined", input$y_mode, input$error_type, input, step = i,
    sample_palette = colour_registry()$samples, time_palette = colour_registry()$times))), character(1))
  ok("each reveal step builds with no treatment and no time", steps == 2 && all(built == "ok"), paste(built, collapse = " | "))
  if (requireNamespace("officer", quietly = TRUE)) {
    f <- outcome(output$download_reveal_pptx)
    ok("the reveal slides are written", identical(f, "ok") && file.size(output$download_reveal_pptx) > 10000, f)
    ok("and the PowerPoint slide", identical(outcome(output$download_pptx), "ok"))
  } else skip("PowerPoint exports with roles missing", "officer is not installed")
  if (requireNamespace("gganimate", quietly = TRUE) && requireNamespace("gifski", quietly = TRUE)) {
    session$setInputs(animation_fps = 2, animation_duration = 1, animation_dpi = 50)
    f <- outcome(output$download_gif)
    ok("the animated GIF is written", identical(f, "ok") && file.size(output$download_gif) > 1000, f)
  } else skip("the animated GIF with roles missing", "gganimate or gifski is not installed")

  # One bar with nothing to name it by: per-bar colouring still has a key name.
  set_mode(session, d, "sample_time")
  session$setInputs(bar_color_mode = "manual")
  ok("a single bar with no treatment and no time is keyed 'All bars' when coloured bar by bar",
     identical(visible_bar_keys(), "All bars") && identical(outcome(current_plot()), "ok") &&
       identical(outcome(output$bar_color_ui), "ok") && grepl("^All bars \\(", legend_text()) &&
       identical(outcome(legend_key()), "ok"),
     paste(visible_bar_keys(), collapse = "|"))
  session$setInputs(bar_color_mode = "group")
  set_mode(session, d, "combined")

  ok("the caption names the test that ran between the samples",
     grepl("Welch t-test", current_plot()$labels$caption, fixed = TRUE))
  set_mode(session, d, "sample_both")
  km <- key_mapping()
  ok("one sample, no time column: one colour, named by the sample",
     identical(km$variable, "key_group") && identical(km$entries$name, "MG1655") &&
       grepl("^MG1655 \\(", legend_text()))
  ok("and the caption does not claim a test between timepoints that do not exist",
     "message" %in% names(current_stats()) && !grepl("t-test", current_plot()$labels$caption, fixed = TRUE),
     current_plot()$labels$caption)
  set_mode(session, d, "sample_time")
  ok("nor a test between treatments that do not exist",
     !grepl("t-test", current_plot()$labels$caption, fixed = TRUE), current_plot()$labels$caption)
  set_mode(session, d, "sample_both")

  # The no-replicate file: rows are counted, and labelled as technical.
  upload(session, fx("cfu_two_cols.tsv"))
  map_from_guess(session, import_result()$roles)
  d <- cfu_data()
  set_mode(session, d, "combined")
  st <- current_stats()
  ok("no replicate column: two rows per sample give n = 2 a side and a test",
     nrow(st) == 1 && st$n_a == 2 && st$n_b == 2 && is.finite(st$p.value))
  ok("labelled technical replicates only, in the table and in the caption",
     grepl("technical", st$unit_of_replication) && grepl("technical replicates only", current_plot()$labels$caption))
  ok("error bars exist", all(is.finite(current_summary()$sd_y)))
  ok("the Figure QA says the unit of replication needs review",
     identical(figure_qa()$status[figure_qa()$check == "Unit of replication"], "Review"))
})

# Paired survival needs a time column, two timepoints and a replicate column.
shiny::testServer(app, {
  do.call(session$setInputs, defaults)
  upload(session, fx("cfu_long_phage.csv"))
  session$setInputs(col_sample = "Strain", col_conc = "Phage", col_time = "Time (min)", col_rep = NONE_COLUMN,
                    col_bio_rep = "__same__", col_cfu = "CFU/mL")
  d <- cfu_data()
  session$setInputs(control_concentration = levels(d$concentration_label)[1])
  set_mode(session, d, "survival")
  session$setInputs(samples = levels(d$sample), surv_baseline = "0 min", surv_readout = "30 min")
  p <- outcome(current_plot())
  ok("survival with a time column but no replicate column is refused: pairing rows by order would invent pairs",
     is_message(p) && grepl("no replicate column to pair", p), p)
  ok("the filter panel says the same", grepl("no replicate column to pair", output$filter_ui$html, fixed = TRUE))
  set_mode(session, d, "combined")
  ok("absolute CFU still draws for that file", identical(outcome(current_plot()), "ok") &&
       setequal(unique(current_summary()$n), c(2L, 3L)))
  session$setInputs(col_rep = "Rep")
  set_mode(session, cfu_data(), "survival")
  ok("with the replicate column mapped, survival draws", identical(outcome(current_plot()), "ok") && is_survival_frame(plot_data()))

  session$setInputs(times = "0 min")
  set_mode(session, cfu_data(), "combined")
  session$setInputs(col_time = NONE_COLUMN)
  d <- cfu_data()
  set_mode(session, d, "survival")
  p <- outcome(current_plot())
  ok("survival with the time column set to (none) says it has no time column",
     is_message(p) && grepl("no time column", p), p)
})

cat("\n-- B8. the bundle says what produced it --\n")
bundle_of <- function(f) {
  ex <- file.path(work, paste0("bundle_", gsub("[^A-Za-z0-9]+", "_", f)))
  dir.create(ex, recursive = TRUE, showWarnings = FALSE)
  info <- NULL
  shiny::testServer(app, {
    do.call(session$setInputs, defaults)
    session$setInputs(bundle_gif = FALSE)
    upload(session, fx(f))
    map_from_guess(session, import_result()$roles)
    d <- cfu_data()
    set_mode(session, d, "combined")
    session$setInputs(control_concentration = levels(d$concentration_label)[1])
    z <- output$download_all
    zip::unzip(z, exdir = ex)
    file.copy(output$download_svg, file.path(ex, "app_figure.svg"), overwrite = TRUE)
    info <<- list(legend_text = legend_text(), width = export_width(), height = export_height())
  })
  c(list(dir = ex), info)
}
check_bundle <- function(f, layout_line, none_line, reshaped) {
  b <- bundle_of(f)
  ex <- b$dir
  have <- list.files(ex)
  readme <- paste(readLines(file.path(ex, "README.txt"), warn = FALSE), collapse = "\n")
  ok(sprintf("%s: the bundle has every table, the figure and the key", f),
     all(c("figure.svg", "figure.png", "legend_key.svg", "legend_key.png", "legend_text.txt", "data_cleaned.csv",
           "data_plotted.csv", "summary.csv", "statistics.csv", "anova.csv", "qc_replicates.csv", "figure_qa.csv",
           "assumption_diagnostics.csv", "recreate_figure.R", "plot_preset.json", "analysis_manifest.json",
           "README.txt") %in% have) && !grepl("NOT INCLUDED", readme, fixed = TRUE),
     paste(setdiff(c("figure.svg", "legend_key.svg", "summary.csv", "statistics.csv", "anova.csv"), have), collapse = ","))
  ok("   the README says how the file was read",
     grepl("HOW THE FILE WAS READ", readme, fixed = TRUE) && grepl(layout_line, readme, fixed = TRUE) &&
       grepl(none_line, readme, fixed = TRUE) && grepl(f, readme, fixed = TRUE) &&
       (!reshaped || grepl("Reshaped:       Read as a wide table", readme, fixed = TRUE)), readme)
  mj <- jsonlite::read_json(file.path(ex, "analysis_manifest.json"))
  ok("   the manifest JSON does too",
     grepl(sub("^.*: +", "", sub(" \\(.*$", "", layout_line)), mj$import$table_layout, fixed = TRUE) &&
       identical(mj$import$file, f) && identical(mj$app_version, "0.4.1") &&
       grepl(sub("^.*: ", "", none_line), mj$import$roles_set_to_none, fixed = TRUE),
     paste(mj$import$table_layout, mj$import$roles_set_to_none))
  pj <- jsonlite::read_json(file.path(ex, "plot_preset.json"))
  ok("   the preset carries no layout, sheet or column choice",
     !any(c("table_layout", "excel_sheet", "csv_format") %in% names(pj$settings)) && !any(grepl("^col_", names(pj$settings))))
  scr <- readLines(file.path(ex, "recreate_figure.R"), warn = FALSE)
  ok("   recreate_figure.R records it in its header",
     any(grepl("# How the source file was read:", scr, fixed = TRUE)) && any(grepl(layout_line, scr, fixed = TRUE)) &&
       any(grepl(none_line, scr, fixed = TRUE)))
  # A fresh R session: the script must not lean on anything this process holds.
  # One extra line writes the rebuilt figure as SVG at the app's export size.
  writeLines(c(scr, sprintf("ggsave('recreated.svg', obj, width = %s, height = %s, units = 'in', device = 'svg')",
                            deparse(b$width), deparse(b$height))), file.path(ex, "recreate_and_svg.R"))
  old_wd <- setwd(ex)
  res <- suppressWarnings(system2(rscript, c("-e", shQuote("source('recreate_and_svg.R')")), stdout = TRUE, stderr = TRUE))
  setwd(old_wd)
  ok("   recreate_figure.R runs in a fresh R session", identical(as.integer(attr(res, "status") %||% 0L), 0L),
     paste(tail(res, 6), collapse = "\n"))
  ok("   and writes the figure and the key",
     file_looks_like(file.path(ex, "cfu_plot_recreated.png"), "png") && file_looks_like(file.path(ex, "legend_key_recreated.png"), "png"))
  rec_txt <- if (file.exists(file.path(ex, "legend_text_recreated.txt")))
    paste(readLines(file.path(ex, "legend_text_recreated.txt"), warn = FALSE), collapse = "\n") else ""
  ok("   the recreated legend text is the app's", identical(rec_txt, b$legend_text), rec_txt)
  ok("   the recreated figure is byte for byte the SVG the app exported",
     file.exists(file.path(ex, "recreated.svg")) &&
       identical(readBin(file.path(ex, "recreated.svg"), "raw", 5e6), readBin(file.path(ex, "app_figure.svg"), "raw", 5e6)))
  plotted <- read.csv(file.path(ex, "data_plotted.csv"), check.names = FALSE)
  ok("   the plotted data in the bundle has n = 3 in every group",
     all(table(plotted$sample, plotted$time_raw, useNA = "ifany")[table(plotted$sample, plotted$time_raw, useNA = "ifany") > 0] == 3))
}
if (requireNamespace("zip", quietly = TRUE) && requireNamespace("jsonlite", quietly = TRUE)) {
  check_bundle("cfu_minimal.csv", "Table layout:   long (one row per plate) (detected automatically)",
               "Roles with no column: treatment, time", reshaped = FALSE)
  check_bundle("cfu_wide.csv", "Table layout:   wide, samples in columns (detected automatically)",
               "Roles with no column: treatment", reshaped = TRUE)
  check_bundle("cfu_w_reps_as_cols.csv", "Table layout:   wide, replicates in columns (detected automatically)",
               "Roles with no column: treatment, time", reshaped = TRUE)
} else skip("the bundle", "zip or jsonlite is not installed")

cat("\n-- B9. the version is 0.4.1 everywhere it lives --\n")
ok("APP_VERSION", identical(APP_VERSION, "0.4.1"))
ok("CITATION.cff", any(grepl("^version: \"0.4.1\"", readLines("CITATION.cff", warn = FALSE))))
ok("README.md", any(grepl("Version 0.4.1", readLines("README.md", warn = FALSE), fixed = TRUE)))
ok("CHANGELOG.md", any(grepl("^## 0\\.4\\.1 .* 2026-11-30", readLines("CHANGELOG.md", warn = FALSE))))

unlink(work, recursive = TRUE)
if (file.exists("Rplots.pdf")) unlink("Rplots.pdf")

cat(sprintf("\n%s\n", strrep("-", 60)))
if (fails == 0) cat("ALL DATA LOADING TESTS PASSED\n") else {
  cat(sprintf("%d TEST(S) FAILED\n", fails)); quit(status = 1)
}
