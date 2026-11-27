# Writes od_sheet_stacked_blocks.csv and its .xlsx twin. Run from the project
# root:  Rscript tests/fixtures/make_od_sheet_stacked_blocks.R
#
# A SYNTHETIC sheet in the shape a plate-reader growth curve is often kept in:
# a Time column that restarts for each of three stacked replicate blocks, one
# column per sample, and one sample that stops being read early, which leaves
# trailing blank cells in its column. Every value is made up here -- a logistic
# curve, a decline for the two "phage" samples, and noise from a fixed seed --
# and none is taken from anybody's data.
#
# The CSV is written the way Excel writes "CSV UTF-8": a byte-order mark and
# CRLF line ends. tests/test_data_loading.R reads both files; .gitattributes
# keeps them byte for byte.

set.seed(20261126)

times <- seq(0, 300, by = 10)            # 31 reads per block
blocks <- 3
stop_after <- c(7, 6, 8)                 # reads of the third sample, per block

logistic <- function(t, top, rate, mid) top / (1 + exp(-rate * (t - mid)))

one_block <- function(b) {
  noise <- function() exp(rnorm(length(times), 0, 0.03))
  host <- (0.05 + logistic(times, 2.6, 0.035, 110)) * noise()
  # Grows with the host, then clears.
  phage_a <- (0.05 + logistic(times, 1.1, 0.045, 70) * (1 - logistic(times, 0.92, 0.05, 190))) * noise()
  # Collapses early and is not read after that.
  phage_b <- (0.05 + logistic(times, 0.5, 0.06, 40)) * noise()
  phage_b[seq_along(times) > stop_after[b]] <- NA
  data.frame(Time = times, Host = host, `Host + phage A` = phage_a, `Host + phage B` = phage_b,
             check.names = FALSE)
}

sheet <- do.call(rbind, lapply(seq_len(blocks), one_block))
# Five decimals, as a reader exports them; the workbook holds the same numbers
# the CSV text parses to.
cell <- function(x) ifelse(is.na(x), "", sprintf("%.5f", x))
for (nm in names(sheet)[-1]) sheet[[nm]] <- as.numeric(ifelse(is.na(sheet[[nm]]), NA, sprintf("%.5f", sheet[[nm]])))

dir <- file.path("tests", "fixtures")
lines <- c(paste(names(sheet), collapse = ","),
           paste(sheet$Time, cell(sheet[[2]]), cell(sheet[[3]]), cell(sheet[[4]]), sep = ","))
con <- file(file.path(dir, "od_sheet_stacked_blocks.csv"), "wb")
writeBin(as.raw(c(0xEF, 0xBB, 0xBF)), con)
writeBin(charToRaw(paste0(paste(lines, collapse = "\r\n"), "\r\n")), con)
close(con)

if (requireNamespace("writexl", quietly = TRUE)) {
  writexl::write_xlsx(list(Sheet1 = sheet), file.path(dir, "od_sheet_stacked_blocks.xlsx"))
} else {
  message("writexl is not installed, so od_sheet_stacked_blocks.xlsx was not rewritten.")
}
cat(nrow(sheet), "rows,", sum(is.na(sheet)), "blank cells\n")
