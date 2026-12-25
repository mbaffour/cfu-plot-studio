suppressPackageStartupMessages({
  suppressWarnings(library(shiny))
  suppressWarnings(library(ggplot2))
  suppressWarnings(library(dplyr))
  suppressWarnings(library(readr))
  suppressWarnings(library(emmeans))
  suppressWarnings(library(broom))
  suppressWarnings(library(DT))
  suppressWarnings(library(colourpicker))
})

demo_file <- "dummy_cfu_example.csv"

# One version string for the whole app. A bundle whose manifest cannot name the
# code that produced it is not reproducible, so this constant is the single
# source of truth for the UI footer, the manifest, the bundle README and
# CITATION.cff -- bump all of them together.
APP_VERSION <- "0.4.2"

# Git SHA of the working tree, when the app is run from a checkout. Absent in a
# plain download, which is why it is optional rather than part of APP_VERSION.
app_git_sha <- function() {
  sha <- tryCatch(
    suppressWarnings(system2("git", c("rev-parse", "--short", "HEAD"),
                             stdout = TRUE, stderr = FALSE)),
    error = function(e) character(0)
  )
  if (length(sha) != 1 || !nzchar(sha)) NA_character_ else sha
}

app_version_line <- function() {
  sha <- app_git_sha()
  if (is.na(sha)) paste0("CFU Plot Studio ", APP_VERSION)
  else paste0("CFU Plot Studio ", APP_VERSION, " (", sha, ")")
}

`%||%` <- function(x, y) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) y else x
}

axis_limit <- function(x) {
  if (is.null(x) || length(x) == 0 || is.na(x) || !is.finite(x)) NA_real_ else as.numeric(x)
}

clean_names <- function(x) {
  trimws(x)
}

MM_PER_INCH <- 25.4

# Screen pixels per figure inch for the preview. The preview canvas is sized to
# export_inches * PREVIEW_PPI and the device resolution is set to the same
# number, so a 7 pt tick label occupies the same fraction of the figure on
# screen as it will in the exported file. Fixed rather than user-adjustable
# because renderPlot() forces `res` once and never re-reads it.
PREVIEW_PPI <- 144

# Figure width/height are entered in whichever unit the user picked, but every
# export path (ggsave, officer, gifski) wants inches. Convert at the boundary so
# there is exactly one place where the unit is interpreted.
size_to_inches <- function(x, units, fallback = NA_real_) {
  x <- suppressWarnings(as.numeric(x))
  if (length(x) != 1 || is.na(x) || !is.finite(x) || x <= 0) return(fallback)
  if (identical(units, "mm")) x / MM_PER_INCH else x
}

# Where a figure of this size goes on a slide: centred, never enlarged.
slide_placement <- function(width, height, slide) {
  scale <- min(1, slide$width / width, slide$height / height)
  w <- width * scale; h <- height * scale
  list(left = (slide$width - w) / 2, top = (slide$height - h) / 2, width = w, height = h, scale = scale)
}

# Emit a live function's own source into the exported reproducible script, so
# the script and the app can never drift apart.
exported_function_source <- function(name) {
  # Resolve in the environment these helpers were defined in, which is the app's
  # top level whether it was sourced or run by shiny::runApp().
  fn <- get(name, envir = environment(exported_function_source))
  lhs <- if (make.names(name) == name) name else paste0("`", name, "`")
  paste0(lhs, " <- ", paste(deparse(fn), collapse = "\n"))
}

# ---------------------------------------------------------------------------
# Fixed panel geometry
# ---------------------------------------------------------------------------
# ggplot sizes the PANEL last: it takes whatever is left after the legend, the
# titles, the axis labels and the caption have claimed their space. Two figures
# exported at the same width therefore have different-sized data areas the
# moment their legends differ -- measured on a 7 x 4.4 in figure, a long legend
# and a three-line caption shrink the panel from 5.62 x 3.62 in to 4.31 x 3.29,
# a 30% change in width with identical data. Panels that are meant to be
# compared side by side cannot be built that way.
#
# Pinning the panel cells to absolute units inverts the priority: the data area
# is fixed and the figure grows around it.
fix_panel_size <- function(p, panel_w_in, panel_h_in) {
  g <- if (inherits(p, "gtable")) p else ggplot2::ggplotGrob(p)
  lay <- g$layout[grepl("^panel", g$layout$name), , drop = FALSE]
  if (nrow(lay) == 0) return(g)
  if (is.finite(panel_w_in) && panel_w_in > 0) {
    g$widths[unique(lay$l)] <- grid::unit(panel_w_in, "in")
  }
  if (is.finite(panel_h_in) && panel_h_in > 0) {
    g$heights[unique(lay$t)] <- grid::unit(panel_h_in, "in")
  }
  g
}

# Measuring text-shaped grobs needs an open device, and the answer depends on
# its resolution. Do the measuring on a throwaway device matching the export so
# the number does not drift between the preview and the file.
with_measure_device <- function(expr, dpi = 300) {
  f <- tempfile(fileext = ".png")
  grDevices::png(f, width = 30, height = 30, units = "in", res = max(72, dpi))
  on.exit({grDevices::dev.off(); unlink(f)}, add = TRUE)
  force(expr)
}

# Total figure size a pinned gtable needs. A cell still measured in "null" units
# has no intrinsic size and converts to zero, which would silently understate
# the total, so those are counted and reported rather than dropped.
gtable_size_in <- function(g, dpi = 300) {
  with_measure_device({
    w <- sum(grid::convertWidth(g$widths, "in", valueOnly = TRUE))
    h <- sum(grid::convertHeight(g$heights, "in", valueOnly = TRUE))
    list(
      width = w, height = h,
      unresolved = sum(as.character(grid::unitType(g$widths)) == "null") +
                   sum(as.character(grid::unitType(g$heights)) == "null")
    )
  }, dpi = dpi)
}

# ---------------------------------------------------------------------------
# Export post-conditions
# ---------------------------------------------------------------------------
# ggsave() reports a dead graphics device as a WARNING, not an error: on macOS
# without XQuartz, `cairo_pdf` emits "failed to load cairo DLL", writes nothing,
# and returns cleanly. The download handler then hands the browser an empty
# file and the bundle silently loses figure.pdf. capabilities("cairo") is TRUE
# on exactly those machines, so it cannot be used as a guard -- the only
# reliable test is to look at the bytes that were written.
file_looks_like <- function(path, kind) {
  if (is.null(path) || !file.exists(path)) return(FALSE)
  size <- file.info(path)$size
  if (!isTRUE(is.finite(size)) || size <= 0) return(FALSE)
  if (is.null(kind)) return(TRUE)
  head_bytes <- function(n) {
    con <- file(path, "rb")
    on.exit(close(con), add = TRUE)
    readBin(con, "raw", n)
  }
  switch(
    kind,
    pdf = identical(rawToChar(head_bytes(4)), "%PDF"),
    png = identical(as.integer(head_bytes(4)), c(137L, 80L, 78L, 71L)),
    svg = any(grepl("<svg", readLines(path, n = 8, warn = FALSE), fixed = TRUE)),
    TRUE
  )
}

# Device chain per export format, most preferred first. cairo_pdf embeds fonts
# and honours alpha; the base pdf device does neither as well, so it is a
# fallback that has to be announced rather than a silent equivalent.
plot_device_chain <- function(kind) {
  switch(
    kind,
    png = list(png = "png"),
    svg = list(svg = "svg"),
    pdf = list(cairo_pdf = grDevices::cairo_pdf, pdf = grDevices::pdf),
    stats::setNames(list(kind), kind)
  )
}

# Try each device in turn and return the first that actually produced a readable
# file. Never leaves a zero-byte file behind: a caller that gets ok = FALSE must
# report the failure rather than ship an empty export.
ggsave_checked <- function(filename, plot, kind, width, height, units = "in", dpi = 300,
                           devices = plot_device_chain(kind)) {
  notes <- character(0)
  for (i in seq_along(devices)) {
    dev_name <- names(devices)[i] %||% "device"
    unlink(filename)
    err <- tryCatch(
      withCallingHandlers(
        {
          ggplot2::ggsave(filename = filename, plot = plot, width = width, height = height,
                          units = units, dpi = dpi, device = devices[[i]])
          NULL
        },
        warning = function(w) {
          notes <<- c(notes, paste0(dev_name, ": ", conditionMessage(w)))
          invokeRestart("muffleWarning")
        }
      ),
      error = function(e) paste0(dev_name, ": ", conditionMessage(e))
    )
    if (!is.null(err)) {
      notes <- c(notes, err)
      next
    }
    if (file_looks_like(filename, kind)) {
      return(list(
        ok = TRUE, device = dev_name, fallback = i > 1L,
        notes = notes,
        message = if (i > 1L) paste0(
          "The ", names(devices)[1], " device is unavailable on this machine, so the ",
          toupper(kind), " was written with the ", dev_name,
          " device instead. Fonts are not embedded; check the file before submitting it."
        ) else NA_character_
      ))
    }
    notes <- c(notes, paste0(dev_name, ": produced no readable ", kind, "."))
  }
  unlink(filename)
  list(ok = FALSE, device = NA_character_, fallback = FALSE, notes = notes,
       message = paste0("No available graphics device could write a ", kind, ": ",
                        paste(notes, collapse = " | ")))
}

format_figure_size <- function(width_in, height_in, dpi) {
  if (!is.finite(width_in) || !is.finite(height_in)) return("Figure size is not set.")
  sprintf(
    "%.2f x %.2f in  (%.0f x %.0f mm)  at %s DPI  =  %d x %d px",
    width_in, height_in, width_in * MM_PER_INCH, height_in * MM_PER_INCH,
    if (is.finite(dpi)) format(dpi) else "?",
    round(width_in * dpi), round(height_in * dpi)
  )
}

# `fallback` is what comes back when no header matches. It used to be the first
# column, always: a file with no treatment, time or replicate column then had
# all three silently mapped to its sample column. The mapping menus now pass
# "no such column" instead (see guess_roles).
guess_column <- function(cols, candidates, fallback = cols[1]) {
  # Lowercase BEFORE stripping to [a-z0-9], or every capital letter in a header is
  # deleted rather than folded ("CFU" -> "", "Sample" -> "ample").
  norm <- function(x) gsub("[^a-z0-9]+", "", tolower(x))
  cols_clean <- norm(cols)
  candidates_clean <- norm(candidates)
  candidates_clean <- candidates_clean[nzchar(candidates_clean)]

  hit <- match(candidates_clean, cols_clean, nomatch = 0)
  if (any(hit > 0)) return(cols[hit[hit > 0][1]])

  # Fall back to a header that contains a candidate, so real bench headers like
  # "inducer_concentration" or "CFU_per_mL" still find "concentration" / "cfu".
  for (cand in candidates_clean) {
    idx <- which(grepl(cand, cols_clean, fixed = TRUE))
    if (length(idx) > 0) return(cols[idx[1]])
  }

  fallback
}

format_label <- function(x, unit = "", append_unit = TRUE) {
  x_chr <- as.character(x)
  x_num <- suppressWarnings(as.numeric(x_chr))
  if (all(!is.na(x_num))) {
    ord <- order(x_num)
    unit_text <- trimws(unit %||% "")
    suffix <- if (isTRUE(append_unit) && nzchar(unit_text)) paste0(" ", unit_text) else ""
    labels <- paste0(x_num[ord], suffix)
    list(values = x_chr[ord], labels = labels, numeric = x_num[ord])
  } else {
    vals <- unique(x_chr)
    list(values = vals, labels = vals, numeric = seq_along(vals))
  }
}

axis_step_breaks <- function(min_val, max_val, step, log_base_10 = FALSE) {
  step <- suppressWarnings(as.numeric(step))
  if (length(step) == 0 || is.na(step) || !is.finite(step) || step <= 0) return(NULL)
  if (!is.finite(min_val) || !is.finite(max_val) || min_val >= max_val) return(NULL)

  if (isTRUE(log_base_10)) {
    min_val <- max(min_val, .Machine$double.eps)
    start <- floor(log10(min_val) / step) * step
    end <- ceiling(log10(max_val) / step) * step
    return(10^seq(start, end, by = step))
  }

  start <- ceiling(min_val / step) * step
  end <- floor(max_val / step) * step
  seq(start, end, by = step)
}

scale_breaks_or_default <- function(x) {
  if (is.null(x) || length(x) == 0) waiver() else x
}

plot_setting_ids <- c(
  "plot_mode", "comparison", "stats_method", "p_adjust", "p_adjust_scope", "label_kind", "show_ns",
  "y_mode", "chart_geom", "bar_color_mode", "error_type", "variation_display", "show_points", "y_min", "y_max",
  "surv_baseline", "surv_readout", "surv_scale", "surv_match_replicates",
  "plot_title", "plot_subtitle", "show_subtitle", "hide_subtitle_no_stats", "show_method_caption",
  "x_label", "y_label", "treatment_unit", "append_treatment_unit", "time_unit", "append_time_unit",
  "show_n_labels", "legend_title", "bar_orientation", "plot_theme", "plot_box", "show_y_ticks",
  "show_minor_y_ticks", "show_y_grid", "show_minor_y_grid", "y_major_step", "y_minor_step",
  "y_tick_length", "minor_y_tick_length", "axis_line_width", "box_line_width",
  "axis_color", "grid_color", "bar_outline_color", "bar_outline_width", "errorbar_width",
  "single_color", "stat_color",
  "bar_width", "dodge_width", "point_size", "point_alpha", "jitter_width", "jitter_seed",
  "font_family", "font_family_custom", "font_size", "title_size", "subtitle_size", "stat_size", "x_angle",
  "title_hjust", "subtitle_hjust", "caption_hjust", "x_title_hjust", "y_title_hjust",
  "legend_position", "legend_x", "legend_y", "legend_just_x", "legend_just_y", "legend_key_on_figure",
  "size_mode", "size_units", "download_width", "download_height", "download_dpi", "animation_fps", "animation_duration",
  "animation_dpi", "ppt_editable"
)

select_setting_ids <- c(
  "plot_mode", "comparison", "stats_method", "p_adjust", "p_adjust_scope", "y_mode",
  "error_type", "variation_display", "bar_orientation", "plot_theme", "legend_position",
  "size_units", "chart_geom", "bar_color_mode",
  # slider_setting_ids is a setdiff residual, so a select id missing from this
  # list gets updateSliderInput called against it: no error, no effect, and the
  # preset silently fails to restore.
  "surv_baseline", "surv_readout", "surv_scale", "size_mode", "font_family"
)

radio_setting_ids <- c("label_kind")

checkbox_setting_ids <- c(
  "show_ns", "show_points", "show_subtitle", "hide_subtitle_no_stats", "show_method_caption",
  "surv_match_replicates", "append_treatment_unit",
  "append_time_unit", "show_n_labels", "plot_box", "show_y_ticks", "show_minor_y_ticks", "show_y_grid",
  "show_minor_y_grid", "ppt_editable", "legend_key_on_figure"
)

text_setting_ids <- c("plot_title", "plot_subtitle", "x_label", "y_label", "treatment_unit", "time_unit", "legend_title",
                      "font_family_custom")

numeric_setting_ids <- c(
  "y_min", "y_max", "y_major_step", "y_minor_step", "download_width", "download_height",
  "download_dpi", "animation_dpi", "jitter_seed"
)

# Colour pickers. Left in the slider residual they were sent through
# updateSliderInput(as.numeric("#262626")) -- NA -- and never restored, which a
# paper style that is meant to keep the axis and outline colours cannot afford.
colour_setting_ids <- c("axis_color", "grid_color", "bar_outline_color", "single_color", "stat_color")

slider_setting_ids <- setdiff(
  plot_setting_ids,
  c(select_setting_ids, radio_setting_ids, checkbox_setting_ids, text_setting_ids, numeric_setting_ids,
    colour_setting_ids)
)

collect_plot_settings <- function(input) {
  out <- lapply(plot_setting_ids, function(id) input[[id]])
  names(out) <- plot_setting_ids
  Filter(function(x) !is.null(x) && length(x) > 0, out)
}

# Settings whose controls are rebuilt with the data or the axis. A preset's
# update message reaches the old control, which is then replaced by a new one at
# its default: a survival preset came back on the wrong baseline, axis and
# limits, and with replicate matching off, which moves the p values. A preset
# therefore also hands these to the rebuilt controls.
rebuilt_setting_ids <- c("surv_baseline", "surv_readout", "surv_scale", "surv_match_replicates", "y_min", "y_max")

# Which y axis the two limit boxes describe; their numbers mean different things.
axis_kind_of <- function(plot_mode, y_mode) {
  if (identical(plot_mode, "survival")) "survival" else y_mode %||% "log10"
}

# What a rebuilt menu shows: the choice in force where it still exists. If
# everything was selected before, everything is selected now, so a level that
# has just appeared is not left out. `was` is the menu's previous choices.
kept_choice <- function(current, was, levels_vec, default, multiple = FALSE) {
  current <- as.character(unlist(current))
  if (multiple && length(was) > 0 && setequal(current, was)) return(levels_vec)
  current <- current[current %in% levels_vec]
  if (length(current) == 0) default else if (multiple) current else current[1]
}

# A paper style is a STYLE: on load it leaves alone the settings that belong
# to one figure, so the title, the plot mode, the axis range and the comparison
# of the figure in front of the user survive. Named by what the user sees; the
# help text in the sidebar is built from these names.
figure_specific_setting_ids <- c(
  "plot title" = "plot_title", "plot mode" = "plot_mode", "y minimum" = "y_min",
  "y maximum" = "y_max", "survival baseline" = "surv_baseline",
  "survival readout" = "surv_readout", "statistics shown" = "comparison"
)

# Sample and timepoint colours are keyed by NAME (see the colour registry), so a
# preset carries them as name -> hex maps rather than as numbered pickers.
plot_settings_payload <- function(input, sample_palette = NULL, time_palette = NULL) {
  settings <- collect_plot_settings(input)
  if (!is.null(sample_palette)) settings$sample_palette <- as.list(unlist(sample_palette))
  if (!is.null(time_palette)) settings$time_palette <- as.list(unlist(time_palette))
  list(
    app = "CFU Plot Studio",
    preset_version = 1,
    created_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
    settings = settings
  )
}

# The settings inside a preset or paper style as read_json() returns it, or NULL
# when the file is valid JSON that is not one: a bare number, a list of numbers,
# or an object with nothing this app knows. Reading `$settings` off the first
# two used to end the session, and at start-up the app with it.
settings_from_json <- function(x) {
  named <- function(v) is.list(v) && length(v) > 0 && !is.null(names(v)) && !is.data.frame(v)
  if (!named(x)) return(NULL)
  settings <- if ("settings" %in% names(x)) x$settings else x
  known <- c(plot_setting_ids, "bar_palette", "sample_palette", "time_palette",
             "sample_color_1", "sample_color_2", "time_color_1", "time_color_2")
  if (!named(settings) || !any(names(settings) %in% known)) return(NULL)
  settings
}

# Where the paper style lives: paper_style.json beside app.R (shiny::runApp and
# run_app.R both run the app with the app folder as the working directory), or
# wherever CFU_PAPER_STYLE points. Read at call time so the variable can be set
# after the app is sourced.
paper_style_path <- function() {
  env <- Sys.getenv("CFU_PAPER_STYLE", "")
  if (nzchar(env)) path.expand(env) else file.path(getwd(), "paper_style.json")
}

significance_label <- function(p) {
  case_when(
    is.na(p) ~ NA_character_,
    p < 0.001 ~ "***",
    p < 0.01 ~ "**",
    p < 0.05 ~ "*",
    TRUE ~ "ns"
  )
}

# Okabe-Ito colorblind-safe qualitative palette (Wong 2011, Nat Methods 8:441).
# Order chosen so the first two entries read clearly for the common 2-group CFU case.
okabe_ito <- c(
  "#0072B2", "#D55E00", "#009E73", "#CC79A7",
  "#E69F00", "#56B4E9", "#F0E442", "#000000"
)

# Human-readable label for the variation/error-bar summary, for figure captions.
#
# CPS-2: the caption has to name the SCALE the summary was taken on, not just
# the statistic. "Mean ± SD" under a log10 analysis is ambiguous between the
# arithmetic mean of the counts and the geometric mean, and those differ by
# 2.35x on a perfectly ordinary three-replicate CFU cell -- so the scale is
# stated wherever the summary is a log-scale one.
error_type_caption <- function(error_type, variation_display = "errorbar",
                               y_mode = "log10", is_survival = FALSE) {
  if (identical(variation_display, "none")) return(NULL)
  error_type <- error_type %||% "SD"
  # A survival figure already plots a log10 ratio and says so on the axis.
  scale_txt <- if (isTRUE(is_survival)) ""
               else if (identical(y_mode, "log10")) " of log10(CFU)"
               else if (identical(y_mode, "raw_log_axis")) " of log10(CFU)"
               else ""
  if (identical(y_mode, "raw_log_axis") && !isTRUE(is_survival)) {
    # The plotted centre is 10^mean(log10), i.e. the geometric mean, and the
    # interval is multiplicative rather than symmetric.
    return(switch(
      error_type,
      "SD" = "bars show the geometric mean, error bars the geometric mean x/÷ 10^SD of log10(CFU)",
      "SEM" = "bars show the geometric mean, error bars the geometric mean x/÷ 10^SEM of log10(CFU)",
      "95% CI" = "bars show the geometric mean with a 95% CI computed on log10(CFU) and back-transformed",
      "IQR" = "centres show the geometric mean, error bars the interquartile range (Q1-Q3) computed on log10(CFU) and back-transformed",
      "Range (min-max)" = "intervals show the min-max range of the replicates",
      paste0("error bars: ", error_type, " computed on log10(CFU) and back-transformed")
    ))
  }
  switch(
    error_type,
    "SD" = paste0("error bars show mean ± SD", scale_txt),
    "SEM" = paste0("error bars show mean ± SEM", scale_txt),
    "95% CI" = paste0("error bars show mean with 95% CI", scale_txt),
    # The drawn centre is the mean in every mode; no median is on the figure.
    "IQR" = paste0("centres show the mean, error bars the interquartile range (Q1-Q3)", scale_txt),
    "Range (min-max)" = "intervals show min-max range",
    paste0("error bars: ", error_type)
  )
}

# The emmeans-based methods, and the family-wise adjustment each one asks
# emmeans itself to apply. CPS-7: an ANOVA table displayed next to a
# star-annotated figure reads as protected post-hoc testing, so the app now
# offers the classical post-hoc procedures instead of only implying them.
is_emmeans_method <- function(m) {
  isTRUE((m %||% "") %in% c("emmeans", "emmeans_tukey", "emmeans_dunnett", "emmeans_sidak"))
}

# "emmeans_sidak" is not a menu choice: it is what emmeans runs when Tukey is
# asked for on comparisons with a control (see run_contrast).
emmeans_adjust_for <- function(m) {
  switch(m %||% "", "emmeans_tukey" = "tukey", "emmeans_dunnett" = "dunnettx", "emmeans_sidak" = "sidak", "none")
}

# Why Dunn's test leaves a two-group panel alone. With two groups its pooled ranks
# are the Wilcoxon ranks, but its normal approximation puts full separation at
# n = 3 at p = 0.0495, where the exact p is 0.1.
DUNN_NEEDS_THREE <- paste(
  "Dunn's test compares groups after a Kruskal-Wallis test, so it needs three or more groups in the panel;",
  "this one has fewer. Use the Wilcoxon rank-sum test, whose p is exact at small n unless values are tied.")

# What the statistics table in front of the figure actually is, read off the
# table: the caption, the default subtitle and the notes name this, not the menu
# choice. The two differ when a survival figure is asked for an emmeans method
# (Welch runs), when Dunnett is asked for on an all-pairs comparison (it is not
# defined there), and when no test could run at all. NULL means "not known":
# the caption then falls back on the settings, as an older script expects.
effective_statistics <- function(stats, stats_method = "welch") {
  # `note` is what the caption adds when Dunn's test had panels it cannot test.
  untested <- if (is.data.frame(stats) && "message" %in% names(stats)) sum(stats$message %in% DUNN_NEEDS_THREE) else 0
  none <- list(ran = FALSE, stats_method = stats_method, p_adjust = "none")
  if (untested > 0) none$note <- "Dunn's test needs three or more groups in a panel"
  if (!is.data.frame(stats) || nrow(stats) == 0 || !"p.value" %in% names(stats)) return(none)
  if (!any(is.finite(stats$p.value))) return(none)
  test <- as.character(stats[["test"]][1] %||% "")
  emm <- as.character(stats[["emmeans_adjust"]][1] %||% "none")
  method <- if (grepl("emmeans", test, fixed = TRUE)) {
    switch(emm, "tukey" = "emmeans_tukey", "dunnettx" = "emmeans_dunnett", "sidak" = "emmeans_sidak", "emmeans")
  } else if (grepl("^Wilcoxon", test)) "wilcoxon"
    else if (grepl("^Dunn", test)) "dunn"
    else if (grepl("^Student", test)) "student"
    else if (grepl("^Paired", test)) "paired"
    else "welch"
  ran <- list(ran = TRUE, stats_method = method, p_adjust = as.character(stats$p_adjust_method[1] %||% "BH"))
  if (untested > 0) ran$note <- "panels with two groups are not tested"
  ran
}

DEFAULT_SUBTITLE <- "Stars show BH-adjusted comparisons: ns, * q<0.05, ** q<0.01, *** q<0.001"

# The subtitle the app writes by itself, for the test that ran. Text the user
# typed is never touched; only the untouched default follows the statistics.
default_subtitle_for <- function(eff, marks_shown = TRUE) {
  if (!isTRUE(eff$ran) || !isTRUE(marks_shown)) return(NULL)
  fw <- emmeans_adjust_for(eff$stats_method)
  what <- if (identical(fw, "tukey")) "Tukey HSD" else if (identical(fw, "dunnettx")) "Dunnett" else if (identical(fw, "sidak")) "Sidak-adjusted" else
    switch(eff$p_adjust, "BH" = "BH-adjusted", "holm" = "Holm-adjusted", "bonferroni" = "Bonferroni-adjusted",
           "none" = "uncorrected", paste0(eff$p_adjust, "-adjusted"))
  sym <- if (!identical(fw, "none") || identical(eff$p_adjust, "none")) "p" else "q"
  paste0("Stars show ", what, " comparisons: ns, * ", sym, "<0.05, ** ", sym, "<0.01, *** ", sym, "<0.001")
}

# Names the statistical test + multiple-comparison correction for figure captions.
stats_caption <- function(stats_method, p_adjust) {
  test_txt <- switch(
    stats_method %||% "welch",
    "welch" = "Welch t-test on log10(CFU)",
    "student" = "Student t-test on log10(CFU)",
    "wilcoxon" = "Wilcoxon rank-sum test on log10(CFU)",
    "dunn" = "Dunn's test (normal approximation) on log10(CFU)",
    # Not a menu choice: what matched replicates turn either t-test into.
    "paired" = "paired t-test on log10(CFU)",
    "emmeans" = "linear model + emmeans on log10(CFU)",
    "emmeans_tukey" = "linear model + emmeans on log10(CFU), Tukey HSD post-hoc",
    "emmeans_dunnett" = "linear model + emmeans on log10(CFU), Dunnett post-hoc versus the control",
    "emmeans_sidak" = "linear model + emmeans on log10(CFU), Sidak-adjusted comparisons with the control",
    "statistical test"
  )
  # Tukey, Dunnett and Sidak carry their own family-wise control; reporting a second
  # correction on top would describe a procedure that did not run.
  if (is_emmeans_method(stats_method) && !identical(emmeans_adjust_for(stats_method), "none")) {
    return(paste0(test_txt, "; family-wise error controlled by that procedure"))
  }
  corr_txt <- switch(
    p_adjust %||% "BH",
    "BH" = "Benjamini-Hochberg FDR",
    "holm" = "Holm",
    "bonferroni" = "Bonferroni",
    "none" = "no",
    p_adjust
  )
  paste0(test_txt, "; ", corr_txt, " correction")
}

# ---------------------------------------------------------------------------
# Colour registry: one colour per sample NAME and per timepoint NAME
# ---------------------------------------------------------------------------
# A strain keeps its colour in every figure of a paper, whichever CSV it comes
# from and wherever it falls in the level order. The registry is a named
# character vector (name -> hex) per kind; a name it has not seen gets the
# first default colour no other name in that registry already uses.
# Samples default to Okabe-Ito in order (its first two, blue and vermillion,
# are the app's long-standing sample colours); timepoints to the two blues the
# app has always used, then Okabe-Ito. "Dark 3" only past the fixed pool.
colour_registry_defaults <- function(kind = "samples", n = 0) {
  pool <- if (identical(kind, "times")) c("#7AA6C2", "#2F5D8C", okabe_ito) else okabe_ito
  if (n > length(pool)) pool <- c(pool, grDevices::hcl.colors(n - length(pool), palette = "Dark 3"))
  pool
}

# The registry with every name in `names` present, existing names untouched.
# Accepts a named list (as a preset's JSON reads back) or a named vector.
extend_colour_registry <- function(registry, names, kind = "samples") {
  reg <- unlist(registry)
  if (is.null(reg) || is.null(names(reg))) reg <- setNames(character(0), character(0))
  reg <- setNames(as.character(reg), names(reg))
  for (nm in unique(as.character(names))) {
    if (is.na(nm) || !nzchar(nm) || nm %in% names(reg)) next
    pool <- colour_registry_defaults(kind, length(reg) + 1)
    taken <- toupper(reg)
    reg[[nm]] <- pool[!toupper(pool) %in% taken][1]
  }
  reg
}

# Colours for the given levels, in level order, from the registry by name.
registry_colours <- function(registry, levels_vec, kind = "samples") {
  levels_vec <- as.character(levels_vec)
  reg <- extend_colour_registry(registry, levels_vec, kind)
  setNames(unname(reg[levels_vec]), levels_vec)
}

# ---------------------------------------------------------------------------
# Font family
# ---------------------------------------------------------------------------
# The family the figure asks for: the menu choice, or the typed name when the
# menu says Custom (blank custom falls back to the default sans).
font_family_request <- function(choice, custom = "") {
  choice <- as.character(choice %||% "sans")[1]
  if (identical(choice, "custom")) {
    custom <- trimws(as.character(custom %||% "")[1])
    if (nzchar(custom)) custom else "sans"
  } else if (nzchar(choice)) choice else "sans"
}

# Whether this machine can draw the requested family. R's generic families are
# always there; a named font is looked up with systemfonts, which silently
# substitutes another family when the name is unknown -- so the match only
# counts when it comes back with the family that was asked for. Without
# systemfonts every named font is treated as unavailable.
resolve_font_family <- function(requested) {
  requested <- as.character(requested %||% "sans")[1]
  if (is.na(requested) || !nzchar(trimws(requested))) requested <- "sans"
  if (tolower(requested) %in% c("sans", "serif", "mono")) {
    return(list(family = tolower(requested), available = TRUE, requested = requested))
  }
  matched <- if (requireNamespace("systemfonts", quietly = TRUE)) {
    tryCatch(as.character(systemfonts::font_info(family = requested)$family[1]),
             error = function(e) NA_character_)
  } else NA_character_
  ok <- length(matched) == 1 && !is.na(matched) && identical(tolower(matched), tolower(requested))
  if (ok) list(family = requested, available = TRUE, requested = requested)
  else list(family = "sans", available = FALSE, requested = requested)
}

format_p <- function(p) {
  ifelse(is.na(p), NA_character_, ifelse(p < 0.001, "p<0.001", paste0("p=", signif(p, 2))))
}

format_q <- function(p) {
  ifelse(is.na(p), NA_character_, ifelse(p < 0.001, "q<0.001", paste0("q=", signif(p, 2))))
}

# ---------------------------------------------------------------------------
# Limit of detection
# ---------------------------------------------------------------------------
# A plate with no colonies is a real measurement -- "below the limit of
# detection" -- not a missing one, and a sterilising treatment is exactly the
# case where it happens. Dropping those wells biases the effect TOWARDS the
# null: on control 1e8 x3 versus treated 1e2, 1e2, 0, discarding the zero
# reports a 6.0-log reduction where censoring it at 1 CFU/mL gives 6.67.
#
# The default stays exclusion, because that is what every earlier version did
# and changing it silently would move published numbers. But the choice is now
# the user's, it is recorded, and the affected wells are named in the exports.
LOD_DEFAULT <- 1          # 1 CFU/mL: the smallest countable titre on a neat plate.

lod_substituted_value <- function(lod_value, lod_rule) {
  v <- suppressWarnings(as.numeric(lod_value))
  if (length(v) != 1 || !is.finite(v) || v <= 0) return(NA_real_)
  if (identical(lod_rule, "half")) v / 2 else v
}

lod_rule_label <- function(lod_mode, lod_value, lod_rule) {
  if (!identical(lod_mode, "substitute")) {
    return("non-positive counts excluded (no LOD substitution)")
  }
  v <- lod_substituted_value(lod_value, lod_rule)
  if (is.na(v)) return("LOD substitution requested but the LOD is not a positive number; counts were excluded")
  paste0("non-positive counts set to ",
         if (identical(lod_rule, "half")) "LOD/2" else "the LOD",
         " = ", format(v, scientific = FALSE), " CFU (LOD = ",
         format(as.numeric(lod_value), scientific = FALSE), ")")
}

# Positive counts under the LOD are kept as counted, which can leave them below a
# zero that was set to the LOD.
below_lod_sentence <- function(n, lod_value, lod_rule) {
  paste0(n, if (n == 1) " well has a count" else " wells have a count", " above zero but below the limit of detection (",
         format(as.numeric(lod_value), scientific = FALSE), "). ", if (n == 1) "It is" else "They are",
         " plotted and tested as counted, so ", if (n == 1) "it" else "they",
         " can sit below a zero count, which is set to ", if (identical(lod_rule, "half")) "half of it" else "it",
         ". Check the limit or the counts.")
}

# ---------------------------------------------------------------------------
# Roles a file may not have
# ---------------------------------------------------------------------------
# Only the sample and the CFU column are required. A file with no treatment,
# time or replicate column says so in its mapping (NONE_COLUMN from the menus,
# or NA), and the role is filled in here, once, for every consumer:
#   treatment, time  one unlabelled group -- an empty label, so nothing on the
#                    figure or in a table names a treatment or timepoint the
#                    file never had;
#   replicate        each row is its own replicate within its sample x
#                    treatment x time cell, numbered in file order.
NONE_COLUMN <- "__none__"

role_is_none <- function(col) {
  is.null(col) || length(col) != 1 || is.na(col) || !nzchar(col) || identical(col, NONE_COLUMN)
}

# TRUE for a role that was filled in as "none": one level, and it is empty.
is_blank_factor <- function(x) {
  lv <- unique(as.character(x))
  lv <- lv[!is.na(lv)]
  length(lv) == 1 && !nzchar(lv)
}

# The mapped columns as plain vectors, one per role, each as long as the table.
# A mapping that names a column the table does not have stops here with a
# sentence, not inside tibble() with a size error.
mapped_roles <- function(raw, mapping) {
  n <- nrow(raw)
  asked <- c(sample = mapping$sample %||% NA_character_, CFU = mapping$cfu %||% NA_character_)
  optional <- c(treatment = mapping$concentration %||% NA_character_, time = mapping$time %||% NA_character_,
                replicate = mapping$replicate %||% NA_character_)
  optional <- optional[!vapply(optional, role_is_none, logical(1))]
  wanted <- c(asked, optional)
  absent <- is.na(wanted) | !(wanted %in% names(raw))
  if (any(absent)) {
    stop("The ", paste(names(wanted)[absent], collapse = ", "), " column is not in this table (",
         paste0("'", wanted[absent], "'", collapse = ", "), "). Columns found: ",
         paste0("'", names(raw), "'", collapse = ", "), ".", call. = FALSE)
  }
  # 0.5 and 0,5 in one column: two readings of a count, two names for one dose.
  for (col in stats::na.omit(c(mapping$cfu, optional[names(optional) != "replicate"]))) {
    refusal <- if (identical(col, mapping$cfu) || column_is_numeric_like(raw[[col]])) attr(raw[[col]], "mixed_marks")
    validate(need(is.null(refusal), refusal))
  }
  pick <- function(col) as.character(raw[[col]])
  sample <- pick(mapping$sample)
  concentration <- if (role_is_none(mapping$concentration)) rep("", n) else pick(mapping$concentration)
  time <- if (role_is_none(mapping$time)) rep("", n) else pick(mapping$time)
  replicate <- if (role_is_none(mapping$replicate)) {
    # Numbered over every source row, before any row is dropped, so a missing
    # plate leaves a gap rather than renumbering the plates after it.
    as.character(stats::ave(seq_len(n), paste(sample, concentration, time, sep = "\r"), FUN = seq_along))
  } else pick(mapping$replicate)
  list(
    sample = sample, concentration = concentration, time = time, replicate = replicate,
    cfu_raw = raw[[mapping$cfu]],
    cfu = count_values(raw[[mapping$cfu]])
  )
}

prep_cfu_data <- function(raw, mapping, treatment_unit = "", time_unit = "min", append_treatment_unit = TRUE, append_time_unit = TRUE,
                          lod_mode = "exclude", lod_value = LOD_DEFAULT, lod_rule = "lod") {
  names(raw) <- clean_names(names(raw))

  # Which column, if any, identifies the BIOLOGICAL replicate -- the independent
  # unit the statistics are entitled to count. NA means the user declared that
  # this file has none, in which case every row is a technical measurement and
  # the app has to say so rather than counting wells as replicates.
  bio_col <- mapping$bio_replicate
  bio_col <- if (is.null(bio_col) || length(bio_col) != 1 || is.na(bio_col) ||
                 !nzchar(bio_col) || !(bio_col %in% names(raw))) NA_character_ else bio_col

  roles <- mapped_roles(raw, mapping)
  out <- tibble(
    sample = roles$sample,
    concentration_raw = roles$concentration,
    time_raw = roles$time,
    replicate = roles$replicate,
    bio_replicate = if (is.na(bio_col)) NA_character_ else as.character(raw[[bio_col]]),
    cfu = roles$cfu
  ) %>%
    filter(!is.na(sample), !is.na(concentration_raw), !is.na(time_raw), !is.na(cfu))

  # Censor at the LOD, or drop, according to the declared rule. Either way the
  # row is marked, so the flag reaches the plotted frame, the summary and the
  # exports rather than living only in a banner on screen.
  sub_value <- lod_substituted_value(lod_value, lod_rule)
  censor <- identical(lod_mode, "substitute") && !is.na(sub_value)
  out <- out %>%
    mutate(
      lod_substituted = censor & (cfu <= 0),
      cfu = ifelse(lod_substituted, sub_value, cfu)
    ) %>%
    filter(cfu > 0)

  conc_info <- format_label(out$concentration_raw, treatment_unit, append_treatment_unit)
  time_info <- format_label(out$time_raw, time_unit, append_time_unit)

  out %>%
    mutate(
      sample = factor(sample, levels = unique(sample)),
      concentration_value = suppressWarnings(as.numeric(concentration_raw)),
      concentration_label = factor(
        concentration_raw,
        levels = conc_info$values,
        labels = conc_info$labels
      ),
      time_value = suppressWarnings(as.numeric(time_raw)),
      time_min = factor(
        time_raw,
        levels = time_info$values,
        labels = time_info$labels
      ),
      replicate = factor(replicate),
      # Blank cells in a declared biological-replicate column are missing, not a
      # group of their own: a well that does not say which biological replicate
      # it belongs to cannot be counted as one.
      bio_replicate = ifelse(is.na(bio_replicate) | !nzchar(trimws(bio_replicate)),
                             NA_character_, trimws(bio_replicate)),
      log10_cfu = log10(cfu)
    )
}

# ---------------------------------------------------------------------------
# The unit of replication
# ---------------------------------------------------------------------------
# A CFU experiment produces two kinds of repeat measurement and they are not
# interchangeable. Plating the same culture four times measures the plating;
# growing four cultures measures the biology. Only the second is an independent
# replicate, and only the second may be counted as n.
#
# Before this was enforced, every unpaired test pulled EVERY ROW in a group, so
# three biological replicates plated four times each entered a t-test as n = 12
# on 22 df. On a 0.4-log difference that is p = 9e-11 where the honest test on
# the three biological means gives p = 0.008 -- seven orders of magnitude of
# false confidence, from a design the app itself flags in the QC tab as
# "duplicate replicate labels".
#
# The paired survival path always collapsed within a replicate label first, so
# the two paths disagreed by construction about what a replicate was. They no
# longer do.
has_biological_replicates <- function(dat) {
  is.data.frame(dat) && "bio_replicate" %in% names(dat) &&
    nrow(dat) > 0 && any(!is.na(dat$bio_replicate))
}

replication_unit_label <- function(dat) {
  if (has_biological_replicates(dat)) "biological replicate"
  else "technical replicates only (no biological replicate column identified)"
}

# Collapse technical measurements to one value per biological replicate, on the
# log10 scale -- the geometric mean of the plates, which is the quantity every
# test in this app analyses. A survival frame arrives already collapsed (its own
# pairing step does it), and a frame with no declared biological replicate
# column is returned untouched so the caller can label the result honestly
# rather than silently inventing a unit of replication.
aggregate_biological_replicates <- function(dat) {
  if (!is.data.frame(dat) || nrow(dat) == 0) return(dat)
  if (is_survival_frame(dat)) return(dat)
  if (!has_biological_replicates(dat)) {
    if (!"n_technical" %in% names(dat)) dat$n_technical <- 1L
    return(dat)
  }
  keep_first <- intersect(c("concentration_raw", "time_raw", "concentration_value",
                            "time_value"), names(dat))
  has_lod <- "lod_substituted" %in% names(dat)
  dat %>%
    filter(!is.na(bio_replicate)) %>%
    group_by(sample, concentration_label, time_min, bio_replicate) %>%
    summarize(
      n_technical = dplyr::n(),
      log10_cfu = mean(log10_cfu),
      # A biological replicate is censored if ANY of its plates was, so the flag
      # cannot be carried by first().
      lod_substituted = if (has_lod) any(lod_substituted, na.rm = TRUE) else FALSE,
      across(all_of(keep_first), ~ dplyr::first(.x)),
      .groups = "drop"
    ) %>%
    mutate(
      cfu = 10^log10_cfu,
      # The biological replicate IS the replicate from here on, so anything that
      # pairs or joins on `replicate` pairs on the right unit.
      replicate = factor(bio_replicate)
    )
}

summary_cfu <- function(dat) {
  # CPS-10: the arithmetic columns are kept -- some readers genuinely want them
  # -- but renamed so a column picked out of summary.csv cannot be mistaken for
  # the quantity the figure draws and the tests analyse. On three wells at 1e6,
  # 1e7 and 1e8 the arithmetic mean is 3.7e7 against a geometric mean of 1e7,
  # and the old `mean_cfu` sat next to `geometric_mean_cfu` with nothing to
  # distinguish them but the word. The geometric side now carries its own
  # dispersion, as a multiplicative FACTOR: the interval is
  # geometric_mean x/÷ geometric_sd_factor.
  has_lod <- "lod_substituted" %in% names(dat)
  has_bio <- "bio_replicate" %in% names(dat) && any(!is.na(dat$bio_replicate))
  dat %>%
    group_by(sample, concentration_label, time_min) %>%
    summarize(
      n = n(),
      n_biological_replicates = if (has_bio) dplyr::n_distinct(bio_replicate[!is.na(bio_replicate)]) else NA_integer_,
      n_lod_substituted = if (has_lod) sum(lod_substituted, na.rm = TRUE) else 0L,
      mean_log10_cfu = mean(log10_cfu),
      sd_log10_cfu = sd(log10_cfu),
      sem_log10_cfu = sd_log10_cfu / sqrt(n),
      geometric_mean_cfu = 10^mean_log10_cfu,
      geometric_sd_factor = 10^sd_log10_cfu,
      geometric_mean_low = geometric_mean_cfu / geometric_sd_factor,
      geometric_mean_high = geometric_mean_cfu * geometric_sd_factor,
      arithmetic_mean_cfu = mean(cfu),
      arithmetic_sd_cfu = sd(cfu),
      arithmetic_sem_cfu = arithmetic_sd_cfu / sqrt(n),
      .groups = "drop"
    )
}

qc_summary <- function(dat) {
  # Repeated replicate labels used to be flagged only as suspicious ("duplicate
  # replicate labels") while every test went on counting them as independent.
  # Now they are the documented way to enter technical repeats, so this table
  # reports how many of each unit a cell holds and what n the tests will use.
  has_bio <- "bio_replicate" %in% names(dat) && any(!is.na(dat$bio_replicate))
  out <- dat %>%
    group_by(sample, concentration_label, time_min) %>%
    summarize(
      biological_replicates = if (has_bio) dplyr::n_distinct(bio_replicate[!is.na(bio_replicate)]) else NA_integer_,
      replicates = n_distinct(replicate),
      rows = n(),
      min_cfu = min(cfu, na.rm = TRUE),
      max_cfu = max(cfu, na.rm = TRUE),
      mean_log10_cfu = mean(log10_cfu, na.rm = TRUE),
      sd_log10_cfu = sd(log10_cfu, na.rm = TRUE),
      .groups = "drop"
    )
  # has_bio is a scalar, so this is an if/else and not a case_when branch --
  # dplyr 1.2 deprecated scalar-LHS case_when for exactly this.
  if (!has_bio) {
    out$unit_of_replication <- "technical only"
    out$flag <- "No biological replicate column identified: these rows are measurements, not replicates"
    return(out)
  }
  out %>%
    mutate(
      unit_of_replication = "biological replicate",
      flag = case_when(
        biological_replicates < 2 ~ "Check: fewer than 2 biological replicates",
        rows > biological_replicates ~ paste0(
          rows, " technical measurements collapsed to ", biological_replicates,
          " biological replicates before testing"),
        TRUE ~ "OK"
      )
    )
}

raw_qc_summary <- function(raw, mapping) {
  # A role the file has no column for counts zero and says why, rather than
  # reporting the one invented group as a treatment or a timepoint.
  no_conc <- role_is_none(mapping$concentration)
  no_time <- role_is_none(mapping$time)
  tibble(
    check = c("Rows in source", "Missing CFU values", "Nonpositive CFU values", "Unique samples",
              if (no_conc) "Unique treatments (no treatment column)" else "Unique treatments",
              if (no_time) "Unique timepoints (no time column)" else "Unique timepoints"),
    value = c(
      nrow(raw),
      sum(is.na(count_values(raw[[mapping$cfu]]))),
      sum(count_values(raw[[mapping$cfu]]) <= 0, na.rm = TRUE),
      n_distinct(raw[[mapping$sample]]),
      if (no_conc) 0L else n_distinct(raw[[mapping$concentration]]),
      if (no_time) 0L else n_distinct(raw[[mapping$time]])
    )
  )
}

# ---------------------------------------------------------------------------
# Assumption diagnostics (advisory)
# ---------------------------------------------------------------------------
# CPS-6. The app offers a Student t-test (var.equal = TRUE) with no equal-
# variance check, and the emmeans/ANOVA path pools ONE residual variance across
# every cell -- routinely violated when a sterilised group sits beside a growing
# one. These numbers do not gate anything and no test is auto-switched: at n = 3
# a formal normality test has almost no power, so using one as a gate would be
# worse than useless. They are here so the user can see the shape of the data
# before choosing.
#
# Computed on the AGGREGATED frame, because that is what the tests see.
assumption_diagnostics <- function(dat) {
  dat <- aggregate_biological_replicates(dat)
  if (!is.data.frame(dat) || nrow(dat) == 0) return(tibble())
  out <- dat %>%
    group_by(sample, concentration_label, time_min) %>%
    summarize(
      n = dplyr::n(),
      mean_log10 = mean(log10_cfu),
      sd_log10 = sd(log10_cfu),
      # shapiro.test() errors below n = 3 and above n = 5000, and on constant
      # input; all three are ordinary in a CFU cell.
      shapiro_p = if (dplyr::n() >= 3 && dplyr::n() <= 5000 &&
                      isTRUE(sd(log10_cfu) > 0)) {
        suppressWarnings(tryCatch(stats::shapiro.test(log10_cfu)$p.value,
                                  error = function(e) NA_real_))
      } else NA_real_,
      .groups = "drop"
    )
  spreads <- out$sd_log10[is.finite(out$sd_log10) & out$sd_log10 > 0]
  smallest_var <- if (length(spreads) > 0) min(spreads)^2 else NA_real_
  out %>%
    mutate(
      variance_ratio_vs_smallest = if (is.na(smallest_var)) NA_real_
                                   else signif(sd_log10^2 / smallest_var, 4),
      note = case_when(
        n < 2 ~ "n < 2: no spread to check.",
        !is.finite(sd_log10) | sd_log10 == 0 ~ "Zero spread: variance-based tests are undefined for this cell.",
        !is.na(variance_ratio_vs_smallest) & variance_ratio_vs_smallest > 4 ~
          "Variance is more than 4x the smallest cell. Welch (the default) handles this; Student and the pooled-variance emmeans model do not.",
        !is.na(shapiro_p) & shapiro_p < 0.05 ~
          "Shapiro-Wilk p < 0.05 on log10(CFU). Advisory only -- consider the rank test, and note that Shapiro has little power at n = 3.",
        TRUE ~ "OK"
      )
    )
}

# The single number worth putting in front of someone who picked Student.
max_variance_ratio <- function(diag) {
  if (!is.data.frame(diag) || nrow(diag) == 0) return(NA_real_)
  v <- diag$variance_ratio_vs_smallest
  v <- v[is.finite(v)]
  if (length(v) == 0) NA_real_ else max(v)
}

# ---------------------------------------------------------------------------
# CSV dialects
# ---------------------------------------------------------------------------
# CPS-9. A European plate-reader or Excel export writes `1,5E+08` with `;`
# separators. read_csv()'s default locale parses that to a character column,
# then to NA, and the !is.na(cfu) filter drops the lot. The drop banner does
# report it, so it failed loudly rather than silently -- but there was no way to
# load the file at all.
detect_csv_format <- function(path) {
  lines <- tryCatch(readLines(path, n = 5, warn = FALSE), error = function(e) character(0))
  if (length(lines) == 0) return("comma")
  count_char <- function(ch) sum(vapply(lines, function(l) {
    m <- gregexpr(ch, l, fixed = TRUE)[[1]]
    if (length(m) == 1 && m[1] == -1L) 0L else length(m)
  }, integer(1)))
  n_semi <- count_char(";")
  n_tab <- count_char("\t")
  n_comma <- count_char(",")
  if (n_semi > n_comma && n_semi >= n_tab) "semicolon"
  else if (n_tab > n_comma && n_tab > n_semi) "tab"
  else "comma"
}

# The decimal mark is read off the cells, never assumed from the delimiter. The
# delimiter used to settle it -- ";" meant decimal comma, "," and tab meant
# decimal point -- and readr then deletes the other mark wherever it stands, so
# 1.5E+08 in a semicolon file loaded as 1.5e9 and 1,5E+08 in a tab file likewise,
# with no warning.
#
# What one cell says about the mark:
#   "." or ","   settled: both marks present (the last is the decimal), a mark
#                repeated in groups of three (it is a thousands separator, so
#                the decimal is the other one), or one mark that cannot be a
#                thousands separator (1.5, 0.125, 1234.567, 1.234E+08)
#   "?."  "?,"   one mark followed by exactly three digits: 1.234 is either
#                1234 or 1.234, and the cell alone cannot say which
#   ""           a number with no mark
#   NA           not a number
# Whole-column steps, no function call per cell: a sheet of 20,000 rows goes through
# here several times.
decimal_mark_evidence <- function(x) {
  x <- trimws(as.character(x))
  out <- rep(NA_character_, length(x))
  at <- which(grepl("^[+-]?[0-9.,]*([eE][+-]?[0-9]+)?$", x) & grepl("[0-9]", sub("[eE].*$", "", x)))
  if (length(at) == 0) return(out)
  has_exp <- grepl("[eE]", x[at])
  body <- sub("^[+-]", "", sub("[eE].*$", "", x[at]))
  dots <- nchar(gsub("[^.]", "", body))
  commas <- nchar(gsub("[^,]", "", body))
  mark <- ifelse(dots > 0, ".", ",")                # the only mark, where there is one kind
  other <- ifelse(dots > 0, ",", ".")
  last <- sub("^.*([.,])[0-9]*$", "\\1", body)      # the later one, where there are both
  last_repeats <- (last == "." & dots > 1) | (last == "," & commas > 1)
  grouped <- grepl("^[0-9]{1,3}([.,][0-9]{3})+$", body)
  two_ways <- !has_exp & grepl("^[1-9][0-9]{0,2}[.,][0-9]{3}$", body)
  out[at] <- ifelse(dots + commas == 0, "",
             ifelse(dots > 0 & commas > 0, ifelse(last_repeats, NA_character_, last),
             ifelse(dots + commas > 1, ifelse(grouped, other, NA_character_),
             ifelse(two_ways, paste0("?", mark), mark))))
  out
}

# A number written with `mark` as the decimal, as R writes it: 1.234,5 -> 1234.5.
canonical_number_text <- function(x, mark) {
  x <- gsub(if (identical(mark, ",")) "." else ",", "", x, fixed = TRUE)
  if (identical(mark, ",")) sub(",", ".", x, fixed = TRUE) else x
}

# One decimal mark per column of a table read as text. A column nothing settles
# follows the rest of the file, and failing that the dialect's own default
# (comma for a semicolon file, point otherwise). For a column that uses both marks
# as the decimal no reading is right for every cell: `mixed` holds the sentence
# that refuses it, for whoever wants to use it as numbers.
# `notes` are the sentences the import banner shows; a file of plain numbers or
# decimal points gets none. They leave out a column of names that merely look
# like numbers, which stays as written. `col_notes` holds what would be said of a
# mostly-text column, for the day the user picks it as the counts.
plan_decimal_marks <- function(text, default = ".", dialect = "comma") {
  ev <- lapply(text, decimal_mark_evidence)
  nm <- names(text)
  role <- vapply(nm, header_role, character(1), USE.NAMES = FALSE)
  filled <- vapply(text, function(x) sum(!is.na(x) & nzchar(trimws(x))), numeric(1))
  n_num <- vapply(ev, function(e) sum(!is.na(e)), numeric(1))
  # A column of counts is one whose header says so, however many of its cells
  # read TNTC, or one that is at least half numbers.
  numeric_like <- n_num > 0 & (n_num >= 0.5 * filled | role == "cfu")
  names_col <- role %in% c("sample", "treatment", "time", "replicate", "aux") & n_num < filled
  marks <- rep(NA_character_, length(text))
  mixed <- vector("list", length(text))
  example <- function(j, what) trimws(text[[j]][which(ev[[j]] == what)[1]])
  for (j in which(n_num > 0)) {
    seen <- intersect(c(".", ","), ev[[j]])
    if (length(seen) == 1) marks[j] <- seen
    if (length(seen) == 2) mixed[[j]] <- paste0(
      "The column '", nm[j], "' mixes decimal points and decimal commas (for example '", example(j, "."),
      "' and '", example(j, ","), "'), so its numbers cannot be read safely. Write them all one way and ",
      "upload the file again.")
  }
  is_mixed <- lengths(mixed) > 0
  settled <- unique(marks[numeric_like & !is.na(marks)])
  rest <- if (length(settled) == 1) settled else default
  open <- is.na(marks) & !is_mixed
  marks[is.na(marks)] <- rest

  has <- function(what) vapply(ev, function(e) any(e %in% what), logical(1))
  describe <- function(cols) {
    here <- seq_along(ev) %in% cols & !is_mixed
    notes <- character(0)
    pointed <- which(here & marks == "." & has(c(".", "?.")))
    comma <- which(here & marks == "," & has(c(",", "?,")))
    # Quote the count column when it is one of them: that is the number that matters.
    one <- function(cols, mark) {
      j <- c(cols[role[cols] == "cfu"], cols)[1]
      cell <- trimws(text[[j]][which(ev[[j]] %in% c(mark, paste0("?", mark)))[1]])
      paste0("'", cell, "' in '", nm[j], "' is ", format(as.numeric(canonical_number_text(cell, mark)), digits = 7))
    }
    if (length(comma) > 0) notes <- c(notes, paste0("Numbers read with a decimal comma (", one(comma, ","), ")."))
    if (length(pointed) > 0 && (identical(default, ",") || length(comma) > 0)) {
      notes <- c(notes, paste0("Numbers read with a decimal point (", one(pointed, "."), ")",
                               if (identical(dialect, "semicolon")) ", although the file is semicolon-separated" else "", "."))
    }
    # 1.234 with nothing else in its column to settle it.
    for (j in which(here & open & has(c("?.", "?,")))) {
      grouped <- setdiff(c(".", ","), marks[j])
      if (!any(ev[[j]] == paste0("?", grouped), na.rm = TRUE)) {
        # 7.123 in a comma-separated file is an ordinary decimal: nothing to say.
        if (identical(marks[j], default) && identical(default, ".")) next
      }
      cell <- trimws(text[[j]][which(ev[[j]] %in% c("?.", "?,"))[1]])
      notes <- c(notes, paste0(
        "Check the column '", nm[j], "': '", cell, "' can be read two ways and was read as ",
        format(as.numeric(canonical_number_text(cell, marks[j])), big.mark = "", scientific = FALSE, digits = 15), "."))
    }
    notes
  }
  shown <- which(numeric_like & !names_col)
  col_notes <- lapply(seq_along(ev), function(j) if (n_num[j] > 0 && !(j %in% shown)) describe(j) else character(0))
  used <- unique(marks[setdiff(shown, which(is_mixed))])
  list(marks = marks, numeric_like = numeric_like, has_number = n_num > 0, mixed = mixed, is_count = role == "cfu", base = rest,
       used = if (length(used) > 0) used else rest, notes = describe(shown), col_notes = col_notes)
}

# The numbers among the cells of a text column, written as R writes them.
point_decimals <- function(x, mark) {
  is_num <- !is.na(decimal_mark_evidence(x))
  x[is_num] <- canonical_number_text(x[is_num], mark)
  x
}

# The numbers in a column of counts. as.numeric() knows only the decimal point: it
# would lose 1,5E+08 beside a "TNTC" and read 1.234 meaning 1234 as 1.234. A column
# whose header says it holds counts is rewritten when it is read. Any other text
# column stays as written, because it may hold names, and carries the decimal mark
# it was found to use. Every place that wants counts comes through here.
count_values <- function(x) {
  if (is.numeric(x)) return(as.numeric(x))
  mark <- attr(x, "decimal_mark")
  x <- as.character(x)
  suppressWarnings(as.numeric(if (is.null(mark)) x else point_decimals(x, mark)))
}

read_cfu_csv <- function(path, csv_format = "auto", skip = 0, name_repair = "unique") {
  fmt <- if (identical(csv_format, "auto") || is.null(csv_format)) detect_csv_format(path) else csv_format
  delim <- switch(fmt, semicolon = ";", tab = "\t", ",")
  dialect_mark <- if (identical(fmt, "semicolon")) "," else "."
  mark_locale <- function(mark) readr::locale(decimal_mark = mark, grouping_mark = if (mark == ",") "." else ",")
  read <- function(mark, ...) {
    if (identical(delim, ",")) readr::read_csv(path, show_col_types = FALSE, trim_ws = TRUE, skip = skip,
                                               name_repair = name_repair, locale = mark_locale(mark), ...)
    else readr::read_delim(path, delim = delim, show_col_types = FALSE, trim_ws = TRUE, skip = skip,
                           name_repair = name_repair, locale = mark_locale(mark), ...)
  }
  text <- suppressWarnings(suppressMessages(read(dialect_mark, col_types = readr::cols(.default = "c"))))
  plan <- plan_decimal_marks(text, dialect_mark, fmt)
  raw <- read(plan$base)
  if (identical(dim(raw), dim(text))) {
    for (j in which(plan$has_number)) {
      if (length(plan$mixed[[j]]) > 0) {
        raw[[j]] <- structure(text[[j]], mixed_marks = plan$mixed[[j]])
        next
      }
      if (plan$numeric_like[j] && !identical(plan$marks[j], plan$base)) {
        raw[[j]] <- readr::parse_guess(text[[j]], locale = mark_locale(plan$marks[j]))
      }
      if (!is.character(raw[[j]])) next
      if (plan$is_count[j]) raw[[j]] <- point_decimals(raw[[j]], plan$marks[j])
      else attr(raw[[j]], "decimal_mark") <- plan$marks[j]      # for count_values()
    }
  }
  attr(raw, "csv_format") <- fmt
  attr(raw, "decimal_mark") <- plan$used
  attr(raw, "column_notes") <- plan$col_notes
  attr(raw, "number_notes") <- plan$notes
  raw
}

# ---------------------------------------------------------------------------
# Reading the sheet as it is kept
# ---------------------------------------------------------------------------
# The figure code wants a LONG table: one row per plate, with a sample and a
# CFU column. Bench sheets are often kept WIDE instead (one column per strain,
# replicate blocks stacked under each other), as an .xlsx, with a title line
# above the header. The import is a small pipeline of pure steps, each testable
# on its own:
#
#   read_cfu_file()        the file as a typed table, header row found
#   classify_table_columns() what each column looks like
#   plan_table_layout()    long, samples in columns, or replicates in columns
#   reshape_wide_*()       a wide table to the long one, cell for cell
#   guess_roles()          which column plays which role
#   import_cfu_file()      all of the above, plus ONE description of what was
#                          done -- the banner, the manifest, the bundle README
#                          and recreate_figure.R all read that description.
#
# Cells are typed by readr or readxl in read_cfu_csv() and read_cfu_file();
# nothing after that re-parses a number.
TABLE_LAYOUTS <- c(
  "Detect automatically" = "auto",
  "Long (one row per plate)" = "long",
  "Wide: samples in columns" = "wide_samples",
  "Wide: replicates in columns" = "wide_reps"
)

table_layout_label <- function(layout) {
  switch(layout %||% "long",
         long = "long (one row per plate)",
         wide_samples = "wide, samples in columns",
         wide_reps = "wide, replicates in columns",
         layout)
}

# Header words per role. guess_column() tries them in order, exact match first.
ROLE_CANDIDATES <- list(
  sample = c("sample", "strain", "vector", "construct", "plasmid", "genotype", "group"),
  concentration = c("treatment", "condition", "dose", "concentration", "inducer", "induction", "iptg",
                    "arabinose", "atc", "phage", "moi", "antibiotic", "drug"),
  time = c("time", "timepoint", "minutes", "hours"),
  replicate = c("replicate", "rep", "biorep", "trial"),
  cfu = c("cfu", "cfuperml", "cfuml", "count", "colonies", "titer", "titre")
)

quote_names <- function(x) paste0("'", x, "'", collapse = ", ")

count_phrase <- function(n, one, many = paste0(one, "s")) paste(n, if (n == 1) one else many)

# The unit a time column's header names: "Time (h)", "Time_min", "Hours",
# "Timepoint [days]". NULL when it names none. Only a unit standing on its own
# counts; the "s" of "Times" does not.
time_header_unit <- function(header) {
  if (role_is_none(header)) return(NULL)
  words <- strsplit(tolower(gsub("([a-z])([A-Z])", "\\1 \\2", header)), "[^a-z]+")[[1]]
  words <- words[nzchar(words)]
  units <- list(h = c("h", "hr", "hrs", "hour", "hours"), min = c("min", "mins", "minute", "minutes"),
                s = c("s", "sec", "secs", "second", "seconds"), d = c("d", "day", "days"))
  hit <- names(units)[vapply(units, function(u) any(words %in% u), logical(1))]
  if (length(hit) == 1) hit else NULL
}

# What the banner says about the unit on the timepoint labels, or NULL. `used`
# is the unit in force, `append` whether it is written on the labels.
time_unit_sentence <- function(header, times, used, append = TRUE) {
  numeric_times <- any(!is.na(times)) && all(!is.na(suppressWarnings(as.numeric(as.character(times[!is.na(times)])))))
  if (role_is_none(header) || !isTRUE(append) || !numeric_times || !nzchar(trimws(used %||% ""))) return(NULL)
  used <- trimws(used)
  named <- time_header_unit(header)
  if (is.null(named)) {
    return(paste0("The header '", header, "' names no unit; times are labelled in ", used,
                  ". Change it under Time unit suffix."))
  }
  if (identical(time_header_unit(used) %||% used, named)) {
    if (identical(named, "min")) return(NULL)
    return(paste0("Times are labelled in ", used, ", read from the header '", header, "'."))
  }
  paste0("Check the time unit: the header says '", header, "' but times are labelled in ", used,
         ". Change it under Time unit suffix.")
}

# What the first bytes say the file is, whatever it is called. An .xlsx is a
# zip archive and an .xls an OLE container; read as text, either is garbage.
sniff_file_kind <- function(path) {
  if (is.null(path) || !file.exists(path)) return("missing")
  bytes <- tryCatch(as.integer(readBin(path, "raw", 8)), error = function(e) integer(0))
  if (length(bytes) == 0) return("empty")
  starts <- function(sig) length(bytes) >= length(sig) && all(bytes[seq_along(sig)] == sig)
  if (starts(c(0x50, 0x4B, 0x03, 0x04)) || starts(c(0x50, 0x4B, 0x05, 0x06))) "zip"
  else if (starts(c(0xD0, 0xCF, 0x11, 0xE0))) "ole"
  else if (starts(c(0xFF, 0xFE)) || starts(c(0xFE, 0xFF))) "utf16"
  else "text"
}

# The header row among the first lines of a sheet, given each line's cells.
# A title or a blank line has at most one filled cell, so the header is the
# first line with two or more -- unless that line is itself a title with a
# comma in it ("Plate counts, runs 3 and 4" splits into two cells). It is
# passed over when the next filled line looks like the real header (two or more
# cells, none of them a number, with numbers somewhere under it) AND either a
# blank line separates the two or the line has fewer filled cells than the
# lines below usually do. A header straight above its data is never passed
# over, so a plain table is read exactly as before.
find_header_line <- function(rows) {
  rows <- lapply(rows, function(r) {
    r <- trimws(as.character(r))
    r[is.na(r)] <- ""
    r
  })
  filled <- vapply(rows, function(r) sum(nzchar(r)), integer(1))
  is_number <- function(x) {
    !is.na(suppressWarnings(as.numeric(gsub(",", "", x, fixed = TRUE)))) |
      !is.na(suppressWarnings(as.numeric(sub(",", ".", x, fixed = TRUE))))
  }
  has_number <- vapply(rows, function(r) any(is_number(r[nzchar(r)])), logical(1))
  header <- which(filled >= 2)[1]
  if (is.na(header)) return(1L)
  repeat {
    below <- which(filled > 0 & seq_along(rows) > header)
    if (length(below) < 2) break
    nxt <- below[1]
    if (!(filled[nxt] >= 2 && !has_number[nxt] && any(has_number[below[-1]]))) break
    counts <- table(filled[utils::head(below, 10)])
    usual <- max(as.integer(names(counts)[counts == max(counts)]))
    if (!(nxt > header + 1 || filled[header] < usual)) break
    header <- nxt
  }
  as.integer(header)
}

# Lines above the header row of a delimited file. Returns 0 unless something
# sits above the header.
count_title_lines <- function(path, csv_format = "comma", n = 60) {
  lines <- tryCatch(suppressWarnings(readLines(path, n = n, warn = FALSE, encoding = "UTF-8")),
                    error = function(e) character(0))
  if (length(lines) == 0) return(0L)
  # Bytes that are not valid UTF-8 (a Latin-1 micro sign in a header) must not
  # stop the count; the reader itself copes with them.
  lines <- iconv(lines, "UTF-8", "UTF-8", sub = "?")
  lines[is.na(lines)] <- ""
  lines[1] <- sub("^\ufeff", "", lines[1])
  delim <- switch(csv_format %||% "comma", semicolon = ";", tab = "\t", ",")
  rows <- lapply(lines, function(l) {
    tryCatch(
      suppressWarnings(scan(text = l, what = character(), sep = delim, quote = "\"", quiet = TRUE,
                            na.strings = character(0), strip.white = TRUE)),
      error = function(e) strsplit(l, delim, fixed = TRUE)[[1]])
  })
  header <- find_header_line(rows)
  # Leading blank lines alone are skipped by the reader anyway.
  above <- unlist(rows[seq_len(header - 1)])
  if (header == 1 || !any(nzchar(trimws(above)))) return(0L)
  as.integer(header - 1)
}

# readr's own "unique" repair, applied after the layout is known: a wide table
# needs its repeated column names as written, a long one needs them made unique
# exactly as readr always made them.
repair_names_unique <- function(nm) {
  nm[is.na(nm)] <- ""
  if (!any(duplicated(nm)) && all(nzchar(nm))) return(nm)
  suppressMessages(names(tibble::as_tibble(stats::setNames(as.list(seq_along(nm)), nm),
                                           .name_repair = "unique")))
}

import_failure <- function(message, info = list()) {
  list(ok = FALSE, message = message, data = NULL, roles = NULL, info = info)
}

# Step 1: the file as a typed table. Column names are left exactly as written
# (repeats and blanks included) for the layout step to look at.
read_cfu_file <- function(path, name = basename(path), csv_format = "auto", sheet = NULL,
                          have_readxl = requireNamespace("readxl", quietly = TRUE)) {
  ext <- tolower(tools::file_ext(name %||% path))
  kind <- sniff_file_kind(path)
  info <- list(file = name, source_kind = "csv", csv_format = NA_character_, sheet = NA_character_,
               sheets = character(0), skipped_lines = 0L)
  if (identical(kind, "missing")) return(import_failure("The file could not be found.", info))
  if (identical(kind, "empty")) return(import_failure(paste0("'", name, "' is empty."), info))

  if (ext %in% c("xlsx", "xlsm", "xls")) {
    info$source_kind <- "excel"
    if (!isTRUE(have_readxl)) {
      return(import_failure(paste0(
        "'", name, "' is an Excel workbook, and reading Excel needs the R package readxl, which is not ",
        "installed. Install it with install.packages(\"readxl\"), or save the sheet as CSV and upload that."), info))
    }
    sheets <- tryCatch(readxl::excel_sheets(path), error = function(e) NULL)
    if (is.null(sheets) || length(sheets) == 0) {
      return(import_failure(paste0(
        "'", name, "' could not be opened as an Excel workbook. Open it in Excel and save it again as ",
        ".xlsx, or save the sheet as CSV and upload that."), info))
    }
    info$sheets <- sheets
    info$sheet <- if (!is.null(sheet) && length(sheet) == 1 && sheet %in% sheets) sheet else sheets[1]
    # Two passes, as for text: every cell as text to find the header row, then
    # readxl's own typed read from that row down.
    read <- tryCatch({
      grid <- readxl::read_excel(path, sheet = info$sheet, range = readxl::cell_rows(c(1, NA)),
                                 col_names = FALSE, col_types = "text", .name_repair = "minimal")
      cells <- as.matrix(grid)
      rows <- lapply(seq_len(min(nrow(cells), 60)), function(i) cells[i, ])
      first <- if (length(rows) == 0) 1L else find_header_line(rows)
      dat <- readxl::read_excel(path, sheet = info$sheet, range = readxl::cell_rows(c(first, NA)),
                                .name_repair = "minimal")
      # Empty rows above the header are not worth a sentence; a title is.
      above <- unlist(rows[seq_len(first - 1)])
      titled <- first > 1 && any(!is.na(above) & nzchar(trimws(above)))
      list(data = dat, skipped = if (titled) as.integer(first - 1) else 0L)
    }, error = function(e) NULL)
    if (is.null(read)) {
      return(import_failure(paste0("Sheet '", info$sheet, "' of '", name, "' could not be read as a table."), info))
    }
    info$skipped_lines <- read$skipped
    dat <- read$data
    # A sheet's used range can run past its last filled row.
    if (ncol(dat) > 0 && nrow(dat) > 0) {
      dat <- dat[rowSums(!is.na(dat)) > 0, , drop = FALSE]
    }
  } else {
    if (kind %in% c("zip", "ole")) {
      return(import_failure(paste0(
        "'", name, "' is named as a text file but it is an Excel workbook or a zip archive, not a table of ",
        "text. Rename it to .xlsx (or .xls) and upload it again, or open it in Excel and save the sheet as CSV."), info))
    }
    if (identical(kind, "utf16")) {
      return(import_failure(paste0(
        "'", name, "' is saved as UTF-16 text (Excel calls this Unicode Text), which cannot be read here. ",
        "Save it as CSV UTF-8, or as .xlsx, and upload it again."), info))
    }
    fmt <- if (identical(csv_format, "auto") || is.null(csv_format)) detect_csv_format(path) else csv_format
    info$csv_format <- fmt
    info$skipped_lines <- count_title_lines(path, fmt)
    dat <- tryCatch(suppressWarnings(read_cfu_csv(path, fmt, skip = info$skipped_lines, name_repair = "minimal")),
                    error = function(e) NULL)
    if (is.null(dat)) {
      return(import_failure(paste0("'", name, "' could not be read as a delimited text table. ",
                                   "Check the CSV dialect, or save the sheet again as CSV."), info))
    }
    info$decimal_mark <- attr(dat, "decimal_mark")
    info$number_notes <- attr(dat, "number_notes")
    info$column_notes <- attr(dat, "column_notes")
  }

  nm <- names(dat)
  nm[is.na(nm)] <- ""
  names(dat) <- clean_names(nm)
  if (ncol(dat) == 0 || nrow(dat) == 0) {
    return(import_failure(paste0(
      "'", name, "' has ", if (ncol(dat) == 0) "no columns" else "a header row but no rows of data",
      if (ncol(dat) > 0) paste0(" (columns found: ", quote_names(names(dat)), ")") else "", "."), info))
  }
  list(ok = TRUE, message = NULL, data = dat, info = info)
}

# A column counts as numbers when at least half of its filled cells are. "TNTC"
# in a column of counts does not make it text; a column of strain names does.
column_is_numeric_like <- function(x) {
  if (is.numeric(x)) return(any(!is.na(x)))
  if (is.logical(x) || inherits(x, c("Date", "POSIXt"))) return(FALSE)
  filled <- !is.na(x) & nzchar(trimws(as.character(x)))
  if (!any(filled)) return(FALSE)
  mean(number_cells(x)[filled]) >= 0.5
}

# Which cells hold a number, also in a column whose decimal mark cannot be settled.
number_cells <- function(x) {
  if (is.null(attr(x, "mixed_marks"))) !is.na(count_values(x)) else !is.na(decimal_mark_evidence(x))
}

# What is written where a plate could not be counted: TNTC, TFTC, TMTC, ND, "too many",
# "<30", ">300". No strain or treatment is called that.
UNCOUNTED_PATTERN <- paste0(
  "^(?:(?:tntc|tftc|tmtc)(?:[^a-z0-9].*)?|too (?:many|numerous|few)(?: to count)?|uncountable|",
  "n[./]?d\\.?|not (?:determined|detected|counted|done)|[<>]=? *[0-9][0-9.,]*(?:e[+-]?[0-9]+)?)$")
uncounted_cells <- function(x) {
  if (!is.character(x)) return(rep(FALSE, length(x)))
  grepl(UNCOUNTED_PATTERN, trimws(x), ignore.case = TRUE, perl = TRUE)
}
# A text column in which every filled cell is a number or one of those is a column of
# counts, however few the numbers are.
column_is_counts_with_gaps <- function(x) {
  if (!is.character(x)) return(FALSE)
  filled <- !is.na(x) & nzchar(trimws(x))
  gaps <- uncounted_cells(x)
  any(gaps) && all((number_cells(x) | gaps)[filled])
}

column_is_empty <- function(x) all(is.na(x) | !nzchar(trimws(as.character(x))))

# What a header says its column is, for telling a long table from a wide one.
# Deliberately stricter than guess_column(): a wide table's headers are sample
# names, and "MG1655 + ATC" must not be taken for a treatment column because it
# contains "atc". A header ending in a number ("Rep 1", "Sample 2") names one
# of a set of value columns, never an id column.
header_role <- function(h) {
  x <- gsub("[^a-z0-9]+", "", tolower(h %||% ""))
  if (is.na(x) || !nzchar(x)) return("")
  if (grepl("cfu|pfu|coloni|colony|titer|titre|count", x)) return("cfu")
  if (x %in% c("od600", "a600")) return("aux")
  if (grepl("[0-9]$", x)) return("")
  if (grepl("^time", x) || x %in% c("tp", "min", "mins", "minute", "minutes", "hr", "hrs", "hour", "hours",
                                    "day", "days", "hpi", "mpi")) return("time")
  if (grepl("^(bio|biological|tech|technical)?(reps?|replicates?|trials?|block|run)(no|num|number|id)?$", x)) return("replicate")
  # The word, alone or with a short unit ("Dose (ug/mL)"), or anything that
  # starts with inducer/induction. Not a prefix match: "Concanavalin A" is a name.
  if (grepl("^(treatments?|conditions?|doses?|dosage|concentrations?|conc|moi)[a-z]{0,6}$", x) ||
      grepl("^(inducer|induction)", x)) return("treatment")
  if (grepl("^(samples?|strains?|vectors?|constructs?|plasmids?|genotypes?|groups?|isolates?|host|species)(name|id)?$", x)) return("sample")
  if (grepl("^(dilution|volume|vol|od|date|plate|well|notes?|comments?|flag|experiment|id)", x)) return("aux")
  ""
}

# A header that is one of a numbered set of replicates: "Rep 1", "R2",
# "replicate_3", "1" or "CFU 2". Captures the word and the number.
REP_HEADER_PATTERN <- paste0(
  "^((?:(?:bio(?:logical)?|tech(?:nical)?)[ ._-]*)?",
  "(?:(?:replicates?|reps?|r|trials?|expt?|experiment|run|plate|cfu(?:[ /]*m?l)?|counts?)[ ._#-]*)?)",
  "#?(\\d+|[a-z])$")

# A numbered set: every header is the same word with a different number
# ("Rep 1, Rep 2, Rep 3"; "1, 2, 3"), which "R1, T4" or "EV, gp75" are not.
is_rep_family <- function(headers) {
  if (length(headers) < 2) return(FALSE)
  x <- tolower(trimws(headers))
  m <- regmatches(x, regexec(REP_HEADER_PATTERN, x, perl = TRUE))
  if (!all(lengths(m) == 3)) return(FALSE)
  stem <- gsub("[^a-z]", "", vapply(m, `[`, character(1), 2))
  idx <- vapply(m, `[`, character(1), 3)
  length(unique(stem)) == 1 && !any(duplicated(idx))
}

# "MG1655 rep 2" -> "MG1655". Only an explicit rep/replicate suffix is removed:
# "T4 r1" or "gp75" are names, not replicate 1 of "T4" or replicate 75 of "gp".
sample_header_base <- function(h) {
  trimws(sub("[ ._-]+(?:bio[ ._-]*)?(?:rep|replicate)[ ._-]*\\d+$", "", trimws(h), ignore.case = TRUE, perl = TRUE))
}

# Step 2: one row per column -- is it empty, is it numbers, what its header says,
# and whether it holds plates that could not be counted, which no id column does.
# ND in a column that is otherwise numbers does not show that: an isolate or a passage
# can be "not determined" too.
classify_table_columns <- function(df) {
  has_uncounted <- function(x) {
    gaps <- uncounted_cells(x)
    if (!any(gaps)) return(FALSE)
    nd <- grepl("^(?:n[./]?d\\.?|not (?:determined|done))$", trimws(x), ignore.case = TRUE, perl = TRUE)
    any(gaps & !nd) || !column_is_numeric_like(x)
  }
  nm <- names(df)
  nm[is.na(nm)] <- ""
  out <- data.frame(
    pos = seq_along(nm),
    name = nm,
    empty = vapply(df, column_is_empty, logical(1), USE.NAMES = FALSE),
    numeric = vapply(df, column_is_numeric_like, logical(1), USE.NAMES = FALSE),
    role = vapply(nm, header_role, character(1), USE.NAMES = FALSE),
    uncounted = vapply(df, has_uncounted, logical(1), USE.NAMES = FALSE),
    stringsAsFactors = FALSE
  )
  # In a wide table a strain that overgrew is a column of mostly TNTC: still a sample,
  # not a list of names. Only here, where the layout is decided; guess_roles() keeps
  # asking for the counts of a long table whose header does not name them.
  out$numeric <- out$numeric | (out$role %in% c("", "sample", "cfu") &
    vapply(df, column_is_counts_with_gaps, logical(1), USE.NAMES = FALSE))
  # A first column with no header, beside named columns, is the row labels of
  # a wide table (times or doses down the side), never a sample of its own --
  # unless it just counts the rows (what write.csv() adds), which labels nothing.
  if (nrow(out) > 1 && !nzchar(out$name[1]) && !out$empty[1] && any(nzchar(out$name[-1]))) {
    first <- suppressWarnings(as.numeric(df[[1]]))
    if (!anyNA(first) && identical(first, as.numeric(seq_along(first)))) out$empty[1] <- TRUE
    else out$role[1] <- "rowlabel"
  }
  out
}

# Step 3: the layout, and which columns are values and which identify a row.
# The automatic rule is a heuristic on the headers and it leans towards LONG:
# a header naming the measurement (CFU, count, colonies, titre) means long, and
# so does a column of sample names beside value columns that are not a numbered
# set, or a text column whose header says nothing. Wide is chosen only when the
# numeric columns can only be samples or replicates; a table it cannot place
# stays long and asks for the missing role, with Table layout as the way out.
plan_table_layout <- function(df, layout = "auto") {
  cls <- classify_table_columns(df)
  live <- cls[!cls$empty, , drop = FALSE]
  id_roles <- c("treatment", "time", "replicate", "aux", "rowlabel")
  is_id <- !live$numeric | live$role %in% id_roles
  # A numeric column under a sample-like header is either sample ids ("Strain":
  # 1, 2, 3) or a sample called "Vector" in a wide table. It is ids only when
  # it holds small whole numbers and the other value columns do not.
  small_whole <- function(p) {
    v <- count_values(df[[p]])
    v <- v[!is.na(v)]
    length(v) > 0 && all(v == round(v)) && max(abs(v)) < 1000
  }
  named_sample <- live$numeric & live$role == "sample"
  if (any(named_sample)) {
    others <- live$pos[live$numeric & !is_id & !named_sample]
    others_small <- length(others) > 0 && all(vapply(others, small_whole, logical(1)))
    is_id[named_sample] <- vapply(live$pos[named_sample], small_whole, logical(1)) & !others_small &
      !live$uncounted[named_sample]
  }
  ids <- live[is_id, , drop = FALSE]
  values <- live[!is_id, , drop = FALSE]            # numeric, and not named as an id
  unnamed_values <- values[values$role != "cfu", , drop = FALSE]
  text <- live[!live$numeric, , drop = FALSE]
  # A column that can hold the sample names: one named for it, or text with no
  # role of its own.
  sample_cols <- ids[ids$role == "sample" | (!ids$numeric & ids$role %in% c("", "rowlabel")), , drop = FALSE]
  plan <- function(layout, value_pos = integer(0), id_pos = integer(0), sample_pos = NA_integer_, how = "detected") {
    list(layout = layout, value_pos = value_pos, id_pos = id_pos, sample_pos = sample_pos, how = how, columns = cls)
  }
  rows_unique <- function(id_pos) {
    if (length(id_pos) == 0) return(nrow(df) <= 1)
    !any(duplicated(do.call(paste, c(lapply(df[id_pos], as.character), sep = "\r"))))
  }
  reps_plan <- function(vals, how) {
    sp <- sample_cols$pos[1]
    plan("wide_reps", vals$pos, setdiff(ids$pos, sp), sp, how)
  }

  if (identical(layout, "long")) return(plan("long", how = "set by hand"))
  if (identical(layout, "wide_samples")) {
    if (nrow(values) == 0) return(plan("unreadable", how = paste0(
      "Table layout is set to 'Wide: samples in columns', but this table has no column of numbers to read ",
      "as a sample. Columns found: ", quote_names(cls$name), ". Set Table layout back to Detect automatically.")))
    return(plan("wide_samples", values$pos, ids$pos, how = "set by hand"))
  }
  if (identical(layout, "wide_reps")) {
    if (nrow(values) == 0 || nrow(sample_cols) == 0) return(plan("unreadable", how = paste0(
      "Table layout is set to 'Wide: replicates in columns', which needs a column of sample names and ",
      "at least one column of numbers. Columns found: ", quote_names(cls$name),
      ". Set Table layout back to Detect automatically.")))
    return(reps_plan(values, "set by hand"))
  }

  if (!any(live$numeric)) return(plan("long"))
  named <- live[live$role == "cfu", , drop = FALSE]
  if (nrow(named) == 1) return(plan("long"))
  if (nrow(named) >= 2) {
    # "CFU 1, CFU 2, CFU 3" beside a column of sample names is replicates in
    # columns; "WT CFU/mL, mutant CFU/mL" with nothing else but ids is samples
    # in columns. "Colonies" and "CFU/mL" side by side is an ordinary long sheet.
    if (all(named$numeric) && nrow(unnamed_values) == 0) {
      if (is_rep_family(named$name) && nrow(sample_cols) > 0 && rows_unique(ids$pos)) return(reps_plan(named, "detected"))
      if (nrow(text) == 0 && !any(ids$role == "sample")) return(plan("wide_samples", named$pos, ids$pos))
    }
    return(plan("long"))
  }
  if (nrow(values) == 0) return(plan("long"))
  if (nrow(values) >= 2 && is_rep_family(values$name) && nrow(sample_cols) > 0 && rows_unique(ids$pos)) {
    return(reps_plan(values, "detected"))
  }
  # Samples are in rows, or there are several text columns, or a text column
  # whose header does not say it is a treatment or a time: a long table whose
  # measurement column the header does not name.
  if (any(ids$role == "sample") || nrow(text) >= 2) return(plan("long"))
  if (any(!ids$numeric & ids$role == "")) return(plan("long"))
  if (nrow(values) == 1 && nrow(text) >= 1) return(plan("long"))
  # Value columns of two kinds -- a few small whole numbers each repeated
  # equally often (a replicate, a time, a dose) beside measurements -- are the
  # id columns of a long table. A sample that was sterilised (a column of
  # zeros) is not that: it does not cycle through a set of values.
  id_like <- !values$uncounted & vapply(values$pos, function(p) {
    v <- count_values(df[[p]])
    v <- v[!is.na(v)]
    counts <- table(v)
    length(counts) >= 2 && length(counts) < length(v) && all(v == round(v)) && max(abs(v)) < 1000 &&
      length(unique(as.integer(counts))) == 1
  }, logical(1))
  if (any(id_like) && !all(id_like)) return(plan("long"))
  plan("wide_samples", values$pos, ids$pos)
}

# A value cell as a number. A blank cell is a plate that was not counted and is
# left out; a filled cell that is not a number ("TNTC") stays as a row with a
# missing count, so it is reported with the other non-numeric rows.
wide_cell_values <- function(x) {
  if (is.numeric(x)) return(list(value = as.numeric(x), blank = is.na(x)))
  chr <- as.character(x)
  list(value = count_values(x), blank = is.na(chr) | !nzchar(trimws(chr)))
}

# Names for the columns a reshape adds, kept clear of the id columns it keeps.
new_column_names <- function(wanted, existing) {
  out <- wanted
  for (i in seq_along(out)) {
    k <- 1
    while (tolower(out[i]) %in% tolower(c(existing, out[seq_len(i - 1)]))) {
      k <- k + 1
      out[i] <- paste0(wanted[i], " (", if (k == 2) "from the table" else k, ")")
    }
  }
  out
}

id_column_names <- function(cls, id_pos) {
  nm <- cls$name[match(id_pos, cls$pos)]
  blank <- !nzchar(nm)
  nm[blank] <- paste("Column", id_pos[blank])
  make.unique(nm, sep = " ")
}

# Roles of the id columns a reshape keeps: time when the header says time,
# a replicate column when it says so, otherwise the first one left is the
# treatment.
kept_column_roles <- function(cls, id_pos, id_names, skip_pos = integer(0)) {
  role <- cls$role[match(id_pos, cls$pos)]
  usable <- !(id_pos %in% skip_pos)
  time <- id_names[usable & role == "time"][1]
  replicate <- id_names[usable & role == "replicate"][1]
  conc <- id_names[usable & role == "treatment"][1]
  if (is.na(conc)) conc <- id_names[usable & !(role %in% c("time", "replicate", "aux"))][1]
  list(concentration = if (is.na(conc)) NONE_COLUMN else conc,
       time = if (is.na(time)) NONE_COLUMN else time,
       replicate = replicate)
}

# Step 4a: samples in columns. Each value column is one sample; repeated column
# names are replicates of it, and so are rows that repeat the id columns (a
# Time column that restarts, or no id column at all).
reshape_wide_samples <- function(df, plan) {
  cls <- plan$columns
  n <- nrow(df)
  vp <- plan$value_pos
  k <- length(vp)
  id_pos <- plan$id_pos
  id_names <- id_column_names(cls, id_pos)
  sample_name <- sample_header_base(cls$name[match(vp, cls$pos)])
  sample_name[!nzchar(sample_name)] <- paste("Column", vp[!nzchar(sample_name)])
  col_rep <- stats::ave(seq_len(k), sample_name, FUN = seq_along)
  roles <- kept_column_roles(cls, id_pos, id_names)
  rep_pos <- if (is.na(roles$replicate)) integer(0) else id_pos[match(roles$replicate, id_names)]
  key_pos <- setdiff(id_pos, rep_pos)
  key <- if (length(key_pos) > 0) do.call(paste, c(lapply(df[key_pos], as.character), sep = "\r")) else rep("", n)
  row_rep <- stats::ave(seq_len(n), key, FUN = seq_along)
  col_repeats <- any(col_rep > 1)
  row_repeats <- any(row_rep > 1)

  cells <- lapply(vp, function(p) wide_cell_values(df[[p]]))
  rows <- rep(seq_len(n), times = k)
  cols <- rep(seq_len(k), each = n)
  replicate <- if (length(rep_pos) == 1) {
    base <- as.character(df[[rep_pos]])[rows]
    if (col_repeats) paste0(base, ".", col_rep[cols]) else base
  } else if (col_repeats && row_repeats) paste0(row_rep[rows], ".", col_rep[cols])
    else if (col_repeats) col_rep[cols]
    else row_rep[rows]
  added <- new_column_names(c("Sample", "Replicate", "CFU"), id_names)
  out <- c(
    stats::setNames(lapply(id_pos, function(p) df[[p]][rows]), id_names),
    stats::setNames(list(sample_name[cols], replicate,
                         unlist(lapply(cells, `[[`, "value"), use.names = FALSE)), added)
  )
  blank <- unlist(lapply(cells, `[[`, "blank"), use.names = FALSE)
  out <- tibble::as_tibble(out, .name_repair = "minimal")[!blank, , drop = FALSE]

  per_cell <- if (nrow(out) == 0) 0L else max(table(paste(key[rows][!blank], sample_name[cols][!blank], sep = "\r")))
  n_samples <- length(unique(sample_name))
  rep_text <- if (length(rep_pos) == 1) paste0("replicates from the ", quote_names(roles$replicate), " column")
    else if (per_cell <= 1) "one value per sample, so no replicates"
    else if (col_repeats && row_repeats) paste0(count_phrase(per_cell, "replicate"), " from repeated column names and repeated rows")
    else if (col_repeats) paste0(count_phrase(per_cell, "replicate"), " from repeated column names")
    else if (length(key_pos) > 0) paste0(count_phrase(per_cell, "replicate"), " from rows that repeat ", quote_names(id_names[match(key_pos, id_pos)]))
    else paste0("each row a replicate (", count_phrase(per_cell, "replicate"), ")")
  kept <- if (length(id_names) > 0) paste0(quote_names(id_names), " kept as ", if (length(id_names) == 1) "a column" else "columns") else NULL
  list(
    data = out,
    roles = list(sample = added[1], concentration = roles$concentration, time = roles$time,
                 replicate = added[2], cfu = added[3]),
    reshape = list(samples = n_samples, replicates = as.integer(per_cell), blank_cells = sum(blank),
                   kept_columns = id_names,
                   text = paste0("Read as a wide table: ", count_phrase(n_samples, "sample"), " in columns, ",
                                 paste(c(rep_text, kept), collapse = ", "), "."))
  )
}

# Step 4b: replicates in columns. Each row is one sample (or one sample at one
# treatment and time); each value column is one replicate of it.
reshape_wide_reps <- function(df, plan) {
  cls <- plan$columns
  n <- nrow(df)
  vp <- plan$value_pos
  k <- length(vp)
  sp <- plan$sample_pos
  id_pos <- c(sp, plan$id_pos)
  id_names <- id_column_names(cls, id_pos)
  rep_label <- trimws(cls$name[match(vp, cls$pos)])
  rep_label[!nzchar(rep_label)] <- as.character(which(!nzchar(rep_label)))
  rep_label <- make.unique(rep_label, sep = ".")
  roles <- kept_column_roles(cls, id_pos, id_names, skip_pos = sp)
  rep_pos <- if (is.na(roles$replicate)) integer(0) else id_pos[match(roles$replicate, id_names)]
  # Rows that repeat a sample are further replicates of it, not overwrites.
  key <- do.call(paste, c(lapply(df[setdiff(id_pos, rep_pos)], as.character), sep = "\r"))
  row_rep <- stats::ave(seq_len(n), key, FUN = seq_along)

  cells <- lapply(vp, function(p) wide_cell_values(df[[p]]))
  rows <- rep(seq_len(n), each = k)
  cols <- rep(seq_len(k), times = n)
  value <- as.vector(t(do.call(cbind, lapply(cells, `[[`, "value"))))
  blank <- as.vector(t(do.call(cbind, lapply(cells, `[[`, "blank"))))
  replicate <- if (length(rep_pos) == 1) {
    base <- as.character(df[[rep_pos]])[rows]
    if (k > 1) paste0(base, ".", rep_label[cols]) else base
  } else if (any(row_rep > 1)) paste0(rep_label[cols], ".", row_rep[rows])
    else rep_label[cols]
  added <- new_column_names(c("Replicate", "CFU"), id_names)
  out <- c(
    stats::setNames(lapply(id_pos, function(p) df[[p]][rows]), id_names),
    stats::setNames(list(replicate, value), added)
  )
  out <- tibble::as_tibble(out, .name_repair = "minimal")[!blank, , drop = FALSE]
  n_samples <- length(unique(as.character(df[[sp]])))
  shown <- if (k > 4) paste0(paste(rep_label[1:3], collapse = ", "), ", ...") else paste(rep_label, collapse = ", ")
  list(
    data = out,
    roles = list(sample = id_names[1], concentration = roles$concentration, time = roles$time,
                 replicate = added[1], cfu = added[2]),
    reshape = list(samples = n_samples, replicates = k, blank_cells = sum(blank),
                   kept_columns = id_names[-1],
                   text = paste0("Read as a wide table: ", count_phrase(k, "replicate"), " in columns (", shown, "), ",
                                 count_phrase(n_samples, "sample"), " in rows from ", quote_names(id_names[1]),
                                 if (length(id_names) > 1) paste0(", ", quote_names(id_names[-1]), " kept as ",
                                                                   if (length(id_names) == 2) "a column" else "columns") else "",
                                 "."))
  )
}

# Step 5: which column plays which role in a long table. Treatment, time and
# replicate fall back to NONE_COLUMN; the sample to the first column that is
# not numbers; the CFU column to the only numeric column nothing else claimed.
# An empty string means "could not tell" and is the user's to choose.
guess_roles <- function(df) {
  cols <- names(df)
  pick <- function(role) guess_column(cols, ROLE_CANDIDATES[[role]], fallback = NA_character_)
  r <- lapply(stats::setNames(nm = names(ROLE_CANDIDATES)), pick)
  numeric <- vapply(df, column_is_numeric_like, logical(1), USE.NAMES = FALSE)
  empty <- vapply(df, column_is_empty, logical(1), USE.NAMES = FALSE)
  if (is.na(r$sample)) {
    taken <- unlist(r[c("concentration", "time", "replicate", "cfu")])
    text <- cols[!numeric & !empty]
    r$sample <- c(setdiff(text, taken), text)[1]
  }
  if (is.na(r$cfu)) {
    left <- setdiff(cols[numeric], unlist(r[c("sample", "concentration", "time", "replicate")]))
    r$cfu <- if (length(left) == 1) left else NA_character_
  }
  for (role in c("concentration", "time", "replicate")) if (is.na(r[[role]])) r[[role]] <- NONE_COLUMN
  for (role in c("sample", "cfu")) if (is.na(r[[role]])) r[[role]] <- ""
  r
}

# The whole import. Returns ok/message, the LONG table, the role guesses and
# `info`, the one description of how the file was read.
import_cfu_file <- function(path, name = basename(path), csv_format = "auto", sheet = NULL, layout = "auto",
                            have_readxl = requireNamespace("readxl", quietly = TRUE)) {
  layout <- if (isTRUE(layout %in% TABLE_LAYOUTS)) layout else "auto"
  read <- read_cfu_file(path, name, csv_format, sheet, have_readxl)
  info <- c(read$info, list(layout_requested = layout, layout = NA_character_, layout_how = NA_character_,
                            reshape = NULL))
  if (!isTRUE(read$ok)) return(import_failure(read$message, info))
  plan <- plan_table_layout(read$data, layout)
  if (identical(plan$layout, "unreadable")) return(import_failure(plan$how, info))
  # A column with both decimal marks stops the import when the figure would read
  # numbers, doses or times from it; an unused one is left as written.
  refused <- function(cols) unlist(lapply(cols, function(col) attr(read$data[[col]], "mixed_marks")))[1]
  if (!identical(plan$layout, "long")) {
    kept <- plan$id_pos[plan$columns$role[match(plan$id_pos, plan$columns$pos)] != "aux"]
    refusal <- refused(c(plan$value_pos, kept))
    if (!is.null(refusal)) return(import_failure(refusal, info))
    # The mark is named once, with one example, however many samples share it.
    notes <- c(info$number_notes, unlist(info$column_notes[plan$value_pos]))
    info$number_notes <- notes[!(grepl("^Numbers read with", notes) & duplicated(sub(" \\(.*$", "", notes)))]
  }
  info$layout <- plan$layout
  info$layout_how <- if (identical(plan$how, "set by hand")) "set by hand" else "detected automatically"
  if (identical(plan$layout, "long")) {
    dat <- read$data
    names(dat) <- repair_names_unique(names(dat))
    roles <- guess_roles(dat)
    if (!is.null(info$column_notes)) names(info$column_notes) <- names(dat)
    used <- unlist(roles[c("cfu", "concentration", "time")])
    used <- used[used %in% names(dat) & (used == roles$cfu | vapply(used, function(u) u %in% names(dat) && column_is_numeric_like(dat[[u]]), logical(1)))]
    refusal <- refused(match(used, names(dat)))
    if (!is.null(refusal)) return(import_failure(refusal, info))
  } else {
    shaped <- if (identical(plan$layout, "wide_samples")) reshape_wide_samples(read$data, plan)
              else reshape_wide_reps(read$data, plan)
    dat <- shaped$data
    roles <- shaped$roles
    info$reshape <- shaped$reshape
    if (nrow(dat) == 0) {
      return(import_failure(paste0(
        sub("\\.$", "", shaped$reshape$text), ", but every value cell is blank, so there is nothing to plot."), info))
    }
  }
  info$columns <- names(dat)
  list(ok = TRUE, message = NULL, data = dat, roles = roles, info = info)
}

# How the file was read, as the sentences the banner shows. `mapping` adds the
# roles the file has no column for.
import_sentences <- function(info, mapping = NULL) {
  out <- character(0)
  if (identical(info$source_kind, "excel") && !is.na(info$sheet %||% NA)) {
    out <- c(out, if (length(info$sheets) > 1) paste0(
      "Read sheet ", quote_names(info$sheet), ", one of ", length(info$sheets), " in this workbook.")
      else paste0("Read sheet ", quote_names(info$sheet), " of the workbook."))
  }
  if (isTRUE(info$skipped_lines > 0)) {
    out <- c(out, paste0("Skipped ", count_phrase(info$skipped_lines, "line"), " above the header row."))
  }
  out <- c(out, info$number_notes, if (is.null(info$reshape)) unlist(info$column_notes[mapping$cfu], use.names = FALSE))
  hand <- identical(info$layout_how, "set by hand")
  if (!is.null(info$reshape)) {
    out <- c(out, paste0(info$reshape$text, if (hand) " Table layout is set by hand; set it to Detect automatically to let the app choose."
                                            else " Change it under Table layout."))
    if (isTRUE(info$reshape$blank_cells > 0)) {
      out <- c(out, paste0(count_phrase(info$reshape$blank_cells, "blank cell"),
                           " left out as plates that were not counted, not zeros."))
    }
  } else if (hand) {
    out <- c(out, "Read as a long table because Table layout is set to Long.")
  }
  none <- roles_set_to_none(mapping)
  if ("treatment" %in% none) out <- c(out, "No treatment column: samples are compared directly.")
  if ("time" %in% none) out <- c(out, "No time column: one unlabelled timepoint.")
  if ("replicate" %in% none) out <- c(out, "No replicate column: each row is its own replicate within its group.")
  out
}

roles_set_to_none <- function(mapping) {
  if (is.null(mapping)) return(character(0))
  c(if (role_is_none(mapping$concentration)) "treatment",
    if (role_is_none(mapping$time)) "time",
    if (role_is_none(mapping$replicate)) "replicate")
}

# The same description as a record, for the manifest, the bundle README and the
# header of recreate_figure.R.
import_record <- function(info, mapping = NULL) {
  none <- roles_set_to_none(mapping)
  list(
    file = info$file %||% NA_character_,
    file_type = if (identical(info$source_kind, "excel")) "Excel workbook" else "delimited text",
    csv_dialect = info$csv_format %||% NA_character_,
    decimal_mark = if (is.null(info$decimal_mark)) NA_character_
                   else paste(ifelse(info$decimal_mark == ",", "comma", "point"), collapse = " and "),
    sheet = info$sheet %||% NA_character_,
    lines_skipped_above_header = as.integer(info$skipped_lines %||% 0L),
    table_layout = table_layout_label(info$layout),
    table_layout_choice = info$layout_how %||% NA_character_,
    reshape = if (is.null(info$reshape)) NA_character_ else info$reshape$text,
    blank_cells_left_out = if (is.null(info$reshape)) 0L else as.integer(info$reshape$blank_cells),
    roles_set_to_none = if (length(none) == 0) "none: every role has a column" else paste(none, collapse = ", "),
    description = paste(c(
      paste0("Table layout: ", table_layout_label(info$layout), " (", info$layout_how %||% "", ")."),
      import_sentences(info, mapping)), collapse = " ")
  )
}

# The record as lines of plain text.
import_record_lines <- function(rec) {
  c(
    paste0("File type:      ", rec$file_type,
           if (!is.na(rec$csv_dialect)) paste0(" (", rec$csv_dialect, ")") else "",
           if (!is.na(rec$sheet)) paste0(", sheet '", rec$sheet, "'") else ""),
    if (!is.na(rec$decimal_mark %||% NA)) paste0("Decimal mark:   ", rec$decimal_mark) else NULL,
    paste0("Lines skipped:  ", rec$lines_skipped_above_header, " above the header row"),
    paste0("Table layout:   ", rec$table_layout, " (", rec$table_layout_choice, ")"),
    if (!is.na(rec$reshape)) paste0("Reshaped:       ", rec$reshape) else NULL,
    if (rec$blank_cells_left_out > 0) paste0("Blank cells:    ", rec$blank_cells_left_out, " left out as missing plates") else NULL,
    paste0("Roles with no column: ", rec$roles_set_to_none)
  )
}

# D6: the table was read, but it is not a CFU table the app can use yet.
unassigned_roles_message <- function(cols, missing_roles) {
  paste0(
    "This does not look like a CFU table yet. Columns found: ", quote_names(cols), ". ",
    "The app needs a column of sample names and a column of counts (CFU); treatment, time and replicate ",
    "columns are optional. No column could be assigned as the ", paste(missing_roles, collapse = " or the "),
    " column: choose it in the column menus, or change Table layout if the samples or the replicates are in columns."
  )
}

# Why a mapped table left nothing to plot, in terms of the user's own column.
no_rows_message <- function(raw, mapping, lod_mode = "exclude") {
  roles <- mapped_roles(raw, mapping)
  cfu_name <- mapping$cfu
  if (!any(!is.na(roles$cfu) & roles$cfu > 0)) {
    cell <- as.character(roles$cfu_raw)
    cell <- cell[!is.na(cell) & nzchar(trimws(cell))][1]
    # Numbers, but none above zero: the column may be right and the rule wrong.
    only_nonpositive <- any(!is.na(roles$cfu)) && !identical(lod_mode, "substitute")
    return(paste0(
      "The CFU column ", quote_names(cfu_name), " has no positive numbers, so there is nothing to plot",
      if (is.na(cell)) " (every cell is blank)" else paste0(" (for example, one cell reads '", cell, "')"), ". ",
      if (only_nonpositive)
        "Counts at or below zero are excluded unless a limit of detection is set under Counts at or below zero. "
      else "",
      "Choose the column that holds the counts under CFU column, or change Table layout if the samples or ",
      "the replicates are in columns."))
  }
  counted <- !is.na(roles$cfu)
  empty <- c(
    if (all(is.na(roles$sample[counted]))) paste0("the sample column ", quote_names(mapping$sample)),
    if (all(is.na(roles$concentration[counted]))) paste0("the treatment column ", quote_names(mapping$concentration)),
    if (all(is.na(roles$time[counted]))) paste0("the time column ", quote_names(mapping$time))
  )
  if (length(empty) > 0) {
    return(paste0("No row can be plotted: ", paste(empty, collapse = " and "),
                  " is blank on every row that has a count. Choose another column for it, or (none in this file)."))
  }
  "No row has a sample, a treatment, a time and a positive count together, so there is nothing to plot."
}

model_formula <- function(dat) {
  terms <- c("sample", "concentration_label", "time_min")
  usable <- terms[vapply(terms, function(z) n_distinct(dat[[z]]) > 1, logical(1))]
  if (length(usable) == 0) {
    as.formula("log10_cfu ~ 1")
  } else {
    as.formula(paste("log10_cfu ~", paste(usable, collapse = " * ")))
  }
}

# What the pairwise table beside the omnibus table actually is. CPS-7: BH across
# a set of two-sample t-tests is a legitimate standalone procedure, but a reader
# who sees an ANOVA next to a star-annotated figure will assume protected
# post-hoc testing unless told otherwise. So the table says which it is.
# `stats_run` is effective_statistics(): Dunn's test leaves a panel of two groups
# untested, and when every panel is one there is no Dunn's test to describe.
pairwise_family_note <- function(stats_method, stats_run = NULL) {
  if (identical(stats_method, "dunn") && identical(stats_run$ran, FALSE)) {
    return(paste0("The Statistics tab reports no test: ", stats_run$note %||% "Dunn's test could not be run on these groups",
                  ". Each row there says why."))
  }
  switch(
    stats_method %||% "welch",
    "emmeans_tukey" = "The Statistics tab reports Tukey HSD contrasts from THIS model: a protected post-hoc family.",
    "emmeans_dunnett" = "The Statistics tab reports Dunnett contrasts against the control from THIS model: a protected post-hoc family.",
    "emmeans_sidak" = "The Statistics tab reports Sidak-adjusted contrasts against the control from THIS model. Tukey HSD covers all pairs, so emmeans applied Sidak's correction to these comparisons instead.",
    "emmeans" = "The Statistics tab reports unadjusted emmeans contrasts from THIS model, corrected by the app's own multiple-comparison setting.",
    "wilcoxon" = "The Statistics tab reports pairwise Wilcoxon rank-sum tests, corrected across that family. They are the nonparametric partner of this omnibus test, not a Dunn post-hoc.",
    "dunn" = "The Statistics tab reports Dunn's test, the rank-based post-hoc of a Kruskal-Wallis test. Its ranks are pooled within each panel, while the omnibus above ranks every group in the figure together, so the two do not share one ranking unless there is a single panel.",
    "paired" = "The Statistics tab is an INDEPENDENT family of paired t-tests on matched replicates, not a post-hoc of this table, which does not use the matching. Its correction is applied across that family alone.",
    "The Statistics tab is an INDEPENDENT family of two-sample t-tests, not a post-hoc of this table. Its correction is applied across that family alone, and a non-significant omnibus does not gate it."
  )
}

run_anova <- function(dat, stats_method = "welch") {
  # CPS-1: the omnibus model gets the same unit of replication as everything
  # else, or its residual df counts plates and its F is as inflated as the
  # pairwise tests used to be.
  unit <- replication_unit_label(dat)
  dat <- aggregate_biological_replicates(dat)
  if (nrow(dat) < 3 || n_distinct(dat$log10_cfu) < 2) return(tibble())

  # CPS-7: a rank-based pairwise family gets a rank-based omnibus. An F test
  # printed above a table of Wilcoxon tests describes a different procedure from
  # the one that produced the stars.
  if (isTRUE(stats_method %in% c("wilcoxon", "dunn"))) {
    terms <- c("sample", "concentration_label", "time_min")
    usable <- terms[vapply(terms, function(z) n_distinct(dat[[z]]) > 1, logical(1))]
    if (length(usable) == 0) return(tibble())
    grp <- interaction(dat[usable], drop = TRUE)
    if (nlevels(grp) < 2) return(tibble())
    kw <- tryCatch(stats::kruskal.test(dat$log10_cfu, grp), error = function(e) NULL)
    if (is.null(kw)) return(tibble())
    return(tibble(
      term = paste(usable, collapse = " x "),
      statistic = signif(unname(kw$statistic), 4),
      df = unname(kw$parameter),
      p.value = signif(unname(kw$p.value), 4),
      ss_type = "Kruskal-Wallis rank sum test on log10(CFU)",
      unit_of_replication = unit,
      n_units = nrow(dat),
      pairwise_family = pairwise_family_note(stats_method)
    ))
  }

  fit <- lm(model_formula(dat), data = dat)
  # CFU designs are routinely unbalanced by the time they reach the ANOVA: the
  # cfu > 0 filter removes whole replicates from some cells. Type I sequential
  # SS then makes each main effect's F depend on the order the terms happen to
  # be listed in the formula. Type II tests each term after the others at its
  # level, which is order-invariant, so use it whenever car is available and
  # label the table with what was actually computed.
  out <- NULL
  ss_type <- "Type I (sequential)"
  if (requireNamespace("car", quietly = TRUE)) {
    out <- tryCatch(tidy(car::Anova(fit, type = 2)), error = function(e) NULL)
    if (!is.null(out)) ss_type <- "Type II (car::Anova)"
  }
  if (is.null(out)) out <- tidy(anova(fit))
  out %>%
    mutate(
      across(where(is.numeric), ~ signif(.x, 4)),
      ss_type = ss_type,
      unit_of_replication = unit,
      n_units = nrow(dat),
      pairwise_family = pairwise_family_note(stats_method)
    )
}

adjust_stats <- function(out, p_adjust, adjustment_scope) {
  if (nrow(out) == 0 || !"p.value" %in% names(out)) return(out)

  # mutate() DELETES a column assigned NULL rather than filling it, so a missing
  # correction method silently removes p_adjust_method and the select() at the
  # end of the caller then fails with "column doesn't exist". Normalise both
  # settings to their UI defaults before they are recorded.
  usable <- function(x) length(x) == 1 && !is.na(x) && nzchar(as.character(x))
  p_adjust <- if (usable(p_adjust)) as.character(p_adjust) else "BH"
  adjustment_scope <- if (usable(adjustment_scope)) as.character(adjustment_scope) else "global"

  if (identical(adjustment_scope, "within_panel") && "panel" %in% names(out)) {
    out <- out %>%
      group_by(panel) %>%
      mutate(q.value = p.adjust(p.value, method = p_adjust)) %>%
      ungroup()
  } else {
    out <- out %>% mutate(q.value = p.adjust(p.value, method = p_adjust))
  }

  out %>%
    mutate(
      significance = significance_label(q.value),
      label_stars = significance,
      label_q = if (identical(p_adjust, "none")) format_p(p.value) else format_q(q.value),
      p_adjust_method = p_adjust,
      adjustment_scope = adjustment_scope
    )
}

# Hedges' g: Cohen's d with the small-sample correction. CFU assays run n=3, and
# at n=3 the uncorrected d overstates the effect by roughly a third.
hedges_g <- function(a, b) {
  na <- length(a); nb <- length(b)
  if (na < 2 || nb < 2) return(NA_real_)
  s_pooled <- sqrt(((na - 1) * var(a) + (nb - 1) * var(b)) / (na + nb - 2))
  if (!is.finite(s_pooled) || s_pooled == 0) return(NA_real_)
  d <- (mean(a) - mean(b)) / s_pooled
  df <- na + nb - 2
  d * (1 - 3 / (4 * df - 1))
}

# Paired effect size for the survival readout. d_z uses the SD of the
# within-replicate differences, which is a different denominator from the
# two-sample Hedges' g -- conflating them overstates or understates the effect
# by a large factor, so the two are reported under different column names.
paired_dz <- function(d) {
  if (length(d) < 2) return(NA_real_)
  s <- sd(d)
  if (!is.finite(s) || s == 0) return(NA_real_)
  mean(d) / s
}

empty_two_group_result <- function(a, b, note, paired = FALSE, n_matched = NA_integer_) {
  # mean(numeric(0)) is NaN, so an empty group produced a NaN estimate. NaN then
  # survives every downstream is.na() guard written for NA and reaches the table.
  est <- mean(a, na.rm = TRUE) - mean(b, na.rm = TRUE)
  if (!is.finite(est)) est <- NA_real_
  tibble(
    n_a = length(a), n_b = length(b),
    p.value = NA_real_, statistic = NA_real_, parameter = NA_real_,
    estimate = est,
    conf.low = NA_real_, conf.high = NA_real_,
    hedges_g = NA_real_, d_z = NA_real_, stderr = NA_real_,
    paired = paired, n_matched = n_matched, message = note
  )
}

# Match two groups replicate by replicate. Only meaningful when the replicate
# labels mean the same thing on both sides -- same split culture, same
# experimental day. That is a claim about how the experiment was run which the
# CSV cannot settle, so the caller has to opt in.
matched_pairs <- function(dat, group_col, level_a, level_b) {
  side <- function(lv) {
    dat %>%
      filter(.data[[group_col]] == lv,
             !is.na(replicate), nzchar(trimws(as.character(replicate)))) %>%
      group_by(replicate) %>%
      summarize(v = mean(log10_cfu), .groups = "drop")
  }
  aa <- side(level_a); bb <- side(level_b)
  m <- inner_join(aa, bb, by = "replicate", suffix = c("_a", "_b"), na_matches = "never")
  list(
    d = m$v_a - m$v_b,
    n_matched = nrow(m),
    n_dropped = (nrow(aa) - nrow(m)) + (nrow(bb) - nrow(m))
  )
}

run_two_group_test <- function(dat, group_col, level_a, level_b, var_equal,
                               test_family = "t", paired = FALSE) {
  # Plain indexing: this runs once per pair, and a dplyr filter each time was
  # most of the cost of a large table.
  group <- as.character(dat[[group_col]])
  a <- dat$log10_cfu[which(group == level_a)]
  b <- dat$log10_cfu[which(group == level_b)]

  if (identical(test_family, "dunn")) return(run_dunn_test(dat, group_col, level_a, level_b))

  if (isTRUE(paired)) {
    mp <- matched_pairs(dat, group_col, level_a, level_b)
    d <- mp$d
    drop_note <- if (mp$n_dropped > 0) {
      paste0(mp$n_dropped, " replicate(s) had no counterpart in the other group and were excluded. ")
    } else ""
    if (length(d) < 2) {
      note <- if (mp$n_matched == 0) {
        paste0(drop_note, "No replicate label appears in both groups, so nothing can be paired.")
      } else {
        paste0(drop_note, "Fewer than two matched replicates, so no paired test is defined.")
      }
      return(empty_two_group_result(a, b, note, paired = TRUE, n_matched = mp$n_matched) %>%
               mutate(estimate = if (length(d) == 1) d[1] else NA_real_))
    }
    sd_d <- sd(d)
    if (!is.finite(sd_d) || sd_d == 0) {
      return(empty_two_group_result(a, b, paste0(
        drop_note, "Every matched replicate differed by an identical amount, so the spread is zero and no t-test is defined."),
        paired = TRUE, n_matched = mp$n_matched) %>% mutate(estimate = mean(d)))
    }
    tt <- tryCatch(t.test(d, mu = 0), error = function(e) e)
    if (inherits(tt, "error")) {
      return(empty_two_group_result(a, b, paste0(drop_note, conditionMessage(tt)),
                                    paired = TRUE, n_matched = mp$n_matched))
    }
    return(tibble(
      n_a = length(a), n_b = length(b),
      p.value = unname(tt$p.value),
      statistic = unname(tt$statistic),
      parameter = unname(tt$parameter),
      estimate = mean(d),
      conf.low = unname(tt$conf.int[1]), conf.high = unname(tt$conf.int[2]),
      # Paired data gets the paired effect size. Reporting Hedges' g here would
      # divide by the wrong spread entirely.
      hedges_g = NA_real_, d_z = paired_dz(d),
      stderr = unname(tt$stderr %||% (sd_d / sqrt(length(d)))),
      paired = TRUE, n_matched = mp$n_matched,
      message = if (nzchar(drop_note)) trimws(drop_note) else NA_character_
    ))
  }

  if (length(a) < 2 || length(b) < 2) {
    return(empty_two_group_result(a, b, "Each group needs at least two replicates for a test."))
  }

  if (identical(test_family, "wilcoxon")) {
    # exact is left at its default so R uses the EXACT distribution whenever the
    # sample is small and untied -- the case a CFU assay is always in. Forcing
    # the normal approximation at n=3 gives p=0.383 where the exact test gives
    # p=0.4. Ties force the approximation; that is reported, not hidden.
    test <- tryCatch(
      suppressWarnings(wilcox.test(a, b, conf.int = TRUE)),
      error = function(e) e
    )
    if (inherits(test, "error")) return(empty_two_group_result(a, b, conditionMessage(test)))
    notes <- character(0)
    if (min(length(a), length(b)) < 4) {
      # With n=3 vs n=3 the smallest attainable two-sided p is 0.1, so a rank
      # test on a typical CFU assay can never reach 0.05. Say so, per row.
      notes <- c(notes, "Rank test: with this n the smallest attainable p may exceed 0.05.")
    }
    if (anyDuplicated(c(a, b)) > 0) {
      notes <- c(notes, "Ties present, so the normal approximation replaced the exact test.")
    }
    return(tibble(
      n_a = length(a), n_b = length(b),
      p.value = unname(test$p.value),
      statistic = unname(test$statistic),
      parameter = NA_real_,
      paired = FALSE, n_matched = NA_integer_, d_z = NA_real_,
      # The Hodges-Lehmann shift, so the point estimate matches the interval the
      # same call returns. A median difference would not sit inside that CI.
      estimate = unname(test$estimate %||% (median(a, na.rm = TRUE) - median(b, na.rm = TRUE))),
      conf.low = unname(test$conf.int[1] %||% NA_real_),
      conf.high = unname(test$conf.int[2] %||% NA_real_),
      hedges_g = hedges_g(a, b),
      stderr = NA_real_,
      message = if (length(notes) > 0) paste(notes, collapse = " ") else NA_character_
    ))
  }

  test <- tryCatch(
    t.test(a, b, var.equal = var_equal),
    error = function(e) e
  )

  if (inherits(test, "error")) {
    return(empty_two_group_result(a, b, conditionMessage(test)))
  }

  tibble(
    n_a = length(a), n_b = length(b),
    p.value = unname(test$p.value),
    statistic = unname(test$statistic),
    parameter = unname(test$parameter),
    paired = FALSE, n_matched = NA_integer_, d_z = NA_real_,
    estimate = mean(a, na.rm = TRUE) - mean(b, na.rm = TRUE),
    conf.low = unname(test$conf.int[1] %||% NA_real_),
    conf.high = unname(test$conf.int[2] %||% NA_real_),
    hedges_g = hedges_g(a, b),
    stderr = unname(test$stderr %||% NA_real_),
    message = NA_character_
  )
}

# Dunn's test (Dunn 1964, Technometrics 6:241), the rank-based partner of a
# Kruskal-Wallis omnibus. Ranks are taken over ALL groups of one panel together
# and the variance is corrected for ties:
#   z = (mean rank a - mean rank b) /
#       sqrt((N(N+1)/12 - sum(t^3 - t)/(12(N-1))) (1/n_a + 1/n_b))
# `pooled` is that panel. p is two-sided and unadjusted; the correction is the
# app's own, as for the other tests.
run_dunn_test <- function(pooled, group_col, level_a, level_b) {
  v <- pooled$log10_cfu; g <- as.character(pooled[[group_col]])
  keep <- is.finite(v) & !is.na(g); v <- v[keep]; g <- g[keep]
  a <- v[g == level_a]; b <- v[g == level_b]
  if (length(a) < 2 || length(b) < 2) {
    return(empty_two_group_result(a, b, "Each group needs at least two replicates for a test."))
  }
  k <- length(unique(g))
  if (k < 3) return(empty_two_group_result(a, b, DUNN_NEEDS_THREE))
  rk <- rank(v); N <- length(v); ties <- as.numeric(table(v))
  s2 <- (N * (N + 1) / 12 - sum(ties^3 - ties) / (12 * (N - 1))) * (1 / length(a) + 1 / length(b))
  if (!is.finite(s2) || s2 <= 0) return(empty_two_group_result(a, b, "Every value is the same, so no rank test is defined."))
  z <- (mean(rk[g == level_a]) - mean(rk[g == level_b])) / sqrt(s2)
  tibble(
    n_a = length(a), n_b = length(b),
    p.value = 2 * stats::pnorm(-abs(z)), statistic = z, parameter = NA_real_,
    paired = FALSE, n_matched = NA_integer_, d_z = NA_real_,
    # The difference of the drawn means; a rank test defines no interval for it.
    estimate = mean(a) - mean(b), conf.low = NA_real_, conf.high = NA_real_,
    hedges_g = hedges_g(a, b), stderr = NA_real_,
    message = paste0("Ranks pooled over the ", k, " groups of this panel; the p value is a normal approximation",
                     if (min(length(a), length(b)) < 5) ", rough with fewer than five replicates per group: confirm one near 0.05 another way" else "", ".")
  )
}

# The labels of one test's row, added as mutate() would add them but without its
# cost, which with one call per pair was most of the time on a large table.
label_test <- function(res, ...) {
  labels <- list(...)
  for (nm in names(labels)) res[[nm]] <- labels[[nm]]
  res
}

run_groupwise_t_tests <- function(dat, comparison, p_adjust, adjustment_scope, control_concentration, ttest_type,
                                  paired = FALSE) {
  var_equal <- identical(ttest_type, "student")
  test_family <- if (isTRUE(ttest_type %in% c("wilcoxon", "dunn"))) ttest_type else "t"
  # Pairing is a t-test concept here; matched-pair ranks would be a signed rank
  # test, a different procedure, so the rank option stays unpaired.
  # NOTE the distinct name: `paired` is also a column in the result, and inside
  # mutate() the data mask would shadow the argument.
  use_paired <- isTRUE(paired) && identical(test_family, "t")

  # CPS-1: one value per biological replicate BEFORE anything is compared.
  # A survival frame is already at that unit and passes through untouched.
  unit <- replication_unit_label(dat)
  dat <- aggregate_biological_replicates(dat)

  if (comparison == "sample") {
    if (n_distinct(dat$sample) < 2) return(tibble(message = "Sample comparison requires at least two samples."))
    # ALL sample pairs, not just the first two. With 3+ samples the old code
    # silently ignored every comparison beyond levels 1-2, and because the
    # missing rows never entered the table, the multiplicity correction was
    # computed over the wrong m as well. pair_rank marks the first pair, which
    # is the one annotated on the plot.
    sample_pairs <- utils::combn(levels(droplevels(dat$sample)), 2, simplify = FALSE)
    strata <- dat %>% distinct(concentration_label, time_min)
    out <- bind_rows(lapply(seq_len(nrow(strata)), function(i) {
      sub <- dat[which(dat$concentration_label == strata$concentration_label[i] & dat$time_min == strata$time_min[i]), ]
      bind_rows(lapply(seq_along(sample_pairs), function(k) {
        pair <- sample_pairs[[k]]
        res <- run_two_group_test(sub, "sample", pair[1], pair[2], var_equal, test_family, use_paired)
        label_test(res,
            comparison_family = "Sample/vector within treatment and time",
            contrast = paste(pair[1], "-", pair[2]),
            sample = NA_character_,
            concentration_label = strata$concentration_label[i],
            time_min = strata$time_min[i],
            panel = paste(strata$time_min[i]),
            numerator = pair[1],
            denominator = pair[2],
            pair_rank = k
          )
      }))
    }))
  } else if (comparison == "time") {
    if (n_distinct(dat$time_min) < 2) return(tibble(message = "Timepoint comparison requires at least two timepoints."))
    time_pairs <- utils::combn(levels(droplevels(dat$time_min)), 2, simplify = FALSE)
    strata <- dat %>% distinct(sample, concentration_label)
    out <- bind_rows(lapply(seq_len(nrow(strata)), function(i) {
      sub <- dat[which(dat$sample == strata$sample[i] & dat$concentration_label == strata$concentration_label[i]), ]
      bind_rows(lapply(seq_along(time_pairs), function(k) {
        pair <- time_pairs[[k]]
        res <- run_two_group_test(sub, "time_min", pair[1], pair[2], var_equal, test_family, use_paired)
        label_test(res,
            comparison_family = "Timepoints within sample/vector and treatment",
            contrast = paste(pair[1], "-", pair[2]),
            sample = as.character(strata$sample[i]),
            concentration_label = strata$concentration_label[i],
            time_min = NA_character_,
            panel = paste(strata$sample[i]),
            numerator = pair[1],
            denominator = pair[2],
            pair_rank = k
          )
      }))
    }))
  } else if (comparison == "concentration_vs_control") {
    if (n_distinct(dat$concentration_label) < 2) return(tibble(message = "Treatment comparison requires at least two treatment groups."))
    if (!control_concentration %in% levels(droplevels(dat$concentration_label))) {
      return(tibble(message = "The selected control treatment is not present in the filtered data."))
    }
    strata <- dat %>% distinct(sample, time_min)
    out <- bind_rows(lapply(seq_len(nrow(strata)), function(i) {
      sub <- dat[which(dat$sample == strata$sample[i] & dat$time_min == strata$time_min[i]), ]
      test_levels <- setdiff(levels(droplevels(sub$concentration_label)), control_concentration)
      bind_rows(lapply(test_levels, function(lvl) {
        res <- run_two_group_test(sub, "concentration_label", lvl, control_concentration, var_equal, test_family, use_paired)
        label_test(res,
            comparison_family = "Treatment versus control within sample/vector and time",
            contrast = paste(lvl, "-", control_concentration),
            sample = as.character(strata$sample[i]),
            concentration_label = lvl,
            time_min = as.character(strata$time_min[i]),
            panel = paste(strata$sample[i], strata$time_min[i]),
            numerator = lvl,
            denominator = control_concentration,
            pair_rank = 1
          )
      }))
    }))
  } else if (comparison == "concentration_all") {
    if (n_distinct(dat$concentration_label) < 2) return(tibble(message = "Treatment comparison requires at least two treatment groups."))
    strata <- dat %>% distinct(sample, time_min)
    out <- bind_rows(lapply(seq_len(nrow(strata)), function(i) {
      sub <- dat[which(dat$sample == strata$sample[i] & dat$time_min == strata$time_min[i]), ]
      levs <- levels(droplevels(sub$concentration_label))
      # A strain plated with one treatment has no pair to test; the others do.
      if (length(levs) < 2) return(NULL)
      pairs <- combn(levs, 2, simplify = FALSE)
      bind_rows(lapply(seq_along(pairs), function(k) {
        pair <- pairs[[k]]
        res <- run_two_group_test(sub, "concentration_label", pair[1], pair[2], var_equal, test_family, use_paired)
        label_test(res,
            comparison_family = "All treatment pairs within sample/vector and time",
            contrast = paste(pair[1], "-", pair[2]),
            sample = as.character(strata$sample[i]),
            concentration_label = pair[1],
            time_min = as.character(strata$time_min[i]),
            panel = paste(strata$sample[i], strata$time_min[i]),
            numerator = pair[1],
            denominator = pair[2],
            pair_rank = k
          )
      }))
    }))
    if (nrow(out) == 0) {
      return(tibble(message = "No sample has two treatments at the same timepoint, so there is no treatment pair to test."))
    }
  } else {
    return(tibble())
  }

  adjust_stats(out, p_adjust, adjustment_scope) %>%
    mutate(
      test = if (identical(test_family, "wilcoxon")) "Wilcoxon rank-sum on log10(CFU)"
             else if (identical(test_family, "dunn")) "Dunn's test on log10(CFU)"
             else if (use_paired) "Paired t-test on log10(CFU), matched by replicate"
             else if (var_equal) "Student t-test on log10(CFU)"
             else "Welch t-test on log10(CFU)",
      # What n counts. Read this column before quoting an n in a manuscript.
      unit_of_replication = unit,
      estimate_log10_difference = estimate,
      # The test runs on log10, so the CI transforms straight into a fold-change
      # interval -- the scale the result is actually reported on.
      fold_change = 10^estimate,
      fold_change_low = 10^conf.low,
      fold_change_high = 10^conf.high
    ) %>%
    select(
      comparison_family, test, contrast, sample, concentration_label, time_min,
      unit_of_replication, n_a, n_b,
      estimate_log10_difference, conf.low, conf.high, fold_change, fold_change_low, fold_change_high,
      hedges_g, d_z, paired, n_matched, statistic, parameter, p.value, q.value,
      significance, p_adjust_method, adjustment_scope, message, everything()
    )
}

run_survival_stats <- function(surv, comparison, p_adjust, adjustment_scope,
                               control_concentration, ttest_type, paired = FALSE) {
  if (!is_survival_frame(surv)) {
    return(tibble(message = "Survival statistics require a paired survival frame."))
  }
  if (identical(comparison, "none")) return(tibble())
  if (identical(comparison, "time")) {
    return(tibble(message = paste(
      "The timepoint comparison is not available on a survival readout:",
      "both timepoints have already been consumed to form the ratio.",
      "Use 'Survival vs no change' instead."
    )))
  }

  if (!identical(comparison, "survival_vs_zero")) {
    # The survival frame carries the per-replicate log ratio in log10_cfu, so
    # the existing pairwise machinery tests exactly the right quantity. Whether
    # these BETWEEN-cell comparisons are themselves paired depends on whether a
    # replicate label means the same thing on both sides -- the caller's claim.
    out <- run_groupwise_t_tests(surv, comparison, p_adjust, adjustment_scope,
                                 control_concentration, ttest_type, paired = paired)
    if (nrow(out) > 0 && "test" %in% names(out)) {
      out <- out %>% mutate(
        test = sub("on log10\\(CFU\\)", "on log10 survival ratio", test),
        effect_size_kind = ifelse(paired & !is.na(d_z),
                                  "paired (d_z)", "two-sample (Hedges g)")
      )
    }
    return(out)
  }

  if (nrow(surv) == 0) return(tibble())
  cells <- surv %>% distinct(sample, concentration_label)
  out <- bind_rows(lapply(seq_len(nrow(cells)), function(i) {
    d <- surv %>%
      filter(sample == cells$sample[i], concentration_label == cells$concentration_label[i]) %>%
      pull(log10_cfu)
    n <- length(d)
    base <- tibble(
      comparison_family = "Survival versus no change, within sample/vector and treatment",
      contrast = "survival vs no change",
      sample = as.character(cells$sample[i]),
      concentration_label = cells$concentration_label[i],
      time_min = NA_character_,
      panel = as.character(cells$sample[i]),
      numerator = "readout", denominator = "baseline",
      n_pairs = n, pair_rank = 1
    )
    if (n < 2) {
      return(base %>% mutate(
        estimate = if (n == 1) d[1] else NA_real_,
        conf.low = NA_real_, conf.high = NA_real_, hedges_g = NA_real_,
        d_z = NA_real_, statistic = NA_real_, parameter = NA_real_, p.value = NA_real_,
        stderr = NA_real_,
        message = if (n == 0) "No complete pairs at this cell." else
          "n = 1 pair: point estimate only, no inference."
      ))
    }
    s <- sd(d)
    if (!is.finite(s) || s == 0) {
      # Every replicate moved by exactly the same amount. t.test() returns a NaN
      # statistic when that constant equals mu and hard-errors when it does not,
      # so neither a bare call nor a tryCatch alone is sufficient.
      return(base %>% mutate(
        estimate = mean(d), conf.low = NA_real_, conf.high = NA_real_,
        hedges_g = NA_real_, d_z = NA_real_, statistic = NA_real_,
        parameter = NA_real_, p.value = NA_real_, stderr = 0,
        message = "Every replicate changed by an identical amount, so the spread is zero and no t-test is defined."
      ))
    }
    tt <- tryCatch(t.test(d, mu = 0), error = function(e) e)
    if (inherits(tt, "error")) {
      return(base %>% mutate(
        estimate = mean(d), conf.low = NA_real_, conf.high = NA_real_,
        hedges_g = NA_real_, d_z = NA_real_, statistic = NA_real_,
        parameter = NA_real_, p.value = NA_real_, stderr = NA_real_,
        message = conditionMessage(tt)
      ))
    }
    base %>% mutate(
      estimate = mean(d),
      conf.low = unname(tt$conf.int[1]), conf.high = unname(tt$conf.int[2]),
      hedges_g = NA_real_, d_z = paired_dz(d),
      statistic = unname(tt$statistic), parameter = unname(tt$parameter),
      p.value = unname(tt$p.value), stderr = unname(tt$stderr %||% (s / sqrt(n))),
      message = NA_character_
    )
  }))

  # A NaN p survives p.adjust and then makes every comparison against it NA
  # rather than "ns", so it would silently draw nothing. Scrub before adjusting.
  out <- out %>% mutate(p.value = ifelse(is.finite(p.value), p.value, NA_real_))

  adjust_stats(out, p_adjust, adjustment_scope) %>%
    mutate(
      test = "One-sample t-test on log10 survival ratio (paired within replicate)",
      estimate_log10_difference = estimate,
      fold_change = 10^estimate,
      fold_change_low = 10^conf.low,
      fold_change_high = 10^conf.high,
      percent_survival = 100 * 10^estimate,
      effect_size_kind = "paired (d_z)"
    ) %>%
    select(
      comparison_family, test, contrast, sample, concentration_label, n_pairs,
      estimate_log10_difference, conf.low, conf.high,
      fold_change, fold_change_low, fold_change_high, percent_survival,
      d_z, effect_size_kind, statistic, parameter, p.value, q.value,
      significance, p_adjust_method, adjustment_scope, message, everything()
    )
}

# The level pairs a comparison forms, in the order run_groupwise_t_tests()
# numbers them.
contrast_pairs <- function(lv, comparison, control = NULL) {
  if (identical(comparison, "concentration_vs_control")) {
    lv <- setdiff(lv, control)
    return(data.frame(numerator = lv, denominator = rep(as.character(control), length(lv)),
                      stringsAsFactors = FALSE))
  }
  m <- utils::combn(lv, 2)
  data.frame(numerator = m[1, ], denominator = m[2, ], stringsAsFactors = FALSE)
}

# Row of `pair_tbl` each emmeans contrast is. A full grid lists every pair, in
# this order, within every `by` group. When emmeans finds a nested design it
# lists fewer, so those rows are matched on the names emmeans may have written.
match_contrast_rows <- function(contrast, by_frame, pair_tbl, var) {
  np <- nrow(pair_tbl)
  n_by <- if (ncol(by_frame) == 0) 1L else nrow(distinct(by_frame))
  if (length(contrast) == np * n_by) {
    grp <- if (ncol(by_frame) == 0) rep(1L, length(contrast)) else do.call(paste, c(lapply(by_frame, as.character), sep = "\r"))
    return(as.integer(stats::ave(seq_along(contrast), grp, FUN = seq_along)))
  }
  forms <- function(x) c(x, paste0("(", x, ")"), paste0(var, x), paste0("(", var, x, ")"))
  vapply(as.character(contrast), function(ct) {
    hit <- which(vapply(seq_len(np), function(i) {
      ct %in% as.vector(outer(forms(pair_tbl$numerator[i]), forms(pair_tbl$denominator[i]), paste, sep = " - "))
    }, logical(1)))
    if (length(hit) == 1) hit else NA_integer_
  }, integer(1), USE.NAMES = FALSE)
}

run_contrast <- function(dat, comparison, p_adjust, control_concentration,
                         adjustment_scope = "global", emm_adjust = "none") {
  # CPS-1: the linear model is fitted to one row per biological replicate, not
  # one row per plate, so its residual df is the df the design really has.
  unit <- replication_unit_label(dat)
  dat <- aggregate_biological_replicates(dat)
  # Dunnett's procedure is defined for a set of treatment-versus-one-control
  # contrasts. Asking for it on an all-pairs family would label the output with
  # a procedure that did not run, so it degrades to no family-wise adjustment
  # and says so on every row.
  dunnett_note <- NA_character_
  if (identical(emm_adjust, "dunnettx") && !identical(comparison, "concentration_vs_control")) {
    emm_adjust <- "none"
    dunnett_note <- paste(
      "Dunnett is defined only against a single control, so it was not applied to this",
      "all-pairs family; the app's own multiple-comparison correction was used instead."
    )
  }
  if (nrow(dat) < 3 || n_distinct(dat$log10_cfu) < 2) return(tibble())
  if (comparison == "sample" && n_distinct(dat$sample) < 2) return(tibble(message = "Sample comparison requires at least two samples."))
  if (comparison == "time" && n_distinct(dat$time_min) < 2) return(tibble(message = "Timepoint comparison requires at least two timepoints."))
  if (comparison %in% c("concentration_vs_control", "concentration_all") && n_distinct(dat$concentration_label) < 2) {
    return(tibble(message = "Treatment comparison requires at least two treatment groups."))
  }

  fit <- lm(model_formula(dat), data = dat)

  # CPS-5: which variables emmeans conditions on. Without them the result frame
  # carries no `panel` column, so adjust_stats()' within_panel branch could not
  # fire even when the user asked for it -- the sidebar control was inert for
  # this method and the correction was silently global.
  # Derived here rather than read back out of the branches below: those run
  # inside tryCatch(), where `<<-` would write past this frame.
  by_candidates <- switch(
    comparison,
    sample = c("concentration_label", "time_min"),
    time = c("sample", "concentration_label"),
    c("sample", "time_min")
  )
  used_by_vars <- by_candidates[vapply(by_candidates,
                                       function(z) n_distinct(dat[[z]]) > 1, logical(1))]

  con <- NULL
  result <- tryCatch({
    con <- if (comparison == "sample") {
      by_vars <- c("concentration_label", "time_min")
      by_vars <- by_vars[vapply(by_vars, function(z) n_distinct(dat[[z]]) > 1, logical(1))]
      spec <- if (length(by_vars) > 0) {
        as.formula(paste("~ sample |", paste(by_vars, collapse = " * ")))
      } else {
        ~ sample
      }
      pairs(emmeans(fit, spec), adjust = emm_adjust)
    } else if (comparison == "time") {
      by_vars <- c("sample", "concentration_label")
      by_vars <- by_vars[vapply(by_vars, function(z) n_distinct(dat[[z]]) > 1, logical(1))]
      spec <- if (length(by_vars) > 0) {
        as.formula(paste("~ time_min |", paste(by_vars, collapse = " * ")))
      } else {
        ~ time_min
      }
      pairs(emmeans(fit, spec), adjust = emm_adjust)
    } else if (comparison == "concentration_vs_control") {
      by_vars <- c("sample", "time_min")
      by_vars <- by_vars[vapply(by_vars, function(z) n_distinct(dat[[z]]) > 1, logical(1))]
      spec <- if (length(by_vars) > 0) {
        as.formula(paste("~ concentration_label |", paste(by_vars, collapse = " * ")))
      } else {
        ~ concentration_label
      }
      emm <- emmeans(fit, spec)
      emm_df <- as.data.frame(emm)
      control_idx <- which(as.character(emm_df$concentration_label) == control_concentration)[1]
      if (is.na(control_idx)) {
        stop("The selected control treatment is not present in the data.", call. = FALSE)
      }
      contrast(emm, method = "trt.vs.ctrl", ref = control_idx, adjust = emm_adjust)
    } else {
      by_vars <- c("sample", "time_min")
      by_vars <- by_vars[vapply(by_vars, function(z) n_distinct(dat[[z]]) > 1, logical(1))]
      spec <- if (length(by_vars) > 0) {
        as.formula(paste("~ concentration_label |", paste(by_vars, collapse = " * ")))
      } else {
        ~ concentration_label
      }
      pairs(emmeans(fit, spec), adjust = emm_adjust)
    }
    con
  }, error = function(e) {
    tibble(message = conditionMessage(e))
  })

  # Tukey's distribution is that of ALL pairs. Asked for it on comparisons with a
  # control, emmeans applies Sidak's correction instead and says so on the R
  # console only. `emm_ran` is the adjustment in its own summary; it names none
  # when a panel has a single contrast, where there is no family to adjust for.
  # A model or control that failed left its message in `result` instead.
  if (is.null(con)) return(result)
  result <- suppressMessages(summary(result))
  mesg <- grep("P value adjustment", attr(result, "mesg"), value = TRUE)
  emm_ran <- if (length(mesg) > 0) sub("^.*adjustment: ([A-Za-z]+) method.*$", "\\1", mesg[1]) else emm_adjust
  sidak_note <- if (identical(emm_adjust, "tukey") && identical(emm_ran, "sidak")) paste(
    "Tukey HSD covers all pairs, so Sidak's correction was applied to these comparisons with the control.",
    "Choose Dunnett for the usual procedure against a control, or All treatment pairs for Tukey HSD.") else NA_character_

  out <- as_tibble(as.data.frame(result))
  if (nrow(out) == 0) return(out)
  if (!"p.value" %in% names(out)) return(out)

  # Which two levels each row compares, as columns. emmeans writes a numeric
  # dose as "concentration_label50" and parenthesises some names, so reading the
  # levels back out of `contrast` lost every Dunnett star on a numeric-dose
  # figure and broke on any name containing " - ".
  main_var <- switch(comparison, sample = "sample", time = "time_min", "concentration_label")
  pair_tbl <- contrast_pairs(levels(droplevels(dat[[main_var]])), comparison, control_concentration)
  idx <- match_contrast_rows(out$contrast, out[intersect(used_by_vars, names(out))], pair_tbl, main_var)
  out$numerator <- pair_tbl$numerator[idx]
  out$denominator <- pair_tbl$denominator[idx]
  # Same meaning as in run_groupwise_t_tests: rank 1 is the pair the figure
  # marks when there is more than one. Against a control every row is marked.
  out$pair_rank <- if (identical(comparison, "concentration_vs_control")) 1L else idx
  out$contrast <- ifelse(is.na(idx), as.character(out$contrast),
                         paste(out$numerator, "-", out$denominator))

  # The interval of the same contrasts under the same adjustment, in the same
  # row order, and the replicates behind each side. Hedges' g is left out: these
  # contrasts share one residual variance, which is not its denominator.
  ci <- tryCatch(suppressMessages(as.data.frame(stats::confint(con, level = 0.95, adjust = emm_adjust))), error = function(e) NULL)
  lims <- if (is.null(ci) || nrow(ci) != nrow(out)) NULL else
    ci[intersect(c("lower.CL", "asymp.LCL", "upper.CL", "asymp.UCL"), names(ci))]
  has_ci <- !is.null(lims) && ncol(lims) == 2
  out$conf.low <- if (has_ci) as.numeric(lims[[1]]) else NA_real_
  out$conf.high <- if (has_ci) as.numeric(lims[[2]]) else NA_real_
  count_side <- function(level) vapply(seq_len(nrow(out)), function(i) {
    if (is.na(level[i])) return(NA_integer_)
    hit <- as.character(dat[[main_var]]) == level[i]
    for (v in intersect(used_by_vars, names(out))) hit <- hit & as.character(dat[[v]]) == as.character(out[[v]][i])
    sum(hit, na.rm = TRUE)
  }, integer(1))
  out$n_a <- count_side(out$numerator)
  out$n_b <- count_side(out$denominator)

  # The `by` variables ARE the panels: one comparison family per combination.
  panel_vars <- intersect(used_by_vars, names(out))
  if (length(panel_vars) > 0) {
    out$panel <- do.call(paste, c(lapply(panel_vars, function(v) as.character(out[[v]])),
                                  list(sep = " | ")))
  } else {
    # A single family. "Within each panel" and "across the table" are then the
    # same thing, and saying so is better than silently relabelling the scope.
    out$panel <- "all comparisons"
  }

  # CPS-7: when emmeans applied a family-wise adjustment of its own (Tukey,
  # Dunnett), its p.value column is ALREADY adjusted. Running the app's
  # correction over it again would be a double correction, so the second pass is
  # disabled and the table records which procedure actually ran.
  emm_adjusted <- !identical(emm_adjust, "none")
  scope_used <- if (emm_adjusted) "emmeans family" else adjustment_scope

  adjust_stats(out, if (emm_adjusted) "none" else p_adjust, scope_used) %>%
    mutate(
      test = paste0(
        "Linear model + emmeans on log10(CFU)",
        switch(emm_ran,
               "tukey" = ", Tukey HSD across all pairs within each panel",
               "dunnettx" = ", Dunnett versus the control within each panel",
               "sidak" = ", Sidak-adjusted comparisons with the control within each panel",
               "")
      ),
      unit_of_replication = unit,
      emmeans_adjust = emm_ran,
      estimate_log10_difference = estimate,
      fold_change = 10^estimate,
      message = if (!is.na(dunnett_note)) dunnett_note else sidak_note,
      fold_change_low = 10^conf.low,
      fold_change_high = 10^conf.high,
      # A Tukey, Dunnett or Sidak interval covers its whole panel at once; the plain
      # emmeans interval, like the t-test ones, covers one comparison.
      interval = if (emm_adjusted) "95% CI, simultaneous within each panel" else "95% CI, one comparison at a time",
      hedges_g = NA_real_
    )
}

# ---------------------------------------------------------------------------
# Paired survival readout
# ---------------------------------------------------------------------------
# For an induction time-course the readout is survival: CFU at the readout
# timepoint relative to CFU at baseline, WITHIN THE SAME CULTURE.
#
# Why pair at all. For a cell where every replicate has both timepoints, the
# paired point estimate is algebraically IDENTICAL to the marginal one --
# mean(a_i - b_i) == mean(a_i) - mean(b_i) is an identity. Pairing buys two
# things instead:
#   1. The standard error becomes the SD of within-replicate differences rather
#      than the pooled spread across replicates. On cultures whose starting
#      titres differ by orders of magnitude that is the difference between
#      p = 0.002 and p = 0.5 on the same estimate.
#   2. When a replicate is missing one timepoint, the marginal estimator
#      subtracts a baseline mean containing a replicate the readout mean cannot
#      contain, charging that replicate's titre to the treatment effect. On the
#      gp75 dummy file that flips the sign of the biology at one dose.
SURVIVAL_READOUT_MARKER <- "survival_log10_ratio"

# A survival frame reuses the plotting contract column names, so nothing
# downstream can tell it apart by shape alone. This marker is how the survival
# code paths refuse to run against raw counts, and vice versa.
is_survival_frame <- function(x) {
  is.data.frame(x) && "readout" %in% names(x) &&
    (nrow(x) == 0 || all(as.character(x$readout) == SURVIVAL_READOUT_MARKER, na.rm = TRUE))
}

# Timepoint levels in true chronological order. format_label() already sorts
# numerically when every time parses as a number, but falls back to order of
# appearance for labels like "pre"/"post" -- so never assume levels()[1] is the
# baseline without consulting time_value.
survival_time_levels <- function(dat) {
  lv <- levels(droplevels(dat$time_min))
  if (length(lv) == 0 || !"time_value" %in% names(dat)) return(lv)
  v <- vapply(lv, function(l) {
    vals <- dat$time_value[as.character(dat$time_min) == l]
    if (length(vals) == 0) NA_real_ else vals[1]
  }, numeric(1))
  if (all(is.finite(v))) lv[order(v)] else lv
}

survival_time_label <- function(baseline_time, readout_time) {
  paste(readout_time, "vs", baseline_time)
}

# Axis text for each display scale. All three scales plot the SAME underlying
# quantity (the log10 ratio) and differ only in how the ticks are written, so
# switching scale never rescales or distorts the data.
survival_axis_label <- function(surv_scale, baseline_time, readout_time) {
  ctx <- paste0(" (", readout_time, " vs ", baseline_time, ")")
  switch(
    surv_scale %||% "log10",
    "fold"    = paste0("Fold change in CFU/mL", ctx),
    "percent" = paste0("Survival, % of baseline CFU/mL", ctx),
    bquote(log[10] ~ "survival ratio" ~ .(ctx))
  )
}

survival_scale_labeller <- function(surv_scale) {
  switch(
    surv_scale %||% "log10",
    # format() pads a vector to a common width, so each tick is formatted alone.
    "fold" = function(x) vapply(x, function(v) {
      if (!is.finite(v)) return("")
      paste0(format(signif(10^v, 3), drop0trailing = TRUE, scientific = FALSE, trim = TRUE), "x")
    }, character(1)),
    "percent" = function(x) vapply(x, function(v) {
      if (!is.finite(v)) return("")
      paste0(format(signif(100 * 10^v, 3), drop0trailing = TRUE, scientific = FALSE, trim = TRUE), "%")
    }, character(1)),
    waiver()
  )
}

# Collapse technical duplicates on the LOG scale before joining. A pairing key
# with two rows is either a genuine technical duplicate or a mislabelled
# replicate; qc_summary already flags it, and averaging the logs (a geometric
# mean of the counts) is the only aggregation consistent with everything else
# here. The count is returned so it can be declared rather than assumed.
survival_side <- function(dat, which_time, value_name, n_name) {
  key <- c("sample", "concentration_label", "replicate")
  dat %>%
    filter(as.character(time_min) == which_time) %>%
    # A blank replicate label cannot be matched to a replicate. Left in, dplyr's
    # default na_matches = "na" pairs one unlabelled baseline well with one
    # unlabelled readout well from anywhere in the cell, inventing a data point
    # that no QC channel reports.
    filter(!is.na(replicate), nzchar(trimws(as.character(replicate)))) %>%
    group_by(across(all_of(key))) %>%
    summarize(
      !!value_name := mean(log10_cfu, na.rm = TRUE),
      !!n_name := dplyr::n(),
      .groups = "drop"
    )
}

pair_survival <- function(dat, baseline_time, readout_time) {
  key <- c("sample", "concentration_label", "replicate")
  empty <- tibble(
    sample = factor(), concentration_label = factor(), replicate = factor(),
    time_min = factor(), baseline_log10 = numeric(), readout_log10 = numeric(),
    log10_cfu = numeric(), cfu = numeric(),
    n_tech_baseline = integer(), n_tech_readout = integer(), readout = character()
  )
  if (is.null(dat) || nrow(dat) == 0) return(empty)
  lv <- levels(droplevels(dat$time_min))
  if (!(baseline_time %in% lv) || !(readout_time %in% lv) ||
      identical(baseline_time, readout_time)) {
    return(empty)
  }

  base <- survival_side(dat, baseline_time, "baseline_log10", "n_tech_baseline")
  read <- survival_side(dat, readout_time, "readout_log10", "n_tech_readout")

  out <- inner_join(base, read, by = key, na_matches = "never") %>%
    mutate(
      log10_cfu = readout_log10 - baseline_log10,
      # cfu holds the fold change so it stays strictly positive: the raw-log
      # axis path and anything that assumes cfu > 0 keeps working.
      cfu = 10^log10_cfu,
      time_min = factor(survival_time_label(baseline_time, readout_time)),
      readout = SURVIVAL_READOUT_MARKER
    )
  if (nrow(out) == 0) return(empty)

  # Preserve the treatment order the rest of the app plots in.
  out %>%
    mutate(concentration_label = factor(concentration_label,
                                        levels = levels(droplevels(dat$concentration_label))),
           sample = factor(sample, levels = levels(droplevels(dat$sample)))) %>%
    arrange(sample, concentration_label, replicate) %>%
    select(sample, concentration_label, replicate, time_min,
           baseline_log10, readout_log10, log10_cfu, cfu,
           n_tech_baseline, n_tech_readout, readout)
}

# Everything the figure and the QC tab need to say about what pairing cost.
survival_pairing_qc <- function(dat, baseline_time, readout_time) {
  key <- c("sample", "concentration_label", "replicate")
  blank <- list(units = 0L, complete = 0L, baseline_only = 0L, readout_only = 0L,
                tech_collapsed = 0L, unlabelled = 0L, empty_cells = character(0), ok = FALSE,
                reason = "Survival needs two different timepoints that both exist in the data.")
  if (is.null(dat) || nrow(dat) == 0) return(blank)
  lv <- levels(droplevels(dat$time_min))
  if (!(baseline_time %in% lv) || !(readout_time %in% lv)) return(blank)
  if (identical(baseline_time, readout_time)) {
    blank$reason <- "Baseline and readout timepoints must be different."
    return(blank)
  }

  base <- survival_side(dat, baseline_time, "baseline_log10", "n_tech_baseline")
  read <- survival_side(dat, readout_time, "readout_log10", "n_tech_readout")
  complete <- inner_join(base, read, by = key, na_matches = "never")

  # Wells with no replicate label are excluded from pairing entirely. They are
  # not orphans -- an orphan lost its partner, these could never have had one --
  # so they get their own count rather than disappearing.
  unlabelled <- dat %>%
    filter(as.character(time_min) %in% c(baseline_time, readout_time)) %>%
    filter(is.na(replicate) | !nzchar(trimws(as.character(replicate)))) %>%
    nrow()

  # Cells that exist in the data but end up with no complete pair at all. These
  # vanish from the figure entirely, so they have to be named.
  cells <- dat %>% distinct(sample, concentration_label)
  have <- complete %>% distinct(sample, concentration_label) %>% mutate(.ok = TRUE)
  gone <- cells %>% left_join(have, by = c("sample", "concentration_label")) %>%
    filter(is.na(.ok))

  list(
    units = nrow(dplyr::full_join(base, read, by = key)),
    complete = nrow(complete),
    baseline_only = nrow(anti_join(base, read, by = key)),
    readout_only = nrow(anti_join(read, base, by = key)),
    tech_collapsed = sum(c(base$n_tech_baseline, read$n_tech_readout) - 1L),
    unlabelled = unlabelled,
    empty_cells = if (nrow(gone) == 0) character(0) else
      paste(gone$sample, "@", gone$concentration_label),
    ok = nrow(complete) > 0,
    reason = if (nrow(complete) > 0) NA_character_ else
      "No replicate has both timepoints, so no survival ratio can be formed."
  )
}

# Summary table for the survival readout. summary_cfu() would take the
# ARITHMETIC mean of the cfu column, which on this frame is a ratio -- that
# publishes a different number than the figure plots.
summary_survival <- function(surv) {
  if (nrow(surv) == 0) return(tibble())
  surv %>%
    group_by(sample, concentration_label) %>%
    summarize(
      n_pairs = dplyr::n(),
      mean_log10_ratio = mean(log10_cfu),
      sd_log10_ratio = sd(log10_cfu),
      sem_log10_ratio = sd_log10_ratio / sqrt(n_pairs),
      geometric_fold_change = 10^mean_log10_ratio,
      percent_survival = 100 * 10^mean_log10_ratio,
      median_log10_ratio = median(log10_cfu),
      .groups = "drop"
    )
}

plot_summary <- function(dat, plot_mode, y_mode, error_type, clamp_zero = TRUE) {
  # Same reason as make_cfu_plot: the survival value is a log ratio already.
  if (identical(plot_mode, "survival")) y_mode <- "log10"
  group_cols <- switch(
    plot_mode,
    combined = c("concentration_label", "sample", "time_min"),
    sample_both = c("concentration_label", "time_min"),
    sample_time = c("concentration_label"),
    survival = c("concentration_label", "sample"),
    c("concentration_label", "sample", "time_min")
  )

  # CPS-2. Both y-axis modes plot the SAME quantity on the SAME log spacing and
  # every test in this app runs on log10(CFU) -- so the summary is computed on
  # log10 in both, and `raw_log_axis` merely back-transforms the result for
  # display. Summarising on the raw scale instead (what this used to do) put the
  # bar at the ARITHMETIC mean while the caption claimed a log10 analysis: on
  # 1e6/1e7/1e8 that draws the bar at 2.35x the geometric mean the test
  # analysed, and mean - SD came out NEGATIVE and was silently clamped to
  # machine epsilon, drawing a whisker from the floor of the axis across
  # twenty-odd decades. Back-transforming a log-scale interval instead gives a
  # multiplicative interval, which is strictly positive by construction and is
  # the interval the statistics correspond to.
  on_log <- y_mode %in% c("log10", "raw_log_axis")
  back_transform <- identical(y_mode, "raw_log_axis")
  # Whether n can be quoted as independent replicates -- see CPS-1. A survival
  # frame has no bio_replicate column because pairing already reduced it to one
  # row per replicate, and there `n` counts complete pairs.
  has_bio <- "bio_replicate" %in% names(dat) && any(!is.na(dat$bio_replicate))
  has_lod <- "lod_substituted" %in% names(dat)

  out <- dat %>%
    mutate(plot_y = if (on_log) log10_cfu else cfu) %>%
    group_by(across(all_of(group_cols))) %>%
    summarize(
      n = n(),
      n_bio = if (has_bio) dplyr::n_distinct(bio_replicate[!is.na(bio_replicate)]) else NA_integer_,
      n_lod_substituted = if (has_lod) sum(lod_substituted, na.rm = TRUE) else 0L,
      mean_y = mean(plot_y, na.rm = TRUE),
      median_y = median(plot_y, na.rm = TRUE),
      sd_y = sd(plot_y, na.rm = TRUE),
      sem_y = sd_y / sqrt(n),
      q1_y = quantile(plot_y, 0.25, na.rm = TRUE, names = FALSE),
      q3_y = quantile(plot_y, 0.75, na.rm = TRUE, names = FALSE),
      min_y = min(plot_y, na.rm = TRUE),
      max_y = max(plot_y, na.rm = TRUE),
      .groups = "drop"
    ) %>%
    # error_type is a single string, not a column, so this is an if/else and not
    # a case_when -- dplyr 1.2 deprecated scalar-LHS case_when for exactly this.
    mutate(
      err_y = if (error_type == "SEM") sem_y
              else if (error_type == "95% CI") qt(0.975, pmax(n - 1, 1)) * sem_y
              else sd_y,
      ymin = if (error_type == "IQR") q1_y
             else if (error_type == "Range (min-max)") min_y
             else mean_y - err_y,
      ymax = if (error_type == "IQR") q3_y
             else if (error_type == "Range (min-max)") max_y
             else mean_y + err_y
    )

  if (back_transform) {
    # 10^ of a log-scale summary: the centre is the geometric mean and the
    # interval is multiplicative (centre x/÷ 10^err). Every value is > 0, so
    # nothing needs clamping and nothing is silently moved.
    out <- out %>%
      mutate(
        across(c(mean_y, median_y, q1_y, q3_y, min_y, max_y, ymin, ymax), ~ 10^.x),
        # Kept in log10 units, which is the only scale on which they are
        # defined; the multiplicative equivalent is the factor below.
        err_factor = 10^err_y,
        summary_scale = "log10, back-transformed",
        centre_statistic = "geometric mean"
      )
  } else {
    out <- out %>%
      mutate(
        # A log10 CFU count cannot go below 0, so clamping the lower whisker
        # there is right for absolute counts. A log10 SURVIVAL RATIO is signed
        # -- 0 is "no change", not a floor -- and clamping it would draw a group
        # that lost a log as though its error bar reached no-change. Hence
        # clamp_zero.
        ymin = if (isTRUE(clamp_zero)) pmax(ymin, 0) else ymin,
        err_factor = NA_real_,
        summary_scale = if (on_log) "log10" else "raw",
        centre_statistic = if (on_log) "mean of log10" else "arithmetic mean"
      )
  }
  out
}

# ---------------------------------------------------------------------------
# What a bar and its error bar summarise
# ---------------------------------------------------------------------------
# The tests have used one value per biological replicate since 0.2.0, but the
# bars, the error bars and the Summary tab still counted plates, beside a
# caption that quotes n in biological replicates. Three cultures plated four
# times each drew a 95% CI of half-width 0.10 log10 where three cultures give
# 0.44. Both summaries now start from the frame the tests start from.
#
# Returned untouched when there is nothing to average (one row per replicate, no
# replicate column, or a survival frame, which is already one row per pair), so
# those figures and tables keep every last digit.
summary_units <- function(dat) {
  if (!has_biological_replicates(dat) || is_survival_frame(dat)) return(dat)
  cell <- paste(dat$sample, dat$concentration_label, dat$time_min, dat$bio_replicate, sep = "\r")
  if (!anyNA(dat$bio_replicate) && !any(duplicated(cell))) return(dat)
  aggregate_biological_replicates(dat)
}

# Wells behind each summary row: how many were averaged, and how many of those
# sat at the limit of detection (the aggregated frame can only count cultures).
well_counts <- function(dat, by) {
  if (!"lod_substituted" %in% names(dat)) dat$lod_substituted <- FALSE
  dat %>%
    filter(!is.na(bio_replicate)) %>%
    group_by(across(all_of(by))) %>%
    summarize(n_wells = dplyr::n(), n_lod_wells = sum(lod_substituted, na.rm = TRUE), .groups = "drop")
}

# plot_summary() at the unit of replication, plus n_wells when plates were
# averaged, so the caption can still say how many measurements went in.
figure_summary <- function(dat, plot_mode, y_mode, error_type, clamp_zero = TRUE) {
  units <- summary_units(dat)
  out <- plot_summary(units, plot_mode, y_mode, error_type, clamp_zero = clamp_zero)
  if (identical(units, dat)) return(out)
  by <- intersect(c("concentration_label", "sample", "time_min"), names(out))
  out %>%
    left_join(well_counts(dat, by), by = by) %>%
    mutate(n_lod_substituted = n_lod_wells) %>%
    select(-n_lod_wells)
}

# The Summary tab and summary.csv, at the same unit as the figure.
table_summary <- function(dat) {
  if (is_survival_frame(dat)) return(summary_survival(dat))
  units <- summary_units(dat)
  out <- summary_cfu(units)
  if (identical(units, dat)) return(out)
  by <- c("sample", "concentration_label", "time_min")
  out %>%
    left_join(well_counts(dat, by), by = by) %>%
    mutate(n_lod_substituted = n_lod_wells) %>%
    select(-n_lod_wells) %>%
    rename(n_technical_measurements = n_wells) %>%
    relocate(n_technical_measurements, .after = n_biological_replicates)
}

# Where a click falls within the area of ALL panels, 0-1 from the left and from
# the bottom, which is what legend.position.inside means. A plot click reports
# the clicked panel only, so in a figure of three timepoints a click in the last
# panel used to put the legend in the middle one. Facets are one row of equal
# panels `gap` pixels apart; `panel` is which one was clicked. NULL if the click
# carries no geometry.
click_in_panels <- function(click, panel = 1, n_panels = 1, gap = 0) {
  rng <- click$range; at <- click$coords_img
  if (is.null(rng) || is.null(at)) return(NULL)
  w <- rng$right - rng$left; h <- rng$bottom - rng$top
  if (!is.finite(w) || !is.finite(h) || w <= 0 || h <= 0) return(NULL)
  left <- rng$left - (panel - 1) * (w + gap)
  clamp <- function(v) max(0, min(1, v))
  list(x = clamp((at$x - left) / (n_panels * w + (n_panels - 1) * gap)),
       y = clamp((rng$bottom - at$y) / h))
}

# Stable identity for one statistic label, so a nudge the user applies by
# dragging survives a re-render, a filter change and a preset round-trip.
annotation_key <- function(ann) {
  paste(
    as.character(ann$contrast %||% ""),
    as.character(ann$x %||% ""),
    as.character(ann$time_min %||% ""),
    as.character(ann$sample %||% ""),
    sep = "|"
  )
}

# Apply the user's canvas nudges. Offsets are stored in axis units (x in
# discrete-position units, y in whatever the y axis is showing), which is what
# a plot click reports, so a nudge stays put when the figure is resized.
apply_annotation_offsets <- function(ann, offsets) {
  if (nrow(ann) == 0 || length(offsets) == 0) return(ann)
  keys <- annotation_key(ann)
  dx <- vapply(keys, function(k) offsets[[k]]$dx %||% 0, numeric(1))
  dy <- vapply(keys, function(k) offsets[[k]]$dy %||% 0, numeric(1))
  ann$x_pos <- as.numeric(ann$x_pos) + dx
  ann$y <- ann$y + dy
  ann
}

# The plot_mode -> default comparison map lives here so make_cfu_plot's caption
# and the server's active_comparison() cannot disagree about which test ran.
resolve_auto_comparison <- function(plot_mode) {
  switch(
    plot_mode %||% "combined",
    combined = "sample",
    sample_both = "time",
    sample_time = "concentration_vs_control",
    survival = "survival_vs_zero",
    "sample"
  )
}

annotation_data <- function(stats, sumdat, comparison, plot_mode, label_kind, show_ns, y_mode,
                            dodge_width = 0.78) {
  if (nrow(stats) == 0) return(tibble())
  if (!all(c("label_stars", "label_q", "p.value") %in% names(stats))) return(tibble())

  # With 3+ samples or timepoints, several pairwise rows share one x position.
  # Stacked star labels are unreadable and ambiguous about which pair they
  # belong to, so the plot annotates only the first pair; the full pairwise
  # table lives in the Statistics tab and the caption says so. The q-values are
  # unchanged by this filter -- the correction ran over the complete table.
  if ("pair_rank" %in% names(stats)) {
    stats <- stats %>% filter(pair_rank == 1)
  }
  if (nrow(stats) == 0) return(tibble())

  label_col <- if (identical(label_kind %||% "stars", "q")) "label_q" else "label_stars"
  stats <- stats %>%
    mutate(label = .data[[label_col]])

  if (!isTRUE(show_ns)) {
    stats <- stats %>% filter(!is.na(label), label != "ns")
  }
  # A cell where no test could run (one pair, or zero spread) has no label at
  # all. Dropping it here rather than letting ggplot discard an NA keeps the
  # "Removed rows" warning off the console; the n row under the axis and the
  # Figure QA pairing check are what tell the reader those cells exist.
  stats <- stats %>% filter(!is.na(label))

  if (nrow(stats) == 0) return(tibble())

  # On a raw log axis the pad is proportional -- but 0.25 * max(ymax) goes
  # NEGATIVE when every group sits below the reference, which on a survival
  # figure means every dose killed. That would push the labels underneath the
  # data. Floor it on the span instead.
  pad <- if (y_mode == "raw_log_axis") {
    # The original proportional pad, unchanged whenever it is usable. It is only
    # replaced when max(ymax) is non-finite (every group single-replicate) or
    # non-positive (every group below the reference on a survival figure), where
    # 0.25 * top would be zero or negative and push labels under the data.
    top <- suppressWarnings(max(sumdat$ymax, na.rm = TRUE))
    if (is.finite(top) && top > 0) {
      0.25 * top
    } else {
      v <- c(sumdat$ymin, sumdat$ymax, sumdat$mean_y)
      v <- v[is.finite(v)]
      span <- if (length(v) > 1) diff(range(v)) else 0
      max(0.08 * span, .Machine$double.eps)
    }
  } else {
    0.45
  }

  # A group with a single replicate has no interval, so ymax is NA and
  # max(na.rm = TRUE) returns -Inf. Fall back to the mean so the label still
  # lands on the data instead of at negative infinity.
  safe_top <- function(ymax, mean_y) {
    # Prefer the interval tops, exactly as the original max(ymax, na.rm = TRUE)
    # did. Only when EVERY ymax in the group is non-finite (which made the old
    # code return -Inf) does the mean stand in. Widening this to always consider
    # mean_y lifts valid labels off their own bars whenever a sibling group has
    # a single replicate.
    v <- ymax[is.finite(ymax)]
    if (length(v) > 0) return(max(v))
    v <- mean_y[is.finite(mean_y)]
    if (length(v) > 0) max(v) else NA_real_
  }

  # What separates the bars at one x position: the sample, or in the one-sample
  # figure the timepoint. ggplot shares the dodge width among the bars PRESENT at
  # that position in that facet, so a cell with no data moves its neighbours.
  dodge_var <- switch(plot_mode, combined = "sample", survival = "sample", sample_both = "time_min", NULL)
  if (!is.null(dodge_var) && !dodge_var %in% names(sumdat)) dodge_var <- NULL
  facet_var <- if (identical(plot_mode, "combined") && "time_min" %in% names(sumdat)) "time_min" else NULL
  bars <- sumdat %>%
    mutate(bar_top = {
      # An interval top per bar, or the mean of a bar that has no interval.
      ifelse(is.finite(ymax), ymax, mean_y)
    }) %>%
    group_by(across(all_of(c("concentration_label", facet_var)))) %>%
    mutate(
      bar_slot = if (is.null(dodge_var)) 1L else rank(as.integer(.data[[dodge_var]]), ties.method = "first"),
      bar_offset = if (is.null(dodge_var)) 0 else (bar_slot - (dplyr::n() + 1) / 2) * (dodge_width / dplyr::n())
    ) %>%
    ungroup()

  # One label over one bar: its x is the bar's own dodged centre, its y the top
  # of that bar, and its facet the bar's facet. `over` names, per statistic, the
  # treatment, sample and timepoint of the bar. A column the statistics do not
  # carry (emmeans drops a factor with one level) is matched only when the
  # figure has a single level of it. A label with no bar to sit on is dropped.
  place_over_bars <- function(stats, over) {
    pick <- vapply(seq_len(nrow(stats)), function(i) {
      hit <- rep(TRUE, nrow(bars))
      for (v in intersect(names(over), names(bars))) {
        want <- as.character(over[[v]][i])
        if (!is.na(want)) hit <- hit & as.character(bars[[v]]) == want
        else if (n_distinct(bars[[v]]) > 1) return(NA_integer_)
      }
      if (sum(hit) == 1) which(hit) else NA_integer_
    }, integer(1))
    stats <- stats[!is.na(pick), , drop = FALSE]
    pick <- pick[!is.na(pick)]
    if (nrow(stats) == 0) return(tibble())
    stats$concentration_label <- bars$concentration_label[pick]
    stats$y <- bars$bar_top[pick] + pad
    stats$x <- stats$concentration_label
    stats$dodge_offset <- bars$bar_offset[pick]
    if (!is.null(facet_var)) stats$time_min <- as.character(bars$time_min[pick])
    stats
  }
  # A statistic's own column, or NA for every row where it has none.
  own <- function(v) if (v %in% names(stats)) as.character(stats[[v]]) else rep(NA_character_, nrow(stats))

  if (comparison == "survival_vs_zero") {
    out <- place_over_bars(stats, list(concentration_label = own("concentration_label"), sample = own("sample")))
  } else if (comparison == "sample") {
    # Between two bars, so centred over the group. A survival summary is
    # collapsed over time, so it has no time_min column to group by. Key on
    # whatever both frames actually carry.
    grp <- intersect(c("concentration_label", "time_min"),
                     intersect(names(sumdat), names(stats)))
    if (!"concentration_label" %in% names(stats)) {
      # emmeans drops a treatment with one level; the figure still has it.
      only <- unique(as.character(sumdat$concentration_label))
      if (length(only) != 1) return(tibble())
      stats$concentration_label <- factor(only, levels = levels(sumdat$concentration_label))
      grp <- c("concentration_label", grp)
    }
    if (length(grp) == 0) return(tibble())
    yref <- sumdat %>%
      group_by(across(all_of(grp))) %>%
      summarize(y = safe_top(ymax, mean_y) + pad, .groups = "drop")
    out <- stats %>% left_join(yref, by = grp) %>%
      mutate(x = concentration_label)
  } else if (comparison == "time" && identical(plot_mode, "combined")) {
    # The two timepoints are in two facets, so there is no "between" to centre
    # on: the label sits over the sample's own bar at the later timepoint, and
    # the caption says what that bar is compared with.
    out <- place_over_bars(stats, list(concentration_label = own("concentration_label"),
                                       sample = own("sample"), time_min = own("denominator")))
  } else if (comparison == "time") {
    if (!"concentration_label" %in% names(stats)) {
      only <- unique(as.character(sumdat$concentration_label))
      if (length(only) != 1) return(tibble())
      stats$concentration_label <- factor(only, levels = levels(sumdat$concentration_label))
    }
    yref <- sumdat %>%
      group_by(concentration_label) %>%
      summarize(y = safe_top(ymax, mean_y) + pad, .groups = "drop")
    out <- stats %>% left_join(yref, by = "concentration_label") %>%
      mutate(x = concentration_label)
  } else if (comparison == "concentration_vs_control") {
    out <- place_over_bars(stats, list(
      concentration_label = if ("numerator" %in% names(stats)) own("numerator") else sub(" - .*", "", own("contrast")),
      sample = own("sample"), time_min = own("time_min")))
  } else {
    return(tibble())
  }
  if (nrow(out) == 0) return(tibble())

  # A numeric copy of the discrete x position. geom_text can be nudged
  # continuously along it, which a factor level cannot be, and it is what the
  # canvas drag writes its offsets into.
  x_levels <- levels(sumdat$concentration_label)
  out %>% mutate(
    x_pos = match(as.character(x), x_levels) + (if ("dodge_offset" %in% names(out)) dodge_offset else 0)
  ) %>%
    # A label with nowhere to go must not reach the figure, where one missing
    # position would open a panel headed NA.
    filter(is.finite(x_pos), is.finite(y))
}

plot_group_cols <- function(plot_mode) {
  switch(
    plot_mode,
    combined = c("time_min", "concentration_label", "sample"),
    sample_both = c("concentration_label", "time_min"),
    sample_time = c("concentration_label"),
    survival = c("concentration_label", "sample"),
    c("time_min", "concentration_label", "sample")
  )
}

reveal_data <- function(dat, sumdat, plot_mode) {
  group_cols <- plot_group_cols(plot_mode)
  groups <- sumdat %>%
    distinct(across(all_of(group_cols))) %>%
    arrange(across(all_of(group_cols))) %>%
    mutate(reveal_order = row_number())

  list(
    groups = groups,
    sumdat = sumdat %>% left_join(groups, by = group_cols),
    dat = dat %>% inner_join(groups, by = group_cols)
  )
}

expand_reveal <- function(x, total_steps) {
  bind_rows(lapply(seq_len(total_steps), function(step) {
    x %>%
      filter(reveal_order <= step) %>%
      mutate(frame = step)
  }))
}

# Identity of a single drawn bar/point, used for per-bar colouring. This is the
# fill variable crossed with the x variable, which is exactly what separates two
# bars inside a panel. Time is a facet in "combined", not a bar, so the same
# sample x treatment bar keeps its colour across both facets.
bar_key_columns <- function(plot_mode) {
  switch(
    plot_mode,
    combined    = c("sample", "concentration_label"),
    sample_both = c("time_min", "concentration_label"),
    sample_time = "concentration_label",
    survival    = c("sample", "concentration_label"),
    c("sample", "concentration_label")
  )
}

bar_keys <- function(dat, plot_mode) {
  cols <- bar_key_columns(plot_mode)
  cols <- cols[cols %in% names(dat)]
  if (length(cols) == 0) return(character(0))
  # A role the file has no column for is one empty label; leave it out of the
  # key rather than naming every bar " · 0".
  labelled <- cols[!vapply(cols, function(cc) is_blank_factor(dat[[cc]]), logical(1))]
  if (length(labelled) == 0) return(rep("All bars", nrow(dat)))
  cols <- labelled
  parts <- lapply(cols, function(cc) as.character(dat[[cc]]))
  do.call(paste, c(parts, list(sep = " · ")))
}

# A name as part of an input id. make.names keeps the id valid for any label
# the user's CSV happens to contain, but it is not one to one: "MG1655+",
# "MG1655-" and "MG1655 " all become "MG1655.", so the +/- strains shared one
# picker. When make.names had to change the name, its bytes are appended.
input_id_name <- function(name) {
  name <- as.character(name)
  safe <- make.names(name)
  bytes <- vapply(name, function(n) paste(charToRaw(enc2utf8(n)), collapse = ""), character(1), USE.NAMES = FALSE)
  ifelse(safe == name, safe, paste0(safe, "_x", bytes))
}

# Input id for one bar's colour picker.
bar_color_input_id <- function(key) paste0("barcol_", input_id_name(key))

# Input ids of the per-name sample and timepoint colour pickers.
sample_colour_input_id <- function(name) paste0("samplecol_", input_id_name(name))
time_colour_input_id <- function(name) paste0("timecol_", input_id_name(name))
colour_input_id <- function(kind, name) {
  if (identical(kind, "times")) time_colour_input_id(name) else sample_colour_input_id(name)
}

# ---------------------------------------------------------------------------
# The figure's colour mapping
# ---------------------------------------------------------------------------
# THE one place a figure's groups get their colours. make_cfu_plot() hands
# `values` straight to scale_fill_manual(), and the legend key and its text
# starter are read off the same object, so the figure, the key and the words
# cannot disagree. Returns:
#   variable  the column the fill is mapped to (sample, time_min, bar_key, or
#             key_group, a constant column for the one-colour figure)
#   values    named fill vector, exactly as passed to the scale
#   entries   one row per group the figure actually draws, in legend order:
#             name, fill, outline, glyph ("bar" or "point"), shape (pch)
#   per_bar   TRUE when bars are coloured one by one
# Sample and timepoint colours come from the colour registry BY NAME
# (sample_palette / time_palette: name -> hex). The app passes its registry;
# the exported script carries the same maps in settings. A level the registry
# does not name gets the next unused default rather than failing.
figure_key_mapping <- function(dat, sumdat, plot_mode, input, bar_palette = NULL,
                               sample_palette = NULL, time_palette = NULL) {
  bar_palette <- bar_palette %||% input$bar_palette
  sample_palette <- sample_palette %||% input$sample_palette
  time_palette <- time_palette %||% input$time_palette
  per_bar <- identical(input$bar_color_mode %||% "group", "manual") && length(bar_palette) > 0
  if (per_bar) {
    present <- unique(bar_keys(sumdat, plot_mode))
    # Any bar the palette does not name falls back to a neutral grey rather than
    # to NA, which ggplot would drop from the plot entirely.
    values <- setNames(rep("#BBBBBB", length(present)), present)
    known <- intersect(present, names(bar_palette))
    values[known] <- unlist(bar_palette[known])
    variable <- "bar_key"
  } else if (identical(plot_mode, "survival")) {
    values <- registry_colours(sample_palette, levels(droplevels(sumdat$sample)), "samples")
    variable <- "sample"
  } else if (identical(plot_mode, "combined")) {
    values <- registry_colours(sample_palette, levels(dat$sample), "samples")
    variable <- "sample"
  } else if (identical(plot_mode, "sample_both") && !is_blank_factor(dat$time_min)) {
    values <- registry_colours(time_palette, levels(dat$time_min), "times")
    variable <- "time_min"
  } else {
    # One sample at one timepoint (or a file with no time column, where there
    # are no timepoints to colour by): one colour. Its name is the sample shown.
    nm <- if ("sample" %in% names(dat)) unique(as.character(dat$sample)) else character(0)
    nm <- if (length(nm) == 1 && !is.na(nm)) nm else "All bars"
    values <- setNames(input$single_color %||% "grey35", nm)
    variable <- "key_group"
  }

  # Per-bar keys were computed from the summary just above, so every one of
  # them is drawn. (Looking them up as a column found none -- the bar_key
  # column is added later, by the figure -- and left the text starter empty.)
  drawn <- if (variable %in% c("key_group", "bar_key")) names(values) else {
    unique(c(as.character(sumdat[[variable]] %||% character(0)),
             as.character(dat[[variable]] %||% character(0))))
  }
  shown <- names(values)[names(values) %in% drawn]
  draw_bars <- identical(input$chart_geom %||% "bar", "bar")
  entries <- data.frame(
    name = shown,
    fill = unname(as.character(values[shown])),
    outline = rep(input$bar_outline_color %||% "grey20", length(shown)),
    glyph = rep(if (draw_bars) "bar" else "point", length(shown)),
    shape = rep(if (draw_bars) NA_integer_ else 21L, length(shown)),
    replicates = rep(isTRUE(input$show_points), length(shown)),
    # Bars use the bar outline width; mean and replicate circles a fixed stroke.
    outline_width = rep(if (draw_bars) (input$bar_outline_width %||% 0.25) else 0.45, length(shown)),
    stringsAsFactors = FALSE
  )
  list(variable = variable, values = values, entries = entries, per_bar = per_bar)
}

make_cfu_plot <- function(dat, sumdat, ann, plot_mode, y_mode, error_type, input, bar_palette = NULL,
                          key_on_figure = NULL, sample_palette = NULL, time_palette = NULL,
                          stats_run = NULL) {
  # Style settings, defaulted individually. The app always supplies these from
  # its UI, but the exported script hands over a plain list a user may edit by
  # hand, and a missing numeric reaches theme_classic(base_size = NULL) and
  # fails with a message naming neither the setting nor the caller.
  # Read one at a time rather than via as.list(input): converting the whole
  # reactivevalues object would make the figure depend on EVERY input and
  # re-render on unrelated changes.
  font_size <- input$font_size %||% 11
  title_size <- input$title_size %||% 14
  subtitle_size <- input$subtitle_size %||% 10
  stat_size <- input$stat_size %||% 3
  x_angle <- input$x_angle %||% 35
  bar_width <- input$bar_width %||% 0.68
  dodge_width <- input$dodge_width %||% 0.78
  point_size <- input$point_size %||% 1.8
  point_alpha <- input$point_alpha %||% 0.9
  jitter_width <- input$jitter_width %||% 0.08
  axis_line_width <- input$axis_line_width %||% 0.6
  box_line_width <- input$box_line_width %||% 0.6
  y_tick_length <- input$y_tick_length %||% 4
  # One family for every piece of text the figure draws: themes, titles, axis
  # text, statistic and n labels. A font this machine lacks falls back to sans.
  font_fam <- resolve_font_family(font_family_request(input$font_family, input$font_family_custom))$family

  is_survival <- identical(plot_mode, "survival")
  # Roles the file has no column for arrive as one empty label. With no time
  # column there is nothing to facet by or to colour by, so the figure draws no
  # strip and no timepoint legend; with no treatment column the x axis has one
  # unlabelled position and the default "Treatment" title would name a thing
  # the file does not have.
  no_time <- is_blank_factor(dat$time_min)
  no_treatment <- is_blank_factor(sumdat$concentration_label)
  x_title <- input$x_label
  if (no_treatment && identical(trimws(x_title %||% ""), "Treatment")) x_title <- NULL
  # The plotted quantity is already a log10 ratio. Sending it through the
  # raw-CFU log axis would log it a second time: the reference line collapses to
  # -Inf, and every replicate that lost ground becomes log10 of a negative
  # number and is silently dropped. Surface scale choice lives in surv_scale.
  if (is_survival) y_mode <- "log10"

  # CFU/mL, CFU/plate and CFU/OD are different quantities; let the axis say which.
  y_quantity <- trimws(input$y_label %||% "")
  if (!nzchar(y_quantity)) y_quantity <- "CFU/mL"
  y_lab <- if (is_survival) {
    survival_axis_label(input$surv_scale, input$surv_baseline %||% "baseline",
                        input$surv_readout %||% "readout")
  } else if (y_mode == "log10") {
    bquote(log[10] ~ .(y_quantity))
  } else {
    y_quantity
  }
  y_min <- axis_limit(input$y_min)
  y_max <- axis_limit(input$y_max)
  if (y_mode == "raw_log_axis" && !is.na(y_min) && y_min <= 0) {
    y_min <- NA_real_
  }
  if (y_mode == "raw_log_axis" && !is.na(y_max) && y_max <= 0) {
    y_max <- NA_real_
  }
  has_y_limits <- !is.na(y_min) || !is.na(y_max)
  coord_limits <- c(y_min, y_max)
  subtitle_text <- if (isTRUE(input$show_subtitle)) input$plot_subtitle else NULL
  if (identical(input$comparison, "none") && isTRUE(input$hide_subtitle_no_stats)) {
    subtitle_text <- NULL
  }
  # What ran (effective_statistics). An exported script carries it in settings;
  # without it the caption falls back on the settings the user chose.
  stats_run <- stats_run %||% input$stats_run
  # The Publication preset's default is the same sentence without "ns".
  no_ns <- sub("ns, ", "", DEFAULT_SUBTITLE, fixed = TRUE)
  if (!is.null(stats_run) && isTRUE(subtitle_text %in% c(DEFAULT_SUBTITLE, no_ns))) {
    marked <- !identical(input$comparison %||% "auto", "concentration_all")
    without_ns <- identical(subtitle_text, no_ns)
    subtitle_text <- default_subtitle_for(stats_run, marks_shown = marked)
    if (without_ns && !is.null(subtitle_text)) subtitle_text <- sub("ns, ", "", subtitle_text, fixed = TRUE)
  }
  plot_theme <- input$plot_theme %||% "classic"
  axis_col <- input$axis_color %||% "grey15"
  grid_col <- input$grid_color %||% "grey87"
  bar_outline_col <- input$bar_outline_color %||% "grey20"
  bar_outline_lwd <- input$bar_outline_width %||% 0.25
  errorbar_lwd <- input$errorbar_width %||% 0.55
  stat_col <- input$stat_color %||% "grey15"
  variation_display <- input$variation_display %||% "errorbar"
  chart_geom <- input$chart_geom %||% "bar"
  draw_bars <- identical(chart_geom, "bar")

  # Per-bar colours. The server resolves them from the dynamic pickers; the
  # exported script carries them in settings. Either way they arrive as a named
  # character vector keyed by bar_keys().
  # Every fill colour on the figure comes from this one object; the legend key
  # and its text starter are read off the same object (figure_key_mapping).
  key_map <- figure_key_mapping(dat, sumdat, plot_mode, input, bar_palette,
                                sample_palette = sample_palette, time_palette = time_palette)
  fill_values <- key_map$values
  per_bar_color <- key_map$per_bar
  if (per_bar_color) {
    key_levels <- names(fill_values)
    sumdat$bar_key <- factor(bar_keys(sumdat, plot_mode), levels = key_levels)
    dat$bar_key <- factor(bar_keys(dat, plot_mode), levels = key_levels)
  }
  # The one-colour figure has no grouping column, so give it a constant one: the
  # bars look exactly as before, and the key has an entry to draw.
  if (identical(key_map$variable, "key_group")) {
    sumdat$key_group <- factor(rep(names(fill_values), nrow(sumdat)), levels = names(fill_values))
    dat$key_group <- factor(rep(names(fill_values), nrow(dat)), levels = names(fill_values))
  }
  # "Place key on figure": the figure's own fill legend IS the key -- drawn by
  # ggplot from the same layers, so the embedded key and the standalone one
  # (legend_key_grob) are the same grob. Off, the figure keeps its usual
  # legend: one per group, none for per-bar or one-colour figures.
  key_on_figure <- isTRUE(key_on_figure %||% input$legend_key_on_figure)
  fill_guide <- if (key_on_figure) "legend" else if (per_bar_color || identical(key_map$variable, "key_group")) "none" else "legend"

  # When every group has the same n, one phrase in the caption says it better
  # than a label under every bar. Per-bar labels are only worth their clutter
  # when n actually varies -- which, after the CFU<=0 filter, it often does.
  # CPS-1: the caption quotes the unit the STATISTICS count. When technical
  # plates were collapsed, n_bio is smaller than the row count and n_bio is the
  # honest number; when no biological replicate column was identified, the
  # caption has to say that the wells are technical and n is not a replicate n.
  bio_ns <- if ("n_bio" %in% names(sumdat)) sumdat$n_bio else rep(NA_integer_, nrow(sumdat))
  have_bio <- length(bio_ns) > 0 && any(!is.na(bio_ns))
  group_ns <- if (have_bio) bio_ns[is.finite(bio_ns)] else sumdat$n[is.finite(sumdat$n)]
  # n_wells is there when plates were averaged into replicates for the bars; a
  # summary taken straight from the plates counts them in n.
  wells <- if ("n_wells" %in% names(sumdat)) sumdat$n_wells else sumdat$n
  wells_per_group <- wells[is.finite(wells)]
  n_is_constant <- length(group_ns) > 0 && length(unique(group_ns)) == 1
  # The n row under the axis must show the same unit the caption quotes.
  sumdat$n_label <- if (have_bio) sumdat$n_bio else sumdat$n
  draw_n_labels <- isTRUE(input$show_n_labels) && length(group_ns) > 0 && !n_is_constant
  # The n row stands in the space kept above the axis title. A figure with no axis
  # title keeps that space with an empty one, or the row prints over the caption.
  if (draw_n_labels && is.null(x_title) && !identical(input$bar_orientation, "horizontal")) x_title <- ""

  # The n row is drawn outside the panel, so it has to be placed past whatever
  # vertical space the tick labels take -- which grows with the label angle.
  base_pt <- font_size %||% 11
  n_label_pt <- max(5, base_pt * 0.82)
  # A fixed seed makes the jittered replicate points land in the same place on
  # every render, which is what lets the exported script reproduce the figure.
  jitter_seed <- suppressWarnings(as.integer(input$jitter_seed %||% 1))
  if (length(jitter_seed) != 1 || is.na(jitter_seed)) jitter_seed <- 1L
  x_angle_rad <- (x_angle %||% 0) * pi / 180
  max_x_chars <- suppressWarnings(max(nchar(as.character(unique(sumdat$concentration_label))), 1, na.rm = TRUE))
  tick_extent_pt <- base_pt * (cos(x_angle_rad) + max_x_chars * 0.55 * sin(x_angle_rad))
  n_row_offset_pt <- 5 + tick_extent_pt + 4
  # On a survival figure n counts PAIRS, not wells: a well whose partner was
  # lost contributes nothing, so calling these "replicates" would overstate it.
  n_unit <- if (is_survival) "complete pairs"
            else if (have_bio) "biological replicates"
            else "technical replicates only - no biological replicate column was identified, so this n is not a replicate n"
  n_caption <- if (length(group_ns) == 0) {
    ""
  } else if (n_is_constant) {
    paste0("n = ", group_ns[1], " ", n_unit, " per group")
  } else if (draw_n_labels) {
    paste0("n = ", min(group_ns), "-", max(group_ns), " ", n_unit, " per group (n row under the axis)")
  } else {
    paste0("n = ", min(group_ns), "-", max(group_ns), " ", n_unit, " per group")
  }
  # Say how many plates went into each of those replicates, when it is more
  # than one -- otherwise a reader counting points on the figure and the n in
  # the caption gets two different numbers with no explanation.
  if (have_bio && length(wells_per_group) == length(group_ns) &&
      length(wells_per_group) > 0 && any(wells_per_group > group_ns)) {
    n_caption <- paste0(
      n_caption, " (",
      if (length(unique(wells_per_group)) == 1) wells_per_group[1]
      else paste0(min(wells_per_group), "-", max(wells_per_group)),
      " technical measurements, averaged on the log10 scale ",
      if ("n_wells" %in% names(sumdat)) "for the bars, the error bars and the tests" else "before testing",
      if ("n_wells" %in% names(sumdat) && isTRUE(input$show_points)) "; each point is one measurement",
      ")"
    )
  }
  # A well that does not name its biological replicate is in no bar, no error
  # bar and no test, but it is still drawn as a point.
  n_unlabelled <- if (have_bio && "n_wells" %in% names(sumdat) && "bio_replicate" %in% names(dat)) {
    sum(is.na(dat$bio_replicate) | !nzchar(dat$bio_replicate))
  } else 0
  if (n_unlabelled > 0) {
    n_caption <- paste0(n_caption, "; ", n_unlabelled,
                        " measurement(s) with no biological replicate label are in no bar, error bar or test",
                        if (isTRUE(input$show_points)) ", only among the points")
  }

  # Auto methods caption: names error-bar type, replicate n, and (when stats are
  # shown) the test + multiple-comparison correction. Disable via the sidebar.
  caption_text <- NULL
  if (isTRUE(input$show_method_caption %||% TRUE)) {
    survival_caption <- if (is_survival) {
      paste0("survival is ", input$surv_readout %||% "readout", " relative to ",
             input$surv_baseline %||% "baseline",
             ", paired within each replicate; the reference line is no change")
    } else NULL
    # CPS-3: a censored well changes what the bar means, so the figure says so.
    lod_caption <- if ("lod_substituted" %in% names(dat) &&
                       any(dat$lod_substituted, na.rm = TRUE)) {
      paste0(sum(dat$lod_substituted, na.rm = TRUE),
             " well(s) were at or below the limit of detection and were ",
             if (identical(input$lod_rule, "half")) "set to half of it" else "censored at it")
    } else NULL
    caption_parts <- c(error_type_caption(error_type, variation_display, y_mode, is_survival),
                       survival_caption, n_caption, lod_caption)
    resolved_cmp <- input$comparison %||% "auto"
    if (identical(resolved_cmp, "auto")) resolved_cmp <- resolve_auto_comparison(plot_mode)
    # A survival test outside survival mode, or a timepoint test inside it, is
    # refused by current_stats() -- so no test ran and the caption must not
    # claim one. The caption and the Statistics tab have to tell one story.
    # Nor can a test between timepoints or treatments have run on a file that
    # has no time or no treatment column.
    stats_ran <- !identical(input$comparison %||% "auto", "none") &&
      !(identical(resolved_cmp, "survival_vs_zero") && !is_survival) &&
      !(identical(resolved_cmp, "time") && is_survival) &&
      !(identical(resolved_cmp, "time") && no_time) &&
      !(resolved_cmp %in% c("concentration_vs_control", "concentration_all") && no_treatment)
    if (stats_ran && !is.null(stats_run) && !isTRUE(stats_run$ran)) {
      stats_ran <- FALSE
      caption_parts <- c(caption_parts, if (is.null(stats_run$note)) "no statistical test could be run on these groups"
                                        else paste0("no statistical test was run: ", stats_run$note))
    }
    if (stats_ran) {
      ran_method <- stats_run$stats_method %||% input$stats_method
      ran_adjust <- stats_run$p_adjust %||% input$p_adjust
      # A paired between-construct test rests on a claim the data cannot prove,
      # so the figure has to state that the claim was made.
      # The rank tests ignore the claim and stay unpaired.
      if (is_survival && isTRUE(input$surv_match_replicates) &&
          !isTRUE(ran_method %in% c("wilcoxon", "dunn")) &&
          !identical(resolved_cmp, "survival_vs_zero")) {
        caption_parts <- c(caption_parts,
          "replicates treated as matched across groups, so the comparison is paired")
      }
      caption_parts <- c(caption_parts, if (identical(resolved_cmp, "survival_vs_zero") && is_survival) {
        paste0("one-sample t-test of the log10 survival ratio against no change; ",
               sub("^.*; ", "", stats_caption(ran_method, ran_adjust)))
      } else if (is_survival && !is.null(stats_run)) {
        sub("on log10(CFU)", "on the log10 survival ratio", stats_caption(ran_method, ran_adjust), fixed = TRUE)
      } else {
        stats_caption(ran_method, ran_adjust)
      }, stats_run$note)
      # When more pairs were tested than the plot can annotate, the figure must
      # say which pair its stars refer to.
      if (identical(resolved_cmp, "sample") && nlevels(droplevels(dat$sample)) > 2) {
        lv <- levels(droplevels(dat$sample))
        caption_parts <- c(caption_parts, paste0(
          "plot annotates ", lv[1], " vs ", lv[2], " only; all sample pairs are in the Statistics tab"))
      }
      if (identical(resolved_cmp, "concentration_all")) {
        caption_parts <- c(caption_parts,
          "no treatment pair is marked on the plot; every pair is in the Statistics tab")
      }
      if (identical(resolved_cmp, "time") && identical(plot_mode, "combined")) {
        lv <- levels(droplevels(dat$time_min))
        if (length(lv) >= 2) caption_parts <- c(caption_parts, paste0(
          "each label sits over the ", lv[2], " bar and compares it with the same sample and treatment at ", lv[1]))
      }
      if (identical(resolved_cmp, "time") && nlevels(droplevels(dat$time_min)) > 2) {
        lv <- levels(droplevels(dat$time_min))
        caption_parts <- c(caption_parts, paste0(
          "plot annotates ", lv[1], " vs ", lv[2], " only; all timepoint pairs are in the Statistics tab"))
      }
    }
    caption_parts <- caption_parts[nzchar(caption_parts %||% "")]
    if (length(caption_parts) > 0) {
      caption_text <- paste(caption_parts, collapse = "; ")
      substr(caption_text, 1, 1) <- toupper(substr(caption_text, 1, 1))
      caption_text <- paste0(caption_text, ".")
      # ggplot will not wrap a caption, it just runs off the page. Wrap it here
      # against the real export width so the methods line survives the export.
      fig_width_in <- size_to_inches(input$download_width, input$size_units %||% "in", fallback = 8.2)
      # In panel mode that number is the data area, not the figure. The caption
      # runs the full figure width, so allow for the y axis and margins that sit
      # outside the panel -- otherwise every caption wraps far too early.
      if (identical(input$size_mode %||% "total", "panel")) fig_width_in <- fig_width_in + 1.4
      caption_pt <- (subtitle_size %||% 10) * 0.92
      chars_per_line <- max(24, floor(fig_width_in * 72 / (caption_pt * 0.58)))
      caption_text <- paste(strwrap(caption_text, width = chars_per_line), collapse = "\n")
    }
  }

  finite_y <- range(c(sumdat$ymin, sumdat$ymax), finite = TRUE)
  if (!all(is.finite(finite_y))) finite_y <- c(0, 1)
  break_min <- if (!is.na(y_min)) y_min else finite_y[1]
  break_max <- if (!is.na(y_max)) y_max else finite_y[2]
  major_breaks <- scale_breaks_or_default(axis_step_breaks(break_min, break_max, input$y_major_step, log_base_10 = identical(y_mode, "raw_log_axis")))
  minor_breaks <- scale_breaks_or_default(axis_step_breaks(break_min, break_max, input$y_minor_step, log_base_10 = identical(y_mode, "raw_log_axis")))
  use_minor_ticks <- isTRUE(input$show_minor_y_ticks)
  y_guide <- if ("minor.ticks" %in% names(formals(ggplot2::guide_axis))) {
    ggplot2::guide_axis(minor.ticks = use_minor_ticks)
  } else {
    ggplot2::guide_axis()
  }
  legend_pos <- input$legend_position %||% "top"
  # A key the user asked to place cannot be hidden by "none": it goes in the
  # right-hand margin, outside the data.
  if (key_on_figure && identical(legend_pos, "none")) legend_pos <- "right"
  legend_theme <- if (identical(legend_pos, "inside")) {
    theme(
      legend.position = "inside",
      legend.position.inside = c(input$legend_x %||% 0.98, input$legend_y %||% 0.98),
      legend.justification = c(input$legend_just_x %||% 1, input$legend_just_y %||% 1),
      legend.background = element_rect(fill = grDevices::adjustcolor("white", alpha.f = 0.86), color = "grey75", linewidth = 0.25)
    )
  } else {
    theme(legend.position = legend_pos)
  }

  base_theme <- theme_classic(base_size = font_size, base_family = font_fam) +
    theme(
      plot.title = element_text(face = "bold", size = title_size, family = font_fam),
      plot.subtitle = element_text(size = subtitle_size, color = "grey30", family = font_fam),
      axis.text.x = element_text(angle = x_angle, hjust = 1, family = font_fam),
      strip.background = element_rect(fill = "grey92", color = NA),
      strip.text = element_text(face = "bold", family = font_fam),
      axis.ticks.y = if (isTRUE(input$show_y_ticks)) element_line(color = axis_col, linewidth = axis_line_width) else element_blank(),
      axis.minor.ticks.y.left = if (use_minor_ticks) element_line(color = axis_col, linewidth = axis_line_width * 0.75) else element_blank(),
      axis.ticks.length.y = grid::unit(y_tick_length, "pt"),
      axis.minor.ticks.length.y = grid::unit(input$minor_y_tick_length %||% 2, "pt"),
      axis.line = element_line(color = axis_col, linewidth = axis_line_width),
      panel.grid.major.y = if (isTRUE(input$show_y_grid)) element_line(color = grid_col, linewidth = 0.3) else element_blank(),
      panel.grid.minor.y = if (isTRUE(input$show_minor_y_grid)) element_line(color = grid_col, linewidth = 0.18) else element_blank(),
      panel.border = if (isTRUE(input$plot_box)) element_rect(color = axis_col, fill = NA, linewidth = box_line_width) else element_blank()
    ) +
    legend_theme

  if (identical(plot_theme, "minimal_grid")) {
    base_theme <- theme_minimal(base_size = font_size, base_family = font_fam) +
      theme(
        plot.title = element_text(face = "bold", size = title_size, family = font_fam),
        plot.subtitle = element_text(size = subtitle_size, color = "grey30", family = font_fam),
        axis.text.x = element_text(angle = x_angle, hjust = 1, family = font_fam),
        strip.background = element_rect(fill = "grey95", color = NA),
        strip.text = element_text(face = "bold", family = font_fam),
        panel.grid.major.x = element_blank(),
        panel.grid.minor.x = element_blank(),
        panel.grid.major.y = element_line(color = grid_col, linewidth = 0.3),
        panel.grid.minor.y = if (isTRUE(input$show_minor_y_grid)) element_line(color = grid_col, linewidth = 0.18) else element_blank(),
        axis.line = element_line(color = axis_col, linewidth = axis_line_width),
        axis.ticks.y = if (isTRUE(input$show_y_ticks)) element_line(color = axis_col, linewidth = axis_line_width) else element_blank(),
        axis.minor.ticks.y.left = if (use_minor_ticks) element_line(color = axis_col, linewidth = axis_line_width * 0.75) else element_blank(),
        axis.ticks.length.y = grid::unit(y_tick_length, "pt"),
        axis.minor.ticks.length.y = grid::unit(input$minor_y_tick_length %||% 2, "pt"),
        panel.border = if (isTRUE(input$plot_box)) element_rect(color = axis_col, fill = NA, linewidth = box_line_width) else element_blank()
      ) +
      legend_theme
  } else if (identical(plot_theme, "boxed")) {
    base_theme <- base_theme +
      theme(
        panel.border = element_rect(color = axis_col, fill = NA, linewidth = box_line_width),
        axis.line = element_blank()
      )
  }

  add_interval_layer <- function(plot_obj, position_obj, width = 0.22) {
    if (identical(variation_display, "none")) return(plot_obj)
    if (identical(variation_display, "linerange")) {
      return(plot_obj + geom_linerange(
        aes(ymin = ymin, ymax = ymax),
        position = position_obj,
        linewidth = errorbar_lwd,
        color = axis_col,
        show.legend = FALSE
      ))
    }
    if (identical(variation_display, "pointrange")) {
      return(plot_obj + geom_pointrange(
        aes(y = mean_y, ymin = ymin, ymax = ymax),
        position = position_obj,
        linewidth = errorbar_lwd,
        size = point_size * 0.75,
        color = axis_col,
        show.legend = FALSE
      ))
    }
    if (identical(variation_display, "crossbar")) {
      return(plot_obj + geom_crossbar(
        aes(y = mean_y, ymin = ymin, ymax = ymax),
        position = position_obj,
        width = width * 1.35,
        linewidth = errorbar_lwd,
        color = axis_col,
        fill = NA,
        show.legend = FALSE
      ))
    }
    plot_obj + geom_errorbar(
      aes(ymin = ymin, ymax = ymax),
      position = position_obj,
      width = width,
      linewidth = errorbar_lwd,
      color = axis_col,
      show.legend = FALSE
    )
  }

  # Bars encode magnitude by length from zero, which a log axis does not support
  # honestly -- on log10(CFU) a bar from 0 is a bar from 1 CFU/mL, an arbitrary
  # baseline. Points let the axis start near the data, which is how viable counts
  # are normally shown. `draw_bars` picks between the two.
  add_mean_layer <- function(plot_obj, position_obj, fixed_fill = NULL) {
    args <- list(position = position_obj, color = bar_outline_col)
    if (!is.null(fixed_fill)) args$fill <- fixed_fill
    if (draw_bars) {
      return(plot_obj + do.call(geom_col, c(args, list(
        width = bar_width, linewidth = bar_outline_lwd
      ))))
    }
    # "Replicate points only" already draws every replicate; a mean marker on top
    # would be a second, differently-defined point.
    if (identical(variation_display, "none")) return(plot_obj)
    plot_obj + do.call(geom_point, c(args, list(
      shape = 21, size = (point_size %||% 1.8) * 1.9, stroke = 0.45
    )))
  }

  # Replicate n per bar, drawn just below the axis. Reviewers ask for n on the
  # figure, not only in a supplementary table -- and after the CFU<=0 filter the
  # n is not always the n you plated, so it has to be read off the plotted data.
  add_n_labels <- function(plot_obj, position_obj, group_var = NULL) {
    # A constant n is already stated once in the caption; repeating it under
    # every bar is noise, and the labels collide on narrow single-column figures.
    if (!draw_n_labels) return(plot_obj)
    # Anchor to a real y value, not -Inf: on a log10 axis -Inf transforms to NaN
    # and every label is silently dropped.
    n_y <- if (!is.na(y_min)) y_min else finite_y[1]
    # The offset below is measured from the PANEL bottom, which is not y_min
    # when the scale expands downwards -- a survival axis does, because it runs
    # in both directions from the reference. Without this the n row lands on
    # top of the tick labels.
    if (is_survival && identical(y_mode, "log10")) {
      lo <- if (!is.na(y_min)) y_min else finite_y[1]
      hi <- if (!is.na(y_max)) y_max else finite_y[2]
      if (is.finite(lo) && is.finite(hi) && hi > lo) n_y <- lo - 0.08 * (hi - lo)
    }
    if (identical(y_mode, "raw_log_axis") && (!is.finite(n_y) || n_y <= 0)) {
      n_y <- suppressWarnings(min(sumdat$ymin[sumdat$ymin > 0], na.rm = TRUE))
    }
    if (!is.finite(n_y)) return(plot_obj)
    n_mapping <- if (is.null(group_var)) {
      aes(x = concentration_label, y = n_y, label = n_label)
    } else {
      aes(x = concentration_label, y = n_y, label = n_label, group = .data[[group_var]])
    }
    plot_obj + geom_text(
      data = sumdat,
      mapping = n_mapping,
      inherit.aes = FALSE,
      position = position_obj,
      # vjust is in multiples of this text's own height, so convert the required
      # point offset into that unit.
      vjust = 1 + n_row_offset_pt / n_label_pt,
      size = n_label_pt * 0.3528,
      color = stat_col,
      family = font_fam
    )
  }

  if (plot_mode == "survival") {
    dodge_pos <- position_dodge(width = dodge_width)
    p <- if (per_bar_color) {
      ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = bar_key, group = sample))
    } else {
      ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = sample))
    }
    # The no-change reference is what the whole figure is read against, so it is
    # drawn first (underneath the data) and is not optional.
    p <- p + geom_hline(yintercept = 0, linewidth = axis_line_width %||% 0.6,
                        color = axis_col, linetype = "22")
    p <- add_mean_layer(p, dodge_pos)
    p <- add_interval_layer(p, dodge_pos, width = 0.22)
    if (isTRUE(input$show_points)) {
      point_aes <- if (per_bar_color) {
        aes(x = concentration_label, y = log10_cfu, fill = bar_key, group = sample)
      } else {
        aes(x = concentration_label, y = log10_cfu, fill = sample)
      }
      p <- p + geom_point(
        data = dat, point_aes,
        position = position_jitterdodge(jitter.width = jitter_width, dodge.width = dodge_width, seed = jitter_seed),
        shape = 21, size = point_size, color = bar_outline_col, stroke = 0.25, alpha = point_alpha
      )
    }
    p <- add_n_labels(p, dodge_pos, "sample")
    p <- p +
      scale_x_discrete(drop = FALSE) +
      scale_fill_manual(values = fill_values, guide = fill_guide) +
      labs(x = x_title, y = y_lab, fill = input$legend_title,
           title = input$plot_title, subtitle = subtitle_text)
  } else if (plot_mode == "combined") {
    dodge_pos <- position_dodge(width = dodge_width)
    # group stays on the sample even when fill moves to bar_key: position_dodge
    # allocates one slot per group, so dodging by a key that also varies with x
    # would ask for one slot per bar in the whole panel.
    p <- if (per_bar_color) {
      ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = bar_key, group = sample))
    } else {
      ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = sample))
    }
    p <- add_mean_layer(p, dodge_pos)
    p <- add_interval_layer(p, dodge_pos, width = 0.22)
    if (isTRUE(input$show_points)) {
      point_aes <- if (per_bar_color) {
        aes(x = concentration_label, y = if (y_mode == "log10") log10_cfu else cfu, fill = bar_key, group = sample)
      } else {
        aes(x = concentration_label, y = if (y_mode == "log10") log10_cfu else cfu, fill = sample)
      }
      p <- p + geom_point(
        data = dat,
        point_aes,
        position = position_jitterdodge(jitter.width = jitter_width, dodge.width = dodge_width, seed = jitter_seed),
        shape = 21, size = point_size, color = bar_outline_col, stroke = 0.25, alpha = point_alpha
      )
    }
    p <- add_n_labels(p, dodge_pos, "sample")
    if (!no_time) p <- p + facet_wrap(~ time_min, nrow = 1)
    p <- p +
      scale_x_discrete(drop = FALSE) +
      scale_fill_manual(values = fill_values, guide = fill_guide) +
      labs(x = x_title, y = y_lab, fill = input$legend_title, title = input$plot_title, subtitle = subtitle_text)
  } else if (plot_mode == "sample_both" && !no_time) {
    dodge_pos <- position_dodge(width = dodge_width)
    p <- if (per_bar_color) {
      ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = bar_key, group = time_min))
    } else {
      ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = time_min))
    }
    p <- add_mean_layer(p, dodge_pos)
    p <- add_interval_layer(p, dodge_pos, width = 0.22)
    if (isTRUE(input$show_points)) {
      point_aes <- if (per_bar_color) {
        aes(x = concentration_label, y = if (y_mode == "log10") log10_cfu else cfu, fill = bar_key, group = time_min)
      } else {
        aes(x = concentration_label, y = if (y_mode == "log10") log10_cfu else cfu, fill = time_min)
      }
      p <- p + geom_point(
        data = dat,
        point_aes,
        position = position_jitterdodge(jitter.width = jitter_width, dodge.width = dodge_width, seed = jitter_seed),
        shape = 21, size = point_size, color = bar_outline_col, stroke = 0.25, alpha = point_alpha
      )
    }
    p <- add_n_labels(p, dodge_pos, "time_min")
    p <- p +
      scale_x_discrete(drop = FALSE) +
      scale_fill_manual(values = fill_values, guide = fill_guide) +
      labs(x = x_title, y = y_lab, fill = input$legend_title, title = input$plot_title, subtitle = subtitle_text)
  } else {
    # One colour, or one per bar: either way the fill is mapped (to key_group or
    # bar_key) so it comes from fill_values like every other mode.
    fill_var <- key_map$variable
    p <- ggplot(sumdat, aes(x = concentration_label, y = mean_y, fill = .data[[fill_var]]))
    p <- add_mean_layer(p, position_identity())
    p <- add_interval_layer(p, position_identity(), width = 0.2)
    if (isTRUE(input$show_points)) {
      p <- p + geom_point(
        data = dat,
        aes(x = concentration_label, y = if (y_mode == "log10") log10_cfu else cfu, fill = .data[[fill_var]]),
        position = position_jitter(width = jitter_width, height = 0, seed = jitter_seed),
        shape = 21, size = point_size, color = bar_outline_col, stroke = 0.25, alpha = point_alpha
      )
    }
    p <- add_n_labels(p, position_identity())
    p <- p +
      scale_x_discrete(drop = FALSE) +
      scale_fill_manual(values = fill_values, guide = fill_guide) +
      labs(x = x_title, y = y_lab, fill = input$legend_title, title = input$plot_title, subtitle = subtitle_text)
  }

  if (nrow(ann) > 0) {
    # Use the numeric x when it is available so canvas nudges can move a label
    # off its bar centre; fall back to the factor for older saved annotations.
    ann_aes <- if ("x_pos" %in% names(ann) && all(is.finite(ann$x_pos))) {
      aes(x = x_pos, y = y, label = label)
    } else {
      aes(x = x, y = y, label = label)
    }
    p <- p + geom_text(data = ann, ann_aes, inherit.aes = FALSE,
                       size = stat_size, color = stat_col, family = font_fam)
  }

  if (!is.null(caption_text)) {
    p <- p + labs(caption = caption_text)
  }

  p <- p + base_theme +
    theme(
      plot.title = element_text(face = "bold", size = title_size, hjust = input$title_hjust %||% 0,
                                family = font_fam),
      plot.subtitle = element_text(size = subtitle_size, color = "grey30", hjust = input$subtitle_hjust %||% 0,
                                   family = font_fam),
      plot.caption = element_text(
        size = (subtitle_size %||% 10) * 0.92, color = "grey35",
        hjust = input$caption_hjust %||% 0, family = font_fam
      ),
      axis.title.x = element_text(hjust = input$x_title_hjust %||% 0.5, family = font_fam),
      axis.title.y = element_text(hjust = input$y_title_hjust %||% 0.5, family = font_fam)
    )

  # One unlabelled position needs no tick mark under it.
  if (no_treatment && !identical(input$bar_orientation, "horizontal")) {
    p <- p + theme(axis.ticks.x = element_blank())
  }

  # The n row sits outside the panel between the tick labels and the axis title,
  # so the title has to move down and the plot needs bottom margin for both.
  if (draw_n_labels) {
    # The axis title is already positioned below the tick labels, so it only
    # needs the extra height the n row adds -- not the tick extent again.
    p <- p + theme(
      axis.title.x = element_text(margin = margin(t = n_label_pt + 7, unit = "pt"),
                                  hjust = input$x_title_hjust %||% 0.5, family = font_fam),
      plot.margin = margin(5.5, 5.5, 8, 5.5, "pt")
    )
  }

  if (y_mode == "raw_log_axis") {
    p <- p + scale_y_log10(breaks = major_breaks, minor_breaks = minor_breaks, guide = y_guide)
  } else {
    p <- p + scale_y_continuous(
      breaks = major_breaks, minor_breaks = minor_breaks, guide = y_guide,
      # A survival axis runs in both directions from the reference, so it needs
      # headroom below as well as above; an absolute-count axis sits on zero.
      expand = if (is_survival) expansion(mult = c(0.08, 0.08)) else expansion(mult = c(0, 0.08)),
      # Fold change and percent are the SAME numbers relabelled, never rescaled,
      # so switching display scale cannot distort a single data point.
      labels = if (is_survival) survival_scale_labeller(input$surv_scale) else waiver()
    )
  }

  coord_ylim <- if (has_y_limits) coord_limits else NULL
  p <- if (identical(input$bar_orientation, "horizontal")) {
    p + coord_flip(ylim = coord_ylim, clip = "off")
  } else {
    p + coord_cartesian(ylim = coord_ylim, clip = "off")
  }

  p
}

make_reveal_plot <- function(dat, sumdat, plot_mode, y_mode, error_type, input, step = NULL, bar_palette = NULL,
                             sample_palette = NULL, time_palette = NULL, stats_run = NULL) {
  reveal <- reveal_data(dat, sumdat, plot_mode)
  if (!is.null(step)) {
    step <- max(1, min(step, nrow(reveal$groups)))
    dat <- reveal$dat %>% filter(reveal_order <= step)
    sumdat <- reveal$sumdat %>% filter(reveal_order <= step)
  }

  make_cfu_plot(
    dat = dat,
    sumdat = sumdat,
    ann = tibble(),
    plot_mode = plot_mode,
    y_mode = y_mode,
    error_type = error_type,
    input = input,
    bar_palette = bar_palette,
    sample_palette = sample_palette,
    time_palette = time_palette,
    stats_run = stats_run
  )
}

make_animated_cfu_plot <- function(dat, sumdat, plot_mode, y_mode, error_type, input, bar_palette = NULL,
                                   sample_palette = NULL, time_palette = NULL, stats_run = NULL) {
  validate(need(requireNamespace("gganimate", quietly = TRUE), "Package gganimate is required for GIF export."))
  validate(need(requireNamespace("gifski", quietly = TRUE), "Package gifski is required for GIF export."))

  reveal <- reveal_data(dat, sumdat, plot_mode)
  total_steps <- nrow(reveal$groups)
  validate(need(total_steps > 0, "No bars are available to animate."))

  sum_frames <- expand_reveal(reveal$sumdat, total_steps)
  dat_frames <- expand_reveal(reveal$dat, total_steps)

  p <- make_cfu_plot(
    dat = dat_frames,
    sumdat = sum_frames,
    ann = tibble(),
    plot_mode = plot_mode,
    y_mode = y_mode,
    error_type = error_type,
    input = input,
    bar_palette = bar_palette,
    sample_palette = sample_palette,
    time_palette = time_palette,
    stats_run = stats_run
  ) +
    gganimate::transition_manual(frame) +
    labs(caption = "Reveal step {current_frame}")

  list(plot = p, steps = total_steps)
}

# ---------------------------------------------------------------------------
# Legend key
# ---------------------------------------------------------------------------
# The standalone key is the figure's own legend, cut out of the figure. The
# figure is built with the key switched on (make_cfu_plot(key_on_figure =
# TRUE)), so the grob below is the very grob "Place key on figure" draws: same
# glyphs, same colours, same names, same font. Nothing is redrawn by hand.
# Returns NULL when the figure has no legend to cut out.
legend_key_grob <- function(p, dpi = 300, pad_pt = 4) {
  with_measure_device({
    g <- ggplot2::ggplotGrob(p)
    boxes <- g$grobs[grepl("^guide-box", g$layout$name)]
    boxes <- Filter(function(b) inherits(b, "gtable") && "guides" %in% b$layout$name, boxes)
    if (length(boxes) == 0) return(NULL)
    box <- boxes[[1]]
    guides <- box$grobs[[which(box$layout$name == "guides")[1]]]
    w <- sum(grid::convertWidth(guides$widths, "in", valueOnly = TRUE))
    h <- sum(grid::convertHeight(guides$heights, "in", valueOnly = TRUE))
    # The figure's own background, so the key sits on the same white.
    bg_grob <- g$grobs[[which(g$layout$name == "background")[1]]]
    bg <- tryCatch(bg_grob$gp$fill, error = function(e) NULL) %||% "white"
    pad <- pad_pt / 72
    out <- gtable::gtable(widths = grid::unit(c(pad, w, pad), "in"),
                          heights = grid::unit(c(pad, h, pad), "in"))
    out <- gtable::gtable_add_grob(out, grid::rectGrob(gp = grid::gpar(fill = bg, col = NA)),
                                   t = 1, l = 1, b = 3, r = 3, name = "background")
    out <- gtable::gtable_add_grob(out, guides, t = 2, l = 2, name = "key")
    list(grob = out, width = w + 2 * pad, height = h + 2 * pad)
  }, dpi = dpi)
}

# Plain colour words for the text starter: nearest entry by CIE Lab distance.
legend_colour_table <- c(
  "black" = "#000000", "dark grey" = "#595959", "grey" = "#808080", "light grey" = "#BFBFBF",
  "white" = "#FFFFFF", "red" = "#E41A1C", "dark red" = "#8B0000", "orange" = "#FF7F00",
  "yellow" = "#FFD700", "green" = "#4DAF4A", "dark green" = "#006400", "teal" = "#008080",
  "cyan" = "#00BFFF", "blue" = "#377EB8", "dark blue" = "#00008B", "navy" = "#000080",
  "purple" = "#984EA3", "magenta" = "#FF00FF", "pink" = "#F781BF", "brown" = "#A65628",
  "olive" = "#808000", "gold" = "#DAA520", "sky blue" = "#56B4E9", "vermillion" = "#D55E00",
  "bluish green" = "#009E73", "reddish purple" = "#CC79A7", "yellow-green" = "#9ACD32"
)

colour_to_lab <- function(cols) {
  grDevices::convertColor(t(grDevices::col2rgb(cols)) / 255, from = "sRGB", to = "Lab")
}

# Two different colours that land on the same word get "light"/"dark" so the
# reader can still tell them apart; identical colours keep the same word.
colour_words <- function(cols) {
  if (length(cols) == 0) return(character(0))
  lab <- colour_to_lab(cols)
  ref <- colour_to_lab(unname(legend_colour_table))
  idx <- apply(lab, 1, function(v) which.min(colSums((t(ref) - v)^2)))
  words <- names(legend_colour_table)[idx]
  hex <- toupper(grDevices::rgb(t(grDevices::col2rgb(cols)), maxColorValue = 255))
  out <- words
  for (w in unique(words[duplicated(words)])) {
    ii <- which(words == w)
    if (length(unique(hex[ii])) < 2) next
    L <- lab[ii, 1]
    already <- grepl("^(dark|light) ", w)
    lightest <- ii[which.max(L)]
    darkest <- ii[which.min(L)]
    out[lightest] <- paste(if (already) "lighter" else "light", w)
    out[darkest] <- paste(if (already) "darker" else "dark", w)
  }
  out
}

# "NAME (colour, marker); NAME (...)." -- read off figure_key_mapping(), the
# same object the figure's fill scale is drawn from.
legend_text_starter <- function(key_map) {
  e <- key_map$entries
  if (is.null(e) || nrow(e) == 0) return("")
  words <- colour_words(e$fill)
  glyph <- ifelse(e$glyph == "bar", "bars", "filled circles")
  glyph <- ifelse(e$glyph == "bar" & e$replicates, "bars, replicates as filled circles", glyph)
  parts <- paste0(e$name, " (", words, ", ", glyph, ")")
  out <- paste0(paste(parts, collapse = "; "), ".")
  outline <- unique(e$outline)
  bars_outlined <- any(e$glyph == "bar" & e$outline_width > 0)
  circles_outlined <- any(e$glyph == "point" | e$replicates)
  what <- c(if (bars_outlined) "bars", if (circles_outlined) "circles")
  if (length(outline) == 1 && length(what) > 0) {
    what <- paste(what, collapse = " and ")
    substr(what, 1, 1) <- toupper(substr(what, 1, 1))
    out <- paste0(out, " ", what, " are outlined in ", colour_words(outline), ".")
  }
  out
}

# What a screen reader says for the preview.
figure_alt_text <- function(title, key_text) {
  title <- trimws(title %||% "")
  trimws(paste0("CFU figure", if (nzchar(title)) paste0(": ", title), ". ", key_text))
}

# One collapsible group of the sidebar.
sidebar_section <- function(title, ..., open = FALSE) {
  tags$details(class = "side-section", open = if (open) NA else NULL, tags$summary(title), ...)
}

ui <- fluidPage(
  tags$head(tags$style(HTML("
    body {
      background:
        radial-gradient(circle at 18% 8%, rgba(122, 166, 194, 0.18), transparent 26%),
        radial-gradient(circle at 88% 16%, rgba(228, 87, 86, 0.10), transparent 22%),
        linear-gradient(180deg, #f7fbfa 0%, #f5f6f4 48%, #ffffff 100%);
      color: #1f2a2a;
    }
    .container-fluid { max-width: 1540px; }
    .well {
      background: rgba(255, 255, 255, 0.94);
      border: 1px solid rgba(42, 73, 77, 0.12);
      border-radius: 8px;
      box-shadow: 0 12px 30px rgba(34, 49, 52, 0.08);
    }
    .tab-content {
      background: rgba(255, 255, 255, 0.82);
      border: 1px solid rgba(42, 73, 77, 0.10);
      border-top: 0;
      padding: 0 14px 18px;
      box-shadow: 0 12px 30px rgba(34, 49, 52, 0.06);
    }
    .nav-tabs > li > a {
      border-radius: 7px 7px 0 0;
      color: #31535a;
      font-weight: 600;
    }
    .nav-tabs > li.active > a,
    .nav-tabs > li.active > a:focus,
    .nav-tabs > li.active > a:hover {
      color: #14363d;
      border-color: rgba(42, 73, 77, 0.14);
      border-bottom-color: transparent;
    }
    .btn {
      border-radius: 6px;
      font-weight: 600;
      border-color: rgba(42, 73, 77, 0.18);
    }
    .btn-default {
      background: #ffffff;
      color: #22474f;
    }
    .btn-default:hover,
    .btn-default:focus {
      background: #eef7f5;
      border-color: rgba(42, 73, 77, 0.28);
      color: #14363d;
    }
    .form-control {
      border-radius: 6px;
      border-color: rgba(42, 73, 77, 0.18);
      box-shadow: none;
    }
    .form-control:focus {
      border-color: #6aa6a1;
      box-shadow: 0 0 0 3px rgba(106, 166, 161, 0.14);
    }
    .lab-hero {
      position: relative;
      overflow: hidden;
      display: flex;
      justify-content: space-between;
      gap: 28px;
      align-items: center;
      margin: 10px 0 12px;
      padding: 12px 20px;
      background:
        linear-gradient(135deg, rgba(255, 255, 255, 0.98), rgba(236, 246, 243, 0.94)),
        linear-gradient(90deg, rgba(80, 126, 132, 0.08), rgba(198, 90, 82, 0.08));
      border: 1px solid rgba(43, 72, 76, 0.14);
      border-radius: 8px;
      box-shadow: 0 18px 45px rgba(34, 49, 52, 0.10);
    }
    .lab-hero:before {
      content: '';
      position: absolute;
      inset: auto -60px -90px auto;
      width: 270px;
      height: 270px;
      background: radial-gradient(circle, rgba(106, 166, 161, 0.18), transparent 68%);
      pointer-events: none;
    }
    .hero-copy { max-width: 820px; position: relative; z-index: 1; }
    .hero-kicker {
      margin-bottom: 8px;
      color: #58737b;
      font-size: 12px;
      font-weight: 800;
      letter-spacing: 0.08em;
      text-transform: uppercase;
    }
    .app-title {
      margin: 0 0 8px;
      color: #132f36;
      font-size: 24px;
      line-height: 1.12;
      font-weight: 800;
      letter-spacing: 0;
    }
    .app-subtitle {
      max-width: 760px;
      color: #415d61;
      margin: 0 0 8px;
      font-size: 14px;
      line-height: 1.5;
    }
    .hero-badges {
      display: flex;
      flex-wrap: wrap;
      gap: 8px;
    }
    .app-version {
      margin: 10px 0 0;
      color: #5c7276;
      font-size: 12px;
      font-family: ui-monospace, SFMono-Regular, Menlo, monospace;
    }
    .badge-pill {
      display: inline-flex;
      align-items: center;
      gap: 7px;
      padding: 7px 10px;
      border-radius: 999px;
      background: #ffffff;
      border: 1px solid rgba(42, 73, 77, 0.12);
      color: #31535a;
      font-size: 12px;
      font-weight: 700;
      box-shadow: 0 6px 16px rgba(34, 49, 52, 0.05);
    }
    .badge-dot {
      width: 8px;
      height: 8px;
      border-radius: 50%;
      background: #6aa6a1;
      box-shadow: 0 0 0 3px rgba(106, 166, 161, 0.16);
    }
    .badge-dot.red { background: #d66b63; box-shadow: 0 0 0 3px rgba(214, 107, 99, 0.16); }
    .badge-dot.blue { background: #4c78a8; box-shadow: 0 0 0 3px rgba(76, 120, 168, 0.16); }
    .petri-stage {
      zoom: 0.5;
      width: 230px;
      min-width: 230px;
      display: flex;
      justify-content: center;
      position: relative;
      z-index: 1;
    }
    .petri-dish {
      position: relative;
      width: 182px;
      height: 182px;
      border-radius: 50%;
      background:
        radial-gradient(circle at 35% 28%, rgba(255, 255, 255, 0.92), rgba(229, 243, 239, 0.9) 45%, rgba(198, 225, 219, 0.82) 100%);
      border: 8px solid rgba(255, 255, 255, 0.9);
      box-shadow:
        inset 0 0 0 2px rgba(53, 91, 94, 0.18),
        inset 16px 18px 38px rgba(255, 255, 255, 0.72),
        0 22px 36px rgba(31, 55, 57, 0.18);
    }
    .petri-dish:before {
      content: '';
      position: absolute;
      inset: 20px 26px auto auto;
      width: 54px;
      height: 18px;
      border-radius: 50%;
      background: rgba(255, 255, 255, 0.55);
      transform: rotate(-24deg);
    }
    .petri-ring {
      position: absolute;
      inset: 18px;
      border-radius: 50%;
      border: 1px dashed rgba(49, 83, 90, 0.18);
    }
    .colony {
      position: absolute;
      width: var(--s);
      height: var(--s);
      left: var(--x);
      top: var(--y);
      border-radius: 50%;
      background: var(--c);
      box-shadow: 0 2px 7px rgba(33, 55, 57, 0.14);
      animation: colonyPulse 3.8s ease-in-out infinite;
      animation-delay: var(--d);
    }
    @keyframes colonyPulse {
      0%, 100% { transform: scale(1); opacity: 0.92; }
      50% { transform: scale(1.16); opacity: 1; }
    }
    .lab-overview {
      margin: 2px 0 14px;
      padding: 15px;
      background: linear-gradient(135deg, rgba(255, 255, 255, 0.98), rgba(246, 250, 249, 0.94));
      border: 1px solid rgba(42, 73, 77, 0.12);
      border-radius: 8px;
    }
    .overview-top {
      display: flex;
      justify-content: space-between;
      gap: 12px;
      align-items: center;
      margin-bottom: 12px;
    }
    .overview-title {
      color: #183a41;
      font-size: 15px;
      font-weight: 800;
    }
    .source-chip {
      display: inline-flex;
      align-items: center;
      padding: 6px 9px;
      border-radius: 999px;
      background: #eef7f5;
      color: #31535a;
      border: 1px solid rgba(42, 73, 77, 0.12);
      font-size: 12px;
      font-weight: 700;
    }
    .metric-row {
      display: grid;
      grid-template-columns: repeat(4, minmax(120px, 1fr));
      gap: 10px;
    }
    .metric-card {
      position: relative;
      overflow: hidden;
      min-height: 0;
      padding: 4px 12px;
      background: #ffffff;
      border: 1px solid rgba(42, 73, 77, 0.10);
      border-radius: 8px;
      box-shadow: 0 8px 18px rgba(34, 49, 52, 0.06);
    }
    .metric-card:after {
      content: '';
      position: absolute;
      right: -18px;
      bottom: -22px;
      width: 72px;
      height: 72px;
      border-radius: 50%;
      background: radial-gradient(circle, rgba(106, 166, 161, 0.18), transparent 66%);
    }
    .metric-value {
      display: inline-block;
      margin-right: 6px;
      color: #14363d;
      font-size: 20px;
      line-height: 1.1;
      font-weight: 800;
    }
    .metric-label {
      display: inline-block;
      color: #607579;
      font-size: 12px;
      font-weight: 700;
      text-transform: uppercase;
      letter-spacing: 0.04em;
    }
    .metric-note {
      display: block;
      margin-top: 0;
      color: #597071;
      font-size: 12px;
    }
    .lab-tip {
      margin-top: 12px;
      padding: 10px 12px;
      border-radius: 7px;
      font-weight: 600;
      border: 1px solid rgba(42, 73, 77, 0.10);
    }
    .lab-tip.ok {
      background: #eff8f1;
      color: #2e6b35;
    }
    .lab-tip.warn {
      background: #fff8e8;
      color: #806126;
    }
    .bench-strip {
      display: grid;
      grid-template-columns: repeat(3, minmax(0, 1fr));
      gap: 12px;
      margin: -2px 0 18px;
    }
    .bench-card {
      position: relative;
      overflow: hidden;
      min-height: 112px;
      padding: 15px 15px 14px 92px;
      background: rgba(255, 255, 255, 0.90);
      border: 1px solid rgba(42, 73, 77, 0.12);
      border-radius: 8px;
      box-shadow: 0 10px 24px rgba(34, 49, 52, 0.07);
    }
    .bench-title {
      display: block;
      color: #17383f;
      font-size: 14px;
      font-weight: 800;
      margin-bottom: 4px;
    }
    .bench-text {
      color: #536b6f;
      font-size: 12px;
      line-height: 1.42;
      margin: 0;
    }
    .bench-art {
      position: absolute;
      left: 16px;
      top: 18px;
      width: 58px;
      height: 70px;
    }
    .pipette {
      position: absolute;
      width: 12px;
      height: 58px;
      left: 18px;
      top: 2px;
      border-radius: 7px;
      background: linear-gradient(#31535a, #6aa6a1);
      transform: rotate(34deg);
      box-shadow: 18px 18px 0 -5px rgba(214, 107, 99, 0.72);
    }
    .pipette:after {
      content: '';
      position: absolute;
      left: 2px;
      bottom: -10px;
      width: 8px;
      height: 14px;
      border-radius: 50% 50% 55% 55%;
      background: #4c78a8;
    }
    .mini-plate {
      position: absolute;
      left: 4px;
      top: 6px;
      width: 54px;
      height: 54px;
      border-radius: 50%;
      background: #eef7f5;
      border: 5px solid #ffffff;
      box-shadow: inset 0 0 0 1px rgba(49, 83, 90, 0.18), 0 9px 18px rgba(34, 49, 52, 0.12);
    }
    .mini-plate span {
      position: absolute;
      width: 7px;
      height: 7px;
      border-radius: 50%;
      background: var(--c);
      left: var(--x);
      top: var(--y);
    }
    .mini-bars {
      position: absolute;
      left: 8px;
      bottom: 7px;
      display: flex;
      align-items: end;
      gap: 6px;
      width: 50px;
      height: 58px;
    }
    .mini-bars span {
      width: 9px;
      height: var(--h);
      border-radius: 3px 3px 0 0;
      background: var(--c);
      box-shadow: 0 4px 9px rgba(34, 49, 52, 0.10);
    }
    .figure-guide {
      display: grid;
      grid-template-columns: repeat(3, minmax(0, 1fr));
      gap: 10px;
      margin: 0 0 14px;
    }
    .guide-card {
      min-height: 82px;
      padding: 12px 13px;
      background: #ffffff;
      border: 1px solid rgba(42, 73, 77, 0.10);
      border-radius: 8px;
      box-shadow: 0 7px 18px rgba(34, 49, 52, 0.05);
    }
    .guide-label {
      display: block;
      color: #17383f;
      font-size: 12px;
      font-weight: 800;
      letter-spacing: 0.05em;
      text-transform: uppercase;
      margin-bottom: 5px;
    }
    .guide-text {
      color: #536b6f;
      font-size: 12px;
      line-height: 1.42;
    }
    .side-section { border-top: 1px solid rgba(42, 73, 77, 0.14); padding: 2px 0; }
    .side-section > summary {
      display: list-item;
      cursor: pointer;
      padding: 9px 2px;
      color: #17383f;
      font-size: 14px;
      font-weight: 800;
    }
    .side-section > summary:focus-visible { outline: 3px solid rgba(106, 166, 161, 0.6); }
    .side-section[open] { padding-bottom: 12px; }
    .jump-to-figure { display: none; }
    /* The figure stays in view while the settings beside it are scrolled. */
    @media (min-width: 768px) {
      .col-sm-8[role=main] { position: sticky; top: 0; max-height: 100vh; overflow-y: auto; }
    }
    @media (max-width: 767px) {
      .jump-to-figure {
        display: block; position: sticky; top: 0; z-index: 5; margin: 0 0 8px; padding: 9px 12px;
        border-radius: 6px; background: #22474f; color: #ffffff; font-weight: 700; text-align: center;
      }
    }
    .copy-status { color: #36613a; display: inline-block; margin-left: 8px; min-height: 20px; }
    .qc-ok { color: #2e6b35; font-weight: 600; }
    /* The preview is drawn at the true export geometry and then shown fitted to
       the frame, so the whole figure is in view; .actual-size shows it 1:1 and
       scrolls. It is never enlarged. */
    .preview-frame:not(.actual-size) .shiny-plot-output { width: fit-content !important; max-width: 100%; }
    .preview-frame:not(.actual-size) .shiny-plot-output img { max-width: 100%; height: auto; display: block; }
    .preview-frame {
      overflow: auto;
      background:
        linear-gradient(45deg, #eef1f2 25%, transparent 25%, transparent 75%, #eef1f2 75%),
        linear-gradient(45deg, #eef1f2 25%, #f8fafa 25%, #f8fafa 75%, #eef1f2 75%);
      background-size: 16px 16px;
      background-position: 0 0, 8px 8px;
      border: 1px solid #d5dedf;
      border-radius: 6px;
      padding: 14px;
      margin-bottom: 10px;
    }
    .preview-frame .shiny-plot-output {
      background: #ffffff;
      box-shadow: 0 1px 6px rgba(20, 40, 45, 0.16);
      margin: 0 auto;
    }
    .canvas-bar {
      display: flex;
      align-items: center;
      gap: 14px;
      flex-wrap: wrap;
      padding: 8px 12px;
      margin-bottom: 8px;
      border: 1px solid #d5dedf;
      border-radius: 6px;
      background: #f6f9f9;
    }
    .canvas-bar .shiny-input-radiogroup { margin-bottom: 0; }
    .canvas-bar label { margin-bottom: 0; }
    .canvas-hint { color: #536b6f; font-size: 12px; flex: 1 1 150px; }
    .canvas-reset { margin-left: auto; }
    .bundle-row {
      display: flex; align-items: center; gap: 14px; flex-wrap: wrap;
      padding: 10px 12px; border: 1px solid #d5dedf; border-radius: 6px;
      background: #f6f9f9;
    }
    .bundle-row .form-group { margin-bottom: 0; }
    .legend-key-box {
      margin-top: 12px; padding: 10px 12px; border: 1px solid #d5dedf; border-radius: 6px;
      background: #f6f9f9;
    }
    .legend-key-row { display: flex; align-items: center; gap: 10px; flex-wrap: wrap; }
    .legend-key-row .form-group { margin-bottom: 0; }
    .legend-key-box textarea { width: 100%; font-size: 13px; resize: vertical; background: #fff; }
    .bundle-hint { color: #536b6f; font-size: 12px; flex: 1 1 280px; }
    .size-readout {
      font-family: ui-monospace, SFMono-Regular, Menlo, Consolas, monospace;
      font-size: 12px;
      color: #536b6f;
      margin: 6px 0 10px;
    }
    @media (max-width: 980px) {
      .lab-hero { align-items: flex-start; }
      .petri-stage { width: 170px; min-width: 170px; }
      .petri-dish { width: 145px; height: 145px; }
      .metric-row { grid-template-columns: repeat(2, minmax(120px, 1fr)); }
      .bench-strip, .figure-guide { grid-template-columns: 1fr; }
    }
    @media (max-width: 720px) {
      .lab-hero { display: block; padding: 22px; }
      .petri-stage { display: none; }
      .metric-row { grid-template-columns: 1fr; }
      .overview-top { display: block; }
      .source-chip { margin-top: 8px; }
      .bench-card { padding-left: 84px; }
    }
  ")),
  tags$script(HTML("
    document.addEventListener('click', function(event) {
      const button = event.target.closest('#preview_scale');
      if (!button) return;
      const actual = document.querySelector('.preview-frame').classList.toggle('actual-size');
      button.setAttribute('aria-pressed', actual ? 'true' : 'false');
      button.textContent = actual ? 'Fit to the page' : 'Show at actual size';
    });
    document.addEventListener('click', async function(event) {
      const button = event.target.closest('#copy_legend_text');
      if (!button) return;
      const box = document.getElementById('legend_text_starter');
      const status = document.getElementById('copy_legend_text_status');
      if (!box) return;
      try {
        await navigator.clipboard.writeText(box.value);
        if (status) status.textContent = 'Copied.';
      } catch (err) {
        box.select();
        if (status) status.textContent = 'Press Ctrl/Cmd+C to copy the selected text.';
      }
    });
    document.addEventListener('click', async function(event) {
      const button = event.target.closest('#copy_plot');
      if (!button) return;
      const status = document.getElementById('copy_plot_status');
      const setStatus = (msg, isError) => {
        if (!status) return;
        status.textContent = msg;
        status.style.color = isError ? '#9b2d20' : '#36613a';
      };
      try {
        const img = document.querySelector('#cfu_plot img');
        if (!img || !img.src) {
          setStatus('No plot image is ready yet.', true);
          return;
        }
        if (!navigator.clipboard || !window.ClipboardItem) {
          setStatus('Clipboard image copy is not supported in this browser.', true);
          return;
        }
        const response = await fetch(img.src);
        const blob = await response.blob();
        const pngBlob = blob.type === 'image/png' ? blob : new Blob([blob], { type: 'image/png' });
        await navigator.clipboard.write([new ClipboardItem({ 'image/png': pngBlob })]);
        setStatus('Copied current plot to clipboard.', false);
      } catch (err) {
        setStatus('Copy failed. Try the PNG download instead.', true);
      }
    });
  "))),
  div(
    class = "lab-hero",
    div(
      class = "hero-copy",
      div(class = "hero-kicker", "Lab figure utility"),
      h1(class = "app-title", "CFU Plot Studio"),
      p(
        class = "app-subtitle",
        "Upload replicate-level CFU data, run log10(CFU) statistics, customize publication plots, and export figures, tables, GIFs, and PowerPoint slides."
      ),
      div(
        class = "hero-badges",
        span(class = "badge-pill", span(class = "badge-dot"), "Replicate aware"),
        span(class = "badge-pill", span(class = "badge-dot red"), "Stats ready"),
        span(class = "badge-pill", span(class = "badge-dot blue"), "Export polished")
      ),
      # A figure exported today has to be traceable to the code that drew it.
      p(class = "app-version", textOutput("app_version_line", inline = TRUE))
    ),
    div(
      class = "petri-stage",
      div(
        class = "petri-dish",
        div(class = "petri-ring"),
        span(class = "colony", style = "--x: 28%; --y: 24%; --s: 13px; --c: #6aa6a1; --d: 0s;"),
        span(class = "colony", style = "--x: 56%; --y: 18%; --s: 9px; --c: #d66b63; --d: .3s;"),
        span(class = "colony", style = "--x: 69%; --y: 43%; --s: 15px; --c: #4c78a8; --d: .6s;"),
        span(class = "colony", style = "--x: 34%; --y: 58%; --s: 10px; --c: #e5a84b; --d: .9s;"),
        span(class = "colony", style = "--x: 51%; --y: 68%; --s: 12px; --c: #6aa6a1; --d: 1.2s;"),
        span(class = "colony", style = "--x: 21%; --y: 43%; --s: 8px; --c: #d66b63; --d: 1.5s;"),
        span(class = "colony", style = "--x: 61%; --y: 57%; --s: 7px; --c: #31535a; --d: 1.8s;")
      )
    )
  ),
  sidebarLayout(
    sidebarPanel(
      tags$a(class = "jump-to-figure", href = "#figure_area", "Jump to figure"),
      sidebar_section("Data", open = TRUE,
      fileInput("file", "Upload CFU table (CSV or Excel)", accept = c(".csv", ".tsv", ".txt", ".xlsx", ".xls")),
      # Table layout and the sheet describe the DATA, not the figure: they are
      # rendered by the server and are deliberately not plot settings, so no
      # preset or paper style carries them to another file.
      uiOutput("layout_ui"),
      uiOutput("sheet_ui"),
      # CPS-9: a European export writes 1,5E+08 with ; separators. Auto-detect
      # covers the common case; the explicit settings cover the rest.
      selectInput("csv_format", "CSV dialect", choices = c(
        "Detect automatically" = "auto",
        "Comma-separated, dot decimal (1.5E+08)" = "comma",
        "Semicolon-separated, comma decimal (1,5E+08)" = "semicolon",
        "Tab-separated" = "tab"
      ), selected = "auto"),
      actionButton("use_demo", "Load dummy example data"),
      downloadButton("download_template", "Download dummy/template CSV"),
      tags$hr(),
      # How the file was read, or why it could not be.
      uiOutput("import_banner"),
      uiOutput("mapping_ui"),
      tags$hr(),
      # CPS-3: zero colonies is a measurement, not a gap. Which of the two
      # defensible treatments applies is the user's call, and it is recorded.
      selectInput("lod_mode", "Counts at or below zero", choices = c(
        "Exclude the well (default)" = "exclude",
        "Substitute at the limit of detection" = "substitute"
      ), selected = "exclude"),
      conditionalPanel(
        "input.lod_mode == 'substitute'",
        numericInput("lod_value", "Limit of detection (CFU, same units as the CFU column)",
                     value = LOD_DEFAULT, min = 0),
        selectInput("lod_rule", "Substitute with", choices = c(
          "The LOD itself" = "lod",
          "LOD / 2" = "half"
        ), selected = "lod")
      ),
      helpText(
        "Excluding sterile wells biases a log-reduction towards the null, because the ",
        "wells that vanish are the ones where the treatment worked. Substituting at the ",
        "LOD keeps them as censored observations. Either way, the rule, the count and ",
        "the affected wells are written into the QC tab, the manifest and the bundle."
      ),
      ),
      sidebar_section("Plot mode, samples and statistics", open = TRUE,
      selectInput(
        "plot_mode", "Plot mode",
        choices = c(
          "Combined samples, faceted by time" = "combined",
          "One sample, all timepoints" = "sample_both",
          "One sample, one timepoint" = "sample_time",
          "Paired survival (readout vs baseline)" = "survival"
        )
      ),
      uiOutput("filter_ui"),
      selectInput("comparison", "Statistics shown on plot", choices = c(
        "Auto for selected plot" = "auto",
        "Survival vs no change (paired)" = "survival_vs_zero",
        "Sample/vector comparison" = "sample",
        "Between timepoints" = "time",
        "Each treatment vs control" = "concentration_vs_control",
        "All treatment pairs" = "concentration_all",
        "None" = "none"
      )),
      uiOutput("control_ui"),
      selectInput("stats_method", "Statistical test", choices = c(
        "Welch t-test on log10(CFU)" = "welch",
        "Student t-test on log10(CFU)" = "student",
        "Wilcoxon rank-sum on log10(CFU)" = "wilcoxon",
        "Dunn's test (ranks, after Kruskal-Wallis)" = "dunn",
        "Linear model + emmeans (app-side correction)" = "emmeans",
        "Linear model + emmeans, Tukey HSD post-hoc" = "emmeans_tukey",
        "Linear model + emmeans, Dunnett vs control" = "emmeans_dunnett"
      ), selected = "welch"),
      conditionalPanel(
        "input.plot_mode == 'survival' && (input.stats_method || '').indexOf('emmeans') == 0",
        helpText("Linear-model tests are not available on a survival readout: survival vs no change is a one-sample t-test and the other comparisons run as Welch t-tests. The caption and the Statistics tab name the test that ran.")
      ),
      helpText("Tukey and Dunnett are classical post-hoc procedures on the model the ANOVA tab reports, and they control the family-wise error themselves -- the correction setting below is then ignored and the table says so. Tukey HSD is defined for all pairs: for Each treatment vs control, emmeans applies Sidak's correction in its place, and the caption names Sidak. The t-test and rank-test families are independent of that ANOVA; the ANOVA tab spells out which relationship applies."),
      helpText("The rank test drops the normality assumption, but it also has very little power at n=3: with three versus three replicates the smallest two-sided p it can return is 0.1, so nothing can reach 0.05. The Statistics tab flags this per row. Dunn's test pools the ranks of every group in a panel. It needs three or more groups, where it can reach 0.05 at n=3, and it leaves a panel with two groups untested. Its p value is a normal approximation, rough at small n."),
      selectInput("p_adjust", "Multiple-comparison correction", choices = c("BH", "holm", "bonferroni", "none"), selected = "BH"),
      selectInput("p_adjust_scope", "Correction scope", choices = c(
        "Across current table" = "global",
        "Within each panel/group" = "within_panel"
      ), selected = "global"),
      radioButtons("label_kind", "Statistic label", choices = c("Stars" = "stars", "Exact q values" = "q"), selected = "stars", inline = TRUE),
      checkboxInput("show_ns", "Show ns labels", value = FALSE),
      helpText("Default stats use replicate-level Welch t-tests on log10(CFU). Use emmeans when you want model-based marginal means."),
      ),
      sidebar_section("Y axis, error bars and quick presets",
      selectInput("y_mode", "Y-axis", choices = c("log10(CFU)" = "log10", "Raw CFU on log axis" = "raw_log_axis"), selected = "log10"),
      selectInput("chart_geom", "Mean shown as", choices = c(
        "Bars from zero" = "bar",
        "Points (no bars)" = "point"
      ), selected = "bar"),
      helpText("A bar reads as a length from zero, which on a log axis means a length from 1 CFU/mL. For viable counts spanning decades, points let the axis start near the data. Use 'Auto y-axis' after switching."),
      selectInput("error_type", "Variation summary", choices = c("SD", "SEM", "95% CI", "IQR", "Range (min-max)"), selected = "SD"),
      selectInput("variation_display", "Variation display", choices = c(
        "Capped error bars" = "errorbar",
        "Uncapped whiskers" = "linerange",
        "Mean point + whiskers" = "pointrange",
        "Mean crossbar interval" = "crossbar",
        "Replicate points only" = "none"
      ), selected = "errorbar"),
      helpText("IQR and min-max range show replicate spread directly. SD/SEM/95% CI summarize uncertainty around the mean."),
      checkboxInput("show_points", "Show replicate points", value = TRUE),
      uiOutput("axis_limit_ui"),
      actionButton("auto_y_axis", "Auto y-axis"),
      tags$hr(),
      actionButton("preset_publication", "Publication preset"),
      actionButton("preset_clean", "Clean no-stats preset"),
      ),
      sidebar_section("Figure size",
      selectInput("size_mode", "Width and height describe", choices = c(
        "The whole figure" = "total",
        "The plot panel only" = "panel"
      ), selected = "total"),
      helpText("ggplot gives the panel whatever space is left after the legend, titles and caption, so two figures at the same width end up with different-sized data areas. Choose 'The plot panel only' to pin the data area instead and let the figure grow around it -- panels then stay comparable however the labelling changes."),
      selectInput("size_units", "Size units", choices = c("Inches" = "in", "Millimetres" = "mm"), selected = "in"),
      fluidRow(
        column(6, numericInput("download_width", "Width", value = 8.2, min = 0.5, max = 600, step = 0.1)),
        column(6, numericInput("download_height", "Height", value = 4.8, min = 0.5, max = 600, step = 0.1))
      ),
      numericInput("download_dpi", "Export DPI (raster)", value = 600, min = 72, max = 1200, step = 50),
      div(class = "size-readout", textOutput("figure_size_readout", inline = TRUE)),
      fluidRow(
        column(4, actionButton("size_single_col", "Single column")),
        column(4, actionButton("size_double_col", "Double column")),
        column(4, actionButton("size_square", "Square"))
      ),
      br(),
      fluidRow(
        column(6, actionButton("size_nature_single", "Nature 1-col (89 mm)")),
        column(6, actionButton("size_nature_double", "Nature 2-col (183 mm)"))
      ),
      helpText("Switching units converts the numbers, so the physical figure stays the same size. The preview above the export buttons is drawn at exactly this geometry, so the font sizes you see are the font sizes you get."),
      ),
      sidebar_section("Titles, labels and units",
      textInput("plot_title", "Plot title", value = "CFU assay summary"),
      textInput("plot_subtitle", "Plot subtitle", value = DEFAULT_SUBTITLE),
      checkboxInput("show_subtitle", "Show subtitle", value = TRUE),
      checkboxInput("hide_subtitle_no_stats", "Hide subtitle when statistics are set to None", value = TRUE),
      checkboxInput("show_method_caption", "Show methods caption (error-bar type, test, correction)", value = TRUE),
      textInput("x_label", "X-axis label", value = "Treatment"),
      textInput("y_label", "Y-axis quantity", value = "CFU/mL"),
      helpText("Name the quantity with its unit -- CFU/mL, CFU/plate, CFU/OD600. In log10 mode this is drawn as log10 of whatever you type."),
      checkboxInput("show_n_labels", "Show replicate n under each bar", value = TRUE),
      textInput("treatment_unit", "Treatment unit suffix", value = ""),
      checkboxInput("append_treatment_unit", "Append unit to numeric treatment labels", value = FALSE),
      textInput("time_unit", "Time unit suffix", value = "min"),
      checkboxInput("append_time_unit", "Append unit to numeric time labels", value = TRUE),
      textInput("legend_title", "Legend title", value = ""),
      ),
      sidebar_section("Theme, ticks and lines",
      radioButtons("bar_orientation", "Bar orientation", choices = c("Vertical" = "vertical", "Horizontal" = "horizontal"), selected = "vertical", inline = TRUE),
      selectInput("plot_theme", "Plot theme", choices = c(
        "Classic journal axes" = "classic",
        "Boxed panel" = "boxed",
        "Minimal grid" = "minimal_grid"
      ), selected = "classic"),
      checkboxInput("plot_box", "Enclose plot area in a box", value = FALSE),
      checkboxInput("show_y_ticks", "Show y-axis tick marks", value = TRUE),
      checkboxInput("show_minor_y_ticks", "Show minor y-axis tick marks", value = FALSE),
      checkboxInput("show_y_grid", "Show horizontal y guide lines", value = FALSE),
      checkboxInput("show_minor_y_grid", "Show minor horizontal guide lines", value = FALSE),
      numericInput("y_major_step", "Major y tick spacing", value = NA, min = 0),
      numericInput("y_minor_step", "Minor y tick spacing", value = NA, min = 0),
      helpText("Leave tick spacing blank for stable automatic ggplot ticks. Enter values only when you want fixed tick intervals."),
      sliderInput("y_tick_length", "Y tick length", min = 1, max = 10, value = 4),
      sliderInput("minor_y_tick_length", "Minor y tick length", min = 1, max = 8, value = 2),
      sliderInput("axis_line_width", "Axis line width", min = 0.2, max = 2, value = 0.6),
      sliderInput("box_line_width", "Box line width", min = 0.2, max = 2, value = 0.6),
      colourInput("axis_color", "Axis/stat line color", value = "#262626"),
      colourInput("grid_color", "Guide line color", value = "#DDDDDD"),
      colourInput("bar_outline_color", "Bar/point outline color", value = "#262626"),
      sliderInput("bar_outline_width", "Bar outline width", min = 0, max = 1.5, value = 0.25),
      sliderInput("errorbar_width", "Error bar line width", min = 0.2, max = 2, value = 0.55),
      ),
      sidebar_section("Colours",
      actionButton("apply_okabe_ito", "Apply Okabe-Ito colorblind palette"),
      helpText("Okabe-Ito is a colorblind-safe qualitative palette (Wong 2011). Applies to sample, time, and single-bar colors."),
      helpText("Colours belong to sample and timepoint NAMES, so a strain keeps its colour in every figure and every CSV of the session. A name seen for the first time takes the next unused colour."),
      uiOutput("sample_colour_ui"),
      uiOutput("time_colour_ui"),
      colourInput("single_color", "Single-bar color", value = "#7AA6C2"),
      selectInput("bar_color_mode", "Bar colouring", choices = c(
        "By group (sample or timepoint)" = "group",
        "Individually, bar by bar" = "manual"
      ), selected = "group"),
      uiOutput("bar_color_ui"),
      colourInput("stat_color", "Statistic label color", value = "#262626"),
      ),
      sidebar_section("Bars, points and font",
      sliderInput("bar_width", "Bar width", min = 0.35, max = 0.95, value = 0.68),
      sliderInput("dodge_width", "Dodge width", min = 0.45, max = 1.1, value = 0.78),
      sliderInput("point_size", "Point size", min = 0.8, max = 4, value = 1.8),
      sliderInput("point_alpha", "Point alpha", min = 0.2, max = 1, value = 0.9),
      sliderInput("jitter_width", "Point jitter", min = 0, max = 0.25, value = 0.08),
      numericInput("jitter_seed", "Jitter seed", value = 1, min = 1, max = 99999, step = 1),
      helpText("The seed fixes where the jittered replicate points land, so re-exporting the same figure -- or running the exported R script -- puts every point back in the same place. Change it only to reshuffle overlapping points."),
      selectInput("font_family", "Font", choices = c(
        "Default sans" = "sans", "Arial", "Helvetica", "Times New Roman",
        "Serif" = "serif", "Custom…" = "custom"
      ), selected = "sans"),
      conditionalPanel(
        "input.font_family == 'custom'",
        textInput("font_family_custom", "Custom font name", "")
      ),
      helpText("Every piece of text on the figure, the key and the exports is drawn in this font. A font this machine does not have is drawn in the default sans, and Figure QA says so."),
      sliderInput("font_size", "Base font size", min = 8, max = 18, value = 11),
      sliderInput("title_size", "Title font size", min = 9, max = 24, value = 14),
      sliderInput("subtitle_size", "Subtitle font size", min = 7, max = 16, value = 10),
      sliderInput("stat_size", "Statistic label size", min = 2, max = 7, value = 3),
      sliderInput("x_angle", "X-label angle", min = 0, max = 70, value = 35),
      ),
      sidebar_section("Text and legend placement",
      helpText("0 is left, 0.5 centred, 1 right."),
      sliderInput("title_hjust", "Title", min = 0, max = 1, value = 0, step = 0.05),
      sliderInput("subtitle_hjust", "Subtitle", min = 0, max = 1, value = 0, step = 0.05),
      sliderInput("caption_hjust", "Methods caption", min = 0, max = 1, value = 0, step = 0.05),
      sliderInput("x_title_hjust", "X-axis title", min = 0, max = 1, value = 0.5, step = 0.05),
      sliderInput("y_title_hjust", "Y-axis title", min = 0, max = 1, value = 0.5, step = 0.05),
      selectInput("legend_position", "Legend position", choices = c("top", "right", "bottom", "left", "inside", "none"), selected = "top"),
      sliderInput("legend_x", "Inside legend x", min = 0, max = 1, value = 0.98),
      sliderInput("legend_y", "Inside legend y", min = 0, max = 1, value = 0.98),
      sliderInput("legend_just_x", "Inside legend anchor x", min = 0, max = 1, value = 1),
      sliderInput("legend_just_y", "Inside legend anchor y", min = 0, max = 1, value = 1),
      ),
      sidebar_section("Animation and PowerPoint",
      sliderInput("animation_fps", "GIF frames per second", min = 1, max = 20, value = 6),
      sliderInput("animation_duration", "GIF duration (seconds)", min = 1, max = 12, value = 4),
      numericInput("animation_dpi", "GIF resolution (DPI)", value = 150, min = 72, max = 300),
      checkboxInput("ppt_editable", "PowerPoint figure is editable vector art", value = TRUE),
      ),
      sidebar_section("Paper style, presets and scripts",
      div(
        class = "paper-style-box",
        tags$strong("Paper style"),
        fluidRow(
          column(6, actionButton("paper_style_save", "Save as paper style")),
          column(6, actionButton("paper_style_forget", "Forget paper style"))
        ),
        div(class = "size-readout", textOutput("paper_style_status", inline = TRUE)),
        helpText(paste0(
          "A paper style keeps today's look -- font, sizes, colours by sample and timepoint name, ",
          "axes, legend, export size -- and applies it every time the app starts, so every figure ",
          "of the paper matches. It leaves the settings that belong to one figure alone: ",
          paste(names(figure_specific_setting_ids), collapse = ", "), "."
        ))
      ),
      fileInput("preset_file", "Load plot preset JSON", accept = ".json"),
      downloadButton("download_preset", "Save plot preset"),
      downloadButton("download_manifest", "Analysis manifest"),
      downloadButton("download_r_script", "Export R script")
      )
    ),
    mainPanel(
      tabsetPanel(
        tabPanel(
          "Plot",
          br(),
          uiOutput("data_status"),
          div(
            id = "figure_area",
            class = "canvas-bar",
            radioButtons("canvas_mode", "Canvas", inline = TRUE, selected = "off", choices = c(
              "Off" = "off",
              "Place legend" = "legend",
              "Move stat labels" = "stats"
            )),
            span(class = "canvas-hint", textOutput("canvas_hint", inline = TRUE)),
            # Client-side only: how large the preview is shown changes no export.
            tags$button(id = "preview_scale", type = "button", class = "btn btn-default btn-sm",
                        `aria-pressed` = "false", "Show at actual size"),
            actionButton("canvas_reset", "Reset placement", class = "canvas-reset btn-sm")
          ),
          div(
            class = "preview-frame",
            plotOutput("cfu_plot", height = "auto", click = "plot_click")
          ),
          div(class = "size-readout", textOutput("figure_size_caption", inline = TRUE)),
          fluidRow(
            column(4, downloadButton("download_png", "PNG")),
            column(4, downloadButton("download_pdf", "PDF")),
            column(4, downloadButton("download_svg", "SVG"))
          ),
          # Legend key: the figure's own legend as a standalone image, in the
          # figure's formats, plus a sentence to paste into the figure legend.
          div(
            class = "legend-key-box",
            div(
              class = "legend-key-row",
              tags$strong("Legend key"),
              downloadButton("download_key_png", "Key PNG"),
              downloadButton("download_key_pdf", "Key PDF"),
              downloadButton("download_key_svg", "Key SVG"),
              checkboxInput("legend_key_on_figure", "Place key on figure", value = FALSE)
            ),
            tags$label(`for` = "legend_text_starter", "Legend text starter"),
            uiOutput("legend_text_ui"),
            tags$button(id = "copy_legend_text", type = "button", class = "btn btn-default btn-sm", "Copy"),
            span(id = "copy_legend_text_status", class = "copy-status")
          ),
          br(),
          fluidRow(
            column(3, downloadButton("download_gif", "Animated GIF")),
            column(3, downloadButton("download_pptx", "PowerPoint")),
            column(4, downloadButton("download_reveal_pptx", "Reveal slides PPT"))
          ),
          br(),
          div(
            class = "bundle-row",
            downloadButton("download_all", "Download everything (.zip)", class = "btn-primary"),
            checkboxInput("bundle_gif", "Include the animated GIF (slow)", value = FALSE),
            span(class = "bundle-hint",
                 "Every figure format, every table, and the files needed to rebuild this exact figure, in one archive with a README listing what is inside.")
          ),
          br(),
          actionButton("copy_plot", "Copy current plot"),
          span(id = "copy_plot_status", class = "copy-status"),
          br(), br(),
          div(
            class = "figure-guide",
            div(
              class = "guide-card",
              span(class = "guide-label", "Publication"),
              span(class = "guide-text", "Set exact inches, DPI, axis limits, tick spacing, fonts, and legend position before export.")
            ),
            div(
              class = "guide-card",
              span(class = "guide-label", "Editable"),
              span(class = "guide-text", "Use SVG/PDF for vector editing or PowerPoint with editable vector art when rvg is installed.")
            ),
            div(
              class = "guide-card",
              span(class = "guide-label", "Reusable"),
              span(class = "guide-text", "Size presets keep figure geometry consistent across CFU projects, talks, and manuscript panels.")
            )
          )
        ),
        tabPanel("Cleaned data", br(), DTOutput("cleaned_table"), downloadButton("download_cleaned", "Download cleaned CSV")),
        tabPanel("Summary", br(), DTOutput("summary_table"), downloadButton("download_summary", "Download summary CSV")),
        tabPanel("Figure QA", br(), DTOutput("figure_qa_table"), downloadButton("download_figure_qa", "Download figure QA CSV")),
        tabPanel(
          "QC",
          br(),
          h4("Source checks"),
          DTOutput("raw_qc_table"),
          h4("Replicate groups"),
          DTOutput("replicate_qc_table"),
          downloadButton("download_qc", "Download QC CSV"),
          # CPS-6: advisory only. Nothing here switches a test.
          h4("Spread and distribution (advisory)"),
          div(class = "lab-tip", uiOutput("assumption_note")),
          DTOutput("assumption_table"),
          downloadButton("download_assumptions", "Download diagnostics CSV")
        ),
        tabPanel("Statistics", br(), DTOutput("stats_table"), downloadButton("download_stats", "Download current stats CSV")),
        tabPanel(
          "ANOVA", br(),
          # CPS-7: state the relationship rather than letting the layout imply one.
          div(class = "lab-tip", htmlOutput("omnibus_relationship")),
          DTOutput("anova_table"), downloadButton("download_anova", "Download ANOVA CSV")
        )
      )
    )
  ),
  div(
    class = "bench-strip",
    div(
      class = "bench-card",
      div(class = "bench-art", div(class = "pipette")),
      span(class = "bench-title", "Import replicate rows"),
      p(class = "bench-text", "Map your sample, treatment, time, replicate, and CFU columns without reshaping the file first.")
    ),
    div(
      class = "bench-card",
      div(
        class = "bench-art",
        div(
          class = "mini-plate",
          span(style = "--x: 18%; --y: 22%; --c: #6aa6a1;"),
          span(style = "--x: 58%; --y: 18%; --c: #d66b63;"),
          span(style = "--x: 42%; --y: 50%; --c: #31535a;"),
          span(style = "--x: 67%; --y: 62%; --c: #4c78a8;")
        )
      ),
      span(class = "bench-title", "Check the experiment"),
      p(class = "bench-text", "QC cards flag replicate structure before you trust error bars, comparisons, or exported tables.")
    ),
    div(
      class = "bench-card",
      div(
        class = "bench-art",
        div(
          class = "mini-bars",
          span(style = "--h: 22px; --c: #7aa6c2;"),
          span(style = "--h: 42px; --c: #4c78a8;"),
          span(style = "--h: 31px; --c: #d66b63;"),
          span(style = "--h: 54px; --c: #6aa6a1;")
        )
      ),
      span(class = "bench-title", "Export editable figures"),
      p(class = "bench-text", "Download SVG, PDF, high-DPI PNG, or PowerPoint with editable vector art when rvg is installed.")
    )
  )
)

server <- function(input, output, session) {
  output$app_version_line <- renderText(app_version_line())

  active_source <- reactiveVal("demo")

  # Table layout belongs to the file in front of the user, so a new file (or
  # the demo data) starts from automatic detection again. The choice is held
  # here rather than read straight from the input, so a layout forced for the
  # previous file is never applied to the next one, not even for one flush.
  layout_choice <- reactiveVal("auto")
  reset_layout <- function() {
    layout_choice("auto")
    updateSelectInput(session, "table_layout", selected = "auto")
  }
  observeEvent(input$table_layout, {
    layout_choice(if (isTRUE(input$table_layout %in% TABLE_LAYOUTS)) input$table_layout else "auto")
  })

  observeEvent(input$use_demo, {
    active_source("demo")
    reset_layout()
  })

  observeEvent(input$file, {
    active_source("upload")
    reset_layout()
  })

  output$layout_ui <- renderUI({
    tagList(
      selectInput("table_layout", "Table layout", choices = TABLE_LAYOUTS, selected = "auto"),
      helpText("Long: one row per plate. Wide: one column per sample (replicates as repeated ",
               "columns or stacked blocks of rows), or one row per sample with replicates in columns.")
    )
  })

  # Sheets of an uploaded workbook; the menu appears only when there is a choice.
  upload_sheets <- reactive({
    if (!identical(active_source(), "upload") || is.null(input$file)) return(character(0))
    ext <- tolower(tools::file_ext(input$file$name %||% input$file$datapath))
    if (!(ext %in% c("xlsx", "xlsm", "xls")) || !requireNamespace("readxl", quietly = TRUE)) return(character(0))
    tryCatch(readxl::excel_sheets(input$file$datapath), error = function(e) character(0))
  })

  output$sheet_ui <- renderUI({
    sheets <- upload_sheets()
    if (length(sheets) < 2) return(NULL)
    selectInput("excel_sheet", "Sheet", choices = sheets, selected = sheets[1])
  })

  # The import: the long table, the role guesses, and the one description of
  # how the file was read. Never raises; a file that cannot be read comes back
  # as ok = FALSE with a sentence.
  import_result <- reactive({
    fmt <- input$csv_format %||% "auto"
    if (identical(active_source(), "upload") && !is.null(input$file)) {
      import_cfu_file(input$file$datapath, input$file$name %||% basename(input$file$datapath),
                      csv_format = fmt, sheet = input$excel_sheet, layout = layout_choice())
    } else if (!file.exists(demo_file)) {
      import_failure("Upload a CSV or restore the dummy example data file.")
    } else {
      import_cfu_file(demo_file, demo_file, csv_format = fmt, layout = layout_choice())
    }
  })

  raw_data <- reactive({
    res <- import_result()
    validate(need(isTRUE(res$ok), res$message %||% "The file could not be read."))
    raw <- res$data
    attr(raw, "csv_format") <- res$info$csv_format
    attr(raw, "import") <- res$info
    raw
  })

  import_info <- reactive(attr(raw_data(), "import"))

  data_source_label <- reactive({
    if (identical(active_source(), "upload") && !is.null(input$file)) {
      paste0("Using uploaded file: ", input$file$name, ".")
    } else {
      "Using synthetic dummy example data."
    }
  })

  column_mapping <- reactive({
    cols <- names(raw_data())
    picks <- list(sample = input$col_sample, concentration = input$col_conc, time = input$col_time,
                  replicate = input$col_rep, cfu = input$col_cfu)
    bio <- input$col_bio_rep %||% "__same__"
    # D1. When a new file replaces the loaded one, the column menus still hold
    # the OLD file's names for a flush or more. A mapping that names a column
    # this table does not have is not ready yet -- it is never handed on.
    req(!any(vapply(picks, is.null, logical(1))))
    known <- function(v, also = character(0)) length(v) == 1 && !is.na(v) && v %in% c(cols, also)
    req(known(picks$sample, ""), known(picks$cfu, ""),
        known(picks$concentration, NONE_COLUMN), known(picks$time, NONE_COLUMN),
        known(picks$replicate, NONE_COLUMN), known(bio, c("__same__", NONE_COLUMN)))
    # D6. The sample and CFU columns are the two the app cannot do without.
    unassigned <- c(if (!nzchar(picks$sample)) "sample", if (!nzchar(picks$cfu)) "CFU")
    validate(need(length(unassigned) == 0, unassigned_roles_message(cols, unassigned)))
    # Resolve the sentinels to a real column name or to NA. Everything
    # downstream sees only "a column, or none".
    none_to_na <- function(v) if (identical(v, NONE_COLUMN)) NA_character_ else v
    replicate <- none_to_na(picks$replicate)
    bio <- if (identical(bio, "__none__")) NA_character_
           else if (identical(bio, "__same__")) replicate
           else bio
    list(
      sample = picks$sample,
      concentration = none_to_na(picks$concentration),
      time = none_to_na(picks$time),
      replicate = replicate,
      bio_replicate = bio,
      cfu = picks$cfu
    )
  })

  # What the import says about the file, plus what the mapping adds to it.
  import_notes <- reactive({
    res <- import_result()
    if (!isTRUE(res$ok)) return(list(ok = FALSE, text = res$message %||% "The file could not be read."))
    mapping <- tryCatch(column_mapping(), shiny.silent.error = function(e) e)
    if (inherits(mapping, "error")) {
      # Waiting for the menus says nothing; a role nobody could assign says why.
      msg <- conditionMessage(mapping)
      return(list(ok = !nzchar(msg), text = if (nzchar(msg)) msg else import_sentences(res$info)))
    }
    used <- unlist(mapping[c("sample", "concentration", "time", "replicate", "bio_replicate", "cfu")])
    unused <- setdiff(names(res$data), used)
    list(ok = TRUE, text = c(
      import_sentences(res$info, mapping),
      if (!role_is_none(mapping$time)) time_unit_sentence(
        mapping$time, res$data[[mapping$time]], time_unit_used(), isTRUE(input$append_time_unit)),
      if (length(unused) > 0 && length(roles_set_to_none(mapping)) > 0)
        paste0("Not used: ", quote_names(unused), ".")
    ))
  })

  output$import_banner <- renderUI({
    notes <- import_notes()
    if (!isTRUE(notes$ok)) return(div(class = "lab-tip warn", notes$text))
    if (length(notes$text) == 0) return(NULL)
    div(class = "lab-tip ok", lapply(notes$text, function(t) div(t)))
  })

  # What a loaded preset still has to hand to the controls that are rebuilt.
  # Read isolated, and an entry is dropped as soon as its input shows it, so the
  # user's later choices stand.
  pending_settings <- reactiveVal(list())
  # Replicate matching is a claim about the file it was made for, not the next.
  observeEvent(input$file, {
    p <- pending_settings()
    pending_settings(p[setdiff(names(p), "surv_match_replicates")])
  }, priority = 20)
  observe({
    p <- pending_settings()
    ids <- intersect(names(p), rebuilt_setting_ids)
    same <- function(a, b) identical(as.character(a), as.character(b)) || (length(a) == 1 && is.na(a) && (b %in% "NA" || is.na(b)))
    done <- vapply(ids, function(id) !is.null(input[[id]]) && isTRUE(same(input[[id]], p[[id]])), logical(1))
    if (any(done)) pending_settings(p[setdiff(names(p), ids[done])])
  })

  # Axis limits last typed for each kind of axis, so a change of plot mode that
  # keeps the axis keeps its limits.
  axis_limits <- new.env(parent = emptyenv())
  observeEvent(list(input$y_min, input$y_max), {
    assign(axis_kind_of(input$plot_mode, input$y_mode), list(y_min = input$y_min, y_max = input$y_max), envir = axis_limits)
  }, ignoreInit = TRUE)
  axis_limit_value <- function(id, kind, default) {
    p <- isolate(pending_settings())
    if (id %in% names(p) && identical(p$axis_kind, kind)) return(suppressWarnings(as.numeric(p[[id]] %||% NA)))
    seen <- axis_limits[[kind]]
    if (is.null(seen)) default else suppressWarnings(as.numeric(seen[[id]] %||% NA))
  }

  output$axis_limit_ui <- renderUI({
    kind <- axis_kind_of(input$plot_mode, input$y_mode)
    if (identical(input$plot_mode, "survival")) {
      return(tagList(
        selectInput("surv_scale", "Survival axis shown as", choices = c(
          "log10 survival ratio" = "log10",
          "Fold change" = "fold",
          "Percent of baseline" = "percent"
        ), selected = kept_choice(isolate(pending_settings())$surv_scale %||% isolate(input$surv_scale), NULL,
                                  c("log10", "fold", "percent"), "log10")),
        helpText("All three are the same numbers with different tick labels, so switching never rescales the data. Fold change and percent are read on a log spacing, which is why they are not offered on a linear axis."),
        numericInput("y_min", "Y minimum (log10 ratio)", value = axis_limit_value("y_min", kind, NA)),
        numericInput("y_max", "Y maximum (log10 ratio)", value = axis_limit_value("y_max", kind, NA)),
        helpText("Enter log10 ratios: -1 is a 10-fold drop, 0 is no change, 1 is a 10-fold rise.")
      ))
    }
    if (input$y_mode == "raw_log_axis") {
      tagList(
        numericInput("y_min", "Y minimum (raw CFU)", value = axis_limit_value("y_min", kind, NA)),
        numericInput("y_max", "Y maximum (raw CFU)", value = axis_limit_value("y_max", kind, NA)),
        helpText("For raw CFU on a log axis, enter raw CFU values such as 1e3 or 1e9. Major/minor tick spacing is entered in log10 intervals.")
      )
    } else {
      tagList(
        numericInput("y_min", "Y minimum (log10 CFU)", value = axis_limit_value("y_min", kind, 0)),
        numericInput("y_max", "Y maximum (log10 CFU)", value = axis_limit_value("y_max", kind, NA)),
        helpText("For log10(CFU), enter log10 values such as 0, 8, 10, or 12. Major/minor tick spacing uses the same log10 units.")
      )
    }
  })

  observeEvent(input$auto_y_axis, {
    if (identical(input$plot_mode, "survival")) {
      # A survival axis is read against the no-change line, so it is framed
      # symmetrically about it: an equal drop and rise must look equal.
      span <- tryCatch({
        sm <- current_summary()
        if (is.null(sm) || nrow(sm) == 0) NULL else range(c(sm$ymin, sm$ymax), finite = TRUE)
      }, error = function(e) NULL)
      if (is.null(span) || !all(is.finite(span))) {
        updateNumericInput(session, "y_min", value = NA)
        updateNumericInput(session, "y_max", value = NA)
        return()
      }
      reach <- max(abs(span), 0.25)
      reach <- ceiling((reach * 1.12) * 4) / 4
      updateNumericInput(session, "y_min", value = -reach)
      updateNumericInput(session, "y_max", value = reach)
      return()
    }
    # Bars must keep their baseline -- a bar chart cropped away from zero
    # misstates every ratio the reader takes off it. Points carry no such
    # promise, so they can be framed around the data.
    if (identical(input$chart_geom %||% "bar", "bar")) {
      updateNumericInput(session, "y_min", value = if (identical(input$y_mode, "log10")) 0 else NA)
      updateNumericInput(session, "y_max", value = NA)
      return()
    }
    span <- tryCatch({
      sumdat <- current_summary()
      if (is.null(sumdat) || nrow(sumdat) == 0) NULL else range(c(sumdat$ymin, sumdat$ymax), finite = TRUE)
    }, error = function(e) NULL)
    if (is.null(span) || !all(is.finite(span)) || span[1] >= span[2]) {
      updateNumericInput(session, "y_min", value = NA)
      updateNumericInput(session, "y_max", value = NA)
      return()
    }
    if (identical(input$y_mode, "log10")) {
      pad <- max(0.25, diff(span) * 0.18)
      updateNumericInput(session, "y_min", value = floor((span[1] - pad) * 2) / 2)
      updateNumericInput(session, "y_max", value = ceiling((span[2] + pad) * 2) / 2)
    } else {
      updateNumericInput(session, "y_min", value = signif(span[1] / 3, 2))
      updateNumericInput(session, "y_max", value = signif(span[2] * 3, 2))
    }
  })

  observeEvent(input$preset_publication, {
    updateSelectInput(session, "comparison", selected = "auto")
    updateRadioButtons(session, "label_kind", selected = "stars")
    updateCheckboxInput(session, "show_ns", value = FALSE)
    updateCheckboxInput(session, "show_points", value = TRUE)
    updateSelectInput(session, "error_type", selected = "SD")
    updateSelectInput(session, "variation_display", selected = "errorbar")
    updateCheckboxInput(session, "show_subtitle", value = TRUE)
    updateSelectInput(session, "plot_theme", selected = "classic")
    updateCheckboxInput(session, "plot_box", value = FALSE)
    updateCheckboxInput(session, "show_y_ticks", value = TRUE)
    updateCheckboxInput(session, "show_minor_y_ticks", value = FALSE)
    updateCheckboxInput(session, "show_y_grid", value = FALSE)
    updateCheckboxInput(session, "show_minor_y_grid", value = FALSE)
    updateSliderInput(session, "font_size", value = 11)
    updateSliderInput(session, "title_size", value = 14)
    updateSliderInput(session, "stat_size", value = 3)
    updateSliderInput(session, "bar_outline_width", value = 0.25)
    updateSliderInput(session, "errorbar_width", value = 0.55)
    updateSelectInput(session, "legend_position", selected = "top")
    updateTextInput(session, "plot_subtitle", value = "Stars show BH-adjusted comparisons: * q<0.05, ** q<0.01, *** q<0.001")
  })

  observeEvent(input$preset_clean, {
    updateSelectInput(session, "comparison", selected = "none")
    updateCheckboxInput(session, "show_subtitle", value = FALSE)
    updateCheckboxInput(session, "show_ns", value = FALSE)
    updateSelectInput(session, "variation_display", selected = "errorbar")
    updateSelectInput(session, "plot_theme", selected = "boxed")
    updateCheckboxInput(session, "plot_box", value = TRUE)
    updateCheckboxInput(session, "show_y_ticks", value = TRUE)
    updateCheckboxInput(session, "show_y_grid", value = TRUE)
    updateSliderInput(session, "font_size", value = 12)
    updateSliderInput(session, "title_size", value = 15)
  })

  observeEvent(input$apply_okabe_ito, {
    # Okabe-Ito in level order to the samples and timepoints loaded now. Names
    # not in this CSV keep whatever colour the registry holds for them.
    lv <- current_levels()
    reg <- colour_registry()
    for (kind in c("samples", "times")) {
      for (i in seq_along(lv[[kind]])) {
        nm <- lv[[kind]][i]
        col <- okabe_ito[((i - 1) %% length(okabe_ito)) + 1]
        reg[[kind]][[nm]] <- col
        updateColourInput(session, colour_input_id(kind, nm), value = col)
      }
    }
    colour_registry(reg)
    updateColourInput(session, "single_color", value = okabe_ito[1])
    showNotification("Applied Okabe-Ito colorblind-safe palette.", type = "message")
  })

  # --- Figure geometry -------------------------------------------------------
  # Canonical geometry is always inches; input$download_* holds whatever unit the
  # user is currently typing in.
  panel_mode <- reactive(identical(input$size_mode %||% "total", "panel"))

  # In panel mode the width/height boxes describe the DATA AREA, so the figure
  # size stops being an input and becomes a consequence.
  requested_width  <- reactive(size_to_inches(input$download_width,  input$size_units %||% "in", fallback = 8.2))
  requested_height <- reactive(size_to_inches(input$download_height, input$size_units %||% "in", fallback = 4.8))

  export_width  <- reactive(if (panel_mode()) figure_geometry()$width  else requested_width())
  export_height <- reactive(if (panel_mode()) figure_geometry()$height else requested_height())
  export_dpi <- reactive({
    d <- suppressWarnings(as.numeric(input$download_dpi))
    if (length(d) != 1 || is.na(d) || !is.finite(d) || d < 72) 600 else d
  })

  # Flipping the unit selector must not resize the figure, so convert the
  # numbers in the boxes to keep the physical size fixed.
  size_units_previous <- reactiveVal("in")
  observeEvent(input$size_units, {
    old <- size_units_previous()
    new <- input$size_units
    if (identical(old, new)) return()
    convert <- function(x) {
      x <- suppressWarnings(as.numeric(x))
      if (length(x) != 1 || is.na(x) || !is.finite(x)) return(x)
      if (identical(new, "mm")) round(x * MM_PER_INCH, 1) else round(x / MM_PER_INCH, 2)
    }
    updateNumericInput(session, "download_width", value = convert(input$download_width))
    updateNumericInput(session, "download_height", value = convert(input$download_height))
    size_units_previous(new)
  }, ignoreInit = TRUE)

  # Presets are written in inches, so convert on the way in if the user is in mm.
  set_figure_size <- function(width_in, height_in, dpi = 600) {
    # The presets are journal FIGURE widths. In panel mode the boxes mean the
    # data area, so hand back the panel that yields that figure rather than
    # silently reinterpreting a 89 mm figure as an 89 mm panel.
    if (isTRUE(panel_mode())) {
      geo <- tryCatch(figure_geometry(), error = function(e) NULL)
      if (!is.null(geo) && is.finite(geo$width) && is.finite(geo$height)) {
        deco_w <- max(geo$width - requested_width(), 0)
        deco_h <- max(geo$height - requested_height(), 0)
        width_in <- max(width_in - deco_w, 0.5)
        height_in <- max(height_in - deco_h, 0.5)
      }
    }
    to_display <- function(x) if (identical(input$size_units %||% "in", "mm")) round(x * MM_PER_INCH, 1) else round(x, 2)
    updateNumericInput(session, "download_width", value = to_display(width_in))
    updateNumericInput(session, "download_height", value = to_display(height_in))
    updateNumericInput(session, "download_dpi", value = dpi)
  }

  output$figure_size_readout <- renderText({
    if (!panel_mode()) return(format_figure_size(export_width(), export_height(), export_dpi()))
    geo <- figure_geometry()
    paste0(
      "Panel pinned at ",
      sprintf("%.2f x %.2f in (%.0f x %.0f mm)", requested_width(), requested_height(),
              requested_width() * MM_PER_INCH, requested_height() * MM_PER_INCH),
      "  ->  figure ", format_figure_size(geo$width, geo$height, export_dpi()),
      if (isTRUE(geo$unresolved > 0)) "  [some layout cells have no fixed size; check the export]" else ""
    )
  })

  output$figure_size_caption <- renderText({
    paste0(
      if (panel_mode()) "Panel fixed; figure sized around it. " else "",
      "Preview drawn at the export geometry: ",
      format_figure_size(export_width(), export_height(), export_dpi())
    )
  })

  observeEvent(input$size_nature_single, set_figure_size(89 / MM_PER_INCH, 70 / MM_PER_INCH, 600))
  observeEvent(input$size_nature_double, set_figure_size(183 / MM_PER_INCH, 110 / MM_PER_INCH, 600))

  observeEvent(input$size_single_col, {
    set_figure_size(3.35, 2.65, 600)
  })

  observeEvent(input$size_double_col, {
    set_figure_size(7.0, 4.2, 600)
  })

  observeEvent(input$size_square, {
    set_figure_size(4.5, 4.5, 600)
  })

  # One path for every way settings arrive: an uploaded preset, the paper style
  # at startup, the paper style just saved. `skip` names settings to leave
  # alone (a paper style skips figure_specific_setting_ids). Returns the
  # settings it sent to the inputs, id -> value.
  apply_preset_settings <- function(settings, session, skip = character(0)) {
    applied <- list()
    for (id in setdiff(intersect(names(settings), plot_setting_ids), skip)) {
      value <- settings[[id]]
      if (id %in% select_setting_ids) {
        updateSelectInput(session, id, selected = value)
      } else if (id %in% radio_setting_ids) {
        updateRadioButtons(session, id, selected = value)
      } else if (id %in% checkbox_setting_ids) {
        updateCheckboxInput(session, id, value = isTRUE(value))
      } else if (id %in% text_setting_ids) {
        updateTextInput(session, id, value = as.character(value %||% ""))
      } else if (id %in% numeric_setting_ids) {
        updateNumericInput(session, id, value = suppressWarnings(as.numeric(value)))
      } else if (id %in% colour_setting_ids) {
        updateColourInput(session, id, value = as.character(value))
      } else if (id %in% slider_setting_ids) {
        updateSliderInput(session, id, value = suppressWarnings(as.numeric(value)))
      }
      applied[[id]] <- value
    }
    rebuilt <- applied[intersect(names(applied), rebuilt_setting_ids)]
    if (length(rebuilt) > 0) {
      rebuilt$axis_kind <- axis_kind_of(settings$plot_mode %||% isolate(input$plot_mode),
                                        settings$y_mode %||% isolate(input$y_mode))
      pending_settings(rebuilt)
    }
    if (!is.null(settings$bar_palette) && length(settings$bar_palette) > 0) {
      pal <- unlist(settings$bar_palette)
      for (key in names(pal)) {
        updateColourInput(session, bar_color_input_id(key), value = unname(pal[[key]]))
      }
    }
    # Sample and timepoint colours merge into the registry BY NAME. Names the
    # current CSV lacks are kept, so a paper-wide palette can name every strain.
    lv <- isolate(current_levels())
    reg <- isolate(colour_registry())
    legacy_note <- character(0)
    for (kind in c("samples", "times")) {
      pal <- unlist(settings[[if (identical(kind, "samples")) "sample_palette" else "time_palette"]])
      if (length(pal) > 0 && !is.null(names(pal))) {
        # Names a preset or paper style colours are the paper's: they stay when
        # the demo data or a unit label goes.
        demo_colours[[kind]] <- unlist(demo_colours[[kind]])[setdiff(names(demo_colours[[kind]]), names(pal))]
        if (identical(kind, "times")) time_labels_now$kept <- union(time_labels_now$kept, names(pal))
        for (nm in names(pal)) {
          reg[[kind]][[nm]] <- as.character(pal[[nm]])
          if (nm %in% lv[[kind]]) updateColourInput(session, colour_input_id(kind, nm), value = as.character(pal[[nm]]))
        }
        applied[[if (identical(kind, "samples")) "sample_palette" else "time_palette"]] <- as.list(pal)
        next
      }
      # Presets from before 0.4.0 numbered their two colours. They go to the
      # first and second level loaded now, which is what they coloured then.
      old_ids <- if (identical(kind, "samples")) c("sample_color_1", "sample_color_2")
                 else c("time_color_1", "time_color_2")
      old <- lapply(old_ids, function(id) settings[[id]])
      if (all(vapply(old, is.null, logical(1)))) next
      targets <- character(0)
      for (k in seq_along(old)) {
        if (is.null(old[[k]]) || length(lv[[kind]]) < k) next
        nm <- lv[[kind]][k]
        reg[[kind]][[nm]] <- as.character(old[[k]])[1]
        updateColourInput(session, colour_input_id(kind, nm), value = as.character(old[[k]])[1])
        targets <- c(targets, nm)
      }
      legacy_note <- c(legacy_note, paste0(
        if (identical(kind, "samples")) "sample" else "timepoint", " colours went to ",
        if (length(targets) > 0) paste(targets, collapse = " and ") else "nothing (no data loaded)"
      ))
    }
    colour_registry(reg)
    # The width and height arrive in the preset's units. Tell the unit
    # converter those units are already in force, or switching the selector
    # would "convert" the preset's numbers a second time.
    if (!is.null(applied$size_units)) size_units_previous(as.character(applied$size_units))
    if (length(legacy_note) > 0) {
      tryCatch(showNotification(paste0(
        "This preset is from before 0.4.0 and numbers its colours; they were given to the first ",
        "and second names loaded now: ", paste(legacy_note, collapse = "; "), "."
      ), type = "warning", duration = 10, session = session), error = function(e) NULL)
    }
    invisible(applied)
  }

  # The settings as a preset or a paper style saves them. A time unit the app
  # read from this file's header is left out: it describes the file, and the next
  # file has a header of its own. A unit the user typed is saved.
  saved_settings_payload <- function() {
    reg <- colour_registry()
    payload <- plot_settings_payload(input, reg$samples, reg$times)
    if (time_unit_is_auto()) payload$settings$time_unit <- NULL
    payload
  }

  # What the last preset or paper style actually set, for the record and tests.
  last_applied_settings <- reactiveVal(NULL)

  observeEvent(input$preset_file, {
    req(input$preset_file)
    validate(need(requireNamespace("jsonlite", quietly = TRUE), "Package jsonlite is required to load plot presets."))
    preset <- tryCatch(
      jsonlite::read_json(input$preset_file$datapath, simplifyVector = TRUE),
      error = function(e) {
        showNotification(paste("Preset could not be read:", conditionMessage(e)), type = "error")
        NULL
      }
    )
    if (is.null(preset)) return()
    settings <- settings_from_json(preset)
    if (is.null(settings)) {
      showNotification("That file holds no CFU Plot Studio settings, so nothing was applied.", type = "error", duration = 8)
      return()
    }
    applied <- tryCatch(apply_preset_settings(settings, session), error = function(e) e)
    if (inherits(applied, "error")) {
      showNotification(paste0("The preset could not be applied: ", conditionMessage(applied)), type = "error", duration = 10)
      return()
    }
    last_applied_settings(applied)
    showNotification("Plot preset loaded.", type = "message")
  })

  # --- Paper style -----------------------------------------------------------
  # Today's settings saved beside the app and applied at every start, so every
  # figure of one paper comes out in the same style from any CSV.
  no_paper_style_text <- "No paper style saved. Save as paper style keeps today's settings for every figure of the paper."
  paper_style_status <- reactiveVal(
    if (file.exists(paper_style_path())) paste0("Paper style: ", paper_style_path()) else no_paper_style_text
  )
  output$paper_style_status <- renderText(paper_style_status())

  load_paper_style <- function() {
    path <- paper_style_path()
    if (!file.exists(path)) {
      paper_style_status(no_paper_style_text)
      return(invisible(NULL))
    }
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      paper_style_status(paste0("Paper style at ", path, " needs the jsonlite package to load."))
      return(invisible(NULL))
    }
    style <- tryCatch(jsonlite::read_json(path, simplifyVector = TRUE), error = function(e) NULL)
    if (is.null(style)) {
      paper_style_status(paste0("Paper style at ", path, " could not be read; nothing was applied."))
      return(invisible(NULL))
    }
    settings <- settings_from_json(style)
    applied <- if (is.null(settings)) NULL else tryCatch(
      # Matching replicates is a claim about how one experiment was run, and it
      # moves the p values: never switched on by a style.
      apply_preset_settings(settings, session, skip = c(unname(figure_specific_setting_ids), "surv_match_replicates")),
      error = function(e) NULL)
    if (is.null(applied)) {
      paper_style_status(paste0("Paper style at ", path, " is damaged or is not a paper style; the app defaults are in use. ",
                                "Save as paper style replaces it."))
      return(invisible(NULL))
    }
    last_applied_settings(applied)
    paper_style_status(paste0("Paper style: ", path, ", saved ", style$created_at %||% "at an unknown time"))
    invisible(applied)
  }

  # After the first flush, so the inputs the style updates exist in the page.
  session$onFlushed(function() isolate(load_paper_style()), once = TRUE)

  observeEvent(input$paper_style_save, {
    if (!requireNamespace("jsonlite", quietly = TRUE)) {
      showNotification("Package jsonlite is required to save a paper style.", type = "error")
      return()
    }
    path <- paper_style_path()
    payload <- saved_settings_payload()
    payload <- c(payload[1], list(kind = "paper_style"), payload[-1])
    written <- tryCatch({
      dir.create(dirname(path), recursive = TRUE, showWarnings = FALSE)
      writeLines(jsonlite::toJSON(payload, pretty = TRUE, auto_unbox = TRUE, null = "null"), path)
      TRUE
    }, error = function(e) conditionMessage(e))
    if (!isTRUE(written)) {
      showNotification(paste0("The paper style could not be written to ", path, ": ", written), type = "error")
      return()
    }
    load_paper_style()
    showNotification(paste0("Paper style saved to ", path, ". It is applied every time the app starts."),
                     type = "message", duration = 8)
  })

  observeEvent(input$paper_style_forget, {
    path <- paper_style_path()
    if (!file.exists(path)) {
      paper_style_status(no_paper_style_text)
      showNotification("No paper style is saved.", type = "message")
      return()
    }
    showModal(modalDialog(
      title = "Forget the paper style?",
      paste0("This deletes ", path, ". The figure in front of you keeps its settings; ",
             "the next session starts from the app defaults."),
      footer = tagList(modalButton("Keep it"), actionButton("paper_style_forget_confirm", "Forget paper style")),
      easyClose = TRUE
    ))
  })

  observeEvent(input$paper_style_forget_confirm, {
    path <- paper_style_path()
    gone <- !file.exists(path) || isTRUE(file.remove(path))
    removeModal()
    if (gone) {
      paper_style_status(no_paper_style_text)
      showNotification(paste0("Paper style forgotten; ", path, " deleted."), type = "message")
    } else {
      showNotification(paste0("Could not delete ", path, "."), type = "error")
    }
  })

  output$mapping_ui <- renderUI({
    res <- import_result()
    # A file that could not be read has no columns to map; the banner says why.
    if (!isTRUE(res$ok)) return(NULL)
    cols <- names(res$data)
    guess <- res$roles
    # Treatment, time and replicate may be absent from a file. The sample and
    # the CFU column may not, so a guess that found none asks instead of
    # settling on the first column.
    optional <- c("(none in this file)" = NONE_COLUMN, setNames(as.list(cols), cols))
    required <- function(sel) if (nzchar(sel)) cols else c("Choose a column" = "", setNames(as.list(cols), cols))
    tagList(
      helpText("Only the sample and CFU columns are required. Treatment, time and replicate ",
               "can each be set to (none in this file)."),
      selectInput("col_sample", "Sample/vector column", choices = required(guess$sample), selected = guess$sample),
      selectInput("col_conc", "Treatment/dose/condition column", choices = optional, selected = guess$concentration),
      selectInput("col_time", "Time column", choices = optional, selected = guess$time),
      selectInput("col_rep", "Replicate column", choices = optional, selected = guess$replicate),
      # The unit of replication is a claim about how the experiment was run, and
      # the CSV cannot settle it: four rows sharing a replicate label are four
      # plates of one culture in some files and four cultures in others. The app
      # refuses to guess, because guessing wrong multiplies n by the number of
      # plates and moves every p-value with it.
      selectInput(
        "col_bio_rep", "Biological replicate column",
        choices = c(
          "Same as the replicate column above" = "__same__",
          "None in this file - technical replicates only" = "__none__",
          setNames(as.list(cols), cols)
        ),
        selected = "__same__"
      ),
      helpText(
        "Which column identifies INDEPENDENT cultures. Rows that share a value here are ",
        "technical repeats of one biological replicate and are averaged on the log10 scale ",
        "before any test, so n counts cultures, not plates."
      ),
      selectInput("col_cfu", "CFU column", choices = required(guess$cfu), selected = guess$cfu)
    )
  })

  # --- Canvas placement ------------------------------------------------------
  # Nudges are keyed by annotation identity, not row number, so they survive a
  # filter change, a re-render and a preset round-trip.
  canvas <- reactiveValues(ann_offsets = list(), selected = NULL)

  output$canvas_hint <- renderText({
    switch(
      input$canvas_mode %||% "off",
      legend = if (identical(input$bar_color_mode %||% "group", "manual") && !isTRUE(input$legend_key_on_figure)) {
        # Per-bar colouring hides the fill legend, so there is nothing to place
        # and a click would look like it did nothing.
        "This figure has no legend to place: per-bar colouring hides it. Switch Bar colouring back to 'By group' first."
      } else if (identical(input$legend_position %||% "top", "none") && !isTRUE(input$legend_key_on_figure)) {
        "The legend is set to 'none'. Choose another legend position first."
      } else {
        "Click anywhere on the figure to put the legend there."
      },
      stats = if (nrow(current_annotation()) == 0) {
        "No statistic labels on this figure yet. Choose a comparison, or switch on 'Show ns labels'."
      } else if (is.null(canvas$selected)) {
        "Click a statistic label to pick it up."
      } else {
        paste0("Carrying \"", canvas$selected$label, "\" - click where it should go.")
      },
      "Canvas editing is off. Pick a mode to place the legend or move statistic labels by clicking."
    )
  })

  observeEvent(input$canvas_mode, {
    canvas$selected <- NULL
  })

  observeEvent(input$plot_click, {
    mode <- input$canvas_mode %||% "off"
    if (identical(mode, "off")) return()
    click <- input$plot_click
    if (is.null(click)) return()

    if (identical(mode, "legend")) {
      facets <- if (identical(input$plot_mode, "combined")) levels(droplevels(plot_data()$time_min)) else character(0)
      panel <- match(as.character(click$panelvar1 %||% NA), facets)
      if (is.na(panel)) { panel <- 1; facets <- character(0) }
      # theme_classic's panel spacing is half the base font size, in points.
      at <- click_in_panels(click, panel, max(1, length(facets)),
                            gap = (input$font_size %||% 11) / 2 / 72 * PREVIEW_PPI)
      if (is.null(at)) return()
      rel_x <- at$x
      rel_y <- at$y
      updateSelectInput(session, "legend_position", selected = "inside")
      updateSliderInput(session, "legend_x", value = round(rel_x, 2))
      updateSliderInput(session, "legend_y", value = round(rel_y, 2))
      # Anchor on the centre so the legend lands under the cursor rather than
      # hanging by a corner from it.
      updateSliderInput(session, "legend_just_x", value = 0.5)
      updateSliderInput(session, "legend_just_y", value = 0.5)
      return()
    }

    ann <- current_annotation()
    # Labels in another facet can share the same x and y; the click names its facet.
    if (is.null(canvas$selected) && !is.null(click$panelvar1) && "time_min" %in% names(ann)) {
      ann <- ann[as.character(ann$time_min) %in% as.character(click$panelvar1), , drop = FALSE]
    }
    if (nrow(ann) == 0) {
      showNotification("There are no statistic labels on this figure to move.", type = "warning")
      return()
    }
    if (is.null(canvas$selected)) {
      # Pick up the nearest label. Distances are normalised by the axis ranges so
      # x and y contribute comparably despite completely different units.
      dom <- click$domain
      xr <- if (is.null(dom)) 1 else (dom$right - dom$left)
      yr <- if (is.null(dom)) 1 else (dom$top - dom$bottom)
      d <- sqrt(((ann$x_pos - click$x) / xr)^2 + ((ann$y - click$y) / yr)^2)
      i <- which.min(d)
      if (length(i) == 0 || !is.finite(d[i]) || d[i] > 0.25) {
        showNotification("No statistic label near that click.", type = "warning")
        return()
      }
      canvas$selected <- list(key = annotation_key(ann[i, ]), label = ann$label[i])
    } else {
      keys <- annotation_key(ann)
      i <- match(canvas$selected$key, keys)
      if (is.na(i)) {
        canvas$selected <- NULL
        return()
      }
      prev <- canvas$ann_offsets[[canvas$selected$key]] %||% list(dx = 0, dy = 0)
      # The stored offset is relative to the label's automatic position, so
      # subtract the offset already applied before recording the new one.
      canvas$ann_offsets[[canvas$selected$key]] <- list(
        dx = (prev$dx %||% 0) + (click$x - ann$x_pos[i]),
        dy = (prev$dy %||% 0) + (click$y - ann$y[i])
      )
      canvas$selected <- NULL
    }
  })

  observeEvent(input$canvas_reset, {
    canvas$ann_offsets <- list()
    canvas$selected <- NULL
    updateSelectInput(session, "legend_position", selected = "top")
    showNotification("Legend and statistic labels returned to their automatic positions.", type = "message")
  })

  # --- Colour registry -------------------------------------------------------
  # Sample and timepoint colours, keyed by NAME. It outlives the CSV: loading
  # another file keeps every name it has seen and gives new names the next
  # unused default, so a strain is the same colour in every figure.
  colour_registry <- reactiveVal(list(
    samples = setNames(character(0), character(0)),
    times = setNames(character(0), character(0))
  ))

  # The sample and timepoint names in the loaded data, in level order; empty
  # before the columns are mapped.
  # Names the demo data put in the registry with the colour it gave them. They
  # are not samples of the user's, so they leave with the demo unless the user or
  # a preset has given them a colour of their own.
  demo_colours <- new.env(parent = emptyenv())
  observeEvent(input$file, {
    reg <- colour_registry()
    for (kind in c("samples", "times")) {
      given <- unlist(demo_colours[[kind]])
      untouched <- names(given)[vapply(names(given), function(nm) identical(unname(reg[[kind]][nm]), unname(given[nm])), logical(1))]
      reg[[kind]] <- reg[[kind]][setdiff(names(reg[[kind]]), untouched)]
      demo_colours[[kind]] <- NULL
    }
    colour_registry(reg)
  }, priority = 20)
  # The timepoint labels of the file in use, by their value in the file.
  time_labels_now <- new.env(parent = emptyenv())

  current_levels <- reactive({
    d <- tryCatch(cfu_data(), error = function(e) NULL)
    if (is.null(d)) return(list(samples = character(0), times = character(0)))
    # A file with no time column has one unlabelled timepoint, which has no
    # name to key a colour by.
    times <- levels(droplevels(as.factor(d$time_min)))
    list(samples = levels(droplevels(as.factor(d$sample))),
         times = times[nzchar(times)])
  })

  observeEvent(current_levels(), {
    lv <- current_levels()
    reg <- colour_registry()
    # Typing a unit relabels every timepoint ("0 h", "0 ho", "0 hou"). The same
    # timepoints of the same file keep their colours under the new label, and
    # the old label leaves the registry; without this every pause in the typing
    # registered another set and the real labels ended up gold and brown.
    d <- tryCatch(cfu_data(), error = function(e) NULL)
    if (!is.null(d) && length(lv$times) > 0) {
      now <- d %>% distinct(raw = as.character(time_raw), label = as.character(time_min))
      key <- tryCatch(filter_key(), error = function(e) NA_character_)
      if (identical(time_labels_now$key, key)) {
        was <- time_labels_now$table
        for (i in seq_len(nrow(now))) {
          old <- was$label[match(now$raw[i], was$raw)]
          if (is.na(old) || identical(old, now$label[i]) || !old %in% names(reg$times)) next
          if (!now$label[i] %in% names(reg$times)) reg$times[[now$label[i]]] <- reg$times[[old]]
          if (!old %in% c(now$label, time_labels_now$kept)) reg$times <- reg$times[names(reg$times) != old]
        }
      }
      time_labels_now$key <- key
      time_labels_now$table <- now
    }
    new <- list(samples = extend_colour_registry(reg$samples, lv$samples, "samples"),
                times = extend_colour_registry(reg$times, lv$times, "times"))
    if (identical(active_source(), "demo")) {
      for (kind in c("samples", "times")) {
        added <- setdiff(names(new[[kind]]), names(isolate(colour_registry())[[kind]]))
        demo_colours[[kind]] <- c(unlist(demo_colours[[kind]]), new[[kind]][added])
      }
    }
    if (!identical(new, isolate(colour_registry()))) colour_registry(new)
  }, priority = 10)

  # Picker -> registry. A picker writes only when its value CHANGES: a picker
  # for a name that left the data keeps its last value in `input`, and that
  # stale value must not overwrite a colour a preset set since.
  picker_seen <- new.env(parent = emptyenv())
  observe({
    lv <- current_levels()
    reg <- isolate(colour_registry())
    changed <- FALSE
    for (kind in c("samples", "times")) {
      for (nm in lv[[kind]]) {
        id <- colour_input_id(kind, nm)
        val <- input[[id]]
        if (is.null(val) || length(val) != 1 || !nzchar(val)) next
        if (identical(val, picker_seen[[id]])) next
        assign(id, val, envir = picker_seen)
        if (!identical(unname(reg[[kind]][nm]), val)) {
          reg[[kind]][[nm]] <- val
          changed <- TRUE
        }
      }
    }
    if (changed) colour_registry(reg)
  })

  colour_picker_ui <- function(kind) {
    lv <- current_levels()[[kind]]
    what <- if (identical(kind, "samples")) "sample" else "timepoint"
    if (length(lv) == 0) {
      if (identical(kind, "times") && isTRUE(tryCatch(no_time_column(), error = function(e) FALSE))) {
        return(helpText("This file has no time column, so there are no timepoints to colour."))
      }
      return(helpText(paste0("Load data to get one colour picker per ", what, ".")))
    }
    cols <- registry_colours(isolate(colour_registry())[[kind]], lv, kind)
    tagList(
      tags$label(class = "control-label", if (identical(kind, "samples")) "Sample colours" else "Timepoint colours"),
      lapply(lv, function(nm) colourInput(colour_input_id(kind, nm), nm, value = unname(cols[[nm]])))
    )
  }
  output$sample_colour_ui <- renderUI(colour_picker_ui("samples"))
  output$time_colour_ui <- renderUI(colour_picker_ui("times"))

  # --- Font ------------------------------------------------------------------
  font_resolved <- reactive(resolve_font_family(font_family_request(input$font_family, input$font_family_custom)))
  # Debounced so typing a custom name does not raise a notice per keystroke.
  font_request_settled <- debounce(reactive(font_family_request(input$font_family, input$font_family_custom)), 1000)
  observeEvent(font_request_settled(), {
    f <- resolve_font_family(font_request_settled())
    if (!isTRUE(f$available)) {
      tryCatch(showNotification(
        paste0(f$requested, " is not installed on this machine; drawn with the default sans."),
        type = "warning", duration = 8
      ), error = function(e) NULL)
    }
  })

  # --- Per-bar colours -------------------------------------------------------
  # One picker per drawn bar. The keys come from the filtered data, so they
  # follow the plot mode and any sample/timepoint filtering.
  visible_bar_keys <- reactive({
    dat <- plot_data()
    if (nrow(dat) == 0) return(character(0))
    unique(bar_keys(current_summary(), input$plot_mode))
  })

  # Seeded from the group colours the user already picked, so switching to
  # per-bar colouring starts from the current figure rather than a blank grey.
  default_bar_color <- function(key, idx) {
    grp <- sub(" · .*$", "", key)
    lv_sample <- levels(droplevels(plot_data()$sample))
    lv_time <- levels(droplevels(plot_data()$time_min))
    # Survival dodges by sample exactly as "combined" does, so its per-bar
    # pickers must seed from the sample colours too -- otherwise every bar
    # starts the same colour and the user has to set all of them by hand.
    if (input$plot_mode %in% c("combined", "survival") && grp %in% lv_sample) {
      unname(registry_colours(colour_registry()$samples, lv_sample, "samples")[grp])
    } else if (identical(input$plot_mode, "sample_both") && nzchar(grp) && grp %in% lv_time) {
      unname(registry_colours(colour_registry()$times, lv_time, "times")[grp])
    } else {
      input$single_color %||% okabe_ito[1]
    }
  }

  output$bar_color_ui <- renderUI({
    if (!identical(input$bar_color_mode %||% "group", "manual")) return(NULL)
    keys <- visible_bar_keys()
    if (length(keys) == 0) {
      return(helpText("Load data and choose a plot mode to get one colour picker per bar."))
    }
    warn <- if (!identical(input$plot_mode, "sample_time")) {
      div(class = "lab-tip warn", paste(
        "Bars are dodged by",
        if (input$plot_mode %in% c("combined", "survival")) "sample" else "timepoint",
        "in this plot mode. Colouring bar by bar means colour no longer identifies the group,",
        "so the legend is hidden -- keep the groups distinguishable some other way,",
        "or use one colour per group."
      ))
    } else NULL
    tagList(
      warn,
      fluidRow(
        column(6, actionButton("bar_colors_okabe", "Okabe-Ito per bar")),
        column(6, actionButton("bar_colors_reset", "Reset to group colours"))
      ),
      br(),
      lapply(seq_along(keys), function(i) {
        key <- keys[i]
        colourInput(bar_color_input_id(key), key,
                    value = isolate(input[[bar_color_input_id(key)]] %||% default_bar_color(key, i)))
      })
    )
  })

  observeEvent(input$bar_colors_okabe, {
    keys <- visible_bar_keys()
    for (i in seq_along(keys)) {
      updateColourInput(session, bar_color_input_id(keys[i]),
                        value = okabe_ito[((i - 1) %% length(okabe_ito)) + 1])
    }
  })

  observeEvent(input$bar_colors_reset, {
    keys <- visible_bar_keys()
    for (i in seq_along(keys)) {
      updateColourInput(session, bar_color_input_id(keys[i]), value = default_bar_color(keys[i], i))
    }
  })

  bar_palette <- reactive({
    if (!identical(input$bar_color_mode %||% "group", "manual")) return(NULL)
    keys <- visible_bar_keys()
    if (length(keys) == 0) return(NULL)
    vals <- vapply(seq_along(keys), function(i) {
      input[[bar_color_input_id(keys[i])]] %||% default_bar_color(keys[i], i)
    }, character(1))
    setNames(vals, keys)
  })

  dropped_rows <- reactive({
    raw <- raw_data()
    mapping <- column_mapping()
    vals <- mapped_roles(raw, mapping)$cfu
    non_numeric <- sum(is.na(vals))
    nonpositive <- sum(vals <= 0, na.rm = TRUE)
    list(
      total = nrow(raw),
      non_numeric = non_numeric,
      nonpositive = nonpositive,
      lost = non_numeric + nonpositive
    )
  })

  # The unit on the timepoint labels. While the box still holds what the app
  # itself put there, the unit named in the time column's header wins; a unit
  # the user (or a preset) typed is never overridden. `pending` covers the
  # moment between asking the page to change the box and the box changing.
  unit_state <- reactiveValues(auto = "min", pending = NULL)
  # "min" when the header names no unit; NULL while the columns are not mapped.
  header_unit <- reactive({
    m <- tryCatch(column_mapping(), error = function(e) NULL)
    if (is.null(m)) NULL else time_header_unit(m$time) %||% "min"
  })
  time_unit_is_auto <- reactive(
    !is.null(unit_state$pending) || identical(input$time_unit %||% "min", unit_state$auto)
  )
  time_unit_used <- reactive({
    typed <- input$time_unit %||% "min"
    if (!is.null(unit_state$pending)) unit_state$pending
    else if (identical(typed, unit_state$auto)) header_unit() %||% typed
    else typed
  })
  observeEvent(header_unit(), {
    typed <- input$time_unit %||% "min"
    if (is.null(unit_state$pending) && !identical(typed, unit_state$auto)) return()
    if (identical(typed, header_unit())) {
      unit_state$pending <- NULL
      unit_state$auto <- typed
      return()
    }
    unit_state$pending <- header_unit()
    updateTextInput(session, "time_unit", value = header_unit())
  }, priority = 5)
  observeEvent(input$time_unit, {
    if (is.null(unit_state$pending)) return()
    if (identical(input$time_unit, unit_state$pending)) unit_state$auto <- unit_state$pending
    unit_state$pending <- NULL
  }, ignoreInit = TRUE, priority = 5)

  cfu_data <- reactive({
    raw <- raw_data()
    mapping <- column_mapping()
    out <- prep_cfu_data(
      raw,
      mapping,
      treatment_unit = input$treatment_unit %||% "",
      time_unit = time_unit_used(),
      append_treatment_unit = isTRUE(input$append_treatment_unit),
      append_time_unit = isTRUE(input$append_time_unit),
      lod_mode = input$lod_mode %||% "exclude",
      lod_value = input$lod_value %||% LOD_DEFAULT,
      lod_rule = input$lod_rule %||% "lod"
    )
    # D6. A table with nothing left to plot says why, once, in terms of the
    # column that was mapped -- every output then shows the same sentence.
    if (nrow(out) == 0) {
      validate(need(FALSE, no_rows_message(raw, mapping, input$lod_mode %||% "exclude")))
    }
    out
  })

  # Which roles this file has no column for, read off the prepared data so it
  # is the same answer the figure code reaches.
  no_time_column <- reactive(is_blank_factor(cfu_data()$time_min))
  no_treatment_column <- reactive(is_blank_factor(cfu_data()$concentration_label))

  # NULL while the data is not ready or cannot be plotted. The banner and the
  # figure area say why; the panels that only exist to filter or summarise the
  # data stay empty rather than repeating the sentence.
  data_if_ready <- function(expr) tryCatch(expr, shiny.silent.error = function(e) NULL)

  # Paired survival forms a ratio between two timepoints within one replicate,
  # so it needs both a time column and a replicate column. Without either it
  # says so; pairing rows by their order in the file would invent the pairs.
  survival_refusal <- function(dat) {
    tl <- survival_time_levels(dat)
    if (is_blank_factor(dat$time_min)) {
      return(paste("Paired survival compares a readout timepoint with a baseline, and this file has no time",
                   "column. Choose another plot mode, or pick the time column in the column menus."))
    }
    if (length(tl) < 2) {
      return(paste0("Paired survival needs two timepoints, and this data has only one (", tl[1] %||% "none",
                    "). Choose another plot mode."))
    }
    if (role_is_none(column_mapping()$replicate)) {
      return(paste("Paired survival pairs each baseline plate with the readout plate of the same replicate,",
                   "and this file has no replicate column to pair them by. Choose another plot mode, or pick",
                   "the replicate column in the column menus."))
    }
    NULL
  }

  # CPS-3: every well the LOD rule touched, named. The on-screen banner does not
  # survive into a bundle, so this is what the manifest and the QC tab report.
  lod_report <- reactive({
    raw <- raw_data()
    mapping <- column_mapping()
    roles <- mapped_roles(raw, mapping)
    vals <- roles$cfu
    idx <- which(!is.na(vals) & vals <= 0)
    mode <- input$lod_mode %||% "exclude"
    sub_value <- lod_substituted_value(input$lod_value %||% LOD_DEFAULT, input$lod_rule %||% "lod")
    list(
      mode = mode,
      rule = lod_rule_label(mode, input$lod_value %||% LOD_DEFAULT, input$lod_rule %||% "lod"),
      lod_value = as.numeric(input$lod_value %||% LOD_DEFAULT),
      substituted_value = if (identical(mode, "substitute")) sub_value else NA_real_,
      n_affected = length(idx),
      n_substituted = if (identical(mode, "substitute") && !is.na(sub_value)) length(idx) else 0L,
      n_excluded = if (identical(mode, "substitute") && !is.na(sub_value)) 0L else length(idx),
      n_counted_below = if (identical(mode, "substitute") && !is.na(sub_value))
        sum(vals > 0 & vals < as.numeric(input$lod_value %||% LOD_DEFAULT), na.rm = TRUE) else 0L,
      wells = if (length(idx) == 0) tibble() else tibble(
        sample = roles$sample[idx],
        treatment = roles$concentration[idx],
        time = roles$time[idx],
        replicate = roles$replicate[idx],
        reported_cfu = vals[idx],
        disposition = if (identical(mode, "substitute") && !is.na(sub_value))
          paste0("substituted at ", format(sub_value, scientific = FALSE)) else "excluded"
      )
    )
  })

  output$data_status <- renderUI({
    dat <- data_if_ready(filtered_data())
    if (is.null(dat)) return(NULL)
    # Counted at the unit of replication, not in plates.
    rep_counts <- aggregate_biological_replicates(dat) %>%
      group_by(sample, concentration_label, time_min) %>%
      summarise(n_reps = n_distinct(replicate), .groups = "drop")
    min_reps <- if (nrow(rep_counts) > 0) min(rep_counts$n_reps, na.rm = TRUE) else NA_integer_
    max_reps <- if (nrow(rep_counts) > 0) max(rep_counts$n_reps, na.rm = TRUE) else NA_integer_
    source_is_upload <- identical(active_source(), "upload") && !is.null(input$file)
    source_text <- if (source_is_upload) {
      paste0("Uploaded: ", input$file$name)
    } else {
      "Synthetic dummy data"
    }
    rep_label <- if (is.na(min_reps)) {
      "No groups"
    } else if (identical(min_reps, max_reps)) {
      as.character(min_reps)
    } else {
      paste0(min_reps, "-", max_reps)
    }
    tip <- if (is.na(min_reps)) {
      div(class = "lab-tip warn", "No visible replicate groups yet. Choose samples and timepoints to build a plot.")
    } else if (min_reps < 2) {
      div(class = "lab-tip warn", "Some visible groups have fewer than 2 replicates, so SD/error bars and tests may be limited.")
    } else {
      div(class = "lab-tip ok", "Visible groups have replicate data for SD/error bars and replicate-level statistics.")
    }
    # CPS-1. The single most consequential thing the app cannot infer from the
    # file: whether the repeated measurements are independent. Say it loudly,
    # because everything downstream -- n, df, every p-value -- depends on it.
    rep_tip <- if (!has_biological_replicates(dat)) {
      div(
        class = "lab-tip warn",
        tags$strong("Technical replicates only. "),
        "No biological replicate column is identified, so every row is treated as a ",
        "separate measurement of the same thing. Tests, n and error bars are labelled ",
        "\"technical replicates only\" and must not be reported as replicate-level ",
        "statistics. Set the biological replicate column in the Data tab to fix this."
      )
    } else {
      collapsed <- nrow(dat) - nrow(aggregate_biological_replicates(dat))
      if (collapsed > 0) {
        div(class = "lab-tip ok", sprintf(
          "%d measurements are averaged on the log10 scale into %d biological replicate values before any bar, error bar or test, so n counts cultures rather than plates.",
          sum(!is.na(dat$bio_replicate)), nrow(aggregate_biological_replicates(dat))
        ))
      } else NULL
    }
    # Rows the pipeline discards never reach the figure, the summary, or the
    # tests. Dropping them quietly makes n look larger than it is.
    drop <- dropped_rows()
    drop_tip <- if (drop$lost > 0) {
      reasons <- c(
        if (drop$nonpositive > 0) paste0(drop$nonpositive, " with CFU <= 0"),
        if (drop$non_numeric > 0) paste0(drop$non_numeric, " non-numeric or blank")
      )
      div(
        class = "lab-tip warn",
        sprintf(
          "%d of %d source rows are excluded (%s). log10 is undefined for these, so they are absent from the figure, the summary and every test -- the plotted n is the surviving n. See the QC tab.",
          drop$lost, drop$total, paste(reasons, collapse = ", ")
        )
      )
    } else {
      NULL
    }
    # A counted 20 below an LOD of 100 plots lower than a zero set to the LOD.
    # The counts are left as entered; the reader has to know.
    below <- lod_report()$n_counted_below
    below_tip <- if (below > 0) div(class = "lab-tip warn", below_lod_sentence(below, input$lod_value, input$lod_rule)) else NULL
    # Pairing loses whole replicates in a way the CFU<=0 banner cannot describe:
    # a well can survive the filter and still contribute nothing because its
    # partner did not. Cells that end up empty vanish from the figure entirely.
    sq <- survival_qc()
    pair_tip <- if (!is.null(sq)) {
      if (!isTRUE(sq$ok)) {
        div(class = "lab-tip warn", paste("No survival ratios could be formed.", sq$reason %||% ""))
      } else {
        bits <- paste0(
          sq$complete, " of ", sq$units, " replicate-cells form a complete pair; ",
          sq$baseline_only + sq$readout_only, " lost their partner and contribute nothing."
        )
        if (length(sq$empty_cells) > 0) {
          bits <- paste0(bits, " No pairs at all for: ", paste(sq$empty_cells, collapse = "; "),
                         " -- these are absent from the figure.")
        }
        if (isTRUE(sq$unlabelled > 0)) {
          bits <- paste0(bits, " ", sq$unlabelled,
                         " well(s) have no replicate label and cannot be paired at all.")
        }
        if (sq$tech_collapsed > 0) {
          bits <- paste0(bits, " ", sq$tech_collapsed,
                         " duplicate replicate label(s) were averaged on the log scale before pairing.")
        }
        div(class = if (length(sq$empty_cells) > 0 || sq$baseline_only + sq$readout_only > 0) "lab-tip warn" else "lab-tip ok", bits)
      }
    } else NULL

    # How the file was read, beside the figure it produced as well as beside
    # the file picker.
    read_notes <- tryCatch(import_notes()$text, error = function(e) character(0))
    read_tip <- if (length(read_notes) > 0) div(class = "lab-tip ok", paste(read_notes, collapse = " ")) else NULL

    div(
      class = "lab-overview",
      div(
        class = "overview-top",
        div(class = "overview-title", "Visible experiment snapshot"),
        span(class = "source-chip", source_text)
      ),
      read_tip,
      div(
        class = "metric-row",
        div(
          class = "metric-card",
          span(class = "metric-value", format(nrow(dat), big.mark = ",")),
          span(class = "metric-label", "Rows"),
          span(class = "metric-note", "After current filters")
        ),
        div(
          class = "metric-card",
          span(class = "metric-value", n_distinct(dat$sample)),
          span(class = "metric-label", "Samples"),
          span(class = "metric-note", "Vectors or individuals")
        ),
        div(
          class = "metric-card",
          span(class = "metric-value", if (is_blank_factor(dat$concentration_label)) 0 else n_distinct(dat$concentration_label)),
          span(class = "metric-label", "Treatments"),
          span(class = "metric-note", "Dose or condition groups")
        ),
        div(
          class = "metric-card",
          span(class = "metric-value", rep_label),
          span(class = "metric-label", "Replicates"),
          span(class = "metric-note", "Range per visible group")
        )
      ),
      rep_tip,
      tip,
      drop_tip,
      below_tip,
      pair_tip,
      tags$span(
        style = "display:none;",
        data_source_label()
      )
    )
  })

  # The filters are rebuilt whenever the data is re-prepared, which includes
  # typing a unit or changing the LOD rule. For the same file and columns they
  # keep the choice in force; a new file starts from its own defaults.
  filter_memory <- new.env(parent = emptyenv())
  label_raw <- new.env(parent = emptyenv())
  filter_key <- function() paste(c(active_source(), input$file$datapath, import_info()$sheet, import_info()$layout,
                                   unlist(column_mapping())), collapse = "\r")
  keep_filter <- function(id, levels_vec, default, multiple = FALSE, labels = NULL, raw = NULL) {
    key <- isolate(filter_key())
    before <- filter_memory[[id]]
    current <- isolate(input[[id]])
    was <- before$levels
    if (!is.null(labels)) {
      # Labels carry the unit, so a choice made as "24 min" is found again as
      # "24 h" through the value in the file.
      pairs <- !duplicated(as.character(labels)) & nzchar(as.character(labels))
      for (i in which(pairs)) assign(as.character(labels)[i], as.character(raw)[i], envir = label_raw)
      relabel <- function(x) {
        old <- vapply(as.character(x), function(l) if (nzchar(l)) label_raw[[l]] %||% l else l, character(1), USE.NAMES = FALSE)
        hit <- match(old, as.character(raw))
        ifelse(is.na(hit), as.character(x), as.character(labels)[hit])
      }
      if (length(current) > 0) current <- relabel(current)
      if (length(was) > 0) was <- relabel(was)
    }
    assign(id, list(key = key, levels = levels_vec), envir = filter_memory)
    preset <- isolate(pending_settings())[[id]]
    if (any(preset %in% levels_vec)) return(kept_choice(preset, NULL, levels_vec, default, multiple))
    if (!identical(before$key, key)) return(default)
    kept_choice(current, was, levels_vec, default, multiple)
  }

  output$filter_ui <- renderUI({
    dat <- data_if_ready(cfu_data())
    if (is.null(dat)) return(NULL)
    sl <- levels(dat$sample)
    tlv <- levels(dat$time_min)
    keep_time <- function(id, choices, default, multiple = FALSE) {
      keep_filter(id, choices, default, multiple, labels = dat$time_min, raw = dat$time_raw)
    }
    # With no time column there is one unlabelled timepoint: nothing to choose,
    # so no timepoint menu is offered and nothing is filtered on it.
    no_time <- no_time_column()
    if (input$plot_mode == "survival") {
      refusal <- survival_refusal(dat)
      if (!is.null(refusal)) return(div(class = "lab-tip warn", refusal))
      tl <- survival_time_levels(dat)
      return(tagList(
        selectizeInput("samples", "Samples to include", choices = sl,
                       selected = keep_filter("samples", sl, sl, multiple = TRUE), multiple = TRUE),
        selectInput("surv_baseline", "Baseline timepoint", choices = tl,
                    selected = keep_time("surv_baseline", tl, tl[1])),
        selectInput("surv_readout", "Readout timepoint", choices = tl,
                    selected = keep_time("surv_readout", tl, tl[length(tl)])),
        helpText("Survival is the readout divided by the baseline within each replicate. Both timepoints are consumed to form the ratio, so there is no timepoint filter in this mode."),
        checkboxInput("surv_match_replicates",
                      "Replicate labels match across samples and treatments",
                      value = identical(keep_filter("surv_match_replicates", c("TRUE", "FALSE"), "FALSE"), "TRUE")),
        helpText("Tick this only if replicate 1 of one construct and replicate 1 of another really are the same experiment -- one split culture, one day. When they are, comparisons between constructs and between doses are run as PAIRED tests, which removes day-to-day variation and is markedly more sensitive. When they are not, ticking it invents a pairing and the p values are wrong. Nothing in the CSV can settle this, so it is off by default.")
      ))
    }
    if (input$plot_mode == "combined") {
      tagList(
        selectizeInput("samples", "Samples to include", choices = sl,
                       selected = keep_filter("samples", sl, sl, multiple = TRUE), multiple = TRUE),
        if (!no_time) selectizeInput("times", "Timepoints to include", choices = tlv,
                                     selected = keep_time("times", tlv, tlv, multiple = TRUE), multiple = TRUE)
      )
    } else if (input$plot_mode == "sample_both") {
      tagList(
        selectInput("single_sample", "Sample/vector", choices = sl, selected = keep_filter("single_sample", sl, sl[1])),
        if (!no_time) selectizeInput("times", "Timepoints to include", choices = tlv,
                                     selected = keep_time("times", tlv, tlv, multiple = TRUE), multiple = TRUE)
      )
    } else {
      tagList(
        selectInput("single_sample", "Sample/vector", choices = sl, selected = keep_filter("single_sample", sl, sl[1])),
        if (!no_time) selectInput("single_time", "Timepoint", choices = tlv, selected = keep_time("single_time", tlv, tlv[1]))
      )
    }
  })

  output$control_ui <- renderUI({
    dat <- data_if_ready(cfu_data())
    if (is.null(dat)) return(NULL)
    # No treatment column, no control to choose.
    if (no_treatment_column()) return(NULL)
    cl <- levels(dat$concentration_label)
    selectInput("control_concentration", "Control treatment", choices = cl,
                selected = keep_filter("control_concentration", cl, cl[1],
                                       labels = dat$concentration_label, raw = dat$concentration_raw))
  })

  # Whether each menu has ever held a choice. An empty menu is then the user's
  # doing and gets a sentence; before that it is a menu still being built.
  menu_filled <- reactiveValues(samples = FALSE, times = FALSE)
  observeEvent(input$samples, menu_filled$samples <- TRUE)
  observeEvent(input$times, menu_filled$times <- TRUE)
  need_choice <- function(id, message) {
    validate(need(length(input[[id]]) > 0 || !isTRUE(menu_filled[[id]]), message))
  }

  filtered_data <- reactive({
    dat <- cfu_data()
    no_time <- no_time_column()
    if (input$plot_mode %in% c("combined", "survival")) need_choice("samples", "Choose at least one sample.")
    if (input$plot_mode %in% c("combined", "sample_both") && !no_time) need_choice("times", "Choose at least one timepoint.")
    # A filter still holding the previous file's names is not ready, exactly
    # like a stale column mapping: wait for the menus rather than report that
    # no rows remain.
    current <- function(picked, available) any(picked %in% available)
    if (input$plot_mode == "survival") {
      refusal <- survival_refusal(dat)
      validate(need(is.null(refusal), refusal))
      req(input$samples, current(input$samples, levels(dat$sample)))
      # Both chosen timepoints must survive: they are the pairing inputs, not a
      # display filter.
      keep <- c(input$surv_baseline, input$surv_readout)
      if (length(keep) > 0) req(current(keep, levels(dat$time_min)))
      return(dat %>% filter(sample %in% input$samples, as.character(time_min) %in% keep) %>% droplevels())
    }
    if (input$plot_mode == "combined") {
      req(input$samples, current(input$samples, levels(dat$sample)))
      if (no_time) return(dat %>% filter(sample %in% input$samples) %>% droplevels())
      req(input$times, current(input$times, levels(dat$time_min)))
      dat %>% filter(sample %in% input$samples, time_min %in% input$times) %>% droplevels()
    } else if (input$plot_mode == "sample_both") {
      req(input$single_sample, current(input$single_sample, levels(dat$sample)))
      if (no_time) return(dat %>% filter(sample == input$single_sample) %>% droplevels())
      req(input$times, current(input$times, levels(dat$time_min)))
      dat %>% filter(sample == input$single_sample, time_min %in% input$times) %>% droplevels()
    } else {
      req(input$single_sample, current(input$single_sample, levels(dat$sample)))
      if (no_time) return(dat %>% filter(sample == input$single_sample) %>% droplevels())
      req(input$single_time, current(input$single_time, levels(dat$time_min)))
      dat %>% filter(sample == input$single_sample, time_min == input$single_time) %>% droplevels()
    }
  })

  # THE frame every downstream consumer must use. In survival mode this is the
  # paired frame; otherwise it is filtered_data() unchanged. Routing everything
  # through one reactive is deliberate: the survival frame reuses the same
  # column names, so a consumer handed the wrong one produces a plausible
  # figure rather than an error.
  survival_pairs <- reactive({
    if (!identical(input$plot_mode, "survival")) return(NULL)
    # Read first: a file survival cannot be formed from says why here, before
    # the wait for the two timepoint menus that will never appear.
    dat <- filtered_data()
    req(input$surv_baseline, input$surv_readout)
    # Pair at the biological unit. pair_survival() collapses technical repeats
    # within a replicate label already; aggregating first is what makes that
    # label the BIOLOGICAL replicate when the user mapped a separate column.
    pair_survival(aggregate_biological_replicates(dat),
                  input$surv_baseline, input$surv_readout)
  })

  survival_qc <- reactive({
    if (!identical(input$plot_mode, "survival")) return(NULL)
    dat <- filtered_data()
    req(input$surv_baseline, input$surv_readout)
    survival_pairing_qc(aggregate_biological_replicates(dat),
                        input$surv_baseline, input$surv_readout)
  })

  plot_data <- reactive({
    if (identical(input$plot_mode, "survival")) {
      sv <- survival_pairs()
      validate(need(!is.null(sv) && nrow(sv) > 0, paste(
        "No complete pairs.",
        (survival_qc() %||% list(reason = ""))$reason %||% ""
      )))
      return(sv)
    }
    filtered_data()
  })

  active_comparison <- reactive({
    if (input$comparison != "auto") return(input$comparison)
    resolve_auto_comparison(input$plot_mode)
  })

  current_summary <- reactive({
    # clamp_zero = FALSE in survival mode: 0 is the no-change reference there,
    # not a floor, and clamping would hide killing.
    # One value per biological replicate, as in the tests: see summary_units().
    figure_summary(plot_data(), input$plot_mode, input$y_mode, input$error_type,
                   clamp_zero = !identical(input$plot_mode, "survival"))
  })

  current_stats <- reactive({
    cmp <- active_comparison()
    if (cmp == "none") return(tibble())
    if (identical(input$plot_mode, "survival")) {
      return(run_survival_stats(
        surv = plot_data(), comparison = cmp, p_adjust = input$p_adjust,
        adjustment_scope = input$p_adjust_scope,
        control_concentration = input$control_concentration,
        ttest_type = input$stats_method,
        paired = isTRUE(input$surv_match_replicates)
      ))
    }
    if (identical(cmp, "survival_vs_zero")) {
      return(tibble(message = "The survival comparison needs the Paired survival plot mode."))
    }
    if (is_emmeans_method(input$stats_method)) {
      run_contrast(filtered_data(), cmp, input$p_adjust, input$control_concentration,
                   adjustment_scope = input$p_adjust_scope,
                   emm_adjust = emmeans_adjust())
    } else {
      run_groupwise_t_tests(
        dat = filtered_data(),
        comparison = cmp,
        p_adjust = input$p_adjust,
        adjustment_scope = input$p_adjust_scope,
        control_concentration = input$control_concentration,
        ttest_type = input$stats_method
      )
    }
  })

  emmeans_adjust <- reactive(emmeans_adjust_for(input$stats_method))

  # What current_stats() turned out to be, for the caption and the notes.
  stats_run <- reactive({
    if (identical(active_comparison(), "none")) return(NULL)
    effective_statistics(current_stats(), input$stats_method %||% "welch")
  })
  # The method the relationship note describes: what ran, when something did.
  pairwise_method <- reactive(if (isTRUE(stats_run()$ran)) stats_run()$stats_method else input$stats_method)

  current_anova <- reactive({
    out <- run_anova(plot_data(), input$stats_method)
    if ("pairwise_family" %in% names(out)) out$pairwise_family <- pairwise_family_note(pairwise_method(), stats_run())
    out
  })

  current_annotation <- reactive({
    ann <- annotation_data(current_stats(), current_summary(), active_comparison(),
                           input$plot_mode, input$label_kind, input$show_ns, input$y_mode,
                           dodge_width = input$dodge_width %||% 0.78)
    apply_annotation_offsets(ann, canvas$ann_offsets)
  })

  figure_qa <- reactive({
    dat <- plot_data()
    sumdat <- current_summary()
    stats <- current_stats()
    # Counted at the unit of replication, not in plates.
    rep_counts <- aggregate_biological_replicates(dat) %>%
      group_by(sample, concentration_label, time_min) %>%
      summarise(n_reps = n_distinct(replicate), .groups = "drop")
    max_label_chars <- max(nchar(as.character(levels(droplevels(dat$concentration_label)))), na.rm = TRUE)
    qa <- tibble(
      check = character(),
      status = character(),
      details = character()
    )
    add_check <- function(check, pass, details_ok, details_warn) {
      tibble(
        check = check,
        status = if (isTRUE(pass)) "OK" else "Review",
        details = if (isTRUE(pass)) details_ok else details_warn
      )
    }
    lod <- lod_report()
    bind_rows(
      qa,
      # CPS-1: the check a reader most needs, first.
      add_check(
        "Unit of replication",
        has_biological_replicates(filtered_data()),
        paste0("n counts biological replicates (",
               replication_unit_label(filtered_data()), ")."),
        "No biological replicate column was identified, so n counts measurements, not replicates. Results are labelled technical replicates only."
      ),
      # CPS-3: an exclusion that never reaches the bundle is not a record.
      add_check(
        "Non-positive counts",
        lod$n_affected == 0 || lod$n_substituted > 0,
        if (lod$n_affected == 0) "No well reported a count at or below zero."
        else paste0(lod$n_affected, " well(s) reported a count at or below zero; ", lod$rule, "."),
        paste0(lod$n_affected, " well(s) reported a count at or below zero and were EXCLUDED. ",
               "Excluding them biases a log-reduction towards the null; consider LOD substitution. ",
               "The affected wells are listed in the manifest and in lod_wells.csv.")
      ),
      if (lod$n_counted_below > 0) add_check(
        "Counts below the limit of detection", FALSE, "",
        below_lod_sentence(lod$n_counted_below, input$lod_value, input$lod_rule)
      ),
      add_check(
        "Replicate groups",
        nrow(rep_counts) > 0 && min(rep_counts$n_reps, na.rm = TRUE) >= 2,
        "All visible groups have at least 2 replicates.",
        "At least one visible group has fewer than 2 replicates."
      ),
      add_check(
        "Replicate points",
        isTRUE(input$show_points),
        "Replicate points are shown.",
        "Replicate points are hidden; consider showing them for small-n CFU assays."
      ),
      add_check(
        "Export resolution",
        export_dpi() >= 300,
        paste0("DPI is ", export_dpi(), "."),
        paste0("DPI is ", export_dpi(), "; use at least 300, preferably 600 for raster exports.")
      ),
      add_check(
        "Panel geometry",
        !panel_mode() || (is.finite(requested_width()) && is.finite(requested_height()) &&
                          isTRUE(figure_geometry()$unresolved == 0)),
        if (!panel_mode())
          "Panel size follows the figure size; it will change if the legend or labels change."
        else
          sprintf("Data area pinned at %.2f x %.2f in, so it is identical across figures however they are labelled.",
                  requested_width(), requested_height()),
        "Panel is pinned but some layout cells still have no fixed size, so the exported figure may not match the computed geometry."
      ),
      add_check(
        "Figure size",
        is.finite(export_width()) && is.finite(export_height()) &&
          export_width() * MM_PER_INCH >= 50 && export_height() * MM_PER_INCH >= 40,
        paste0("Export size is ", format_figure_size(export_width(), export_height(), export_dpi()), "."),
        paste0("Export size is ", format_figure_size(export_width(), export_height(), export_dpi()),
               "; below roughly 50 x 40 mm most journals will not hold the text legible.")
      ),
      {
        f <- font_resolved()
        add_check(
          "Font",
          f$available,
          paste0("Requested ", f$requested, "; drawn in ", f$family, "."),
          paste0("Requested ", f$requested, "; drawn in ", f$family, ", because ", f$requested,
                 " is not installed on this machine. Install it, or pick another font, before export.")
        )
      },
      add_check(
        "Base font size",
        !is.na(input$font_size) && input$font_size >= 9,
        paste0("Base font size is ", input$font_size, " pt at the export size."),
        "Base font size is below 9 pt; check readability after export."
      ),
      add_check(
        "Y-axis quantity",
        nzchar(trimws(input$y_label %||% "")) && grepl("/|per ", input$y_label %||% "", ignore.case = TRUE),
        paste0("Y axis is labelled '", input$y_label, "'."),
        paste0("Y axis is labelled '", input$y_label %||% "", "'; state the denominator (CFU/mL, CFU/plate, CFU/OD600) so the number is interpretable.")
      ),
      add_check(
        "Replicate n on figure",
        isTRUE(input$show_n_labels) || isTRUE(input$show_method_caption),
        if (length(unique(sumdat$n)) == 1) {
          paste0("n = ", sumdat$n[1], " for every group; stated once in the methods caption.")
        } else {
          "n varies between groups and is drawn as a row under the axis."
        },
        "Replicate n appears nowhere on the figure; turn on the n row or the methods caption."
      ),
      add_check(
        "X-label density",
        max_label_chars <= 14 || input$x_angle >= 30 || identical(input$bar_orientation, "horizontal"),
        "Treatment labels should fit with the current angle/orientation.",
        "Long treatment labels may overlap; increase x-label angle or use horizontal bars."
      ),
      add_check(
        "Statistics labels",
        identical(active_comparison(), "none") || nrow(stats) == 0 || !is.na(axis_limit(input$y_max)) || identical(input$label_kind, "q"),
        "Statistics display is unlikely to clip.",
        "When star labels are shown, set a y-axis maximum if labels get clipped."
      ),
      add_check(
        "Pairing completeness",
        is.null(survival_qc()) ||
          (isTRUE(survival_qc()$ok) && length(survival_qc()$empty_cells) == 0 &&
             survival_qc()$baseline_only + survival_qc()$readout_only == 0),
        if (is.null(survival_qc())) "Not a paired readout." else
          paste0("All ", survival_qc()$complete, " replicate-cells pair completely."),
        if (is.null(survival_qc())) "Not a paired readout." else
          paste0(survival_qc()$baseline_only + survival_qc()$readout_only,
                 " replicate(s) lost their partner and are excluded",
                 if (length(survival_qc()$empty_cells) > 0)
                   paste0("; no pairs at all for ", paste(survival_qc()$empty_cells, collapse = "; "),
                          ", which are therefore missing from the figure") else "",
                 ". The plotted n counts pairs, not wells.")
      ),
      add_check(
        "Colour encodes group",
        !identical(input$bar_color_mode %||% "group", "manual") ||
          identical(input$plot_mode, "sample_time"),
        "Colour maps to the sample/timepoint group.",
        paste0("Bars are coloured individually while the plot dodges by ",
               if (input$plot_mode %in% c("combined", "survival")) "sample" else "timepoint",
               ", so colour no longer identifies the group and the legend is hidden. ",
               "Make sure the groups are distinguishable another way before submitting.")
      ),
      add_check(
        "Pairwise coverage on the figure",
        !(identical(active_comparison(), "sample") && n_distinct(dat$sample) > 2) &&
          !(identical(active_comparison(), "time") && n_distinct(dat$time_min) > 2) &&
          !identical(active_comparison(), "concentration_all"),
        "Every tested pair is annotated on the figure.",
        if (identical(active_comparison(), "concentration_all"))
          "All treatment pairs were tested and none is marked on the figure. The caption says so and the full table is in the Statistics tab."
        else "More pairs were tested than the figure annotates; only the first pair is starred. The caption says so and the full table is in the Statistics tab."
      ),
      add_check(
        "Legend placement",
        !identical(input$legend_position, "inside") || n_distinct(dat$sample) <= 2,
        "Legend placement should be manageable.",
        "Inside legend may cover data when many groups are shown; inspect before export."
      )
    )
  })

  current_plot <- reactive({
    validate(need(nrow(filtered_data()) > 0, "No rows remain after filtering."))
    make_cfu_plot(
      dat = plot_data(),
      sumdat = current_summary(),
      ann = current_annotation(),
      plot_mode = input$plot_mode,
      y_mode = input$y_mode,
      error_type = input$error_type,
      input = input,
      bar_palette = bar_palette(),
      sample_palette = colour_registry()$samples,
      time_palette = colour_registry()$times,
      stats_run = stats_run()
    )
  })

  # The object that is actually drawn and exported. In panel mode it is a gtable
  # whose panel cells are pinned; otherwise it is the ggplot unchanged, so the
  # default path is byte-for-byte what it was before this option existed.
  current_grob <- reactive({
    p <- current_plot()
    if (!panel_mode()) return(p)
    fix_panel_size(p, requested_width(), requested_height())
  })

  # Size the figure around the pinned panel. Measured on a device matching the
  # export so the preview and the file agree.
  figure_geometry <- reactive({
    g <- fix_panel_size(current_plot(), requested_width(), requested_height())
    sz <- gtable_size_in(g, dpi = export_dpi())
    list(width = sz$width, height = sz$height, unresolved = sz$unresolved)
  })

  output$cfu_plot <- renderPlot(
    { g <- current_grob(); if (inherits(g, "gtable")) { grid::grid.newpage(); grid::grid.draw(g) } else g },
    width = function() round(export_width() * PREVIEW_PPI),
    height = function() round(export_height() * PREVIEW_PPI),
    res = PREVIEW_PPI,
    alt = reactive(figure_alt_text(input$plot_title, tryCatch(legend_text(), error = function(e) "")))
  )

  # --- Legend key ------------------------------------------------------------
  # The colour mapping the figure is drawn from, from the same function and the
  # same inputs current_plot() passes to make_cfu_plot().
  key_mapping <- reactive({
    validate(need(nrow(filtered_data()) > 0, "No rows remain after filtering."))
    figure_key_mapping(plot_data(), current_summary(), input$plot_mode, input, bar_palette(),
                       sample_palette = colour_registry()$samples, time_palette = colour_registry()$times)
  })

  # The figure with its key switched on. When the key is already on the figure
  # this IS current_plot(), so the standalone key is cut from the very figure
  # being exported.
  key_plot <- reactive({
    if (isTRUE(input$legend_key_on_figure)) return(current_plot())
    validate(need(nrow(filtered_data()) > 0, "No rows remain after filtering."))
    make_cfu_plot(
      dat = plot_data(), sumdat = current_summary(), ann = current_annotation(),
      plot_mode = input$plot_mode, y_mode = input$y_mode, error_type = input$error_type,
      input = input, bar_palette = bar_palette(), key_on_figure = TRUE,
      sample_palette = colour_registry()$samples, time_palette = colour_registry()$times,
      stats_run = stats_run()
    )
  })

  legend_key <- reactive({
    k <- legend_key_grob(key_plot(), dpi = export_dpi())
    validate(need(!is.null(k), "This figure has no groups to put in a key."))
    k
  })

  legend_text <- reactive(legend_text_starter(key_mapping()))

  output$legend_text_ui <- renderUI({
    txt <- tryCatch(legend_text(), error = function(e) "")
    tags$textarea(id = "legend_text_starter", class = "form-control", rows = 3,
                  readonly = NA, txt)
  })

  # Same post-condition as the figure: a key that could not be written raises
  # rather than handing the browser an empty file.
  save_key_file <- function(file, kind, notify = TRUE) {
    k <- legend_key()
    res <- ggsave_checked(filename = file, plot = k$grob, kind = kind,
                          width = k$width, height = k$height, units = "in", dpi = export_dpi())
    if (!isTRUE(res$ok)) stop(res$message, call. = FALSE)
    if (isTRUE(res$fallback) && isTRUE(notify)) {
      tryCatch(showNotification(res$message, type = "warning", duration = 10),
               error = function(e) NULL)
    }
    invisible(res)
  }

  # A closed sidebar section hides its outputs, and Shiny does not run a hidden
  # output: without this the menus a figure is waiting for would never arrive.
  for (id in c("layout_ui", "sheet_ui", "import_banner", "mapping_ui", "filter_ui", "control_ui", "axis_limit_ui",
               "sample_colour_ui", "time_colour_ui", "bar_color_ui", "figure_size_readout", "paper_style_status")) {
    outputOptions(output, id, suspendWhenHidden = FALSE)
  }

  output$cleaned_table <- renderDT({
    datatable(cfu_data(), options = list(pageLength = 12, scrollX = TRUE))
  })

  output$summary_table <- renderDT({
    datatable(table_summary(plot_data()),
              options = list(pageLength = 12, scrollX = TRUE))
  })

  output$raw_qc_table <- renderDT({
    datatable(raw_qc_summary(raw_data(), column_mapping()), options = list(dom = "t", scrollX = TRUE), rownames = FALSE)
  })

  output$replicate_qc_table <- renderDT({
    datatable(qc_summary(cfu_data()), options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE)
  })

  output$stats_table <- renderDT({
    datatable(current_stats(), options = list(pageLength = 15, scrollX = TRUE))
  })

  current_assumptions <- reactive(assumption_diagnostics(plot_data()))

  output$assumption_table <- renderDT({
    datatable(current_assumptions(), options = list(pageLength = 12, scrollX = TRUE), rownames = FALSE)
  })

  output$assumption_note <- renderUI({
    diag <- current_assumptions()
    vr <- max_variance_ratio(diag)
    base <- paste(
      "Per-cell spread on log10(CFU), computed on the same aggregated units the tests use.",
      "These are advisory: nothing here switches a test, and Shapiro-Wilk has almost no",
      "power at n = 3, so a passing p is not evidence of normality."
    )
    if (identical(input$stats_method, "student") && is.finite(vr) && vr > 4) {
      tagList(tags$strong("Student t-test with unequal spread. "),
              sprintf(paste("The widest cell has %.1fx the variance of the narrowest.",
                            "Student pools them; Welch, the default, does not."), vr),
              tags$br(), base)
    } else if (is_emmeans_method(input$stats_method) && is.finite(vr) && vr > 4) {
      tagList(tags$strong("Pooled-variance model with unequal spread. "),
              sprintf(paste("The widest cell has %.1fx the variance of the narrowest, and",
                            "the linear model pools one residual variance across every cell."), vr),
              tags$br(), base)
    } else {
      base
    }
  })

  output$download_assumptions <- downloadHandler(
    filename = function() "assumption_diagnostics.csv",
    content = function(file) write_csv(current_assumptions(), file)
  )

  output$omnibus_relationship <- renderUI({
    tagList(
      tags$strong("How this table relates to the Statistics tab: "),
      pairwise_family_note(pairwise_method(), stats_run()),
      tags$br(),
      sprintf("Unit of replication: %s.", replication_unit_label(plot_data()))
    )
  })

  output$anova_table <- renderDT({
    datatable(current_anova(), options = list(pageLength = 12, scrollX = TRUE))
  })

  output$figure_qa_table <- renderDT({
    datatable(figure_qa(), options = list(dom = "t", pageLength = 20, scrollX = TRUE), rownames = FALSE)
  })

  # `kind` is the FORMAT, not the device: which device can actually write that
  # format is decided per machine by ggsave_checked(). A format that cannot be
  # written raises, so a download handler fails loudly and the bundle records
  # the item as missing rather than adding an empty file.
  save_plot_file <- function(file, kind, notify = TRUE) {
    res <- ggsave_checked(
      filename = file,
      plot = current_grob(),
      kind = kind,
      width = export_width(),
      height = export_height(),
      units = "in",
      dpi = export_dpi()
    )
    if (!isTRUE(res$ok)) stop(res$message, call. = FALSE)
    if (isTRUE(res$fallback) && isTRUE(notify)) {
      tryCatch(showNotification(res$message, type = "warning", duration = 10),
               error = function(e) NULL)
    }
    invisible(res)
  }

  add_plot_slide <- function(doc, plot_obj) {
    doc <- officer::add_slide(doc, layout = "Blank", master = "Office Theme")
    # At the export size and centred, so the slide has the proportions and the
    # text size of every other export. Only a figure larger than the slide is
    # scaled down, and then as an image, so its text shrinks with it.
    place <- slide_placement(export_width(), export_height(), officer::slide_size(doc))
    where <- officer::ph_location(left = place$left, top = place$top, width = place$width, height = place$height)
    if (place$scale == 1 && isTRUE(input$ppt_editable) && requireNamespace("rvg", quietly = TRUE)) {
      # rvg::dml(ggobj=) only accepts a ggplot. A pinned panel is a gtable, so
      # it is drawn through the code path instead -- still editable vector art.
      vec <- if (inherits(plot_obj, "gtable")) {
        rvg::dml(code = {grid::grid.newpage(); grid::grid.draw(plot_obj)})
      } else {
        rvg::dml(ggobj = plot_obj)
      }
      officer::ph_with(doc, vec, location = where)
    } else {
      tmp <- tempfile(fileext = ".png")
      # Raster fallback for the static slide: use the figure export DPI, not the
      # GIF DPI (default 150), or a non-rvg PowerPoint comes out soft.
      ggsave(
        filename = tmp,
        plot = plot_obj,
        width = export_width(),
        height = export_height(),
        units = "in",
        dpi = export_dpi()
      )
      officer::ph_with(doc, officer::external_img(tmp), location = where)
    }
  }

  save_pptx_file <- function(file) {
    validate(need(requireNamespace("officer", quietly = TRUE), "Package officer is required for PowerPoint export."))
    doc <- officer::read_pptx()
    doc <- add_plot_slide(doc, current_grob())
    print(doc, target = file)
  }

  save_reveal_pptx_file <- function(file) {
    validate(need(requireNamespace("officer", quietly = TRUE), "Package officer is required for PowerPoint export."))
    reveal <- reveal_data(filtered_data(), current_summary(), input$plot_mode)
    total_steps <- nrow(reveal$groups)
    validate(need(total_steps > 0, "No bars are available for reveal slides."))

    doc <- officer::read_pptx()
    for (step in seq_len(total_steps)) {
      step_plot <- make_reveal_plot(
        dat = plot_data(),
        sumdat = current_summary(),
        plot_mode = input$plot_mode,
        y_mode = input$y_mode,
        error_type = input$error_type,
        input = input,
        step = step,
        bar_palette = bar_palette(),
        sample_palette = colour_registry()$samples,
        time_palette = colour_registry()$times,
        stats_run = stats_run()
      ) +
        labs(caption = paste0("Reveal step ", step, " of ", total_steps))
      doc <- add_plot_slide(doc, step_plot)
    }
    print(doc, target = file)
  }

  csv_literal <- function(x) {
    validate(need(requireNamespace("jsonlite", quietly = TRUE), "Package jsonlite is required for reproducibility exports."))
    txt <- paste(utils::capture.output(utils::write.csv(x, row.names = FALSE, na = "")), collapse = "\n")
    as.character(jsonlite::toJSON(txt, auto_unbox = TRUE))
  }

  dput_literal <- function(x) {
    paste(utils::capture.output(dput(x)), collapse = "\n")
  }

  manifest_payload <- reactive({
    list(
      app = "CFU Plot Studio",
      app_version = APP_VERSION,
      app_git_sha = app_git_sha(),
      generated_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      data_source = data_source_label(),
      csv_format = if (identical(import_info()$source_kind, "excel")) "not a CSV (Excel workbook)"
                   else attr(raw_data(), "csv_format") %||% "comma",
      # How the file was read: layout, sheet, lines skipped, roles with no column.
      import = import_record(import_info(), column_mapping()),
      column_mapping = {
        m <- column_mapping()
        for (role in c("concentration", "time", "replicate")) {
          if (role_is_none(m[[role]])) m[[role]] <- "(none in this file)"
        }
        m
      },
      max_variance_ratio = max_variance_ratio(current_assumptions()),
      plot_mode = input$plot_mode,
      active_comparison = active_comparison(),
      statistics_run = stats_run() %||% "none requested",
      # CPS-1/CPS-2: a bundle has to say what n counted and what scale the
      # figure summarised on, or the numbers in it cannot be interpreted.
      replication = list(
        unit = replication_unit_label(filtered_data()),
        biological_replicate_column = column_mapping()$bio_replicate %||% NA_character_,
        rows_before_aggregation = nrow(filtered_data()),
        units_after_aggregation = nrow(aggregate_biological_replicates(filtered_data())),
        bars_error_bars_and_tests_use = if (has_biological_replicates(filtered_data()))
          "one value per biological replicate" else "every row (no biological replicate column)"
      ),
      limit_of_detection = {
        lod <- lod_report()
        list(
          mode = lod$mode,
          rule = lod$rule,
          lod_value = lod$lod_value,
          substituted_value = lod$substituted_value,
          wells_at_or_below_zero = lod$n_affected,
          wells_substituted = lod$n_substituted,
          wells_excluded = lod$n_excluded,
          affected_wells = lod$wells
        )
      },
      summary_scale = list(
        y_mode = input$y_mode,
        centre_statistic = unique(as.character(current_summary()$centre_statistic %||% NA)),
        scale = unique(as.character(current_summary()$summary_scale %||% NA)),
        statistics_scale = if (is_survival_frame(plot_data())) "log10 survival ratio" else "log10(CFU)"
      ),
      settings = c(collect_plot_settings(input), list(
        bar_palette = as.list(bar_palette() %||% NULL),
        sample_palette = as.list(colour_registry()$samples),
        time_palette = as.list(colour_registry()$times)
      )),
      font = list(
        requested = font_resolved()$requested,
        used = font_resolved()$family,
        available = font_resolved()$available
      ),
      visible_data = list(
        rows = nrow(plot_data()),
        readout = if (is_survival_frame(plot_data())) "paired survival ratio" else "absolute CFU",
        survival_pairing = survival_qc(),
        samples = as.character(levels(droplevels(plot_data()$sample))),
        treatments = as.character(levels(droplevels(plot_data()$concentration_label))),
        timepoints = as.character(levels(droplevels(plot_data()$time_min)))
      ),
      figure_qa = figure_qa(),
      packages = list(
        R = as.character(getRversion()),
        shiny = as.character(utils::packageVersion("shiny")),
        ggplot2 = as.character(utils::packageVersion("ggplot2")),
        dplyr = as.character(utils::packageVersion("dplyr")),
        readr = as.character(utils::packageVersion("readr")),
        emmeans = as.character(utils::packageVersion("emmeans"))
      )
    )
  })

  reproducible_script <- reactive({
    validate(need(requireNamespace("jsonlite", quietly = TRUE), "Package jsonlite is required for R script export."))
    settings <- collect_plot_settings(input)
    # The per-bar palette lives in dynamic inputs, so collect_plot_settings
    # cannot see it. Bake it in or the exported script loses the colours.
    settings$bar_palette <- as.list(bar_palette() %||% NULL)
    # Sample and timepoint colours live in the registry, keyed by name; the
    # script reads them from settings exactly as the app reads the registry.
    settings$sample_palette <- as.list(colour_registry()$samples)
    settings$time_palette <- as.list(colour_registry()$times)
    # Which test ran and how an LOD well was set, so the caption says the same.
    settings$stats_run <- stats_run()
    settings$lod_rule <- input$lod_rule
    dat_csv <- csv_literal(plot_data())
    sum_csv <- csv_literal(current_summary())
    ann_csv <- csv_literal(current_annotation())
    settings_code <- dput_literal(settings)
    plot_mode_code <- dput_literal(input$plot_mode)
    y_mode_code <- dput_literal(input$y_mode)

    paste(c(
      "# Reproducible CFU Plot Studio figure export",
      paste0("# App:       ", app_version_line()),
      paste0("# Generated: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
      "# This script rebuilds the visible figure from embedded filtered data, summary data, annotations, and plot settings.",
      "#",
      "# How the source file was read:",
      paste0("#   Source:         ", gsub("[\r\n]+", " ", data_source_label())),
      paste0("#   ", gsub("[\r\n]+", " ", import_record_lines(import_record(import_info(), column_mapping())))),
      "",
      "library(ggplot2)",
      "",
      paste0("dat <- read.csv(text = ", dat_csv, ", check.names = FALSE)"),
      paste0("sumdat <- read.csv(text = ", sum_csv, ", check.names = FALSE)"),
      # A figure without statistic labels has an empty annotation table, which
      # read.csv() refuses outright; that must not stop the figure rebuilding.
      paste0("ann <- tryCatch(read.csv(text = ", ann_csv, ", check.names = FALSE), error = function(e) data.frame())"),
      "",
      # A role the file has no column for is one EMPTY label, and read.csv()
      # reads a column of nothing but empty cells back as NA.
      "blank_if_all_na <- function(d) { for (nm in intersect(c('concentration_label', 'time_min'), names(d))) if (nrow(d) > 0 && all(is.na(d[[nm]]))) d[[nm]] <- ''; d }",
      "dat <- blank_if_all_na(dat); sumdat <- blank_if_all_na(sumdat); ann <- blank_if_all_na(ann)",
      "for (nm in intersect(c('sample', 'concentration_label', 'time_min'), names(dat))) dat[[nm]] <- factor(dat[[nm]], levels = unique(dat[[nm]]))",
      "for (nm in intersect(c('sample', 'concentration_label', 'time_min'), names(sumdat))) sumdat[[nm]] <- factor(sumdat[[nm]], levels = unique(sumdat[[nm]]))",
      "if ('concentration_label' %in% names(ann)) ann$concentration_label <- factor(ann$concentration_label, levels = levels(sumdat$concentration_label))",
      "",
      paste0("settings <- ", settings_code),
      paste0("plot_mode <- ", plot_mode_code),
      paste0("y_mode <- ", y_mode_code),
      "",
      "# The figure builder below is the app's own make_cfu_plot(), emitted",
      "# verbatim. Keeping one implementation is the only way the exported script",
      "# can be trusted to reproduce what was on screen.",
      paste0("MM_PER_INCH <- ", MM_PER_INCH),
      exported_function_source("%||%"),
      exported_function_source("axis_limit"),
      exported_function_source("size_to_inches"),
      exported_function_source("scale_breaks_or_default"),
      exported_function_source("axis_step_breaks"),
      exported_function_source("okabe_ito"),
      exported_function_source("colour_registry_defaults"),
      exported_function_source("extend_colour_registry"),
      exported_function_source("registry_colours"),
      exported_function_source("font_family_request"),
      exported_function_source("resolve_font_family"),
      exported_function_source("fix_panel_size"),
      exported_function_source("with_measure_device"),
      exported_function_source("gtable_size_in"),
      exported_function_source("survival_axis_label"),
      exported_function_source("survival_scale_labeller"),
      exported_function_source("resolve_auto_comparison"),
      exported_function_source("is_blank_factor"),
      exported_function_source("annotation_key"),
      exported_function_source("apply_annotation_offsets"),
      exported_function_source("bar_key_columns"),
      exported_function_source("bar_keys"),
      exported_function_source("figure_key_mapping"),
      exported_function_source("error_type_caption"),
      exported_function_source("is_emmeans_method"),
      exported_function_source("emmeans_adjust_for"),
      exported_function_source("stats_caption"),
      exported_function_source("DEFAULT_SUBTITLE"),
      exported_function_source("default_subtitle_for"),
      exported_function_source("make_cfu_plot"),
      exported_function_source("legend_key_grob"),
      exported_function_source("legend_colour_table"),
      exported_function_source("colour_to_lab"),
      exported_function_source("colour_words"),
      exported_function_source("legend_text_starter"),
      "",
      "if (!'y' %in% names(ann)) ann$y <- numeric(0)",
      "p <- make_cfu_plot(",
      "  dat = dat, sumdat = sumdat, ann = ann,",
      "  plot_mode = plot_mode, y_mode = y_mode,",
      "  error_type = settings$error_type %||% 'SD',",
      "  input = settings",
      ")",
      "",
      "",
      "w_in <- size_to_inches(settings$download_width, settings$size_units %||% 'in', 8.2)",
      "h_in <- size_to_inches(settings$download_height, settings$size_units %||% 'in', 4.8)",
      "",
      "if (identical(settings$size_mode %||% 'total', 'panel')) {",
      "  # Width and height describe the DATA AREA. Pin the panel cells and let",
      "  # the figure size follow, so the panel matches the app exactly.",
      "  obj <- fix_panel_size(p, w_in, h_in)",
      "  geo <- gtable_size_in(obj, dpi = settings$download_dpi %||% 600)",
      "  w_in <- geo$width; h_in <- geo$height",
      "} else {",
      "  obj <- p",
      "}",
      "",
      "# On screen only when there is a screen: Rscript's default device is pdf(),",
      "# which cannot draw a system font such as Times New Roman.",
      "if (interactive()) { grid::grid.newpage(); grid::grid.draw(if (inherits(obj, 'gtable')) obj else ggplotGrob(obj)) }",
      "ggsave(",
      "  'cfu_plot_recreated.png', obj,",
      "  width = w_in, height = h_in,",
      "  units = 'in', dpi = settings$download_dpi %||% 600",
      ")",
      "",
      "# Legend key: the figure's own legend, cut out of the figure built with the",
      "# key switched on, and the legend text starter from the same colour mapping.",
      "key <- legend_key_grob(",
      "  make_cfu_plot(dat = dat, sumdat = sumdat, ann = ann, plot_mode = plot_mode, y_mode = y_mode,",
      "                error_type = settings$error_type %||% 'SD', input = settings, key_on_figure = TRUE),",
      "  dpi = settings$download_dpi %||% 600",
      ")",
      "if (!is.null(key)) {",
      "  ggsave('legend_key_recreated.png', key$grob, width = key$width, height = key$height,",
      "         units = 'in', dpi = settings$download_dpi %||% 600)",
      "}",
      "writeLines(legend_text_starter(figure_key_mapping(dat, sumdat, plot_mode, settings)), 'legend_text_recreated.txt')"
    ), collapse = "\n")
  })

  output$download_png <- downloadHandler(
    filename = function() "cfu_plot.png",
    content = function(file) save_plot_file(file, "png")
  )

  output$download_pdf <- downloadHandler(
    filename = function() "cfu_plot.pdf",
    content = function(file) save_plot_file(file, "pdf")
  )

  output$download_svg <- downloadHandler(
    filename = function() "cfu_plot.svg",
    content = function(file) save_plot_file(file, "svg")
  )

  output$download_key_png <- downloadHandler(
    filename = function() "cfu_plot_legend_key.png",
    content = function(file) save_key_file(file, "png")
  )

  output$download_key_pdf <- downloadHandler(
    filename = function() "cfu_plot_legend_key.pdf",
    content = function(file) save_key_file(file, "pdf")
  )

  output$download_key_svg <- downloadHandler(
    filename = function() "cfu_plot_legend_key.svg",
    content = function(file) save_key_file(file, "svg")
  )

  output$download_gif <- downloadHandler(
    filename = function() "cfu_bar_reveal.gif",
    content = function(file) {
      anim <- make_animated_cfu_plot(
        dat = plot_data(),
        sumdat = current_summary(),
        plot_mode = input$plot_mode,
        y_mode = input$y_mode,
        error_type = input$error_type,
        input = input,
        bar_palette = bar_palette(),
        sample_palette = colour_registry()$samples,
        time_palette = colour_registry()$times, stats_run = stats_run()
      )
      if (panel_mode()) {
        showNotification(
          "GIF frames are animated from the ggplot, so the panel is not pinned in the GIF. The still exports are.",
          type = "warning", duration = 8
        )
      }
      nframes <- max(anim$steps, round(input$animation_duration * input$animation_fps))
      rendered <- gganimate::animate(
        anim$plot,
        nframes = nframes,
        fps = input$animation_fps,
        width = export_width(),
        height = export_height(),
        units = "in",
        res = input$animation_dpi,
        renderer = gganimate::gifski_renderer()
      )
      gganimate::anim_save(file, animation = rendered)
    }
  )

  output$download_pptx <- downloadHandler(
    filename = function() "cfu_plot.pptx",
    content = function(file) save_pptx_file(file)
  )

  output$download_reveal_pptx <- downloadHandler(
    filename = function() "cfu_bar_reveal_slides.pptx",
    content = function(file) save_reveal_pptx_file(file)
  )

  output$download_template <- downloadHandler(
    filename = function() "dummy_cfu_template.csv",
    content = function(file) file.copy(demo_file, file, overwrite = TRUE)
  )

  output$download_preset <- downloadHandler(
    filename = function() "cfu_plot_preset.json",
    content = function(file) {
      validate(need(requireNamespace("jsonlite", quietly = TRUE), "Package jsonlite is required for plot preset export."))
      writeLines(jsonlite::toJSON(saved_settings_payload(), pretty = TRUE, auto_unbox = TRUE, null = "null"), file)
    }
  )

  output$download_manifest <- downloadHandler(
    filename = function() "cfu_analysis_manifest.json",
    content = function(file) {
      validate(need(requireNamespace("jsonlite", quietly = TRUE), "Package jsonlite is required for manifest export."))
      writeLines(jsonlite::toJSON(manifest_payload(), pretty = TRUE, auto_unbox = TRUE, null = "null"), file)
    }
  )

  output$download_r_script <- downloadHandler(
    filename = function() "recreate_cfu_plot.R",
    content = function(file) writeLines(reproducible_script(), file)
  )

  output$download_cleaned <- downloadHandler(
    filename = function() "cleaned_cfu_data.csv",
    content = function(file) write_csv(cfu_data(), file)
  )

  # Must mirror output$summary_table exactly: the button sits under the table.
  summary_for_export <- reactive({
    table_summary(plot_data())
  })

  output$download_summary <- downloadHandler(
    filename = function() "summary_statistics.csv",
    content = function(file) write_csv(summary_for_export(), file)
  )

  output$download_qc <- downloadHandler(
    filename = function() "cfu_qc_summary.csv",
    content = function(file) {
      qc_out <- bind_rows(
        raw_qc_summary(raw_data(), column_mapping()) %>%
          mutate(section = "source", value = as.character(value), .before = 1),
        qc_summary(cfu_data()) %>%
          mutate(section = "replicate_groups", check = flag, value = as.character(replicates), .before = 1) %>%
          select(section, check, value, everything())
      )
      write_csv(qc_out, file)
    }
  )

  output$download_figure_qa <- downloadHandler(
    filename = function() "cfu_figure_qa.csv",
    content = function(file) write_csv(figure_qa(), file)
  )

  output$download_stats <- downloadHandler(
    filename = function() "cfu_statistics.csv",
    content = function(file) write_csv(current_stats(), file)
  )

  # One archive holding every export the app can produce for the current figure,
  # plus a README saying what is in it and what could not be produced. Each item
  # is attempted independently: a missing optional package costs that one file,
  # not the whole bundle.
  output$download_all <- downloadHandler(
    filename = function() {
      stem <- if (!is.null(input$file) && nzchar(input$file$name %||% "")) {
        tools::file_path_sans_ext(basename(input$file$name))
      } else "cfu_plot_studio"
      paste0(gsub("[^A-Za-z0-9._-]+", "_", stem), "_bundle_", format(Sys.Date(), "%Y-%m-%d"), ".zip")
    },
    content = function(file) {
      validate(need(requireNamespace("zip", quietly = TRUE),
                    "Package zip is required to build the archive. Install it with install.packages('zip')."))
      dir <- file.path(tempdir(), paste0("cfu_bundle_", as.integer(runif(1, 1, 1e9))))
      dir.create(dir, recursive = TRUE, showWarnings = FALSE)
      on.exit(unlink(dir, recursive = TRUE), add = TRUE)

      made <- character(0)
      skipped <- character(0)
      add <- function(name, label, fn) {
        r <- tryCatch({ fn(file.path(dir, name)); TRUE },
                      error = function(e) { skipped <<- c(skipped, sprintf("%-34s %s", name, conditionMessage(e))); FALSE })
        if (isTRUE(r) && file.exists(file.path(dir, name))) {
          made <<- c(made, sprintf("%-34s %s", name, label))
        }
      }

      steps <- 13 + as.integer(isTRUE(input$bundle_gif))
      withProgress(message = "Building the archive", value = 0, {
        bump <- function(msg) incProgress(1 / steps, detail = msg)

        bump("figures")
        add("figure.png", "Raster figure at the export DPI.", function(f) save_plot_file(f, "png"))
        add("figure.pdf", "Vector figure for a manuscript.", function(f) save_plot_file(f, "pdf"))
        add("figure.svg", "Vector figure for editing in Illustrator or Inkscape.", function(f) save_plot_file(f, "svg"))

        bump("legend key")
        add("legend_key.png", "The figure's legend key on its own, raster.", function(f) save_key_file(f, "png"))
        add("legend_key.pdf", "The figure's legend key on its own, vector.", function(f) save_key_file(f, "pdf"))
        add("legend_key.svg", "The figure's legend key on its own, editable text.", function(f) save_key_file(f, "svg"))
        add("legend_text.txt", "Legend text starter: each group with its colour and marker in words.",
            function(f) writeLines(legend_text(), f))

        bump("PowerPoint")
        add("figure.pptx", "PowerPoint slide, editable vector art when rvg is installed.",
            function(f) save_pptx_file(f))

        if (isTRUE(input$bundle_gif)) {
          bump("animated GIF")
          add("figure_reveal.gif", "Animated build of the figure. Panel pinning does not apply to GIF frames.",
              function(f) {
                anim <- make_animated_cfu_plot(
                  dat = plot_data(), sumdat = current_summary(), plot_mode = input$plot_mode,
                  y_mode = input$y_mode, error_type = input$error_type, input = input,
                  bar_palette = bar_palette(), sample_palette = colour_registry()$samples,
                  time_palette = colour_registry()$times, stats_run = stats_run())
                rendered <- gganimate::animate(
                  anim$plot, nframes = max(anim$steps, round(input$animation_duration * input$animation_fps)),
                  fps = input$animation_fps, width = export_width(), height = export_height(),
                  units = "in", res = input$animation_dpi, renderer = gganimate::gifski_renderer())
                gganimate::anim_save(f, animation = rendered)
              })
        }

        bump("plotted data")
        add("data_cleaned.csv", "Every row that survived import, before plot filtering.",
            function(f) write_csv(cfu_data(), f))
        add("data_plotted.csv",
            if (is_survival_frame(plot_data())) "The paired survival ratios actually plotted, with both source counts."
            else "The rows actually plotted, after filtering.",
            function(f) write_csv(plot_data(), f))

        bump("summary")
        add("summary.csv", "Group summary exactly as shown on the Summary tab.",
            function(f) write_csv(summary_for_export(), f))

        bump("statistics")
        add("statistics.csv", "Every comparison, with intervals, effect sizes and adjusted q values.",
            function(f) write_csv(current_stats(), f))
        add("anova.csv", "ANOVA table, with the sum-of-squares type it used.",
            function(f) write_csv(current_anova(), f))

        bump("QC")
        add("qc_replicates.csv", "Source checks and per-group replicate structure.",
            function(f) {
              write_csv(bind_rows(
                raw_qc_summary(raw_data(), column_mapping()) %>%
                  mutate(section = "source", value = as.character(value), .before = 1),
                qc_summary(cfu_data()) %>%
                  mutate(section = "replicate_groups", check = flag, value = as.character(replicates), .before = 1) %>%
                  select(section, check, value, everything())
              ), f)
            })
        add("figure_qa.csv", "Publication-readiness checklist for this figure.",
            function(f) write_csv(figure_qa(), f))
        add("assumption_diagnostics.csv", "Per-cell spread and normality checks on the tested units (advisory).",
            function(f) write_csv(current_assumptions(), f))
        # CPS-3: only written when there is something to record, so a clean
        # dataset does not ship an empty file the README has to explain.
        if (lod_report()$n_affected > 0) {
          add("lod_wells.csv", "Wells reporting a count at or below zero, and what was done with each.",
              function(f) write_csv(lod_report()$wells, f))
        }

        bump("reproducibility")
        add("recreate_figure.R", "Standalone script that rebuilds this figure from embedded data.",
            function(f) writeLines(reproducible_script(), f))
        add("plot_preset.json", "Every plot setting, reloadable from the sidebar.",
            function(f) writeLines(jsonlite::toJSON(saved_settings_payload(), pretty = TRUE,
                                                    auto_unbox = TRUE, null = "null"), f))
        add("analysis_manifest.json", "What was loaded, what was filtered, and how the figure was made.",
            function(f) writeLines(jsonlite::toJSON(manifest_payload(), pretty = TRUE,
                                                    auto_unbox = TRUE, null = "null"), f))

        bump("README")
        writeLines(c(
          "CFU Plot Studio export bundle",
          paste0("App:     ", app_version_line()),
          paste0("Created: ", format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z")),
          paste0("Source:  ", if (identical(active_source(), "upload") && !is.null(input$file)) input$file$name else "bundled example data"),
          paste0("Figure:  ", format_figure_size(export_width(), export_height(), export_dpi())),
          paste0("Readout: ", if (is_survival_frame(plot_data()))
            paste0("paired survival, ", input$surv_readout, " relative to ", input$surv_baseline,
                   ", within each replicate")
            else "absolute CFU"),
          "",
          "HOW THE FILE WAS READ",
          tryCatch(import_record_lines(import_record(import_info(), column_mapping())),
                   error = function(e) "Not recorded."),
          "",
          "CONTENTS",
          made,
          if (length(skipped) > 0) c("", "NOT INCLUDED", skipped) else NULL,
          "",
          "To rebuild the figure without this app, open recreate_figure.R in R and run it.",
          "It carries its own copy of the plotting code and the data it needs.",
          "To carry on in the app instead, load plot_preset.json from the sidebar.",
          "",
          "https://github.com/mbaffour/cfu-plot-studio"
        ), file.path(dir, "README.txt"))

        bump("compressing")
        zip::zip(zipfile = file, files = list.files(dir), root = dir)
      })

      if (length(skipped) > 0) {
        showNotification(
          paste0(length(skipped), " item(s) could not be produced and are listed in the README."),
          type = "warning", duration = 8)
      }
    }
  )

  output$download_anova <- downloadHandler(
    filename = function() "cfu_anova.csv",
    content = function(file) write_csv(current_anova(), file)
  )
}

shinyApp(ui, server)
