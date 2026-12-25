# Changelog

All notable changes to CFU Plot Studio. Versions follow [semantic versioning](https://semver.org/).

Entries marked **STATISTICS CHANGE** alter numbers this app has previously produced.
Figures and p-values from a version before such a change are not comparable with figures
and p-values from a version after it.

## 0.4.2 — unreleased

Fixes from the December 2026 review; `LOOP-2026-12.md` lists every finding. The default
figures of a file with one row per replicate are still byte-identical to 0.3.0.

### Numbers that change

- **STATISTICS CHANGE. Numbers change: bars, error bars and the Summary table** of a file with
  several plates per biological replicate. The tests have used one value per biological
  replicate since 0.2.0, but the figure and `summary.csv` still summarised plates, under a
  caption quoting n in biological replicates. They now use the same values as the tests.
  Example: three cultures with log10 means 7.00, 7.20 and 6.85, four plates each: SD 0.157 is now
  0.176, SEM 0.045 is now 0.101, and the 95% CI half-width 0.100 is now 0.436. With 6, 1 and 1
  plates per culture the bar moves too: means of 8, 6 and 6 were drawn at 7.50 and are now drawn at
  6.67, the value the test uses. In `summary.csv` `n` is the number of cultures, the
  `arithmetic_*` columns are taken over cultures, and `n_technical_measurements` is added. Points on the
  figure are still every plate. A file with one labelled row per replicate does not change.
- **Numbers change: rows with a blank biological replicate label.** The tests have left them
  out since 0.2.0; the bar, its error bar, n and the Summary table now do too, also in a file that
  otherwise has one row per replicate. Example: log10 values 8.0, 8.2 and 8.1 with labels and 6.0
  without were drawn at 7.58 with n = 4 and are now drawn at 8.10 with n = 3. The row is still a
  point, and the caption counts it.
- **Numbers change: files whose decimal mark does not match their delimiter.** The decimal mark
  was assumed from the delimiter and the other mark deleted, so `1.5E+08` in a semicolon file, and
  `1,5E+08` in a tab file or quoted in a comma file, all loaded as 1.5e9, and `7.91e+07` as 7.91e9, with
  no warning. They now load as written. The mark is read off the cells of each column; a count,
  treatment or time column that mixes both is refused; the banner, the manifest and the bundle README name the mark.
- **Numbers change: thousands separators and decimal commas in a count column that also holds text**
  such as `TNTC`, whether text is the smaller or the larger part of the column. `1,400,000` beside a
  `TNTC` was dropped as not a number and is now 1.4e6; `15.000` meaning 15000 in a decimal-comma file
  was read as 15 and is now 15000, with a note in the banner. A column whose header does not name
  counts is read the same way once it is chosen as the CFU column.
- **Numbers change: wide tables in which a sample or replicate column is mostly, or only, `TNTC`** (also `TFTC`,
  `TMTC`, `ND`, `too many`, `<30`, `>300`). The column was taken for the sample names, so the other samples' counts
  were drawn under its cells; it is now read as the sample it is. Example: a sheet `Time, WT, KO` with KO = 2.5E+06
  and three `TNTC` drew WT's four counts as two samples called "2.5E+06" and "TNTC" and left KO out; it now
  draws WT with those four counts and KO with one count, 2.5e6, and counts the three `TNTC` wells as not numbers.
  With the layout set to wide by hand KO became the treatment; that is right now too. A mostly-`TNTC` `Rep 3` had
  become the treatment; under the headers `CFU 1`, `CFU 2`, `CFU 3` only `CFU 1` was read.
- **Numbers change: small colony counts beside a single `TNTC` in a wide table.** A column named like a strain list
  (`Vector`, `Strain`) that held 12, 14, 15 and `TNTC` was taken for the sample names, so KO's four counts were
  drawn under "12", "14", "15" and "TNTC"; it is now the sample Vector with counts 12, 14 and 15. A column of repeated
  small counts and a `TNTC` was taken for a replicate or time column and the file asked for its roles; it is now a sample.
  This does not hold for `ND`, which can also be an isolate or passage that was not determined: a column of small whole
  numbers with a few `ND` is read as in 0.4.1. `Isolate, Time, Value` with isolates 1, 2 and ND asks for its columns, and
  `Vector` with 12, 14, 15 and `ND` is still taken for the sample names; name that column `EV`, say.
  A table with only a time column and one mostly-`TNTC` column is read as one sample named by that column's header.
- No p value, q value or estimate changes for a file that was read correctly.

### Fixed

- **Statistic labels** sit over their own bar in their own facet. In the faceted figure a
  treatment-versus-control comparison printed every sample's label at one place, a timepoint
  comparison opened a panel headed NA, `emmeans` stacked all sample pairs on top of each
  other, and a comparison against numeric doses drew no label at all. A bar missing from a group no
  longer shifts the survival labels off their neighbours. With *All treatment pairs* the caption says no pair is marked.
- **The caption, the default subtitle, the ANOVA note and the manifest name the test that
  ran.** They named the selected one: Tukey on a survival figure where Welch ran, Dunnett
  where it does not apply, a Welch test with one sample, "BH-adjusted" with no correction.
  The IQR caption no longer claims a median, the LOD/2 caption no longer says the well sits
  at the LOD, a rank test on a survival figure is no longer called paired, and a paired one is no longer
  called a Welch test.
- **All treatment pairs** no longer replaces the figure with "n < m" when a strain has one treatment.
- **A `Time (h)` column is labelled in h**, not min. The unit is read from the header until
  you type one; the banner says which unit is in force. A preset or paper style saves a unit only if
  you typed it, so the unit of one file does not label the next.
- **Tukey HSD with *Each treatment vs control*** is reported as what `emmeans` runs there: Sidak's
  correction. The caption, subtitle and `test` column said Tukey HSD. The p values are the same as
  before (example: Sidak 0.0615; Tukey HSD over all pairs would be 0.0730). Choose Dunnett for
  comparisons with a control, or *All treatment pairs* for Tukey HSD.
- **The n row** has its own space in a figure with no treatment column. It was printed over the caption, and
  off the page with the caption off. Figures with a treatment column are drawn as before.
- **MG1655+ and MG1655-** (names that differ only in punctuation) have their own colour pickers.
- **A preset** restores the survival baseline, readout, axis, replicate matching and y limits, and
  the bundle's `plot_preset.json` carries the sample and timepoint colours.
- **A JSON file that is not a preset** is refused in a sentence. It ended the session, and as
  `paper_style.json` it stopped the app at every start.
- **Filters keep the choice in force** when a unit is typed, the plot mode changes or the LOD rule
  changes, and the y limits stay while the axis is the same. A new file still starts from everything.
- **Colours**: the demo data's strains no longer take blue and vermillion from the first uploaded
  file, and typing a time unit no longer fills the colour registry with half-typed
  timepoints. The first strains of an upload after the demo therefore start at blue, not
  bluish green. Colours in a saved preset or paper style still win.
- **Place legend** puts the legend where the click was in a faceted figure.
- **An empty selection** says "Choose at least one sample." instead of a blank page.
- **PowerPoint** places the figure at its export size, centred; it was stretched to the slide.
- Survival ticks at half-log steps read `0.316x` and `31.6%`, not seven digits.

### Added

- **Intervals for the `emmeans` methods**: `conf.low`, `conf.high`, the fold-change interval, `n_a`,
  `n_b`, and `interval`, which says whether the interval is simultaneous (Tukey, Dunnett) or per comparison.
  Also `numerator`, `denominator` and `pair_rank`; a numeric dose is written `50 - 0` in `contrast`.
- **Dunn's test** as a statistical test, tie-corrected, checked against rstatix 1.1.0. Its omnibus is
  Kruskal-Wallis. (Deferred in the September audit as CPS-7.) It needs three or more groups in a
  panel. A panel with two is left untested with a sentence, because the normal approximation gives
  p = 0.0495 for 3 versus 3 where the exact p is 0.1. The caption and each row name the approximation.
- A banner and Figure QA note when positive counts lie below the limit of detection.
- Alt text on the preview: the title and the legend text.

### Changed

- The preview is shown fitted to the page (**Show at actual size** switches), stays in view while
  the settings are scrolled, and the sidebar is grouped into sections, the first two open. On a phone a
  **Jump to figure** link leads the page. The introduction cards moved below the figure.
- The menus say *Between timepoints* and *One sample, all timepoints*.
- `svglite` is a required package in `run_app.R`; `car` and `systemfonts` are listed as optional.
- Pairwise tests take about half the time on large tables, with identical results.
- Reading a text file takes longer than in 0.4.1, because the decimal mark is worked out from every cell:
  about 0.45 s for 20,000 rows, where 0.4.1 took 0.13 s.

## 0.4.1 — 2026-11-30

Data loading that takes the sheet as it is kept. The app used to load only a long table
with all five roles; anything else showed raw errors, mapped the missing roles to the
first column, or said "No rows remain after filtering".

What stays the same for a file 0.4.0 could load: the table read from it is the same,
column for column, and the same column mapping gives the same data, statistics and
figure (`tests/test_data_loading.R` compares against `git show a84b5a1:app.R`); the
default figures are still byte-identical to 0.3.0. What differs is the DEFAULT mapping,
and only where 0.4.0 fell back to the first column: a long file with no header that
looks like a treatment, a time or a replicate now starts with that role set to *(none in
this file)* instead of mapped to the first column, which changes n, the error bars and
the tests relative to 0.4.0's default for that file. Choosing the old column in the menu
gives the old result.

### Added

- **Wide tables.** A table with one column per sample (replicates as repeated column
  names, as stacked blocks of rows under a restarting first column, or one row per
  replicate with no first column) or with one row per sample and replicates in columns is
  detected and reshaped to the long table before the column menus, which then show the
  reshaped columns already assigned. A leading column is kept as the time when its header
  looks like time, otherwise as the treatment. Blank cells are plates that were not
  counted, never zeros. Detection is a rule on the headers and it leans towards long: a
  header naming the measurement (CFU, count, colonies, titre) means long, as does a
  column of sample names beside columns that are not a numbered set, or a text column
  whose header says nothing. A table the rule cannot place stays long and asks for the
  missing role; **Table layout** is the way in.
- **Table layout** control: Detect automatically / Long (one row per plate) / Wide:
  samples in columns / Wide: replicates in columns. It belongs to the data, so it is not
  a plot setting, is in no preset or paper style, and goes back to automatic when a new
  file is loaded.
- **Excel.** `.xlsx` and `.xls` are read with the optional `readxl` package (added to
  `OPTIONAL` in `run_app.R`): the first sheet by default, and a **Sheet** menu when the
  workbook has more than one. The file picker accepts them.
- **Title rows above the header** are skipped, in text files and in sheets. A title with
  a comma in it (which splits into two cells and looks like a header) is recognised when
  the next filled line looks like the real header and either a blank line separates
  them or the title has fewer cells than the rows below.
- **A banner** under the file picker and above the figure says how the file was read:
  the sheet, the lines skipped, the wide layout and what it was reshaped into ("Read as a
  wide table: 2 samples in columns, 3 replicates from repeated column names, 'Time
  (min)' kept as a column. Change it under Table layout."), the blank cells left out, the
  roles the file has no column for, and the columns that were not used.
- **The same description in every bundle**: `analysis_manifest.json` (`import`), the
  bundle `README.txt` ("HOW THE FILE WAS READ") and the header of `recreate_figure.R`
  record the layout, the sheet, the lines skipped and the roles set to none.
- `tests/test_data_loading.R` and `tests/fixtures/`.

### Changed

- **Treatment, time and replicate are optional.** Each menu has a *(none in this file)*
  choice, and that is what the guess falls back to when no header matches — it used to
  fall back to the first column, so a file of `Sample, CFU` had all three mapped to
  `Sample`: one replicate per group, no error bars, no tests. Now, with no treatment
  column the samples are compared directly (and the default "Treatment" x-axis title is
  not drawn); with no time column there is one unlabelled timepoint and no facet strip,
  timepoint menu or timepoint colour picker; with no replicate column each row is its own
  replicate within its sample, treatment and time, numbered in file order and labelled
  *technical replicates only*. The methods caption no longer names a test between
  timepoints or treatments for a file that has no time or no treatment column.
- The sample column falls back to the first column that is not numbers, and the CFU
  column to the only numeric column no other role claimed. When neither can be told, the
  menu asks ("Choose a column") instead of settling on the first column.
- Paired survival says in a sentence when it cannot be formed: no time column, only one
  timepoint, or no replicate column to pair baseline with readout by.
- `phage`, `moi`, `antibiotic` and `drug` are recognised as treatment headers.
- The bundle README names the bundled example data as the source when the example data
  is what was plotted, even if a file was uploaded earlier in the session.

### Fixed

- **Raw errors when a new file replaced the loaded one.** The column menus held the old
  file's names for a flush or more, and every output showed `Tibble columns must have
  compatible sizes`. A mapping (or a sample/timepoint filter) that names something the
  new table does not have is now "not ready", never an error, and `prep_cfu_data()`
  refuses a mapping with a missing column in a plain sentence.
- **A file that is not a CFU table** no longer says "No rows remain after filtering" or
  draws a nonsense figure. It says which columns were found, what is needed and which
  role could not be assigned; a CFU column with no positive numbers is named, with one of
  its cells.
- A zip or Excel file under a `.csv` name, an Excel file without `readxl`, an empty file
  and UTF-16 "Unicode Text" each get one sentence instead of CSV garbage.
- The legend text starter was empty for a figure coloured bar by bar (the key image was
  right); it now lists every bar.

## 0.4.0 — 2026-11-09

One style for the whole paper. No statistic, summary or plotted value changes, and
figures with every setting at its default render byte-identically to 0.3.0
(`tests/test_paper_style.R` renders the demo data in all four plot modes with the 0.3.0
code and this code, in separate R processes, and compares the SVG files and legend keys
byte for byte).

### Added

- **Colours by sample and timepoint NAME.** The two numbered sample pickers and the two
  timepoint pickers ("0 min color", "120 min color") are replaced by one picker per
  sample and one per timepoint in the loaded data, labelled with the name. Colours live
  in a per-session colour registry keyed by name (`extend_colour_registry()`,
  `registry_colours()`): loading another CSV keeps every name's colour and gives a new
  name the first default no other name uses. `figure_key_mapping()` reads the registry,
  so the figure, the legend key and the text starter follow it; per-bar colours seed
  from it. **Apply Okabe-Ito** assigns Okabe-Ito in level order to the names loaded.
  Presets, the manifest and `recreate_figure.R` carry `sample_palette` and
  `time_palette` (name -> hex); loading a preset merges them by name and keeps names the
  current CSV lacks.
- **Font family.** A **Font** menu (Default sans, Arial, Helvetica, Times New Roman,
  Serif, Custom…) above **Base font size**, threaded through both themes, every
  `element_text()` and both `geom_text()` layers (statistic labels and the n row), so
  the legend key, PowerPoint, reveal slides and GIF follow. `resolve_font_family()`
  checks a named font with systemfonts (optional) and falls back to sans when the
  machine does not have it; the app says so once, and Figure QA has a **Font** row
  (requested / used). Saved in presets, the manifest (requested and used) and
  `recreate_figure.R`.
- **Paper style.** **Save as paper style** writes the current settings and colour
  registry to `paper_style.json` beside `app.R` (`CFU_PAPER_STYLE` overrides the path),
  in the shape of a preset with `"kind": "paper_style"`. It is applied at every start
  through the same code as a preset upload (`apply_preset_settings()`), except the
  settings that belong to one figure (`figure_specific_setting_ids`: plot title, plot
  mode, y minimum, y maximum, survival baseline, survival readout, statistics shown).
  **Forget paper style** deletes the file after a confirmation. `paper_style.json` is
  git-ignored.
- `tests/test_paper_style.R`.

### Changed

- **A figure with three or more samples or timepoints** now colours the third and later
  groups with Okabe-Ito (bluish green, reddish purple, orange, ...) instead of
  `hcl.colors("Dark 3")`. One- and two-group figures are unchanged. "Dark 3" is used only
  past eight samples (ten timepoints).
- Deselecting a sample no longer shifts the others' colours: colour follows the name.

### Compatibility

- A preset saved before 0.4.0 still loads. Its `sample_color_1` / `sample_color_2` go to
  the first and second sample loaded at the time, `time_color_1` / `time_color_2` to the
  first and second timepoint, and a notification says so. A preset that carries
  `sample_palette` / `time_palette` uses those instead.

### Fixed

- **Colour settings in presets were never restored.** The axis, guide-line, outline,
  single-bar and statistic-label colours fell into the slider residual of
  `slider_setting_ids` and were sent through `updateSliderInput(as.numeric("#262626"))`.
  They now have their own list, `colour_setting_ids`, and `updateColourInput()`.
- **A preset in millimetres no longer has its size converted twice.** Applying
  `size_units` with the width and height made the unit converter treat the preset's
  numbers as inches; the converter is now told the preset's units are in force.
- **`recreate_figure.R` no longer draws on Rscript's default `pdf()` device**, which
  cannot draw a system font such as Times New Roman (it stopped with "failed to find or
  load PDF CID font" on the log10 axis title). It draws to the screen only in an
  interactive session; the PNG files it writes are unchanged.

## 0.3.0 — 2026-11-08 (released together with 0.4.0)

The legend key. No statistic, summary or plotted value changes: figures with the new
switch off render byte-identically to 0.2.0 (checked on SVG output in every plot mode).

### Added

- **Legend key for every figure.** Under the figure's PNG / PDF / SVG buttons: **Key
  PNG / Key PDF / Key SVG**, a read-only **Legend text starter** with a **Copy** button,
  and a **Place key on figure** switch.
  - The standalone key is the figure's own legend, cut out of the figure built with the
    key switched on (`legend_key_grob()`), so its glyphs, exact colours, outline, names
    and font are the ones drawn on the figure. Names are live text in SVG and PDF. It is
    written through `ggsave_checked()`, so a failed write raises rather than shipping an
    empty file.
  - **Place key on figure** draws that same legend on the figure at the chosen legend
    position (the right margin when the position is *none*). It is how the one-sample
    figure and per-bar colouring, which normally show no legend, get a key.
  - The text starter reads `NAME (colour, marker); ...` plus the outline colour. Colour
    words are the nearest entry of a fixed 27-name table by CIE Lab distance, with
    "light" / "dark" added only when two groups in one figure would share a word.
  - The switch is saved in plot presets, the manifest and `recreate_figure.R`.
- **One colour mapping per figure.** `figure_key_mapping()` is now the single place a
  figure's groups get their fill colours; `make_cfu_plot()` passes its values to
  `scale_fill_manual()` in every mode, and the key and text starter are read from it.
- `tests/test_legend_key.R`: from the files the handlers write, on a three-sample fixture.

Figures the app makes, and how each gets its key:

| Figure | Encodes groups by | Key |
| --- | --- | --- |
| Main figure, *combined* mode (PNG / PDF / SVG / preview) | fill per sample | standalone key + switch |
| Main figure, *survival* mode | fill per sample | standalone key + switch |
| Main figure, *sample_both* mode | fill per timepoint | standalone key + switch |
| Main figure, *sample_time* mode | one sample, one colour | standalone key (one entry) + switch |
| Any mode with per-bar colouring | fill per bar | standalone key (one entry per bar) + switch |
| PowerPoint slide | same figure | embedded via the switch |
| Reveal slides (PPT), one per step | same figure, groups revealed so far | embedded via the switch |
| Animated GIF | same figure | embedded via the switch (not panel-pinned, as before) |
| Download everything (.zip) | — | `legend_key.png/.pdf/.svg` + `legend_text.txt` |
| `recreate_figure.R` | — | rebuilds `legend_key_recreated.png` + `legend_text_recreated.txt` |

The app has no other figures: the QC, assumption-diagnostics, statistics and ANOVA tabs
are tables. There is no per-group marker shape or line type to key — every group is a
bar or a shape-21 circle with the same outline — so the key varies by fill only.

### Fixed

- **`recreate_figure.R` now runs in a fresh R session.** It called `stats_caption()`,
  which since 0.2.0 needs `is_emmeans_method()` and `emmeans_adjust_for()`, without
  carrying them, so any figure with statistics failed; a figure with no statistic labels
  failed on `read.csv()` of the empty annotation table. `test_bundle.R` did not see
  either because it runs the script inside a session that already holds the app's
  helpers; `test_legend_key.R` runs it in a separate `Rscript` process.

## 0.2.0 — 2026-09-14

The 2026-09 statistical audit and its fixes. Every finding and its disposition is in
`AUDIT-2026-09.md`.

### Comparability with 0.1.x

**Statistics from 0.1.x are NOT comparable with 0.2.0.** Two changes move published-looking
numbers:

- Any file that carries technical plate replicates will produce different p-values,
  confidence intervals, effect sizes and degrees of freedom, because `n` now counts
  biological replicates rather than plates. p-values generally get **larger** — the old
  ones were inflated. A file with exactly one row per biological replicate is unaffected.
- Everything drawn on the **Raw CFU on log axis** mode changes: the bar is now the
  geometric mean rather than the arithmetic mean, and the error bar is multiplicative.
  The default `log10(CFU)` axis is unchanged.

If you need to reproduce an older figure exactly, check out the 0.1.0 tag; the version is
now stamped into every export bundle so an existing bundle can be traced to the code that
made it.

### Changed — STATISTICS CHANGE

- **Technical replicates no longer inflate `n`** (CPS-1). The data mapping asks which
  column identifies the *biological* replicate. Rows sharing that value are technical
  repeats and are averaged on the log10 scale — the geometric mean of the plates, the
  scale every test runs on — before the pairwise tests, the ANOVA, the `emmeans` model and
  survival pairing. Previously `run_two_group_test()` pulled every row, so three
  biological replicates plated four times each entered a t-test as `n = 12` on 22 df; on a
  0.4-log difference that reports p = 9e-11 where the honest test on the three biological
  means gives p = 0.008. The paired survival path had always collapsed within a replicate
  label first, so the two paths disagreed by construction about what a replicate was.
  A file with no such column is not guessed at: the banner, the caption, the QC table and
  a `unit_of_replication` column on every result all say "technical replicates only".
  `n_a` / `n_b` now report the units actually compared.
- **"Raw CFU on log axis" summarises on the log scale** (CPS-2). That mode previously
  summarised on the raw scale while the statistics and the caption both said log10, so on
  wells at 1e6 / 1e7 / 1e8 the bar sat at 2.35e7 — 2.35x the geometric mean the test
  analysed — `mean - SD` came out negative, and the lower whisker was silently clamped to
  machine epsilon, drawing an error bar across some twenty decades. Both axis modes now
  summarise on log10; the raw mode back-transforms, giving a geometric mean with a
  multiplicative interval that is positive by construction. The caption names the centre
  statistic and the scale instead of an unqualified "mean ± SD".
- **The correction scope is honoured by the `emmeans` path** (CPS-5). `run_contrast()`
  hardcoded a global adjustment and attached no panel column, so the "Within each
  panel/group" control was inert for that method. The `emmeans` `by` variables are now the
  panel and the user's scope is applied.

### Added

- **Limit-of-detection substitution** (CPS-3). A plate with no colonies is a measurement
  below the limit of detection, not a gap, and dropping it biases a log-reduction *towards
  the null*: on control 1e8 x3 against treated 1e2, 1e2 and 0, dropping the zero reports
  6.0 logs where censoring at 1 CFU/mL gives 6.667. **Counts at or below zero** in the
  sidebar now offers substitution at a user-set LOD (default 1 CFU/mL), at the LOD or at
  LOD/2, against the unchanged default of exclusion. Censored wells are marked in the
  plotted frame, counted in the summary, named in the figure caption and in a new
  "Non-positive counts" figure-QA check, and listed well by well in
  `analysis_manifest.json` and in `lod_wells.csv` inside the bundle. A biological
  replicate is marked censored if any of its plates was.
- **Tukey HSD and Dunnett-versus-control post-hoc procedures** on the `emmeans` model
  (CPS-7), for users who want the classical protected route. They control the family-wise
  error themselves, so the app's own correction is disabled for them and the table records
  `p_adjust_method = none` rather than correcting twice. Dunnett degrades rather than
  mislabelling an all-pairs family.
- **A Kruskal-Wallis omnibus** for the rank-test family (CPS-7), so the omnibus and the
  pairwise table describe the same kind of procedure. Dunn's post-hoc is not implemented.
- **A statement of what the ANOVA is** (CPS-7). The ANOVA tab now says in words whether the
  pairwise table is a protected post-hoc family or an independent one, rather than leaving
  the layout to imply the former.
- **Assumption diagnostics** (CPS-6). The QC tab carries a per-cell table of `n`, mean and
  SD on `log10(CFU)`, a Shapiro-Wilk p where one is defined, and each cell's variance as a
  ratio to the narrowest, computed on the aggregated units the tests use. A note appears
  when Student or a pooled-variance `emmeans` model is selected and the widest cell has
  more than 4x the variance of the narrowest. Deliberately advisory: nothing switches a
  test and nothing is gated on a p-value, because at n = 3 Shapiro-Wilk has almost no
  power. Exported as `assumption_diagnostics.csv`.
- **A CSV dialect control** (CPS-9) with comma, semicolon/decimal-comma and tab options,
  defaulting to sniffing the delimiter from the first few lines. A European export
  (`1,5E+08` with `;` separators) previously parsed to a character column, then to `NA`,
  and was dropped wholesale by the `!is.na(cfu)` filter. The dialect used is recorded in
  the manifest.
- **`APP_VERSION`** (CPS-8), surfaced in the UI header and written into
  `analysis_manifest.json`, the bundle `README.txt` and the `recreate_figure.R` header,
  with the short git SHA when the app runs from a checkout. A bundle that cannot name the
  code that produced it is not reproducible, which is the whole claim of that export.
- **Geometric dispersion in `summary.csv`** (CPS-10): `geometric_sd_factor`,
  `geometric_mean_low` and `geometric_mean_high`, a multiplicative interval around the
  geometric mean, which previously carried no dispersion at all.
- **A "Unit of replication" figure-QA check** (CPS-1).

### Fixed

- **`cairo_pdf` exports silently wrote nothing** (CPS-4). `ggsave()` reports a graphics
  device that failed to open as a *warning*, not an error, so on macOS without XQuartz the
  PDF download handed the browser an empty file and the export bundle lost `figure.pdf`
  without saying so. `capabilities("cairo")` returns `TRUE` on exactly those machines, so
  it is not a usable guard. `ggsave_checked()` now asserts the post-condition instead — the
  file must exist, be non-empty and start with the magic bytes of the format requested —
  and falls back from `cairo_pdf` to the base `pdf` device with a visible note about font
  embedding. A format that cannot be written at all raises, so the bundle records it as
  missing rather than shipping a zero-byte file.

### Renamed

- `mean_cfu` / `sd_cfu` / `sem_cfu` in `summary.csv` are now `arithmetic_mean_cfu` /
  `arithmetic_sd_cfu` / `arithmetic_sem_cfu` (CPS-10). On three wells at 1e6, 1e7 and 1e8
  the arithmetic mean is 3.7e7 against a geometric mean of 1e7, and the old names sat
  beside `geometric_mean_cfu` with nothing but the word to tell them apart. **Any script
  reading those three columns by name needs updating.**

### Tests

- `tests/test_statistics.R` gained coverage of the unit of replication, the back-transformed
  plot summary, the `emmeans` panel and scope, Tukey and Dunnett, the LOD rules, the summary
  column names and the assumption diagnostics. Each case re-derives its expected value from
  first principles rather than from the app's own helpers.
- `tests/test_bundle.R` previously asserted only that `figure.pdf` was *in* the archive,
  which the CPS-4 defect satisfied with an unreadable file; it now checks the headers of all
  three figure formats and the version stamps.
- `tests/test_panel_size.R` covers `ggsave_checked()` directly, including a device chain that
  cannot work.
- `tests/test_column_matching.R` covers the CSV dialects.

## 0.1.0 — 2026-09-12

Initial public release. See `RELEASE_NOTES_v0.1.0.md` for the full list.
