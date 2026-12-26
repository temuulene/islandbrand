# islandbrand 0.3.0

This release builds whole slide decks, stacks counts with their totals, marks
targets on trend figures and colours maps with up to seven ordered classes. It
also corrects figures of shares made from data with missing values. Use it with
islandepi 0.2.0 or later.

## Before you update

* Check your `islh_share_bars()` figures. If a bar had a missing value, such as
  a suppressed count, version 0.2.0 counted it as zero, so the other shares in
  that bar were too high. The bar is now left out, and a message names it.
  Redraw any figure of shares made from data with missing or suppressed counts.
  Figures made from complete data do not change.
* Scripts written for version 0.2.0 still run. No function or argument was
  removed or renamed.

## Slide decks

* New `islh_slide()` and `islh_pptx_deck()` build a slide deck in the format of
  the population health status (PHS) update. Each slide has its key message as
  the title, one or two figures, and boxes beside them for number callouts and
  a short message. A footer holds the section name and slide number. Slides can
  also have alternative text and speaker notes. The titles, callouts, messages
  and footer stay editable in PowerPoint. Every figure is drawn to fit its space
  in your PowerPoint template, so nothing is stretched.
* New `islh_deck_style()` changes the colours, sizes and widths of the whole
  deck in one place.
* `islh_stat_callout()` can lead with the comparison: `highlight = "difference"`
  shows "19%" over "higher than BC". It also writes alternative text.

## Figures

* New `islh_stack_bars()` stacks counts, with each count inside its segment
  and the total at the end of the bar. Use it when readers need the totals as
  well as the split. It takes up to four categories, and leaves out a bar's
  total when one of its counts is missing.
* `islh_trend_plot()` marks a target with the new `target` argument: a light
  green band for a range, such as `target = c(-Inf, 450)` for 450 or lower, or a
  dotted line for a single value. It works in every layout. The target is named
  beside the band where no line crosses the words, and in the figure's notes
  otherwise. `target_label` sets the name.
* `scale_fill_islh_ordinal()` takes up to seven classes when you name two colour
  families. `family = c("fern", "blue")` runs from light fern to dark blue, and
  `c("cedar", "blue")` from light cedar to dark blue. The order also shows in
  black and white and for colour-blind readers.

## Fixes

* `islh_bar_compare()` no longer cuts off the longest bar's label on a narrow
  figure.
* `islh_plotly()` converts every `islh_trend_plot()` line figure. It stopped
  with "object 'x' not found" when no end label had to move aside.
* `islh_pptx_place()` accepts `&`, `<` and quotation marks in `alt` with every
  version of officer. Versions before 0.7.9 stopped with an error.
* `islh_save_plot()` warns when a crowded figure is saved too short, and says
  what text size or height would fit. At the PHS presets, the row layouts of
  `islh_trend_plot()` with all 14 local health areas and a title are too tall,
  so area names could print over each other.
* `islh_trend_plot()` leaves a little more space between a line's last point and
  its label.
* The help for the ordinal scales now says that, with one colour family, the
  first level takes the darkest colour. It said the reverse. The colours have
  not changed.
* The licence note that reports carry with BC Sans links to the licence text
  again. The old address no longer exists.

## Guides and installation

* The guides are easier to follow for R users who know no other programming
  language. The "Writing reports" guide no longer prints a table's raw HTML,
  and its figure example is no longer blank. Example chunks now start with
  `{r}`, so they run when you copy them into a report. The code in the maps
  guide uses dplyr and real boundaries, and the Git steps use RStudio rather
  than typed commands.
* The maps guide's example for clipping boundaries to the coastline now
  downloads real map files, so you can run it as it is. The old code stopped
  with an error, repeated areas or left the water in with some land files.
* Staff install from GitHub with `remotes::install_github()`, and the README
  and guides now describe only that route. The steps for installing from a
  `.zip` file are gone.

# islandbrand 0.2.0

This release adds figures for slide decks, new guides and faster figures. Use
it with islandepi 0.2.0.

## Before you update

* Two- and three-category charts now use Thistle and Fern after Blue, and
  Central Vancouver Island is Fern. Redraw older figures that will sit beside
  new ones.
* `islh_example_trends()` names its level column `area_level`, not `level`.
* R 4.2 and `ggplot2` 3.5.2 are the new minimum versions.

## Fixes to the slide figures

* `islh_trend_plot()` labels evenly spaced years. A series from 2021 to 2026
  skipped 2023; now up to seven years are all labelled, and longer series step
  evenly from the first year, with a shorter last gap only where the years do
  not divide evenly. Narrow panels drop labels rather than overlapping them.
* The dumbbell layout marks Island Health with a dark blue diamond. When it was
  drawn as a row, it took the same blue as South Vancouver Island, and British
  Columbia did too. Both now keep their fixed colours in every layout, and in
  `islh_bar_compare()`, when they are not comparators.
* HSDA colours are used only when every group is an Island Health area.
  Regional districts such as Comox Valley share a name with a local health
  area, so a figure of regional districts coloured a few of them by HSDA and
  rewrote their names. A message now says when only some names match.
* A value between two missing ones, such as the one year that was not
  suppressed, is drawn as a dot. It was left out of trend lines with no
  warning. Lines in the sparkbar layout now break at a missing value, as in the
  other layouts, and missing values no longer give "Removed rows" warnings.
* When an area's last period is missing, the dumbbell, sparkbar and small
  multiples layouts write the period beside its older value, as in
  `"456.1 (2023)"`. It read as a value for the last period. Comparator notes do
  the same, and the dumbbell legend names the periods the areas cover rather
  than those of a comparator with a longer series.
* A percentage-point change that rounds to zero reads `"0.0 pp"`, not
  `"+0.0 pp"`.
* `islh_epi_curve()` labels a curve longer than three years by year. Quarterly
  labels ran into each other.
* `islh_plotly()` keeps the values written on the dumbbell and spotlight
  figures, puts end labels beside their points rather than over them, and
  refuses a combined plot, of which it silently kept only the last panel.

## Speed

* `theme_islh()` builds each theme once per session, so figures are quicker to
  create, most of all those with several panels.
* `islh_label_rate()` and `islh_label_pct()` are several times faster on long
  columns, and `islh_plotly()` on long epidemic curves.

## Slide figures

New functions for slide decks, built for the population health status (PHS)
update. Each takes one long table with `area`, `period`, `value`, `lower` and
`upper` columns, and returns a ggplot.

* `islh_trend_plot()` draws trend lines with Island Health and British
  Columbia in fixed colours, short end labels (`area_names = "short"`),
  auto-framed y axes (`zero = "auto"`), and dodged end-year confidence
  whiskers when three or more lines are shown (`ci = "auto"`, `"ribbon"`,
  `"end"` or `"none"`). With more than five lines it defaults to an HSDA
  spotlight plot (`layout = "hsda_spotlight"`) for local health areas or a
  connected dot plot (`layout = "dumbbell"`) for other groups, and lets
  callers choose `"hsda_spotlight"`, `"dumbbell"`, `"sparkbar"`,
  `"small_multiples"` (with a light min-max range band and two-line panel
  headers), `"hsda"` or `"lines"`. Mixing local health areas and HSDAs in the
  same figure warns to filter on `area_level` first.
* `islh_bar_compare()` draws sorted bars by area with Island Health and BC in
  their fixed comparator colours, recognized Island Health areas in their
  fixed HSDA colours (`area_colours = TRUE`, matching `islh_trend_plot()`),
  short area names (`area_names = "short"`), and each value written at the
  end of its bar. Mixing local health areas and HSDAs warns to filter on
  `area_level` first.
* `islh_age_sex_bars()`, `islh_season_plot()` and `islh_share_bars()` draw
  bars by age group and sex (female in Thistle 55, male in Blue 35), one
  line per season with the current season darkest, and 100% stacked shares.
* Comparators other than Island Health and BC, such as `"Canada"` or a
  `"Total"` row, are drawn as dark long-dashed reference lines and
  highlighted bars.
* `islh_stat_callout()` draws a big-number tile with its comparison and a
  direction arrow, from `islandepi::islh_compare_reference()` or from
  numbers. Missing fields in the row count as absent, `type = "count"` is
  read, vertical spacing scales proportionally to text size and wrapped
  lines, optional `width` matches note wrapping to wider tiles, and tiny
  non-zero differences below 0.1% or 0.1 points read `"Less than 0.1"`.
* `islh_label_rate()` and `islh_label_pct()` round every number the same
  way: rates to one decimal place, percentages to whole numbers or one
  decimal place below 10%, with halves rounded away from zero as Excel does.
* `islh_pptx_place()` puts a saved figure on a PowerPoint slide at its own
  size, centred in a named frame of the template.
* `islh_save_plot()` has PHS deck presets: `"phs_wide"` (13 × 6 in),
  `"phs_half"` (10 × 6 in), `"phs_third"` (6.5 × 6 in) and `"phs_callout"`
  (4 × 2.5 in). The figure presets draw text, lines and points 1.75 times
  larger (and `"phs_callout"` 1.65 times larger) to suit the deck's 20-inch
  canvas, and the new `text_scale` argument sets this for any preset. Every
  PNG records its size, so it can be inserted at 100%. Slide figures record
  the width their layout needs, and saving one much narrower warns, naming a
  width that fits.
* `islh_example_trends()` returns simulated rates for every area, to
  practise with. Its level column is now named `area_level` (replacing
  `level`) and an `area_code` column has been added to match
  `islandepi::islh_add_totals()`; update existing scripts that filter on
  `trends$level` to use `trends$area_level`.

## Areas, palettes and comparators

* Qualitative and slide palettes now lead with Blue, Thistle and Fern before
  Cedar, so two- and three-category charts use Thistle and Fern as secondary
  colours. Central Vancouver Island uses Fern in `islh_areas()` and the area
  scales (South in Blue, Central in Fern, North in Thistle).
* The area scales give Island Health a fixed Blue 20 and British Columbia a
  fixed Grey 45, at both levels, instead of the missing-data grey and a
  warning. They also accept the short HSDA names `"South Island"`,
  `"Central Island"` and `"North Island"`, and `"BC"`.
* `islh_areas(comparators = TRUE)` lists the two comparators with the areas.
* The minimum `ggplot2` version is now 3.5.2, which exports `is_ggplot()`
  that current `patchwork` needs for the sparkbar and HSDA rows layouts.
* `islh_area_name()` writes area names one way, official or short, from any
  name, code or common spelling.

## Figures

* `islh_epi_curve()` refuses `labels = "total"` with dodged `fill` groups,
  where a period total floated above bars that each show one group. It
  names a missing `date` or `count`, and stops when a reference column the
  caller named, such as `reference_mean = "mean_typo"`, is not in
  `reference`. Default reference column names may still be absent.
* `islh_area_labels()` describes `size` in millimetres, the unit it uses.
* `islh_caption()` ends every part with one full stop, so a source ending in
  a full stop no longer gives `".."`. It refuses an empty or non-text
  `source`, vector values for the optional parts, and a `width` below 1.
* Palette sizes and counts are checked as whole numbers within R's integer
  range, so `Inf`, text and very large values stop with a clear message.

## Tables and fonts

* `islh_flextable(groupname_col = )` gathers unsorted rows under one heading
  per value, in order of first appearance, as `islh_gt()` does, and shades
  the heading of a missing-value group.
* `islh_gt()` adds BC Sans to any CSS the table already carries, once,
  rather than replacing it. `islh_gt()` and `islh_flextable()` refuse input
  that is neither a table nor a data frame.
* `islh_gtsummary_gt(embed_fonts = FALSE)` no longer embeds the font when
  `islh_setup()` is active.
* Embedded fonts declare the format of the installed file, so WOFF2, WOFF
  and OpenType copies of BC Sans load in the browser.
* Widgets and documents share one font dependency name, so a page holding
  both carries the font once.

## Projects and setup

* `islh_use_quarto()` and `islh_use_brand()` return paths relative to the
  project on Windows too, check `dir`, `logos` and `overwrite`, and show
  folder names with braces as written.
* `islh_create_report()` checks `path`, `title` and `author`, only tells you
  to open an `.Rproj` file when it writes one, and the example report reads
  the CSV it copies into `data/`.
* `islh_check_project()` stops with a message when a folder sits where a
  project file belongs, and a failed manifest write is reported.
* `islh_install_deps("both")` reports missing packages for both formats.
* The install command in messages asks for binaries only on Windows and
  macOS, where CRAN publishes them, as `islh_install_deps()` already did.
* `islh_setup()` and `with_islh()` no longer load flextable and gtsummary
  just to record their settings. `islh_reset()` and `with_islh()` restore
  flextable and gtsummary only when setup configured them, so settings made
  after a plot-only setup survive, and pass flextable only settings it
  accepts.
* Help-page examples restore the font setting they change, so running one
  no longer turns BC Sans off for the rest of the session.
* The help for `with_islh()` says that patchwork layouts are returned as
  they are.
* The minimum supported R version is now 4.2, matching `ggplot2`'s current
  dependency chain (`S7` requires R 4.2 or newer).

## Guides

* The new guide "Customizing outputs" (`vignette("customizing")`) shows how to
  change a figure with ggplot2 and keep it on brand. It works through axis
  years, a target band, stacked bars of counts with totals, and a map with
  seven ordered classes.
* The slide figure guide says to insert saved figures into PowerPoint rather
  than paste them, because a pasted picture can change size.

# islandbrand 0.1.0

First public release. It includes:

* Staff can install directly from GitHub with one `remotes::install_github()`
  command, alone or together with `islandepi`. Dependencies arrive as Windows
  binaries, outdated ones are updated, and no Rtools is needed. A release tag
  installs an approved version, and release files remain for computers
  without GitHub access.
* `islh_check()` and `islh_install_deps()` accept `interactive = TRUE` to
  check or install the optional interactive HTML packages.
* `islh_plotly()` turns existing ggplots, including epidemic curves, into
  branded interactive HTML plots with hover, zoom and legend controls.
  Epidemic-curve tooltips use the reporting period's start date and group
  count, respect plot labels, identify reference values, and omit internal
  plotting fields and year-separator tooltips. Case-tile areas show the same
  labels, reference numbers are rounded for display, and existing plot themes
  are preserved. Partial theme tweaks retain the active `islh_setup()` session
  theme, including custom text size and gridlines, or the default Island Health
  styling after `islh_reset()`. A shared fill/facet field appears only once in
  hover labels.
* `islh_reactable()` creates branded HTML tables with search, sorting and
  pagination, with optional column filters and reactable customisation.
  Missing values have an explicit label; the guide shows how to display
  suppressed counts while keeping numeric sorting.
* Interactive dependency checks and installation both select HTML at the
  console, while respecting format detection inside a report render.
* The interactive reporting guide is on the website only. It carries the
  Plotly library, which made up more than half of the installed package.
* `islh_setup()`, which applies the Island Health theme to plots and tables
  for HTML or Word output. Setup either completes or changes nothing: if a
  step fails part way, the session is put back as the call found it, and the
  record from an earlier successful setup is kept for `islh_reset()`.
* Report scaffolding with a Quarto extension for HTML and Word, and tools to
  check and update an existing project without losing local edits.
  * `islh_create_report()` treats a folder holding only hidden files, such as
    `.git` or `.gitignore`, as not empty, checks every file it will write
    before writing any, and lists the files `overwrite = TRUE` replaced.
  * The project's `.gitignore` keeps the Word template in Git, so a fresh
    clone renders to Word. Projects created earlier need the line
    `!/_extensions/**/*.docx` added by hand.
  * `islh_update_project()` gives each update its own backup folder and never
    writes into an earlier one, backs up every file before replacing any, and
    leaves the manifest untouched when nothing changed.
  * Project checks hash a text file with lone carriage returns as it stands;
    such files used to hash as empty.
* Branded ggplot2 themes, colour and fill scales, epidemic curves and plot
  saving.
  * `islh_epi_curve()` groups rows by their values, so `aggregate = TRUE`
    keeps `"A.B"` with `"C"` apart from `"A"` with `"B.C"`, and a missing
    fill or facet value is a group of its own, total label included. Case
    tiles keep zero-count periods, panels and fill groups. A reference needs
    one row per date, or per date and facet, and a single period takes its
    width from the interval islandepi records.
* Map styling for Island Health geographies, with an example local health
  area map and its build record.
  * `islh_areas()` chooses each label colour by measured contrast, and every
    label reaches 4.5:1 on its fill. South Vancouver Island is Blue 45 for
    this reason. A new `line_colour` column, used by
    `scale_colour_islh_area()`, reaches 3:1 on white for every area.
  * `scale_fill_islh_area()` and `scale_colour_islh_area()` accept `breaks`
    and `limits`, and check the names in them.
* Brand colours, BC Sans, logos, a `_brand.yml` and a Word reference document.
  Links in `_brand.yml` use Blue 30, which reaches 4.5:1 on white; the
  primary Blue 50 does not.
* `flextable`, `gt` and `gtsummary` tables in the Island Health style. Every
  table function checks the declared minimum version of the package it uses,
  so an old flextable stops a direct `islh_flextable()` call with the version
  needed and the install command. `islh_gt()` embeds BC Sans unless the
  document being knitted already carries it.
* `islh_install_deps()` checks again after installing and warns when packages
  are still not ready, even with `quiet = TRUE`. The README shows how to
  install the packages `islandbrand` is built on before the package file.
* Releases publish only after the Windows and Linux builds pass their checks
  and the Windows binary installs into an empty library, on R 4.4.1 and on
  the current R. The release workflow can also be run by hand as a rehearsal
  that publishes nothing.
