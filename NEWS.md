# shinybeez 1.5.0

## New Features

- **Decimal commas in uploads** — a comma or tab file that writes decimals with
  a comma (`7,5`, `0,25`, a price header such as `R$0,50`) is now read as
  intended, and the upload says how many values were converted, with one
  example. Semicolon files were already converted; they now show the same
  notice. Id and group columns are left as typed. In a long comma or tab file
  (one with `x` and `y` columns) only `x`, `y` and `y_ll4` are converted or
  count as evidence of decimal commas; a covariate such as `dose` is left as
  typed. In a semicolon file a comma can only be a decimal mark, so every
  column but id and group is converted.
- **Within-subject demand files** — an id that appears in more than one group
  is analysed as one curve per group, labelled by id and group (`1 (a)`,
  `1 (b)`), and the upload shows a warning naming those ids. Before, Two Stage
  fits and the ungrouped empirical measures stopped with "Duplicates found
  where id = ...".

## Breaking Changes

- **Ambiguous numbers are rejected instead of guessed** — a cell such as `1,234`
  in a file with no clear decimal commas, a file that mixes decimal commas and
  decimal points, and cells such as `1-2`, `<1` or a date are now rejected at
  upload with a message naming the cell. Before, `7,5` was read as 75, `1,234`
  as 1234 and `1-2` as 1, with no warning. Remove thousands separators before
  uploading. `1,234.50` and `1,234,567` can only be grouped numbers and are still
  read as such.
- **Accounting negatives are rejected** — `(3)` and `3-` in a number column are
  rejected at upload. Before, they were read as 3 or became a missing value,
  depending on the column.
- **Long demand and indifference-point files are cell-checked** — a cell that
  does not hold exactly one number is rejected at upload, as in wide files.
  Before, it became missing or was read from its first digits. A cell with one
  number and a unit or currency (`6 drinks`, `$0.50`) is read as that number,
  and the upload says how many cells were read this way. Leave a missing value
  empty or write `NA`; `.` and `n/a` are rejected.
- **Within-subject demand files need two prices per group** — when an id appears
  in more than one group, each of its groups needs at least two distinct prices,
  because each is its own curve. The upload names the id and the group.
- **Mixed-effects demand files are cell-checked** — a cell in `x`, `y` or
  `y_ll4` that is not a plain number (`1,234`, `n/a`, `6 drinks`) is rejected at
  upload with a message naming the column and the cell. Before, only the column
  names were checked.
- **27-Item MCQ responses must be 0, 1 or empty** — any other value is rejected
  at upload with a message naming the column and the value. Before, a response
  such as 2 or 0.5 was scored as given and changed k and consistency without a
  warning, and a text cell stopped the scoring with a raw error.
- **27-Item MCQ files** — a file in which a participant answers the same
  question twice, or a question number outside 1–27, is rejected at upload.
- **Repeated delays in the systematic criteria** — when an id has more than one
  indifference point at a delay, the Systematic Criteria table is not computed and
  a message names the id and the delay. Before, the criteria compared the repeated
  points with each other. Regression accepts such files as before.
- **27-Item MCQ proportion plot with missing responses** — the proportion of
  smaller-sooner choices at each k rank is taken over the items a participant
  answered. Before, a missing response was counted as a larger-later choice, so
  the proportions were too low. A participant who answered none of a rank's 3
  items is left out of that rank's average. The plot also changes for files with
  several participants and no missing responses; see "Mean proportion of
  smaller-sooner choices" under Bug Fixes.

## Bug Fixes

### Uploads

- A text cell far down a long column no longer turns into a missing value
  because the column type was guessed from the first rows.
- In a semicolon file, id and group labels are left as typed, as in comma and
  tab files. Before, an id `01,5` was read as the number 1.5, and ids `001` and
  `1` became one participant. Whole-number ids too long to store exactly (16 digits
  or more) are kept as text in every file type.
- A minus sign typed by a word processor (`−3`) is read as a minus. Before, the
  cell was read as 3 or became a missing value, depending on the column.
- In the wide-to-long mapper, a response with one number and a unit
  (`6 drinks`) is read as that number, and the preview reports how many
  responses were read from text and how many were dropped.

### Discounting

- **MCQ scoring with INN imputation** — imputed responses were assigned to the
  wrong questions when a participant's rows were not in question order. Rows
  are now sorted by participant and question before scoring.
- **Mean proportion of smaller-sooner choices** — now computed per participant
  and then averaged. Before, all participants were scored as one.
- **MCQ question ids with leading zeros** (`01` to `27`) are read as question
  numbers. Before, the proportion plot was wrong for such files.
- **Systematic criteria** — the result no longer depends on the row order of
  the file; delays are sorted within each participant first.
- **Regression table** — estimates, standard errors, confidence limits,
  p-values, `finTol`, `deviance` and `sigma` show four significant digits, so
  small values no longer print as 0.

### Demand

- **Alpha** shows four significant digits in the results tables. Small values
  used to print as 0.
- The aggregate row of a grouped empirical table is no longer rounded to one
  decimal place when the other rows are not.
- **Legend title** — the legend of a grouped plot is titled "group" on the
  first fit. Before, it had no title until the plot was updated.
- **Grouping box with ungrouped data** — the Descriptives, Empirical Measures
  and Systematic Criteria tables show one short message when the box is checked
  but the data has no `group` column. Before, each table left its own error on
  screen until it was closed.
- The plot's download and resize handlers are set up once per session instead
  of once per fit, plot update and colour-mode change.

### Mixed Effects Demand

- **ZBEn** is fitted to the Y variable selected in the sidebar. A `y_ll4`
  column is used as it stands only when it is the one selected.
- **Covariate conditioning value** resets to the covariate's default when the
  data or the covariate changes, and keeps a typed value otherwise. The default
  is the covariate's mean to three decimal places, or to four significant
  digits when the mean is below 1: a mean of 0.00068 used to show as 0.001.
- **Export All** writes the settings, data, descriptives and systematic criteria
  of the fitted model, not whatever the sidebar shows at the time of export. The
  systematic criteria are grouped by the selected factors even when their tab was
  never opened; before, the levels of a within-subject factor were pooled. Its summary
  sheet reports the app's version; it used to say 1.0.0.
- **Optimizer presets** — Balanced and Faster show a tolerance of 1e-4, the
  value the fit actually used; typed control values are held to the same
  limits.
- **Collapse levels** — two collapsed groups can no longer be given the same
  name.
- **Comparisons** — a factor is no longer stratified by itself.
- The systematic-criteria export groups by the factors selected for the model.

## Internal

- **On/off environment variables** (`TELEMETRY_ENABLED`, `GA_ENABLED`,
  `LOG_TO_CONSOLE`, `LOG_PERFORMANCE`, `TELEMETRY_TRACK_INPUTS`,
  `TELEMETRY_ANONYMIZE`) accept `1/true/yes/on` and `0/false/no/off` in any
  case. Before, `1` and `yes` were read as missing. Any other value keeps the
  variable's default and is reported in the startup log.
- **CI** — the Docker image is smoke-tested before it is pushed, and the tested
  image itself is pushed and deployed, by digest. Before, a release run pushed
  `:latest` first. The production deploy downloads the image before it checks that
  nobody is connected, so the restart follows the check at once, and returns to the
  previous image when ShinyProxy does not come up.
- **Error log** — participant ids and cell values quoted in an error message are
  removed before the message is written to the log or to telemetry, and group labels
  are no longer logged when a group fails to fit. The message on screen still shows
  them.
- **beezdiscounting** is pinned to GitHub commit `c616b4f` (0.4.0.9000) in
  place of CRAN 0.3.2. That version sorts by delay in `check_unsystematic()`
  and aligns imputed MCQ responses by question id; the app sorted before both
  calls already, so those results do not change. Its `prop_ss()` ignores
  missing responses, which changes the MCQ proportion plot (see Breaking
  Changes).
- Log messages are written as data. A message containing `{` or `}` (for
  example from a column name) could fail to log or be evaluated as a template.

# shinybeez 1.4.1

## Bug Fixes

- **Upload guard on the Demand tab** — a wide demand file with a price cell that
  is not a number is now rejected at upload with a message naming the column and
  the cell. Before, the file failed with a raw `Can't combine` message, or, if
  every price column held text such as `$5`, those values silently became missing.
- **Repeated prices within a participant** — a long demand file in which one `id`
  (within one `group`, when there is a group column) has more than one row at the
  same price is now rejected at upload with a message naming the ids and prices.
  Before, the file passed validation, descriptives and curve fits, and then the
  Empirical Measures tab stayed blank with a "Duplicates found where id = ..."
  notice from beezdemand.

## Telemetry

- Table exports (Copy, CSV, Excel, PDF, Print) now record the module they came
  from. The export hook read DT's own table id, which names no module, so every
  table export was stored as module "other".
- Client-side JavaScript errors are recorded as `client_js:<script>:<line>`
  without the proxy path or query string, and at most ten per session. One
  session used to write the same browser error dozens of times.
- 5.5-Trial format rejections carry a reason code (`five_trial_missing_items`,
  `five_trial_duplicate_responseid`, ...) like the other upload checks.
- Error rows record the tab the session had open (`tab`), and upload rows record
  the stored layout (`layout`: long, wide, mcq_wide, mcq_long or five_trial) and
  whether a `group` column was present (`has_group`).
- **Systematic criteria on the Discounting tab** — opening the tab with a 5.5-Trial
  or MCQ file while "What are you scoring?" is on Indifference Point Regression now
  explains the mismatch in place instead of showing a raw `Column id is not found`
  error.

# shinybeez 1.4.0

## Branding

- **Sharper hex logos** — the shinybeez, beezdemand and beezdiscounting hex
  stickers were rebuilt as vectors from the original artwork (same bee, same
  fitted curves, Futura wordmark as outlines, frame at its original weight,
  the four asterisks back). The navbar logo, the info-modal logo, the plot
  watermark and the favicon use the new renders; sources live in `brand/`.

## New Features

- **Analytics consent** — a banner on first visit lets you choose what the
  app may send: *Nothing* (only one anonymous record of the choice),
  *Diagnostics only* (errors, failed uploads and timings, as counts; no Google
  Analytics, no cookies) or *Usage and diagnostics* (which tools and settings
  are used, plus page views via Google Analytics with advertising features
  off). The choice is stored in the browser and can be changed any time from
  the shield icon in the navbar or the Welcome page. Visitors in the EU/EEA/UK/CH
  default to *Diagnostics only*; everyone else to *Usage and diagnostics*.
  Google Analytics is now loaded by the browser only at the usage level, never
  by the server, and the anonymous-user cookie the telemetry package used to
  set is gone.

## Bug Fixes

- **Upload guards on the Discounting tab** — a wide 27-Item MCQ file with the
  same `subjectid` on more than one row (or a blank one), and a wide
  indifference-point file with a cell that is not a number, are now rejected at
  upload with a message naming the repeated ids or the offending column and
  cells. Both used to pass validation and abort inside the data reshape, which
  ended the session with a grey screen. For an otherwise valid wide
  indifference-point file, the reshape form does not open on this rejection,
  since it cannot repair a cell.
- **A failed data reshape no longer disconnects** — if preparing an upload on
  the Demand or Discounting tab fails, the app shows the error as a
  notification and leaves the data panel empty instead of closing the session.
- **No work on load for the Mixed Effects tab** — a fresh session no longer
  loads the Mixed Effects example data or computes its systematic criteria
  before that tab is opened, so the "Computing systematic criteria..." notice
  no longer appears over the Welcome page. The example data loads the first
  time the tab is opened, as before, and the Systematic Criteria table is
  computed when its subtab is shown. Notices about a transformed `y_ll4`
  response or a missing group-by column now appear on that subtab.
- Performance telemetry rows now carry the session token; every one of them
  used to be unattributable.
- Errors Shiny could not recover from are recorded as normal error rows
  (context `unhandled`) instead of the telemetry package's own unread format.
- Telemetry payloads are checked against a per-event schema before they are
  stored: quoted user strings in messages are replaced by an ellipsis, factor
  and covariate names are recorded as counts, and file names never leave the
  session. Validation failures carry a stable `reason_code`.

# shinybeez 1.3.0

## New Features

- **Background model fits** — mixed-effects and fixed-effects demand model
  fits now run in a background worker (via `mirai`/`shiny::ExtendedTask`)
  instead of blocking the main session. The app stays responsive while a fit
  runs, shows a busy indicator with elapsed time, and offers a Cancel button.
  Fitted numbers are unchanged. Controlled by three new environment variables:
  `SHINYBEEZ_DAEMONS` (default `1`; set to `0` to restore the previous
  synchronous fitting behavior), `SHINYBEEZ_FIT_TIMEOUT_MS` (default
  `600000`), and `SHINYBEEZ_DAEMON_RSS_LIMIT_MB` (default `900`). See
  `deploy-shinyproxy/ASYNC-FITS.md` for the operational runbook.

- **Wide-to-long reshape form** — when an uploaded file does not match a
  template on the Demand, Mixed-effects demand, or Discounting (indifference
  point) tab, a form now asks which column identifies the participant and
  which columns hold the responses, takes the prices or delays (typed, or
  read from the column names), previews the converted data, and loads it.
  Several commodities side by side become groups (demand) or a `series`
  column (mixed effects); extra columns can be carried along on the
  mixed-effects tab. The converted long file can be downloaded from the form.
  A file that is already one row per observation but carries the wrong column
  names (`subject, price, consumption`, extra columns, any column order) is
  handled by the same form: it opens on the layout it detects and asks which
  columns hold the id, the price or delay, and the response, rather than asking
  you to rename them by hand. A radio at the top switches between the two
  layouts if the guess is wrong.

- **Plot layer prominence controls** — the mixed-effects demand plot sidebar
  gains a Layers section: show/hide plus a prominence slider for population
  and individual lines (alpha and width), with an Advanced expander for exact
  values. Defaults reproduce the previous plot exactly.

- **Dark-mode-safe palettes** — in dark mode every palette entry below 3:1
  contrast against the plot canvas is lightened just enough to reach it, hue
  preserved, so low-contrast entries (Okabe-Ito black, the brand navy and
  purple) no longer vanish.

- **Sixteen plot palettes with swatch previews** — the Color Palette picker on
  the mixed-effects and demand plots now offers Codedbx, Okabe-Ito, Brewer
  Dark2/Set2/Paired, six ggprism palettes, viridis, cividis, the two HCL
  palettes and a print Grayscale, each option drawn with its colours. A note
  under the picker warns when the groups outnumber the palette, when an entry
  is faint on the current canvas, or when a sequential ramp's steps are too
  close to tell apart in greyscale. It never blocks the plot.

## Bug Fixes

- **Semicolon CSVs and decimal commas** — Excel in Portuguese, Spanish and most
  European locales saves CSV files with `;` between fields and a decimal comma.
  These were read as a single column, so every tab rejected them ("The first
  column is not `id`", "Unrecognised discounting data format") and the reshape
  form had nothing to split. The delimiter is now detected from the file, and
  both `0,5` and `0.5` read as numbers. A comma file whose lines end in a run
  of semicolons is read as if they were not there.

- **More currency symbols in price headers** — wide demand headers such as
  `R$0.50`, `US$1`, `A$2`, `0.50€`, `¥100` and `₹20` now count as prices.
  Headers that only contain a symbol and digits, like `Q$1`, still do not.

- **Wide demand headers must be whole numbers** — item-style headers such as
  `APT_1`, `APT_2` were parsed to prices 1, 2, … and fitted silently. A header
  now counts as a price only when the whole header is a number (currency symbol
  allowed); anything else opens the reshape form.

- **Wide discounting template accepted** — the bundled
  `template_discounting_wide.csv` (`id` plus one column per delay) was rejected
  by the indifference-point validator. It now loads and is reshaped to
  `id, x, y` as documented.

- **Wide files on the discounting tab** — because the wide indifference-point
  template is now accepted, a wide demand file whose price headers are all
  positive numbers is also accepted there as indifference points. Headers that
  are not whole numbers (for example `price_1` or `1,000`), which the old
  parser tolerated, now open the reshape form instead of loading directly.

- **Mixed-effects plot colour after a refit** — refitting with different
  factors while the Plot tab was open drew the first plot without the new
  colour and linetype mapping; only a later Update Plot applied it. The plot
  now waits for the new selections and draws them on the first render. A shape
  selection that is still a factor of the new model is kept across refits.

- **Plot title and axis defaults** — the demand plot's settings started with
  the placeholder text `title`, `x` and `y`, and the discounting regression
  plot's with `title`, `x` and `y` as well. They now start as "Demand Curve",
  "Price" and "Consumption" (demand) and a blank title, "Delay" and
  "Indifference Point" (discounting). An empty title no longer leaves a blank
  band above the plot.

- **Palette picker layout** — each dropdown entry shows the palette name on its
  own line above its swatches, so long names such as "prism_light" and
  "winter_bright" display in full at the standard Plot Settings sidebar width; the
  selected palette stays on one line with smaller swatches, and the swatch
  borders are visible on the dark dropdown.

- **Demand plot blank after a fit** — in a longer session, a fit that followed
  an Update Plot click or a dark-mode switch could leave the Plots tab empty,
  with no error message, until Update Plot was clicked again. The plot now
  draws after every successful fit.

- **Table row counts** — the demand Model Results table said "Showing 1 to 0
  of 3 entries" with all three rows on screen, and the mixed-effects Data
  table said "Showing 1 to 0 of 135 entries" above several thousand pixels of
  blank space. Both now count the rows you can see, and the mixed-effects
  Data table scrolls inside a fixed height like the other tables.

- **Constrained Q0 must be above 0** — ticking "constrain Q0" filled the box
  with 0, and a fit with Q0 fixed at 0 ran without warning (in koff, zero
  predicted consumption at every price). The box now starts empty, and
  Calculate asks for a Q0 greater than 0 instead of fitting. Fits with a
  constrained Q0 and one subject that cannot be fitted no longer stop with
  "subscript out of bounds"; that subject is reported as not converged.

## Internal

- Plot settings are recorded as a `configuration_snapshot` (module
  `mixed_effects_plot`) once per rendered mixed-effects plot; plot downloads
  are attributed to the tab that produced them.

- Discounting plot downloads are now named `shinybeez-discounting-prop-ss`,
  `shinybeez-discounting-boxplot` and `shinybeez-discounting-regression`
  (previously `export-ggplot`).

- Removed the unused `app/view/shared/plot_settings.R` module (no caller; its
  four-palette select predated the palette picker).

# shinybeez 1.1.3

Patch release over v1.1.2. Runtime R dependencies are unchanged (`renv.lock` is
identical to v1.1.2). The only user-visible behavior change is the
mixed-effects fix below; the generated JavaScript bundle was rebuilt from
unchanged source after the Babel 7 build-tool update.

## Bug Fixes

- **Mixed-effects X variable guard** — the X selector now offers only numeric
  columns and character columns that convert completely to numeric. Clean
  numeric text is converted before fitting; missing or invalid X selections
  receive an actionable notification instead of reaching
  `beezdemand::fit_demand_mixed()` and producing its raw error (#23).

## Internal

- Updated Babel 7 build dependencies to address the advisories tracked in #25.
- Updated grouped GitHub Actions dependencies (#24, #27).
- Removed vestigial Cypress scaffolding (#26).
- Hardened integration assertions against empty or stale result tables (#28).
- Added integration coverage for the X-variable guard's module wiring, so the
  selector filtering and the pre-fit rejection are tested end to end rather
  than only as helper functions (#23).
- Excluded `logs/` from rsconnect bundles and stopped tracking `logs/log.txt`.

# Historical development notes (shipped in v1.1.0–v1.1.2)

> These sections predate per-release changelog entries. Release notes for those
> versions live in their annotated tag messages.

## Major Changes

- **beezdemand v0.2.0 migration:** Complete API overhaul — `FitCurves` →
  `fit_demand_fixed()`, `GetDescriptives` → `get_descriptive_summary()`,
  `GetEmpirical` → `get_empirical_measures()`, `CheckUnsystematic` →
  `check_systematic_demand()`. All view code updated to use named accessors
  (`$results`, `$predictions`, `$measures`, `$statistics`).

- **Full CI/CD pipeline:** GitHub Actions workflow with R linting, ESLint,
  stylelint, testthat, Docker image build (amd64), smoke test, SBOM generation
  (anchore/syft), Trivy security scan, and automated deployment to Docker Hub
  and DigitalOcean.

- **Production infrastructure:** ShinyProxy v3.2.2 on DigitalOcean with nginx
  HTTPS reverse proxy, Let's Encrypt SSL, staging + production app environments,
  Undertow access logging, and container memory limits.

## New Features

- **Mixed effects demand analysis:** Full workflow with data upload, factor
  collapse controls (separate Q0 and Alpha), continuous covariate support,
  nlme model fitting, systematic criteria evaluation, EMMs, pairwise
  comparisons, and demand curve plotting.

- **Professional Excel export:** Comprehensive export for mixed effects
  analysis with styled headers, summary sheets, descriptives, model results,
  EMMs, and comparisons. Partial export available before model fitting.
  Systematic criteria export includes grouping information.

- **Loading indicators:** `withProgress` loading bars for demand computations
  and analysis operations.

- **Citation modal:** Info modal replaced with publication citation and links.

- **Customizable plot themes:** Selectable plot themes and styling options with
  optional watermark. Plot palette controls for demand curves.

- **Welcome page improvements:** Workflow step hints for new users, improved
  readability, fitting controls linked from the welcome page.

- **Accessibility improvements:** beezdemand API alignment for accessible
  output.

## Bug Fixes

- **Phantom column removal** before validation, preventing upload errors from
  extra empty columns in user CSVs (closes #4).

- **Discounting file upload crash** — resolved session crash on file upload in
  the discounting module.

- **Discounting validation** — tightened id-format validation to require
  exact `id`, `x`, `y` column names.

- **MCQ NA preservation** — fixed NA removal for both wide and long format MCQ
  data to preserve expected missing values for imputation.

- **Plot parameter alignment** — corrected plot parameter names and controls
  for beezdemand v0.2.0 API compatibility.
