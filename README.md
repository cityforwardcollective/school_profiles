# School Profiles for Elected Officials

PDF school profiles for every Wisconsin Assembly and Senate district, plus Milwaukee-area
local offices (Common Council, MPS School Board, Mayor, County Executive). One PDF per
district, hosted on GitHub Pages, with a searchable index page linking to each one.

- Index page: `https://cityforwardcollective.github.io/school_profiles/`
- PDFs: `compiled_reports/{house}/{house} District {district}.pdf`
  (Mayor and County Executive: `compiled_reports/{house}/{house}.pdf`)

File names use the **district, not the incumbent**, so links never change when officials do.

Each district also has a **one-page profile** (added December 2026), alongside the full PDF:

- One-pagers: `compiled_one_pagers/{house}/{house} District {district} One-Pager.pdf`
  (Mayor and County Executive: `compiled_one_pagers/{house}/{house} One-Pager.pdf`)

## How it fits together

| Piece | Where | What it does |
|---|---|---|
| Roster of officials | `../lege_profiles/data/electeds_june_2024.csv` | One row per office. Hand-maintained. |
| Roster + boundaries | `../lege_profiles/R/1_...` through `5_...` | Join the roster to district shapefiles, write `electeds_with_sf_2024.rda`, copy it into this repo's `data/`. |
| School data | `wisconsink12` package | Report cards, enrollment, sector coding, geocodes. |
| Profile template | `template_report/template_report.qmd` | One profile. Finds every school inside the district polygon. |
| Renderer | `R/0_make_reports.R` | Loops over all rows of the `.rda` and renders the template to `compiled_reports/`. |
| Index page | `index.qmd` -> `index.html` | Searchable table built from the same `.rda`. |
| One-pager data | `R/one_pager_data.R` | Writes `data/one_pager_data.csv`: one row per district with every figure the one-pager prints. |
| One-pager maps | `R/one_pager_maps.R` | Draws a locator map per district into `template_one_pager/maps/`. |
| One-pager build | `template_one_pager/build_one_pagers.py` + `template.html` | Python. Fills the HTML template from the CSV and prints each page to PDF with Chrome. |

Everything is keyed on `electeds_with_sf_2024.rda`. The file name keeps "2024" on purpose:
about ten scripts read it by that name.

## Annual update

Do these in order. Steps 1-3 are data, 4-7 are rendering, 8 is publishing.

### 1. Update the school data (`wisconsink12`)

1. Load the new year's report cards, enrollment and geocodes into `wisconsink12` and reinstall it.
2. Check sector coding before running anything statewide. Compare counts of
   `accurate_agency_type` by year and list schools whose type changed. In 2025-26 this caught
   Shalom High and NOVA flipping from Partnership to Traditional Public by mistake.
3. Check new schools: `milwaukee_indicator` set, a row in `geocodes`, and a sector code that
   agrees with DPI's `charter_indicator` (or differs on purpose, as with multi-district
   virtual academies).

### 2. Update the roster (`lege_profiles`)

1. Edit `../lege_profiles/data/electeds_june_2024.csv`. Keep the columns and the file name
   exactly as they are; scripts 1, 2, 3 and 5 read it by name.
2. When to touch it: November of even years (all 99 Assembly seats, half the Senate), April
   elections (Common Council, MPS board, Mayor), and any special election or vacancy.
3. New legislators have no phone or email until they are sworn in in January. Leave those
   blank and mark `needs_update`.
4. The **County Executive is not in the CSV**. The name is hard-coded in
   `../lege_profiles/R/4_county.R`.

### 3. Rebuild the roster + boundaries file (`lege_profiles`)

Run in the `lege_profiles` project, in order, **in one R session**:

1. `R/1_make_leges_with_sf.R` - Assembly and Senate
2. `R/2_make_common_council.R` - adds Common Council
3. `R/3_make_sbd.R` - adds MPS School Board
4. `R/4_county.R` - adds County Executive
5. `R/5_mayor.R` - adds Mayor, then copies the `.rda` to `../school_profiles/data` and
   `../school_reps_shiny`

Notes:

- Always run all five. Script 4 appends the county row without removing an old one, so
  running it alone twice duplicates it.
- Script 2 has a leftover `left_join(lege_sf, reps, ...)` block that only works because
  script 1 left those objects in memory. It fails in a fresh session.
- If district lines changed (redistricting, new aldermanic or school board maps), replace
  the shapefiles in `../lege_profiles/data/` first.
- Check the result: 158 rows (99 Assembly, 33 Senate, 15 Common Council, 9 MPS board,
  1 Mayor, 1 County Executive).

### 4. Point the template at the new year

In `template_report/template_report.qmd`:

1. `params: school_year:` - set to the new year. `R/0_make_reports.R` does not pass this, so the
   default in the template is what every profile uses.
2. `cfc_scored <- read_rds("../../report_cards_2024_25/data/cfc_scored.rda")` - repoint to
   the new year's report card project, or regenerate with `R/cfc_scores.R` (writes
   `data/cfc_scored.rda`) and read that instead.
3. `prof <- read_rds("../../forward_exam_2020_21/data/wi_all_school_test_results.rda")` -
   confirm this file has rows for the new year. It feeds the ELA and math columns in the
   school list.

### 5. Render the profiles

1. Test one district first: source `R/0_make_reports.R` down to the `do_it` function, then run
   `do_it(1)` and open the PDF.
2. Run the whole script. The last line, `walk(1:nrow(these_leges), do_it)`, renders all 158
   and overwrites what is in `compiled_reports/`.

Requirements on the machine: a Mapbox token (for the locator map), Georgia and Verdana at
the font paths in the template's setup chunk, `../shapefiles/Milwaukee/City Limits/`, and
the `cityforwardcollective` package.

### 6. Build the one-pagers

R builds the data and maps; Python lays out the pages.

1. In `R/one_pager_data.R`, update the parameters at the top: `this_sy`, the four per-pupil
   funding figures (from By the Numbers) and the `cfc_scored.rda` path. Run the script. It
   writes `data/one_pager_data.csv` and prints the citywide funding-gap check.
2. Run `source("R/one_pager_maps.R")`. It should leave 158 PNGs in `template_one_pager/maps/`.
   Only needed when district lines or the roster's districts change, but it is quick.
3. In Terminal, from the repo root:

   ```
   python3 -m pip install --user jinja2 playwright     # first time only
   python3 template_one_pager/build_one_pagers.py --only "Senate:25" "Common Council:1"
   python3 template_one_pager/build_one_pagers.py
   ```

   The first build line is a two-district test; the second builds all 158 into
   `compiled_one_pagers/`. `--milwaukee` builds only districts that overlap the city.

Requirements: Python 3, Google Chrome, and Trebuchet MS installed (it ships with macOS). If
the font is missing the pages fall back to Fira Sans. The funding per-pupil labels in
`build_one_pagers.py` (`PER_PUPIL`) must match the figures in `R/one_pager_data.R`.

### 7. Rebuild the index page

Render `index.qmd` (`quarto render index.qmd`). It reads the same `.rda`, so the incumbent
names in the table update here.

### 8. Check and publish

1. Spot-check a Milwaukee district, a rural district, the Mayor and the County Executive:
   incumbent name on the title page, school year on the charts, a populated school list.
2. Confirm `compiled_reports/` and `compiled_one_pagers/` each have 99 / 33 / 15 / 9 / 1 / 1
   files, and that every one-pager is a single page.
3. Commit `compiled_reports/`, `compiled_one_pagers/`, `template_one_pager/`, `index.html`,
   `index_files/`, `data/electeds_with_sf_2024.rda` and `data/one_pager_data.csv`, then push
   to `main`. GitHub Pages serves the repo as is.

## Optional outputs

Not part of the profile pipeline. Run only if you need them.

| Script | Output |
|---|---|
| `R/assembly_paper_map.R`, `R/senate_paper_map.R`, `R/cc_paper_map.R`, `R/sbd_paper_map.R` | Printable Milwaukee-area district maps in `plots/` |
| `R/district_perc_mps_students.R` | Milwaukee delegation spreadsheet: share of students in MPS, estimated lost funding |
| `R/district_perc_local_district_students.R` | One table of all districts: share of students in local district schools vs independent charters vs private choice |
| `R/export_for_bobby.R`, `R/export_leges_sf_geojson.R` | Roster + boundaries as `.rda`, `.csv` or GeoJSON |

## Things to know

- **Sector definitions.** The profile's "Enrollment by School Sector" chart uses
  `broad_agency_type`: district schools are Traditional Public plus Instrumentality Charter.
- **Partnership schools are excluded** from every chart and the school list. The filter is
  in `make_data()` in the template. `district_perc_local_district_students.R` excludes them
  too, so its numbers match the PDFs.
- **Shalom High and NOVA are hard-coded as Partnership** in `make_data()` and in
  `district_perc_local_district_students.R`, because `wisconsink12` miscodes them as
  Traditional Public for 2025-26. Remove both overrides once the package is fixed.
- **Schools are placed by geocode, not by flag.** A school counts toward a district if its
  point falls inside the polygon. A few schools flagged `milwaukee_indicator == 1` are
  geocoded just outside the city limits, and vice versa.
- **Schools with no geocode are silently dropped** (`filter(!is.na(lat))`).
- **Virtual schools** count wherever their one address is.
- **Private schools** are choice and SNSP participants only, using the "Private - Choice
  Students" report card.

## One-pager method

The one-pager uses the same school universe and rules as the full profile (same sectors,
Partnership schools excluded, CFC ratings, schools placed by geocode). What is specific to it:

- **Percent not meeting expectations** is among students in rated schools, as on By the
  Numbers. The comparison figure is the same calculation for all Wisconsin schools.
- **Funding section** prints only for districts that overlap the City of Milwaukee and
  contain Milwaukee charter or private choice schools (49 districts in 2025-26).
- **Funding gap** is calculated school by school: Milwaukee charter and private choice
  enrollment in the district times each sector's per-pupil gap with MPS. Private enrollment
  is split between K-8 and 9-12 using each school's share of students in grades 9-12 from the
  grade-level enrollment table. That table covers all students, not only choice students, so
  the split is an estimate for schools serving both bands.
- **District figures are not scaled to the published citywide number.** They sum to about
  $290M against the $285M CFC publishes, which uses DPI's Milwaukee program FTE counts and
  includes Partnership students at the charter rate. The aim is to be ballpark right; the
  page prints rounded figures ("About $27M"). `data/one_pager_funding_check.csv` shows the
  reconciliation.
- **Academy of Excellence** (`0000_1652`) is included at its full report card enrollment and
  footnoted with an asterisk on the districts that contain it. It enrolls students through
  the Milwaukee, Racine and statewide choice programs, so it raises those districts' gap.
- **Districts that reach past the city** (under 95% of students in Milwaukee schools) show
  Milwaukee's per-pupil figures in the orange call-out instead of in the sector cards, so
  MPS funding is not printed beside suburban districts' schools.
- **Who it serves** shows the two largest racial or ethnic groups in the district, so the
  tiles differ from page to page. Students with disabilities covers district and charter
  schools only.
- **Brand:** CFC Brand Rules (updated 11/17/2026): Trebuchet MS, dark green, the CFC
  wordmark (`template_one_pager/logo.svg`), Spring 2026 sector colors. Rating colors match
  the full profile and the Fall 2026 data brief.

