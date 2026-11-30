# School Profiles for Elected Officials

PDF school profiles for every Wisconsin Assembly and Senate district, plus Milwaukee-area
local offices (Common Council, MPS School Board, Mayor, County Executive). One PDF per
district, hosted on GitHub Pages, with a searchable index page linking to each one.

- Index page: `https://cityforwardcollective.github.io/school_profiles/`
- PDFs: `compiled_reports/{house}/{house} District {district}.pdf`
  (Mayor and County Executive: `compiled_reports/{house}/{house}.pdf`)

File names use the **district, not the incumbent**, so links never change when officials do.

## How it fits together

| Piece | Where | What it does |
|---|---|---|
| Roster of officials | `../lege_profiles/data/electeds_june_2024.csv` | One row per office. Hand-maintained. |
| Roster + boundaries | `../lege_profiles/R/1_...` through `5_...` | Join the roster to district shapefiles, write `electeds_with_sf_2024.rda`, copy it into this repo's `data/`. |
| School data | `wisconsink12` package | Report cards, enrollment, sector coding, geocodes. |
| Profile template | `template_report/template_report.qmd` | One profile. Finds every school inside the district polygon. |
| Renderer | `R/0_make_reports.R` | Loops over all rows of the `.rda` and renders the template to `compiled_reports/`. |
| Index page | `index.qmd` -> `index.html` | Searchable table built from the same `.rda`. |

Everything is keyed on `electeds_with_sf_2024.rda`. The file name keeps "2024" on purpose:
about ten scripts read it by that name.

## Annual update

Do these in order. Steps 1-3 are data, 4-6 are rendering, 7 is publishing.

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

### 6. Rebuild the index page

Render `index.qmd` (`quarto render index.qmd`). It reads the same `.rda`, so the incumbent
names in the table update here.

### 7. Check and publish

1. Spot-check a Milwaukee district, a rural district, the Mayor and the County Executive:
   incumbent name on the title page, school year on the charts, a populated school list.
2. Confirm `compiled_reports/` still has 99 / 33 / 15 / 9 / 1 / 1 files.
3. Commit `compiled_reports/`, `index.html`, `index_files/` and `data/electeds_with_sf_2024.rda`,
   then push to `main`. GitHub Pages serves the repo as is.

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
