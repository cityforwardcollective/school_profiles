# one_pager_data.R
#
# Builds the data behind the one-page district profiles: one row per elected
# district (all 158 rows of electeds_with_sf_2024) with every figure the page
# prints. The page itself is laid out outside R from the CSV this writes.
#
# Run from the school_profiles project root.
#
# Output:
#   data/one_pager_data.csv      one row per district
#   data/one_pager_funding_check.csv   citywide funding-gap reconciliation
#
# Method follows template_report.qmd (make_data()) so the one-pager agrees
# with the full profile:
#   - school universe: make_wi_rc(exclude_milwaukee = FALSE), choice report
#     cards for private schools, 2025-26
#   - Partnership schools excluded entirely (Shalom High and NOVA recoded)
#   - ratings are CFC ratings (cfc_scored.rda), not DPI ratings
#   - a school belongs to every district polygon its geocoded point falls in
#   - enrollment is report card school_enrollment
#   - "percent not meeting expectations" is among students in rated schools,
#     as on By the Numbers
#
# Funding gap (districts overlapping the City of Milwaukee only):
#   Per-pupil figures are the 2026-27 By the Numbers values. The gap is
#   estimated for Milwaukee charter and private choice schools located in the
#   district. Private schools are funded at different rates for K-8 and 9-12,
#   so each private school's enrollment is split using its share of students
#   in grades 9-12 from the grade-level enrollment table (all students, so
#   this is an estimate for schools serving both grade bands).
#   District figures are calculated school by school and are NOT scaled to the
#   published $285M citywide figure; they sum to roughly $290M (Spencer,
#   12/2/2026: aim to be ballpark right). Partnership schools are excluded.
#   Academy of Excellence is included at its full report card enrollment and
#   flagged (has_aoe) so the page can footnote it.

library(tidyverse)
library(wisconsink12)
library(sf)

# ---- parameters -------------------------------------------------------------

this_sy <- "2025-26"

# 2026-27 per-pupil funding, from cityforwardcollective.org/by-the-numbers
pp_mps         <- 18493
pp_charter     <- 12797
pp_private_k8  <- 11305
pp_private_hs  <- 13799

# published citywide gap (Colleston's Corner, Nov. 17, 2026)
published_gap <- 285e6

aoe_id <- "0000_1652"   # Academy of Excellence

district_types <- c("Traditional Public", "Instrumentality Charter")
charter_types  <- c("2r/2x Charter", "Non-Instrumentality Charter")

rating_levels <- c("Fails to Meet Expectations",
                   "Meets Few Expectations",
                   "Meets Expectations",
                   "Exceeds Expectations",
                   "Significantly Exceeds Expectations",
                   "No Rating")

# ---- data -------------------------------------------------------------------

leges_sf <- read_rds("data/electeds_with_sf_2024.rda")

cfc_scored <- read_rds("../report_cards_2025_26/data/cfc_scored.rda")

# City of Milwaukee boundary = the Mayor's row
mke_city <- leges_sf |>
  filter(house == "City of Milwaukee") |>
  st_geometry()

# share of each school's students in grades 9-12
hs_share <- enrollment |>
  filter(school_year == this_sy, group_by == "Grade Level") |>
  mutate(is_hs = group_by_value %in% c("9", "09", "10", "11", "12")) |>
  group_by(dpi_true_id) |>
  summarise(hs_share = sum(student_count[is_hs], na.rm = TRUE) /
              sum(student_count, na.rm = TRUE))

mke_ids <- schools |>
  filter(school_year == this_sy, milwaukee_indicator == 1) |>
  pull(dpi_true_id)

wi_schools <- make_wi_rc(exclude_milwaukee = FALSE, private_type = "choice") |>
  filter(school_year == this_sy) |>
  # TEMP: Shalom High and NOVA are Partnership schools in 2025-26 but are
  # miscoded as Traditional Public in wisconsink12. Remove once fixed.
  mutate(accurate_agency_type = ifelse(dpi_true_id %in% c("3619_1072", "3619_1074"),
                                       "Partnership", accurate_agency_type)) |>
  filter(accurate_agency_type != "Partnership") |>
  left_join(cfc_scored, by = c("school_year", "dpi_true_id")) |>
  left_join(hs_share, by = "dpi_true_id") |>
  mutate(sector = case_when(
           accurate_agency_type %in% district_types ~ "district",
           accurate_agency_type %in% charter_types  ~ "charter",
           accurate_agency_type == "Private"        ~ "private"),
         rating = replace_na(cfc_rating, "No Rating"),
         rating = factor(rating, levels = rating_levels),
         quality = case_when(
           rating %in% rating_levels[1:2] ~ "not_meeting",
           rating %in% rating_levels[3:5] ~ "meeting",
           TRUE ~ "no_rating"),
         enr = replace_na(school_enrollment, 0),
         mke_school = dpi_true_id %in% mke_ids,
         # schools with no grade-level data are treated as K-8
         hs_share = replace_na(hs_share, 0),
         gap = case_when(
           !mke_school ~ 0,
           sector == "charter" ~ enr * (pp_mps - pp_charter),
           sector == "private" ~ enr * (1 - hs_share) * (pp_mps - pp_private_k8) +
                                 enr * hs_share * (pp_mps - pp_private_hs),
           TRUE ~ 0)) |>
  left_join(geocodes |> select(dpi_true_id, lat, long), by = "dpi_true_id")

no_geocode <- wi_schools |> filter(is.na(lat))

wi_schools_sf <- wi_schools |>
  filter(!is.na(lat)) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326) |>
  st_transform(crs = st_crs(leges_sf))

# ---- one row of figures for any set of schools ------------------------------

summarise_schools <- function(d) {

  by_sector <- function(s) {
    x <- d |> filter(sector == s)
    rated <- sum(x$enr[x$quality != "no_rating"])
    tibble(schools = nrow(x),
           students = sum(x$enr),
           not_meeting = sum(x$enr[x$quality == "not_meeting"]),
           meeting = sum(x$enr[x$quality == "meeting"]),
           no_rating = sum(x$enr[x$quality == "no_rating"]),
           pct_not_meeting = ifelse(rated > 0, not_meeting / rated, NA_real_)) |>
      rename_with(~ paste0(s, "_", .x))
  }

  by_rating <- d |>
    group_by(rating, .drop = FALSE) |>
    summarise(enr = sum(enr), .groups = "drop") |>
    mutate(rating = c("fails", "meets_few", "meets", "exceeds",
                      "sig_exceeds", "no_rating")) |>
    pivot_wider(names_from = rating, values_from = enr, names_prefix = "rating_")

  # subgroups: enrollment-weighted report card percentages, as in the profile
  sub <- d |> filter(enr > 0, !is.na(per_ed))
  wm <- function(v) if (nrow(sub) == 0) NA_real_ else
    weighted.mean(sub[[v]], w = sub$enr, na.rm = TRUE)

  # students with disabilities: public schools only (private schools are not
  # required to identify students with disabilities the same way)
  sub_pub <- sub |> filter(sector != "private")

  rated <- sum(d$enr[d$quality != "no_rating"])

  tibble(n_schools = nrow(d),
         total_students = sum(d$enr),
         students_rated = rated,
         students_not_meeting = sum(d$enr[d$quality == "not_meeting"]),
         pct_not_meeting = ifelse(rated > 0, students_not_meeting / rated, NA_real_)) |>
    bind_cols(by_sector("district"), by_sector("charter"), by_sector("private"),
              by_rating) |>
    mutate(pct_black = wm("per_b_aa"),
           pct_hispanic = wm("per_hisp_lat"),
           pct_white = wm("per_white"),
           pct_asian = wm("per_asian"),
           pct_econ_disadv = wm("per_ed"),
           pct_english_learners = wm("per_lep"),
           pct_swd_public = if (nrow(sub_pub) == 0) NA_real_ else
             weighted.mean(sub_pub$per_swd, w = sub_pub$enr, na.rm = TRUE),
           # funding gap: Milwaukee charter and choice schools in the district
           gap_charter_students = sum(d$enr[d$mke_school & d$sector == "charter"]),
           gap_private_students = sum(d$enr[d$mke_school & d$sector == "private"]),
           gap_private_hs_students = sum((d$enr * d$hs_share)[d$mke_school & d$sector == "private"]),
           funding_gap = sum(d$gap),
           # students in Milwaukee schools; less than total_students means the
           # district reaches past the city, and the page shows per-pupil
           # funding in the Milwaukee call-out instead of the sector cards
           mke_students = sum(d$enr[d$mke_school]),
           # Academy of Excellence (0000_1652) enrolls students statewide through
           # several choice programs; flag districts that contain it so the page
           # can footnote it
           has_aoe = as.integer(aoe_id %in% d$dpi_true_id),
           aoe_students = sum(d$enr[d$dpi_true_id == aoe_id]),
           aoe_gap = sum(d$gap[d$dpi_true_id == aoe_id]))
}

# ---- every district ---------------------------------------------------------

one_pager <- map_df(1:nrow(leges_sf), function(i) {
  this <- leges_sf[i, ]

  in_dist <- st_join(wi_schools_sf, this |> select(geometry), left = FALSE) |>
    st_drop_geometry()

  this |>
    st_drop_geometry() |>
    select(house, title, district, name, party_aff) |>
    mutate(overlaps_milwaukee = as.integer(lengths(st_intersects(this, mke_city)) > 0)) |>
    bind_cols(summarise_schools(in_dist))
})

# statewide comparison figure for the outstate pages (all schools, geocoded or not)
statewide <- summarise_schools(wi_schools)

one_pager <- one_pager |>
  mutate(school_year = this_sy,
         statewide_pct_not_meeting = statewide$pct_not_meeting,
         # the funding section prints only where there is a Milwaukee gap
         show_funding = as.integer(overlaps_milwaukee == 1 & funding_gap > 0),
         funding_gap = ifelse(show_funding == 1, funding_gap, NA_real_))

write_csv(one_pager, "data/one_pager_data.csv")

# ---- funding gap reconciliation ---------------------------------------------

mke_all <- wi_schools |> filter(mke_school)

funding_check <- tibble(
  item = c("Milwaukee charter students",
           "Charter gap per pupil",
           "Charter gap",
           "Milwaukee private choice students",
           "  of which grades 9-12 (estimated)",
           "Private gap per pupil, K-8",
           "Private gap per pupil, 9-12",
           "Private gap",
           "Average private gap per pupil",
           "Estimated citywide gap",
           "Published citywide gap",
           "Estimate as share of published"),
  value = c(sum(mke_all$enr[mke_all$sector == "charter"]),
            pp_mps - pp_charter,
            sum(mke_all$gap[mke_all$sector == "charter"]),
            sum(mke_all$enr[mke_all$sector == "private"]),
            sum((mke_all$enr * mke_all$hs_share)[mke_all$sector == "private"]),
            pp_mps - pp_private_k8,
            pp_mps - pp_private_hs,
            sum(mke_all$gap[mke_all$sector == "private"]),
            sum(mke_all$gap[mke_all$sector == "private"]) /
              sum(mke_all$enr[mke_all$sector == "private"]),
            sum(mke_all$gap),
            published_gap,
            sum(mke_all$gap) / published_gap))

write_csv(funding_check, "data/one_pager_funding_check.csv")

print(funding_check, n = Inf)
message(nrow(no_geocode), " schools (", sum(no_geocode$enr),
        " students) have no geocode and are in no district.")
