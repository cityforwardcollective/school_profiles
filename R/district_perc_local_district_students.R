# district_perc_local_district_students.R
#
# For every row in electeds_with_sf_2024 (Assembly, Senate, MPS board,
# Common Council, county, mayor), calculate the share of students attending
# "local district" schools -- Traditional Public + Instrumentality Charter --
# vs. independent charters (2r/2x + Non-Instrumentality) and private choice
# schools. Same sector coding as the Milwaukee analyses, applied statewide.
#
# Adapted from R/district_perc_mps_students.R (MPS-only version).
# Method: schools (report card universe, choice privates) are geocoded points;
# each school is assigned to every elected district polygon it falls inside;
# shares are enrollment-weighted within each polygon.
#
# NOTE: electeds_with_sf_2024.rda is copied over from lege_profiles by
# 5_mayor.R -- rerun lege_profiles scripts 1-5 after updating the electeds
# CSV so the names here reflect the Nov. 2026 winners.
#
# CAVEAT: multi-district virtual academies are geocoded at a single location,
# so their enrollment lands in whichever elected district that point falls in.

library(tidyverse)
library(wisconsink12)
library(sf)
library(scales)
library(openxlsx)

# ---- parameters -------------------------------------------------------------

this_sy <- "2025-26"

local_district_types <- c("Traditional Public", "Instrumentality Charter")
indep_charter_types  <- c("2r/2x Charter", "Non-Instrumentality Charter")

# ---- data -------------------------------------------------------------------

leges_sf <- read_rds("data/electeds_with_sf_2024.rda")

wi_schools <- make_wi_rc(exclude_milwaukee = FALSE, private_type = "choice") |>
  filter(school_year == this_sy) |>
  # TODO: remove this correction once wisconsink12 is fixed -- Shalom High and
  # NOVA are Partnership schools in 2025-26 but are miscoded as Traditional
  # Public in the current package data
  mutate(accurate_agency_type = ifelse(dpi_true_id %in% c("3619_1072", "3619_1074"),
                                       "Partnership",
                                       accurate_agency_type)) |>
  # Partnership schools are excluded entirely (consistent with the data brief):
  # they are in neither bucket and not in the denominator
  filter(accurate_agency_type != "Partnership") |>
  transmute(school_year,
            dpi_true_id,
            school_name,
            accurate_agency_type,
            student_count = school_enrollment,
            sector = case_when(
              accurate_agency_type %in% local_district_types ~ "local_district",
              accurate_agency_type %in% indep_charter_types  ~ "indep_charter",
              accurate_agency_type == "Private"              ~ "private_choice"
            )) |>
  left_join(geocodes |>
              select(-school_year),
            by = "dpi_true_id") |>
  filter(!is.na(lat)) |>
  st_as_sf(coords = c("long", "lat"), crs = 4326) |>
  st_transform(crs = st_crs(leges_sf))

# ---- calculate shares per elected district ----------------------------------

w_percs <- map_df(1:nrow(leges_sf), function(i) {
  this <- leges_sf[i, ]

  j <- st_join(wi_schools, this, left = FALSE) |>
    as_tibble()

  if (nrow(j) == 0) {
    return(this |>
             mutate(n_schools = 0,
                    total_students = 0,
                    count_local_district = NA_real_,
                    perc_local_district = NA_real_,
                    count_indep_charter = NA_real_,
                    perc_indep_charter = NA_real_,
                    count_private_choice = NA_real_,
                    perc_private_choice = NA_real_))
  }

  totals <- j |>
    group_by(sector) |>
    summarise(students = sum(student_count, na.rm = TRUE), .groups = "drop") |>
    complete(sector = c("local_district", "indep_charter", "private_choice"),
             fill = list(students = 0)) |>
    mutate(perc = students / sum(students))

  grab <- function(s, col) totals |> filter(sector == s) |> pull({{ col }})

  this |>
    mutate(n_schools = nrow(j),
           total_students = sum(j$student_count, na.rm = TRUE),
           count_local_district = grab("local_district", students),
           perc_local_district  = grab("local_district", perc),
           count_indep_charter  = grab("indep_charter", students),
           perc_indep_charter   = grab("indep_charter", perc),
           count_private_choice = grab("private_choice", students),
           perc_private_choice  = grab("private_choice", perc))
})

# ---- output -----------------------------------------------------------------

output_data <- w_percs |>
  as_tibble() |>
  transmute(house,
            district,
            title,
            name,
            party_aff,
            n_schools,
            total_students,
            count_local_district,
            perc_local_district = round(perc_local_district, 2),
            count_indep_charter,
            perc_indep_charter = round(perc_indep_charter, 2),
            count_private_choice,
            perc_private_choice = round(perc_private_choice, 2))

write_csv(output_data, "data/perc_local_district_by_dist.csv")

# keep the sf version around for mapping / profile use
saveRDS(w_percs, "data/electeds_with_local_district_percs.rda")

# ---- formatted workbook -----------------------------------------------------

wb <- createWorkbook()
addWorksheet(wb, "Districts")
writeData(wb, "Districts", output_data)
addFilter(wb, "Districts", row = 1, cols = 1:ncol(output_data))

addStyle(wb, "Districts",
         style = createStyle(textDecoration = "bold"),
         rows = 1, cols = 1:ncol(output_data))

addStyle(wb, "Districts",
         style = createStyle(halign = "center"),
         rows = 1:(nrow(output_data) + 1),
         cols = 2:ncol(output_data),
         gridExpand = TRUE, stack = TRUE)

pct_cols <- which(str_detect(names(output_data), "^perc_"))
addStyle(wb, "Districts",
         style = createStyle(numFmt = "0%"),
         rows = 2:(nrow(output_data) + 1),
         cols = pct_cols,
         gridExpand = TRUE, stack = TRUE)

setColWidths(wb, "Districts", cols = 1:ncol(output_data), widths = "auto")

saveWorkbook(wb,
             "data/Local District Student Share by Elected District.xlsx",
             overwrite = TRUE)
