library(dplyr)
library(readr)

base_url <- "https://health.data.ny.gov/resource/"
year_ids <- c(`2018` = "yjgt-tq93", `2019` = "4ny4-j5zv", `2020` = "nxi5-zj9x", `2021` = "tg3i-cinn",
              `2022` = "5dtw-tffi", `2023` = "46xm-urtu", `2024` = "sf4k-39ay")
facility_dataset <- "vn5v-hh5r"
page_size <- 50000L
out_dir <- "data"

soda <- function(id, params) {
  values <- vapply(params, function(v) utils::URLencode(format(v, scientific = FALSE, trim = TRUE), reserved = TRUE), character(1))
  url <- paste0(base_url, id, ".csv?", paste(names(params), values, sep = "=", collapse = "&"))
  read_csv(url, col_types = cols(.default = col_character()), show_col_types = FALSE, progress = FALSE)
}

clean_id <- function(x) sub("^0+", "", trimws(x))

title_case <- function(x) tools::toTitleCase(tolower(x))

fetch_year <- function(year, id) {
  charge <- "replace(total_charges::text, ',', '')::number"
  cost <- "replace(total_costs::text, ',', '')::number"
  dims <- "permanent_facility_id,facility_name,hospital_county,apr_drg_code,apr_drg_description,apr_severity_of_illness_code"
  select <- paste0(dims, ",count(*) as n",
                   ",avg(", charge, ") as mean_charge,median(", charge, ") as median_charge",
                   ",avg(", cost, ") as mean_cost,median(", cost, ") as median_cost")
  pages <- list()
  offset <- 0L
  repeat {
    message("Downloading ", year, ", rows from ", format(offset, big.mark = ","))
    page <- soda(id, list(
      `$select` = select,
      `$where` = "permanent_facility_id IS NOT NULL",
      `$group` = dims,
      `$order` = dims,
      `$limit` = page_size,
      `$offset` = offset
    ))
    pages[[length(pages) + 1]] <- page
    if (nrow(page) < page_size) break
    offset <- offset + page_size
  }
  bind_rows(pages) |> mutate(year = as.integer(year))
}

raw <- bind_rows(Map(fetch_year, names(year_ids), year_ids))

stays <- raw |>
  transmute(
    year,
    facility_id = clean_id(permanent_facility_id),
    facility_name,
    hospital_county,
    drg = as.integer(apr_drg_code),
    apr_drg_description,
    severity = as.integer(apr_severity_of_illness_code),
    discharges = as.integer(n),
    mean_charge = round(as.numeric(mean_charge), 2),
    median_charge = round(as.numeric(median_charge), 2),
    mean_cost = round(as.numeric(mean_cost), 2),
    median_cost = round(as.numeric(median_cost), 2)
  ) |>
  filter(!is.na(drg), severity %in% 1:4, mean_cost > 0)

latest <- max(stays$year)

facility_locations <- soda(facility_dataset, list(`$select` = "fac_id,latitude,longitude", `$limit` = 50000)) |>
  transmute(facility_id = clean_id(fac_id), lat = round(as.numeric(latitude), 5), lon = round(as.numeric(longitude), 5)) |>
  distinct(facility_id, .keep_all = TRUE)

hospitals <- stays |>
  distinct(facility_id, year, facility_name, hospital_county) |>
  mutate(mixed_case = grepl("[a-z]", facility_name)) |>
  arrange(facility_id, desc(mixed_case), desc(year)) |>
  group_by(facility_id) |>
  summarise(
    hospital = if_else(first(mixed_case), first(facility_name), title_case(first(facility_name))),
    county = hospital_county[which.max(year)],
    .groups = "drop"
  ) |>
  left_join(facility_locations, by = "facility_id")

drgs <- stays |>
  group_by(drg) |>
  summarise(
    description = title_case(apr_drg_description[which.max(year)]),
    discharges_latest = sum(discharges[year == latest]),
    .groups = "drop"
  ) |>
  arrange(desc(discharges_latest))

dir.create(out_dir, showWarnings = FALSE)
write_csv(stays |> select(year, facility_id, drg, severity, discharges, mean_charge, median_charge, mean_cost, median_cost),
          file.path(out_dir, "hospital_stays.csv.gz"))
write_csv(hospitals, file.path(out_dir, "hospitals.csv"))
write_csv(drgs, file.path(out_dir, "stay_types.csv"))

message("Done: ", format(nrow(stays), big.mark = ","), " rows for ", n_distinct(stays$facility_id),
        " hospitals, ", min(stays$year), "-", max(stays$year), ". Files written to ", normalizePath(out_dir))
