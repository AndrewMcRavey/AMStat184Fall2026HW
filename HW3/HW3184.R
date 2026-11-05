# HW3.R  -- Problems 1-3

library(ggplot2); library(dplyr); library(tidyr); library(readr); library(sf)

# HW3 - Problem 1: Reproduce and explain plots

vehicles <- ggplot2::mpg
gems     <- ggplot2::diamonds

# Part A 

make_p1a <- function(dat) {
  ggplot(dat, aes(x = displ, y = hwy)) +
    geom_point(aes(color = drv), alpha = 0.6, size = 1.8) +
    geom_smooth(method = "lm", se = FALSE, formula = y ~ x) +
    facet_wrap(~ drv) +
    labs(x = "Engine displacement (litres)",
         y = "Highway fuel economy (mpg)",
         color = "drv") +
    theme_bw()
}

p1a      <- make_p1a(filter(vehicles, displ <= 5))   # matches reference
p1a_full <- make_p1a(vehicles)                       # every row of mpg
cat("Rows used in reference-style plot:", sum(vehicles$displ <= 5),
    "of", nrow(vehicles), "\n")
print(p1a); print(p1a_full)
ggsave("p1a.png", p1a, width = 9, height = 4, dpi = 150)
ggsave("p1a_full.png", p1a_full, width = 9, height = 4, dpi = 150)

# A:
# The colour aesthetic is local to geom_point(), so geom_smooth() does NOT
# group by drv. Three lines appear anyway because facet_wrap(~ drv) splits
# the data into three subsets before any layer is computed; each
# panel gets its own stat_smooth fit using only that panel's rows. So the
# three lines come from faceting, not from the colour mapping

# Part B 

p1b_count <- ggplot(vehicles, aes(x = drv, fill = factor(cyl))) +
  geom_bar() +
  labs(x = "drv", y = "count", fill = "factor(cyl)") +
  theme_bw()


p1b_prop <- ggplot(vehicles, aes(x = drv, fill = factor(cyl))) +
  geom_bar(position = "fill") +
  labs(x = "drv", y = "Proportion within drive type", fill = "factor(cyl)") +
  theme_bw()
print(p1b_count); print(p1b_prop)
ggsave("p1b_count.png", p1b_count, width = 5, height = 4, dpi = 150)
ggsave("p1b_prop.png",  p1b_prop,  width = 5, height = 4, dpi = 150)

prop_tbl <- vehicles %>%
  count(drv, cyl) %>%
  group_by(drv) %>%
  mutate(n_drv = sum(n), prop = n / n_drv) %>%
  ungroup()
print(prop_tbl)
p1b_prop2 <- ggplot(prop_tbl, aes(x = drv, y = prop, fill = factor(cyl))) +
  geom_col() +
  labs(x = "drv", y = "Proportion within drive type", fill = "factor(cyl)") +
  theme_bw()
print(p1b_prop2)
print(count(vehicles, drv))   # sample sizes behind the bars

# B:
# With position = "fill" every bar is rescaled to height 1, so each bar shows
# only the share of each cylinder count within its drive type.


# Part C 

x_max <- 3
gems_small <- gems %>% filter(carat > 0, carat <= x_max)
n_retained <- nrow(gems_small)
n_excluded <- nrow(gems) - n_retained
cat("Retained:", n_retained, " Excluded:", n_excluded,
    " Total:", nrow(gems), "\n")

make_hist <- function(bw) {
  ggplot(gems_small, aes(x = carat)) +
    geom_histogram(binwidth = bw, boundary = 0, closed = "right",
                   fill = "steelblue", color = "white", linewidth = 0.1) +
    scale_x_continuous(limits = c(0, x_max), breaks = seq(0, x_max, 0.5)) +
    labs(title = paste0("Bin width = ", bw, " carat"),
         x = "Carat", y = "Count") +
    theme_bw()
}
p_fine   <- make_hist(0.01)
p_coarse <- make_hist(0.5)
print(p_fine); print(p_coarse)
ggsave("p_fine.png",   p_fine,   width = 8, height = 4, dpi = 150)
ggsave("p_coarse.png", p_coarse, width = 8, height = 4, dpi = 150)

gems %>% filter(carat %in% c(0.99, 1.00)) %>% count(carat) %>% print()
n_099 <- sum(gems$carat == 0.99); n_100 <- sum(gems$carat == 1.00)
cat("0.99 carat:", n_099, "| 1.00 carat:", n_100, "\n")

# Explanation (C, <= 4 sentences):
# The narrow bins (0.01) reveal sharp spikes at "round" sizes such as 0.3,
# 0.4, 0.5, 0.7, 1.0, 1.5 and 2.0, with dips just below them. Only 23
# diamonds are recorded at 0.99 carat versus about 1,558 at 1.00, so cutters
# and sellers appear to favor the round weight. 

# Problems 2 and 3

# CONFIG

POINTS_FILE <- "C:/Users/andre/OneDrive/Documents/data/raw/Libraries_-_Locations.csv.csv"
DISTRICT_FILE <- "C:/Users/andre/OneDrive/Documents/data/raw/Boundaries_-_Community_Areas.geojson"

STUDY_FILE <- NA_character_
CRS_M <- 26916
NAME_COL <- "BRANCH"
LAT_COL <- NA
LON_COL <- NA
LOC_COL <- "LOCATION"
DIST_ID_COL <- "area_numbe"
DIST_NAME_COL <- "community"
FACILITY <- "Public libraries"
SOURCE_DATE <- "Data: City of Chicago Data Portal (accessed 2026-11-04)"

dir.create("output", showWarnings = FALSE)
dir.create("data/clean", showWarnings = FALSE, recursive = TRUE)

# data_sources.csv

data_sources <- tibble::tribble(
  ~dataset, ~publisher, ~url, ~file, ~format, ~accessed, ~license_note,
  "Libraries", "City of Chicago",
  "https://data.cityofchicago.org (Libraries - Locations, Contact Information, and Usual Hours)",
  POINTS_FILE, "CSV", "2026-11-04",
  "City of Chicago open data terms; verify on portal",
  "Community Areas", "City of Chicago",
  "https://data.cityofchicago.org (Boundaries - Community Areas)",
  DISTRICT_FILE, "GeoJSON", "2026-11-04",
  "City of Chicago open data terms; verify on portal"
)

write_csv(data_sources, "data_sources.csv")


# PROBLEM 2 


raw <- read_csv(POINTS_FILE, show_col_types = FALSE)
n_raw <- nrow(raw)

cat("Raw records:", n_raw, "\n")
print(names(raw))


if (!is.na(LAT_COL) && !is.na(LON_COL)) {
  raw$lat <- suppressWarnings(as.numeric(raw[[LAT_COL]]))
  raw$lon <- suppressWarnings(as.numeric(raw[[LON_COL]]))
} else {
  parts <- strsplit(gsub("[()]", "", raw[[LOC_COL]]), ",")
  raw$lat <- suppressWarnings(as.numeric(sapply(parts, `[`, 1)))
  raw$lon <- suppressWarnings(as.numeric(sapply(parts, `[`, 2)))
}


n_missing <- sum(is.na(raw$lat) | is.na(raw$lon))

ok <- !is.na(raw$lat) & !is.na(raw$lon) &
  raw$lat > 41 & raw$lat < 43 &
  raw$lon > -89 & raw$lon < -87

n_removed <- sum(!ok)

cat("Raw:", n_raw,
    "| Missing coordinates:", n_missing,
    "| Removed:", n_removed, "\n")

clean <- raw[ok, ] %>%
  mutate(
    site_id = paste0("S", sprintf("%03d", row_number())),
    site_name = .data[[NAME_COL]]
  ) %>%
  select(site_id, site_name, lat, lon)

cat("After cleaning:", nrow(clean), "\n")

# Count duplicate coordinates without removing them

cat("Rows sharing coordinates:",
    sum(duplicated(clean[c("lat", "lon")]) |
          duplicated(clean[c("lat", "lon")], fromLast = TRUE)),
    "\n")

stopifnot(nrow(clean) >= 20)

write_csv(clean, "data/clean/sites_clean.csv")


sites_m <- st_as_sf(
  clean,
  coords = c("lon", "lat"),
  crs = 4326,
  remove = FALSE
) %>%
  st_transform(CRS_M)

cat("CRS: EPSG", CRS_M, "(UTM 16N), units = metres\n")


districts <- st_read(DISTRICT_FILE, quiet = TRUE) %>%
  transmute(
    district_id = as.character(.data[[DIST_ID_COL]]),
    district_name = as.character(.data[[DIST_NAME_COL]])
  ) %>%
  st_transform(CRS_M) %>%
  st_make_valid()

stopifnot(nrow(districts) >= 5)


cap <- paste0(SOURCE_DATE, " | ", nrow(sites_m), " libraries")

p_sites <- ggplot() +
  geom_sf(data = districts, fill = "grey95", color = "grey60") +
  geom_sf(data = sites_m, aes(color = "Library"), size = 1.5) +
  scale_color_manual(
    name = NULL,
    values = c(Library = "firebrick")
  ) +
  labs(
    title = "Chicago public libraries",
    caption = cap
  ) +
  theme_bw()

print(p_sites)

buf500 <- st_union(st_buffer(sites_m, 500))
buf1000 <- st_union(st_buffer(sites_m, 1000))

buffer_summary <- tibble(
  radius_m = c(500, 1000),
  union_area_km2 = as.numeric(
    c(st_area(buf500), st_area(buf1000))
  ) / 1e6
)

print(buffer_summary)

stopifnot(
  buffer_summary$union_area_km2[2] >=
    buffer_summary$union_area_km2[1]
)

write_csv(buffer_summary, "output/buffer_summary.csv")

# 500m buffer map

p_buffers <- ggplot() +
  geom_sf(data = districts, fill = "grey95", color = "grey60") +
  geom_sf(
    data = st_sf(layer = "500 m buffer", geometry = buf500),
    aes(fill = layer),
    alpha = 0.5
  ) +
  geom_sf(data = sites_m, aes(color = "Library"), size = 1) +
  scale_fill_manual(
    name = NULL,
    values = c("500 m buffer" = "steelblue")
  ) +
  scale_color_manual(
    name = NULL,
    values = c(Library = "firebrick")
  ) +
  labs(
    title = "Libraries and combined 500 m buffer",
    caption = cap
  ) +
  theme_bw()

print(p_buffers)

ggsave("output/p_sites.png", p_sites, width = 7, height = 8)
ggsave("output/p_buffers.png", p_buffers, width = 7, height = 8)


# PROBLEM 3 



hits <- st_intersects(sites_m, districts)
site_match_audit <- tibble(
  site_id = sites_m$site_id,
  n_area_matches = lengths(hits)
)

write_csv(site_match_audit, "output/site_match_audit.csv")

print(table(site_match_audit$n_area_matches))
print(filter(site_match_audit, n_area_matches != 1))

one <- lengths(hits) == 1

site_area <- districts$district_id[unlist(hits[one])]

n_assigned <- sum(one)
n_unassigned <- nrow(sites_m) - n_assigned

cat("Assigned sites:", n_assigned, "\n")
cat("Unassigned sites:", n_unassigned, "\n")


district_counts <- districts %>%
  mutate(
    area_km2 = as.numeric(st_area(geometry)) / 1e6,
    n_sites = sapply(district_id, function(id) {
      sum(site_area == id)
    }),
    sites_per_km2 = n_sites / area_km2
  ) %>%
  st_drop_geometry() %>%
  select(
    district_id,
    district_name,
    n_sites,
    area_km2,
    sites_per_km2
  )

# Check calculations

stopifnot(
  all(district_counts$area_km2 > 0),
  sum(district_counts$n_sites) == n_assigned
)

print(as_tibble(district_counts), n = Inf)

write_csv(district_counts, "output/district_counts.csv")


map_df <- left_join(
  districts,
  district_counts,
  by = c("district_id", "district_name")
)

cap3 <- paste0(
  SOURCE_DATE, " | ",
  n_assigned, " sites counted, ",
  n_unassigned, " unassigned"
)


p_count <- ggplot(map_df) +
  geom_sf(aes(fill = n_sites), color = "white") +
  scale_fill_viridis_c(
    name = "Libraries\n(count)",
    direction = -1
  ) +
  labs(
    title = "Libraries per community area",
    caption = cap3
  ) +
  theme_bw()


p_density <- ggplot(map_df) +
  geom_sf(aes(fill = sites_per_km2), color = "white") +
  scale_fill_viridis_c(
    name = "Libraries\nper km²",
    direction = -1
  ) +
  labs(
    title = "Library density per community area",
    caption = cap3
  ) +
  theme_bw()


print(p_count)
print(p_density)

ggsave("output/p_count.png", p_count, width = 7, height = 8)
ggsave("output/p_density.png", p_density, width = 7, height = 8)

