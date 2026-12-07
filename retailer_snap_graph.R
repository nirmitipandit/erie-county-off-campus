#' To do: Visualize SNAP-accepting retailers in Erie County
#'
#' Install packages once if you don't have them
#'  install.packages(c("dplyr", "tidyr", "readr", "lubridate", "dygraphs", "ggplot2", "here", "sf", "tigris", "leaflet", "htmltools", "htmlwidgets"))
#'
#'  1. Package and project root

library(dplyr)
library(tidyr)
library(readr)
library(lubridate)
library(dygraphs)
library(ggplot2)
library(here)
library(sf)
library(tigris)
library(leaflet)
library(htmltools)
library(htmlwidgets)

here::i_am("retailer_snap_graph.R")
options(tigris_use_cache = TRUE)

state_abbr    <- "NY"
county_name   <- "Erie"
tiger_year    <- 2024
crs_proj      <- 2261          # NAD83 / New York West (ftUS)
crs_geo       <- 4326          # WGS84 lat/lon in the source CSV
ft_per_mi     <- 5280
sqft_per_sqmi <- ft_per_mi^2

snap_csv      <- here("data", "raw", "ERIE_SNAP_Retailer_Location_data.csv")
snap_hist     <- here("data", "raw", "ERIE_SNAP_Retailer_Historic_2020_2025.csv")
inst_path     <- here("data", "processed",
                      "eriecounty_institutions_geocoded.csv")
processed_dir <- here("data", "processed")
out_dir       <- here("output")
out_path      <- here("data", "processed", "snap_tract_leaflet.rds")
source_note   <- "USDA SNAP Retailer Locator"

#' Time series settings
years_back  <- 5
keep_types <- c("Convenience Store", "Other", "Grocery Store", "Supermarket",
                "Super Store", "Specialty Store", "Farmers & Markets")

#' Bins for retailers per tract: 0, then upper bounds, then open-ended top bin
bin_breaks <- c(2, 5, 10)
buf_cols   <- c("#fff7b2", "#fdd977", "#f7a35c", "#e8636b", "#a8326e")

place_label <- paste0(county_name, " County, ", state_abbr)

dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

for (f in c(snap_csv, snap_hist)) {
  if (!file.exists(f)) stop("Input file not found: ", f, call. = FALSE)
}


#' Load current SNAP retailers

snap_raw <- read_csv(snap_csv, col_types = cols(.default = "c"))

required_cols <- c("County", "State", "Store_Name", "Store_Type", "City",
                   "Latitude", "Longitude")
missing_cols <- setdiff(required_cols, names(snap_raw))
if (length(missing_cols) > 0) {
  stop("Missing columns: ", paste(missing_cols, collapse = ", "))
}

snap <- snap_raw |>
  filter(toupper(County) == toupper(county_name), State == state_abbr)

if ("Record_ID" %in% names(snap)) {
  snap <- distinct(snap, Record_ID, .keep_all = TRUE)
}

stopifnot(nrow(snap) > 0)
cat("SNAP-accepting retailers in", place_label, ":", nrow(snap), "\n")

#' Summaries
by_type <- snap |>
  count(Store_Type, sort = TRUE) |>
  mutate(pct = round(100 * n / sum(n), 1))
print(by_type)

by_city <- snap |>
  count(City, sort = TRUE)
print(head(by_city, 10))

write_csv(by_type, file.path(out_dir, "snap_by_type.csv"))
write_csv(by_city, file.path(out_dir, "snap_by_city.csv"))


#' SNAP-accepting retailers graph (dygraph, five-year history)

to_date <- function(x) {
  if (inherits(x, c("Date", "POSIXt"))) return(as.Date(x))
  if (is.numeric(x)) return(as.Date(x, origin = "1899-12-30"))
  as.Date(suppressWarnings(
    parse_date_time(x, orders = c("mdy", "mdY", "Ymd"), quiet = TRUE)))
}

hist_raw <- read_csv(snap_hist, col_types = cols(.default = "c"))
names(hist_raw) <- gsub("[^a-z0-9]+", "_", tolower(trimws(names(hist_raw))))

need <- c("store_type", "authorization_date", "end_date", "county")
if (length(setdiff(need, names(hist_raw))) > 0) {
  stop("Historic file missing: ", paste(setdiff(need, names(hist_raw)), collapse = ", "))
}

hist <- hist_raw |>
  filter(toupper(county) == toupper(county_name))
if ("record_id" %in% names(hist)) {
  hist <- distinct(hist, record_id, .keep_all = TRUE)
}
hist <- hist |>
  mutate(start_date = to_date(authorization_date),
         end_date   = to_date(end_date)) |>
  filter(!is.na(start_date)) |>
  mutate(type_grp = case_when(
    grepl("convenience",  store_type, ignore.case = TRUE) ~ "Convenience Store",
    grepl("combination",  store_type, ignore.case = TRUE) ~ "Other",
    grepl("super ?store", store_type, ignore.case = TRUE) ~ "Super Store",
    grepl("supermarket",  store_type, ignore.case = TRUE) ~ "Supermarket",
    grepl("grocery",      store_type, ignore.case = TRUE) ~ "Grocery Store",
    grepl("specialty",    store_type, ignore.case = TRUE) ~ "Specialty Store",
    grepl("farmer",       store_type, ignore.case = TRUE) ~ "Farmers & Markets",
    TRUE ~ "Other"
  ))

# Keep only the requested categories that exist in the data
present_types <- keep_types[keep_types %in% hist$type_grp]

# Window ends at the latest date in the data and runs back `years_back` years
window_end   <- floor_date(max(c(hist$start_date, hist$end_date), na.rm = TRUE), "month")
window_start <- window_end %m-% years(years_back)
month_ends   <- ceiling_date(seq(window_start, window_end, by = "month"), "month") - 1

active_on    <- function(d, df) sum(df$start_date <= d & (is.na(df$end_date) | df$end_date > d))
count_series <- function(df) vapply(month_ends, active_on, numeric(1), df = df)

ts_mat <- sapply(present_types, function(g) count_series(filter(hist, type_grp == g)))
ts_xts <- xts::xts(ts_mat, order.by = month_ends)

write_csv(bind_cols(tibble(month_end = month_ends), as_tibble(ts_mat)),
          file.path(out_dir, "snap_retailers_5yr.csv"))

access_cols <- c("#a8326e",
                 "#86733f",
                 "#c15259",
                 "#7a7755",
                 "#a16a3c")

n_ser       <- length(present_types)
series_cols <- rep_len(access_cols, n_ser)
series_pat  <- rep_len(c("solid", "dashed", "dotted", "dotdash"), n_ser)
series_shp  <- rep_len(c("circle", "square", "triangle", "diamond",
                         "pentagon", "hexagon", "star"), n_ser)

legend_css <- tempfile(fileext = ".css")
writeLines(
  ".dygraph-legend { left: auto !important; right: 8px !important;
     top: 45px !important; background: rgba(255,255,255,.95) !important;
     border-radius: 6px; padding: 6px 8px; font-size: 12px; }",
  legend_css)

snap_dy <- dygraph(ts_xts, ylab = "Active retailers") |>
  dyOptions(drawPoints = TRUE, pointSize = 3, strokeWidth = 2.5,
            useDataTimezone = TRUE, rightGap = 190,
            gridLineColor = "#e5e5e5", axisLineColor = "#555555") |>
  dyHighlight(highlightCircleSize = 6, highlightSeriesBackgroundAlpha = 0.25,
              hideOnMouseOut = TRUE) |>
  dyLegend(show = "always", labelsSeparateLines = TRUE, width = 190) |>
  dyCSS(legend_css) |>
  dyRangeSelector(height = 25)

for (i in seq_len(n_ser)) {
  snap_dy <- dySeries(snap_dy, present_types[i],
                      color = series_cols[i], strokePattern = series_pat[i],
                      pointShape = series_shp[i], strokeWidth = 2.5)
}

print(snap_dy)

htmlwidgets::saveWidget(snap_dy, file.path(out_dir, "snap_retailers_5yr.html"),
                        selfcontained = TRUE)

#' Save plot object for Quarto
saveRDS(snap_dy, file.path(processed_dir, "snap_by_type_plot.rds"))


#' Retailer points

snap_ok <- snap |>
  mutate(
    lon = suppressWarnings(as.numeric(trimws(Longitude))),
    lat = suppressWarnings(as.numeric(trimws(Latitude)))
  ) |>
  filter(is.finite(lat), is.finite(lon),
         between(lat, -90, 90), between(lon, -180, 180))

n_dropped <- nrow(snap) - nrow(snap_ok)
if (n_dropped > 0) warning(n_dropped, " retailers lack valid coordinates.")

snap_pts <- st_as_sf(snap_ok, coords = c("lon", "lat"),
                     crs = crs_geo, remove = FALSE) |>
  st_transform(crs_proj)


#' Institutions (valid coordinates only)

if (!file.exists(inst_path)) {
  stop("Institutions file not found: ", inst_path, call. = FALSE)
}

inst <- read.csv(inst_path, stringsAsFactors = FALSE,
                 fileEncoding = "UTF-8") |>
  mutate(
    latitude  = suppressWarnings(as.numeric(trimws(as.character(latitude)))),
    longitude = suppressWarnings(as.numeric(trimws(as.character(longitude))))
  ) |>
  filter(is.finite(latitude), is.finite(longitude),
         between(latitude, -90, 90), between(longitude, -180, 180)) |>
  distinct(institution, address, .keep_all = TRUE)

if (nrow(inst) == 0L) stop("No usable institution coordinates.")

inst_sf <- st_as_sf(inst, coords = c("longitude", "latitude"),
                    crs = crs_geo, remove = FALSE) |>
  st_transform(crs_proj)

cat("Institutions with valid coordinates:", nrow(inst_sf), "\n")


#' Get census boundary

erie_tracts <- tracts(state = state_abbr, county = county_name,
                      cb = TRUE, year = tiger_year) |>
  st_transform(crs_proj) |>
  mutate(tract_sqmi = as.numeric(st_area(geometry)) / sqft_per_sqmi) |>
  select(GEOID, NAMELSAD, tract_sqmi)

erie_county <- counties(state = state_abbr, cb = TRUE, year = tiger_year) |>
  filter(NAME == county_name) |>
  st_transform(crs_proj)

tracts <- erie_tracts


#' How many retailers per tract?

pts_join <- st_join(snap_pts, tracts["GEOID"], join = st_within)

n_unmatched <- sum(is.na(pts_join$GEOID))
if (n_unmatched > 0) {
  message(n_unmatched, " point(s) outside tracts; assigning nearest tract.")
  idx <- which(is.na(pts_join$GEOID))
  nearest <- st_nearest_feature(pts_join[idx, ], tracts)
  pts_join$GEOID[idx] <- tracts$GEOID[nearest]
}

tract_counts <- pts_join |>
  st_drop_geometry() |>
  count(GEOID, name = "n_retail")

tract_types <- pts_join |>
  st_drop_geometry() |>
  count(GEOID, Store_Type) |>
  arrange(GEOID, desc(n)) |>
  group_by(GEOID) |>
  summarise(
    type_html = paste0(htmlEscape(Store_Type), ": ", n, collapse = "<br>"),
    .groups = "drop"
  )

brks <- c(-Inf, 0, bin_breaks, Inf)
lv <- c(
  "0 (none)",
  paste0(c(1, head(bin_breaks, -1) + 1), "-", bin_breaks),
  paste0(max(bin_breaks) + 1, "+")
)
stopifnot(length(lv) == length(buf_cols))

tracts <- tracts |>
  left_join(tract_counts, by = "GEOID") |>
  left_join(tract_types,  by = "GEOID") |>
  mutate(
    n_retail    = coalesce(n_retail, 0L),
    type_html   = coalesce(type_html, "No SNAP retailers"),
    density     = n_retail / tract_sqmi,
    count_class = cut(n_retail, breaks = brks, labels = lv)
  )


#' Internal Diagnostics

cat("\n== CRS check ==\n")
print(c(retail = st_crs(snap_pts)$input,
        inst   = st_crs(inst_sf)$input,
        tracts = st_crs(tracts)$input,
        county = st_crs(erie_county)$input))
stopifnot(st_crs(snap_pts) == st_crs(tracts),
          st_crs(inst_sf)  == st_crs(tracts))

cat("\n== Row counts ==\n")
print(c(retailers_in_file = nrow(snap),
        retailers_with_coords = nrow(snap_pts),
        institutions = nrow(inst_sf),
        tracts = nrow(tracts)))

cat("\n== Retailers inside county boundary? ==\n")
inside <- lengths(st_intersects(snap_pts, st_union(erie_county))) > 0
print(table(inside))

cat("\n== Institutions inside county boundary? ==\n")
inst_inside <- lengths(st_intersects(inst_sf, st_union(erie_county))) > 0
print(table(inst_inside))
print(inst_sf$institution[!inst_inside])   # likely bad geocodes

cat("\n== Tract counts ==\n")
print(table(tracts$count_class))
cat("Tracts with zero retailers:", sum(tracts$n_retail == 0), "of", nrow(tracts), "\n")
cat("Retailers in tract counts:", sum(tracts$n_retail), "of", nrow(snap_pts), "\n")
stopifnot(sum(tracts$n_retail) == nrow(snap_pts))

print(tracts |> st_drop_geometry() |>
        arrange(desc(n_retail)) |>
        select(GEOID, NAMELSAD, n_retail, tract_sqmi, density) |>
        head(10))

plot(st_geometry(tracts), col = "grey95", border = "grey80")
plot(st_geometry(erie_county), add = TRUE, lwd = 2)
plot(st_geometry(snap_pts), add = TRUE, pch = 16, cex = 0.3, col = "#d95f02")
plot(st_geometry(inst_sf), add = TRUE, pch = 3, col = "red")


#' Plot a static choropleth

m_static <- ggplot() +
  geom_sf(data = tracts, aes(fill = count_class),
          color = "white", linewidth = 0.1) +
  geom_sf(data = erie_county, fill = NA, color = "black", linewidth = 0.4) +
  scale_fill_manual(values = setNames(buf_cols, lv), drop = FALSE,
                    name = "SNAP retailers\nper tract") +
  labs(
    title    = paste("SNAP-accepting retailers by census tract,", place_label),
    subtitle = paste(sum(tracts$n_retail == 0), "of", nrow(tracts),
                     "tracts have none"),
    caption  = paste0("Sources: ", source_note,
                      "; U.S. Census Bureau (", tiger_year, ")")
  ) +
  theme_void(base_size = 13)

ggsave(file.path(out_dir, "snap_tract_map.png"), m_static,
       width = 9, height = 8, dpi = 300)

write_csv(
  tracts |> st_drop_geometry() |>
    select(GEOID, NAMELSAD, n_retail, tract_sqmi, density) |>
    arrange(desc(n_retail)),
  file.path(out_dir, "snap_by_tract.csv")
)


#' Make a leaflet map

tracts_ll <- st_transform(tracts, 4326)
county_ll <- st_transform(erie_county, 4326)
pts_ll    <- st_transform(snap_pts, 4326)
inst_ll   <- st_transform(inst_sf, 4326)

pal_tr <- colorFactor(palette = buf_cols, domain = lv, levels = lv)

tracts_ll$popup_html <- paste0(
  "<div style='font-size:13px;line-height:1.35;'>",
  "<b style='font-size:14px;'>", htmlEscape(tracts_ll$NAMELSAD), "</b><br>",
  "GEOID: ", tracts_ll$GEOID,
  "<hr style='margin:8px 0;border:0;border-top:1px solid #ddd;'>",
  "<b>SNAP retailers: ", tracts_ll$n_retail, "</b><br>",
  "Density: ", round(tracts_ll$density, 1), " per sq mi<br><br>",
  tracts_ll$type_html, "</div>"
)

inst_ll$popup_html <- paste0(
  "<div style='font-size:13px;line-height:1.35;'>",
  "<b style='font-size:14px;'>", toupper(htmlEscape(inst_ll$institution)), "</b><br>",
  htmlEscape(inst_ll$address), "</div>"
)

tract_grp  <- "Census tracts"
county_grp <- "County boundary"
pts_grp    <- "SNAP retailers"
inst_grp   <- "Institutions"

css <- tags$style(HTML("
  .leaflet-container { font-family: 'Helvetica Neue', Arial, sans-serif; }
  .leaflet-control-layers { border-radius: 8px;
     box-shadow: 0 1px 6px rgba(0,0,0,.2);
     border: 1px solid #ccc; padding: 4px 6px; }
  .leaflet-control-layers-separator { margin: 6px -6px; }
  .leaflet-popup-content-wrapper { border-radius: 14px; padding: 6px 8px;
     box-shadow: 0 3px 14px rgba(0,0,0,.3); }
  .leaflet-popup-content { margin: 12px 14px; }
  .info.legend { background: rgba(255,255,255,.92); border-radius: 8px;
     box-shadow: 0 1px 6px rgba(0,0,0,.2); padding: 8px 10px;
     font-size: 13px; }
  .legend-title { font-weight: 700; font-size: 15px; }
  .src-note { background: rgba(255,255,255,.92); border-radius: 6px;
     padding: 5px 9px; font-size: 12px; color: #333;
     box-shadow: 0 1px 6px rgba(0,0,0,.15); }
"))

m <- leaflet(options = leafletOptions(zoomControl = TRUE)) |>
  addMapPane("polys",  zIndex = 410) |>
  addMapPane("points", zIndex = 640) |>
  addMapPane("inst",   zIndex = 650) |>          # institutions always on top
  addTiles(
    urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
    attribution = "&copy; OpenStreetMap contributors",
    options = tileOptions(maxZoom = 19)
  ) |>
  addPolygons(
    data = tracts_ll, group = tract_grp,
    fillColor = ~pal_tr(count_class), fillOpacity = 0.7,
    color = "#ffffff", weight = 0.7,
    options = pathOptions(pane = "polys"),
    highlightOptions = highlightOptions(weight = 2, color = "#333333",
                                        bringToFront = FALSE),
    label = ~paste0(NAMELSAD, ": ", n_retail, " retailers"),
    popup = ~popup_html,
    popupOptions = popupOptions(maxWidth = 300, maxHeight = 320)
  ) |>
  addPolygons(
    data = county_ll, group = county_grp,
    fill = FALSE, color = "#6b7280", weight = 1.5,
    options = pathOptions(pane = "polys")
  ) |>
  addCircleMarkers(
    data = pts_ll, group = pts_grp,
    radius = 2.5, color = "#333333", weight = 1,
    fillColor = "#333333", fillOpacity = 0.7,
    options = pathOptions(pane = "points"),
    label = ~Store_Name
  ) |>
  addCircleMarkers(
    data = inst_ll, group = inst_grp,
    radius = 4, color = "#ffffff", weight = 1,
    fillColor = "#6b5b4b", fillOpacity = 0.9,
    options = pathOptions(pane = "inst"),
    label = ~institution,
    popup = ~popup_html,
    popupOptions = popupOptions(maxWidth = 340, maxHeight = 360)
  ) |>
  leaflet::addLegend("bottomright", colors = buf_cols, labels = lv,
                     title = "SNAP retailers<br>per tract", opacity = 0.9) |>
  addLayersControl(
    overlayGroups = c(tract_grp, county_grp, pts_grp, inst_grp),
    position      = "topright",
    options       = layersControlOptions(collapsed = FALSE)
  ) |>
  hideGroup(pts_grp) |>
  addControl(
    html = paste0("<div class='src-note'>Source: ", source_note, "</div>"),
    position = "bottomleft"
  ) |>
  htmlwidgets::prependContent(css)

bb <- st_bbox(county_ll)
m <- fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])


#' Save output

saveRDS(m, out_path)
saveRDS(m_static, here("data", "processed", "snap_tract_map.rds"))

st_write(tracts_ll, here("data", "processed", "snap_tracts.gpkg"),
         delete_dsn = TRUE, quiet = TRUE)
st_write(pts_ll, here("data", "processed", "snap_points.gpkg"),
         delete_dsn = TRUE, quiet = TRUE)
st_write(inst_ll |> select(-popup_html), here("data", "processed", "institution_points.gpkg"),
         delete_dsn = TRUE, quiet = TRUE)

message("Saved map to: ", out_path)
