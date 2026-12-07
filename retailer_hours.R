#' To do: Visualize public transit access for Erie County institutions
#'
#'Install once if you don't have these packages
#' install.packages(c("here", "dplyr", "sf", "tigris", "tidycensus", "leaflet", "htmltools", "htmlwidgets"))
#'
#' 1. Package and project root

library(here)

here::i_am("retailer_hours.r")

project_root <- here::here()
message("Project root: ", project_root)

if (!dir.exists(file.path(project_root, "data"))) {
  stop("No 'data/' folder under project root: ", project_root,
       "\nRun here::set_here() in the project folder, or open the project.")
}

proj_path <- function(...) file.path(project_root, ...)

#' TRUE = rebuild from source data; FALSE = reuse the saved map if it exists.
if (!exists("rebuild", inherits = FALSE)) rebuild <- TRUE

library(dplyr)
library(sf)
library(tigris)
library(tidycensus)
library(leaflet)
library(htmltools)
library(htmlwidgets)

options(tigris_use_cache = TRUE)
#' census_api_key("YOUR_KEY", install = TRUE)   # run once

out_dir  <- proj_path("data", "processed")
out_map  <- file.path(out_dir, "tract_vehicle_transit_map.rds")
out_csv  <- file.path(out_dir, "tract_vehicle_transit.csv")
out_inst <- file.path(out_dir, "institution_transit_access.csv")
out_geo  <- file.path(out_dir, "tract_vehicle_transit.geojson")
dir.create(out_dir, showWarnings = FALSE, recursive = TRUE)

find_file <- function(pattern, ext, dir = proj_path("data")) {
  f <- list.files(dir, pattern = pattern, recursive = TRUE,
                  full.names = TRUE, ignore.case = TRUE)
  f <- f[grepl(paste0("\\.", ext, "$"), f, ignore.case = TRUE)]
  if (length(f) == 0) {
    stop("No .", ext, " file matching '", pattern, "' under ", dir,
         "\nFiles found: ",
         paste(head(list.files(dir, recursive = TRUE), 20), collapse = "; "))
  }
  if (length(f) > 1) message("Multiple matches for '", pattern, "'; using: ", f[1])
  f[1]
}

#' 2. Build function (Sections 3-9 run only when needed)

build_transit_vehicle_map <- function() {

  cfg <- list(
    counties     = "Erie",             # add "Niagara" to cover the full NFTA area
    acs_year     = 2024,
    route_miles  = 0.25,               # radius for routes listed in institution popups
    crs_proj     = 2261,               # NAD83 / New York West (ftUS)
    ft_per_mi    = 5280,
    rail_snap_ft = 150,                # stop within this distance of rail = rail
    rail_types   = c(0, 1, 2),
    rail_regex   = "rail|tram|light",
    inst_path    = find_file("institutions.*geocoded", "csv"),
    routes_shp   = find_file("route.*shape", "shp"),
    stops_shp    = find_file("stops", "shp")
  )
  cfg$sqft_per_sqmi <- cfg$ft_per_mi^2

  message("Institutions: ", cfg$inst_path)
  message("Routes:       ", cfg$routes_shp)
  message("Stops:        ", cfg$stops_shp)

#' 3. Tracts + households with no vehicle (ACS B08201)

  acs <- get_acs(
    geography = "tract", state = "NY", county = cfg$counties,
    variables = c(hh_total = "B08201_001", hh_nov = "B08201_002"),
    year = cfg$acs_year, survey = "acs5", output = "wide"
  ) |>
    transmute(GEOID,
              hh_total   = hh_totalE,
              hh_nov     = hh_novE,
              hh_nov_moe = hh_novM,
              pct_nov    = if_else(hh_total > 0, 100 * hh_nov / hh_total,
                                   NA_real_))

  tracts <- tracts(state = "NY", county = cfg$counties,
                   cb = TRUE, year = cfg$acs_year) |>
    st_transform(cfg$crs_proj) |>
    st_make_valid() |>
    mutate(tract_sqmi = as.numeric(st_area(geometry)) / cfg$sqft_per_sqmi) |>
    select(GEOID, NAMELSAD, tract_sqmi) |>
    left_join(acs, by = "GEOID")

  county_sf <- counties(state = "NY", cb = TRUE, year = cfg$acs_year) |>
    filter(NAME %in% cfg$counties) |>
    st_transform(cfg$crs_proj)

#' 4. Routes and stops (NFTA shapefiles)

  routes_sf <- st_read(cfg$routes_shp, quiet = TRUE) |>
    st_transform(cfg$crs_proj)

  need <- c("route_id", "rt_shrt_nm", "rt_long_nm", "route_type",
            "rt_typ_txt", "rt_color")
  miss <- setdiff(need, names(routes_sf))
  if (length(miss)) stop("Route shapefile is missing fields: ",
                         paste(miss, collapse = ", "))

  routes_sf <- routes_sf |>
    mutate(route_label = coalesce(na_if(rt_shrt_nm, ""),
                                  na_if(rt_long_nm, ""), route_id),
           is_rail = route_type %in% cfg$rail_types |
             grepl(cfg$rail_regex, rt_typ_txt, ignore.case = TRUE),
           mode = ifelse(is_rail, "Rail", "Bus"))

  stops_sf <- st_read(cfg$stops_shp, quiet = TRUE) |>
    st_transform(cfg$crs_proj)
  if (!"stop_name" %in% names(stops_sf)) stop("Stops shapefile has no stop_name field.")

  stops_sf$mode <- "Bus"
  rail_lines <- routes_sf |> filter(is_rail)
  if (nrow(rail_lines) > 0) {
    near_rail <- as.numeric(st_distance(stops_sf, st_union(rail_lines))) <=
      cfg$rail_snap_ft
    stops_sf$mode[near_rail] <- "Rail"
  }

  study <- st_union(county_sf)
  stops_sf  <- stops_sf[lengths(st_intersects(stops_sf, study)) > 0, ]
  routes_sf <- routes_sf[lengths(st_intersects(routes_sf, study)) > 0, ]

  cat("\n== Checks ==\n")
  print(table(routes_sf$mode)); print(table(stops_sf$mode))
  stopifnot(st_crs(stops_sf) == st_crs(tracts),
            st_crs(routes_sf) == st_crs(tracts))


#' 5. Institutions (valid coordinates only)

  inst <- read.csv(cfg$inst_path, stringsAsFactors = FALSE,
                   fileEncoding = "UTF-8") |>
    mutate(latitude  = suppressWarnings(as.numeric(trimws(as.character(latitude)))),
           longitude = suppressWarnings(as.numeric(trimws(as.character(longitude))))) |>
    filter(is.finite(latitude), is.finite(longitude),
           between(latitude, -90, 90), between(longitude, -180, 180)) |>
    distinct(institution, address, .keep_all = TRUE) |>
    mutate(inst_id = row_number())
  if (nrow(inst) == 0L) stop("No usable institution coordinates.")

  inst_sf <- st_as_sf(inst, coords = c("longitude", "latitude"),
                      crs = 4326, remove = FALSE) |>
    st_transform(cfg$crs_proj)

  cat("\n== Institutions inside study area? ==\n")
  inside <- lengths(st_intersects(inst_sf, study)) > 0
  print(table(inside))
  print(inst_sf$institution[!inside])   # likely bad geocodes

#' 6. Tract-level transit supply vs. no-vehicle need

  stop_counts <- st_join(stops_sf, tracts["GEOID"]) |>
    st_drop_geometry() |>
    count(GEOID, mode) |>
    tidyr::pivot_wider(names_from = mode, values_from = n,
                       names_prefix = "n_", values_fill = 0)
  for (nm in c("n_Bus", "n_Rail"))
    if (!nm %in% names(stop_counts)) stop_counts[[nm]] <- 0L

  rt_hits <- st_intersects(tracts, routes_sf)
  tracts$n_routes   <- vapply(rt_hits, function(h)
    length(unique(routes_sf$route_label[h])), numeric(1))
  tracts$route_list <- vapply(rt_hits, function(h)
    paste(sort(unique(routes_sf$route_label[h])), collapse = ", "), character(1))

  tracts <- tracts |>
    left_join(stop_counts, by = "GEOID") |>
    mutate(n_bus_stops  = coalesce(n_Bus, 0L),
           n_rail_stops = coalesce(n_Rail, 0L),
           n_stops      = n_bus_stops + n_rail_stops,
           stop_density = n_stops / tract_sqmi) |>
    select(-n_Bus, -n_Rail)

  # Distance from tract interior point to nearest stop
  cent <- st_point_on_surface(tracts)
  tracts$nearest_stop_mi <- apply(
    matrix(as.numeric(st_distance(cent, stops_sf)), nrow = nrow(cent)), 1, min) /
    cfg$ft_per_mi

  write.csv(st_drop_geometry(tracts), out_csv, row.names = FALSE)

  cat("\n== Summary ==\n")
  cat("Correlation (% no-vehicle vs stop density):",
      round(cor(tracts$pct_nov, tracts$stop_density, use = "complete.obs"), 3), "\n")
  print(tracts |> st_drop_geometry() |>
          arrange(desc(pct_nov)) |>
          select(GEOID, hh_nov, pct_nov, n_stops, nearest_stop_mi) |> head(10))

#' 7. Institution transit access

  route_buf_ft <- cfg$route_miles * cfg$ft_per_mi

  inst_sf$nearest_stop_mi <- apply(
    matrix(as.numeric(st_distance(inst_sf, stops_sf)), nrow = nrow(inst_sf)),
    1, min) / cfg$ft_per_mi

  inst_hits <- st_intersects(st_buffer(inst_sf, route_buf_ft), routes_sf)
  inst_sf$n_routes   <- vapply(inst_hits, function(h)
    length(unique(routes_sf$route_label[h])), numeric(1))
  inst_sf$route_list <- vapply(inst_hits, function(h)
    paste(sort(unique(routes_sf$route_label[h])), collapse = ", "), character(1))

  inst_sf <- st_join(inst_sf, tracts[c("GEOID", "NAMELSAD", "hh_nov",
                                       "hh_total", "pct_nov")]) |>
    distinct(inst_id, .keep_all = TRUE)

  write.csv(st_drop_geometry(inst_sf), out_inst, row.names = FALSE)


#' 8. Leaflet map

  tracts_ll <- st_transform(tracts, 4326)
  county_ll <- st_transform(county_sf, 4326)
  routes_ll <- st_transform(routes_sf, 4326)
  inst_ll   <- st_transform(inst_sf, 4326)

  #' Route colors from the shapefile (rt_color); red = rail, blue = bus fallback
  routes_ll$line_col <- ifelse(
    grepl("^[0-9A-Fa-f]{6}$", trimws(routes_ll$rt_color)),
    paste0("#", trimws(routes_ll$rt_color)),
    ifelse(routes_ll$is_rail, "#d7191c", "#2b83ba"))

  #' Accessible palette for the tract choropleth
  buf_cols <- c("#fff7b2", "#fdd977", "#f7a35c", "#e8636b", "#a8326e")
  col_na   <- "#d1d5db"
  col_text <- "#1f2937"
  col_inst <- "#4a3b2f"
  col_edge <- "#4b5563"

  fmt <- function(x, d = 0)
    ifelse(is.na(x), "n/a", format(round(x, d), big.mark = ","))

  #' Tract popup
  tracts_ll$popup_html <- vapply(seq_len(nrow(tracts_ll)), function(i) {
    t <- tracts_ll[i, ] |> st_drop_geometry()
    paste0("<div style='font-size:13px;'><b>", htmlEscape(t$NAMELSAD), "</b> (",
           t$GEOID, ")<hr style='margin:8px 0;'>",
           "No-vehicle households: ", fmt(t$hh_nov), " of ", fmt(t$hh_total),
           " (", fmt(t$pct_nov, 1), "%, MOE &plusmn;", fmt(t$hh_nov_moe), ")<br>",
           "Bus stops: ", t$n_bus_stops, " &middot; Rail stops: ",
           t$n_rail_stops, "<br>",
           "Nearest stop: ", fmt(t$nearest_stop_mi, 2), " mi from tract center<br><br>",
           "<b>Routes in tract:</b> ",
           ifelse(nzchar(t$route_list), htmlEscape(t$route_list), "<i>none</i>"),
           "</div>")
  }, character(1))

  #' Institution popup
  inst_ll$popup_html <- vapply(seq_len(nrow(inst_ll)), function(i) {
    t <- inst_ll[i, ] |> st_drop_geometry()
    paste0("<div style='font-size:13px;line-height:1.35;'>",
           "<b style='font-size:14px;'>", toupper(htmlEscape(t$institution)),
           "</b><br>", htmlEscape(t$address),
           "<hr style='margin:10px 0;border:0;border-top:1px solid #ddd;'>",
           "Nearest stop: ", fmt(t$nearest_stop_mi, 2), " mi<br>",
           "Tract no-vehicle households: ", fmt(t$hh_nov), " (",
           fmt(t$pct_nov, 1), "%)<br><br>",
           "<b>Routes within ", cfg$route_miles, " mi (", t$n_routes,
           "):</b><br>",
           ifelse(nzchar(t$route_list), htmlEscape(t$route_list), "<i>none</i>"),
           "</div>")
  }, character(1))

  nov_domain  <- range(tracts_ll$pct_nov, na.rm = TRUE)
  pal_nov     <- colorNumeric(buf_cols, domain = nov_domain, na.color = col_na)
  pal_nov_rev <- colorNumeric(buf_cols, domain = nov_domain, reverse = TRUE,
                              na.color = col_na)
  rev_labels  <- labelFormat(suffix = "%", digits = 0,
                             transform = function(x) sort(x, decreasing = TRUE))

  tract_grp <- "% households, no vehicle"
  inst_grp  <- "Institutions"

  tract_label <- ~paste0(NAMELSAD, ": ", fmt(hh_nov), " no-vehicle HHs (",
                         fmt(pct_nov, 1), "%)")

  css <- tags$style(HTML(sprintf("
    .leaflet-container { font-family: 'Helvetica Neue', Arial, sans-serif;
       color: %1$s; }
    .leaflet-control-layers { border-radius: 8px;
       box-shadow: 0 1px 6px rgba(0,0,0,.25); border: 1px solid #6b7280;
       padding: 4px 6px; font-size: 13px; color: %1$s; }
    .leaflet-popup-content-wrapper { border-radius: 14px; padding: 6px 8px;
       box-shadow: 0 3px 14px rgba(0,0,0,.3); color: %1$s; }
    .leaflet-popup-content { margin: 12px 14px; }
    .info.legend { background: rgba(255,255,255,.96); border-radius: 8px;
       box-shadow: 0 1px 6px rgba(0,0,0,.25); padding: 8px 10px;
       font-size: 13px; color: %1$s; line-height: 1.4; }
    .info.legend i { opacity: 1 !important; }
    .src-note { background: rgba(255,255,255,.96); border-radius: 6px;
       padding: 5px 9px; font-size: 12px; color: %1$s;
       box-shadow: 0 1px 6px rgba(0,0,0,.2); }
  ", col_text)))

  m <- leaflet(options = leafletOptions(zoomControl = TRUE)) |>
    addMapPane("tr",   zIndex = 410) |>
    addMapPane("rt",   zIndex = 420) |>
    addMapPane("inst", zIndex = 640) |>      # institutions always on top
    addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
             attribution = "&copy; OpenStreetMap contributors",
             options = tileOptions(maxZoom = 19)) |>
    addPolygons(data = tracts_ll, group = tract_grp,
                fillColor = ~pal_nov(pct_nov), fillOpacity = 0.8,
                color = col_edge, weight = 0.8,
                options = pathOptions(pane = "tr"),
                label = tract_label, popup = ~popup_html,
                popupOptions = popupOptions(maxWidth = 380, maxHeight = 420)) |>
    addPolygons(data = county_ll, group = "County boundary", fill = FALSE,
                color = "#374151", weight = 1.8,
                options = pathOptions(pane = "tr", interactive = FALSE)) |>
    addPolylines(data = routes_ll, group = "Routes",
                 color = ~line_col, weight = 1.5, opacity = 0.9,
                 options = pathOptions(pane = "rt"),
                 label = ~paste(mode, "route", route_label)) |>
    addCircleMarkers(data = inst_ll, group = inst_grp,
                     radius = 5, color = "#ffffff", weight = 1.5,
                     fillColor = col_inst, fillOpacity = 1,
                     options = pathOptions(pane = "inst"),
                     label = ~institution, popup = ~popup_html,
                     popupOptions = popupOptions(maxWidth = 340, maxHeight = 360)) |>
    #' Single legend, right side
    addLegend("bottomright", pal = pal_nov_rev, values = nov_domain,
              labFormat = rev_labels, opacity = 1,
              title = "No-vehicle<br>households (%)") |>
    addLayersControl(overlayGroups = c(tract_grp, "Routes", inst_grp,
                                       "County boundary"),
                     position = "topright",
                     options = layersControlOptions(collapsed = FALSE)) |>
    #' Source note at the bottom
    addControl(paste0("<div class='src-note'>Click a tract or institution for ",
                      "details. Sources: ACS ", cfg$acs_year,
                      " 5-yr B08201; NFTA route and stop shapefiles</div>"),
               position = "bottomleft") |>
    prependContent(css)

  bb <- st_bbox(county_ll)
  m <- fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])


#' 9. Save

  saveRDS(m, out_map)
  st_write(tracts_ll |> select(-popup_html), out_geo,
           delete_dsn = TRUE, quiet = TRUE)
  message("Saved map:          ", out_map)
  message("Saved tract counts: ", out_csv)
  message("Saved institutions: ", out_inst)

  m
}

#' 10. Run (or reuse saved map)

m <- if (!rebuild && file.exists(out_map)) {
  message("Reusing saved map: ", out_map)
  readRDS(out_map)
} else {
  build_transit_vehicle_map()
}

invisible(m)
