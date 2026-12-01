# ----------------------------------------------------------
# 1. Packages and settings
# ----------------------------------------------------------
library(dplyr)
library(here)
library(sf)
library(leaflet)
library(htmltools)
library(htmlwidgets)

# Project root is found from .git / .Rproj / .here (no file name hard-coded)
data_dir <- here("data")

# Find a file by name pattern anywhere under data/
find_file <- function(pattern, ext, dir = data_dir) {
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

cfg <- list(
  buffer_miles = c(0.5, 1),
  crs_proj     = 2261,       # NAD83 / New York West (ftUS)
  ft_per_mi    = 5280,
  rail_snap_ft = 150,        # stop within this distance of a rail line = rail
  rail_types   = c(0, 1, 2), # GTFS route_type codes treated as rail
  rail_regex   = "rail|tram|light",
  inst_path    = find_file("institutions.*geocoded", "csv"),
  routes_shp   = find_file("route.*shape", "shp"),
  stops_shp    = find_file("stops", "shp"),
  out_dir      = here("data", "processed")
)
cfg$popup_miles <- max(cfg$buffer_miles)   # radius used for popup route lists

out_map <- file.path(cfg$out_dir, "institution_transit_map.rds")
out_csv <- file.path(cfg$out_dir, "institution_transit_counts.csv")
dir.create(cfg$out_dir, showWarnings = FALSE, recursive = TRUE)

stopifnot(is.numeric(cfg$popup_miles), length(cfg$popup_miles) == 1,
          is.finite(cfg$popup_miles), cfg$popup_miles > 0,
          is.finite(cfg$ft_per_mi))

message("Institutions: ", cfg$inst_path)
message("Routes:       ", cfg$routes_shp)
message("Stops:        ", cfg$stops_shp)


# ----------------------------------------------------------
# 2. Institutions
# ----------------------------------------------------------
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


# ----------------------------------------------------------
# 3. Routes and stops (NFTA shapefiles)
# ----------------------------------------------------------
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
  rail_union <- st_union(rail_lines)
  near_rail  <- as.numeric(st_distance(stops_sf, rail_union)) <= cfg$rail_snap_ft
  stops_sf$mode[near_rail] <- "Rail"
}

cat("\n== Checks ==\n")
print(table(routes_sf$mode))
print(table(stops_sf$mode))
stopifnot(st_crs(stops_sf) == st_crs(inst_sf),
          st_crs(routes_sf) == st_crs(inst_sf))


# ----------------------------------------------------------
# 4. Nearest stop and buffer counts
# ----------------------------------------------------------
d_mat <- st_distance(inst_sf, stops_sf)
inst_sf$nearest_stop_ft <- apply(matrix(as.numeric(d_mat), nrow = nrow(d_mat)),
                                 1, min)

make_buffers <- function(miles) {
  b  <- st_buffer(inst_sf, dist = miles * cfg$ft_per_mi)
  b$radius <- miles
  sh <- st_intersects(b, stops_sf)
  rh <- st_intersects(b, routes_sf)

  b$n_bus_stops  <- vapply(sh, function(h) sum(stops_sf$mode[h] == "Bus"),  numeric(1))
  b$n_rail_stops <- vapply(sh, function(h) sum(stops_sf$mode[h] == "Rail"), numeric(1))
  b$n_stops      <- b$n_bus_stops + b$n_rail_stops

  n_routes <- function(h, md) {
    length(unique(routes_sf$route_label[h][routes_sf$mode[h] == md]))
  }
  b$n_bus_routes  <- vapply(rh, n_routes, numeric(1), md = "Bus")
  b$n_rail_routes <- vapply(rh, n_routes, numeric(1), md = "Rail")
  b$route_list    <- vapply(rh, function(h)
    paste(sort(unique(routes_sf$route_label[h])), collapse = ", "), character(1))
  b
}

buffers <- lapply(cfg$buffer_miles, make_buffers)
names(buffers) <- paste(cfg$buffer_miles, "mile")

write.csv(bind_rows(lapply(buffers, st_drop_geometry)),
          out_csv, row.names = FALSE)


# ----------------------------------------------------------
# 5. Leaflet map (click an institution to toggle nearby routes)
# ----------------------------------------------------------
buf_ll    <- lapply(buffers, st_transform, 4326)
inst_ll   <- st_transform(inst_sf, 4326)
routes_ll <- st_transform(routes_sf, 4326)
stops_ll  <- st_transform(stops_sf, 4326)

routes_ll$line_col <- ifelse(
  grepl("^[0-9A-Fa-f]{6}$", trimws(routes_ll$rt_color)),
  paste0("#", trimws(routes_ll$rt_color)),
  ifelse(routes_ll$is_rail, "#d7191c", "#2b83ba"))

route_cols <- routes_ll |> st_drop_geometry() |>
  distinct(route_label, line_col) |>
  group_by(route_label) |> slice(1) |> ungroup()

pop_hits <- st_intersects(st_buffer(inst_sf, cfg$popup_miles * cfg$ft_per_mi),
                          routes_sf)
inst_routes <- lapply(pop_hits, function(h) sort(unique(routes_sf$route_label[h])))

route_toggle_html <- function(labs) {
  if (length(labs) == 0) return("<i>No routes in range</i>")
  items <- vapply(labs, function(lab) {
    col <- route_cols$line_col[match(lab, route_cols$route_label)]
    paste0("<label style='display:block;margin:2px 0;'>",
           "<input type='checkbox' class='rt-toggle' checked data-route='",
           htmlEscape(lab, attribute = TRUE), "'> ",
           "<span style='color:", col, ";font-weight:700;'>&#9632;</span> ",
           htmlEscape(lab), "</label>")
  }, character(1))
  paste0("<b>Routes within ", cfg$popup_miles, " mile</b> (toggle to show)",
         "<div style='max-height:140px;overflow-y:auto;margin-top:4px;'>",
         paste(items, collapse = ""), "</div>")
}

inst_ll$popup_html <- vapply(seq_len(nrow(inst_ll)), function(i) {
  blocks <- vapply(names(buf_ll), function(nm) {
    b <- buf_ll[[nm]]
    paste0("<b>", htmlEscape(nm), "</b><br>",
           "Bus stops: ", b$n_bus_stops[i],
           " &middot; Rail stops: ", b$n_rail_stops[i], "<br>",
           "Bus routes: ", b$n_bus_routes[i],
           " &middot; Rail routes: ", b$n_rail_routes[i], "<br><br>")
  }, character(1))
  paste0("<div style='font-size:13px;'><b>",
         toupper(htmlEscape(inst_ll$institution[i])), "</b><br>",
         htmlEscape(inst_ll$address[i]), "<hr style='margin:8px 0;'>",
         paste(blocks, collapse = ""),
         route_toggle_html(inst_routes[[i]]), "<br>",
         "Nearest stop: ",
         round(inst_ll$nearest_stop_ft[i] / cfg$ft_per_mi, 2), " mi</div>")
}, character(1))

buf_grps <- paste(names(buf_ll), "buffers")
stop_pal <- colorFactor(c("#2b83ba", "#d7191c"), domain = c("Bus", "Rail"))

m <- leaflet() |>
  addMapPane("buf",  zIndex = 410) |>
  addMapPane("rt",   zIndex = 420) |>
  addMapPane("stop", zIndex = 430) |>
  addMapPane("inst", zIndex = 640) |>
  addTiles(urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
           attribution = "&copy; OpenStreetMap contributors") |>
  addCircleMarkers(data = stops_ll, group = "Stops", radius = 2.5,
                   color = ~stop_pal(mode), weight = 1, fillOpacity = 0.8,
                   options = pathOptions(pane = "stop"),
                   label = ~paste0(mode, " stop: ", stop_name)) |>
  addCircleMarkers(data = inst_ll, group = "Institutions", radius = 5,
                   color = "#6b5b4b", fillColor = "#6b5b4b", fillOpacity = 0.9,
                   options = pathOptions(pane = "inst"),
                   label = ~institution, popup = ~popup_html,
                   popupOptions = popupOptions(maxWidth = 380, maxHeight = 420))

for (k in seq_along(buf_ll)) {
  m <- m |>
    addPolygons(data = buf_ll[[k]], group = buf_grps[k],
                fillColor = "#fdd977", fillOpacity = 0.25,
                color = "#f7a35c", weight = 1,
                options = pathOptions(pane = "buf"),
                label = ~paste0(institution, ": ", n_bus_stops, " bus, ",
                                n_rail_stops, " rail stops"))
}

# One Leaflet group per route label, hidden until an institution is clicked
route_groups <- paste0("rt::", route_cols$route_label)
for (lab in route_cols$route_label) {
  sub <- routes_ll[routes_ll$route_label == lab, ]
  m <- m |>
    addPolylines(data = sub, group = paste0("rt::", lab),
                 color = ~line_col, weight = 3.5, opacity = 0.9,
                 options = pathOptions(pane = "rt"),
                 label = ~paste(mode, "route", route_label))
}

m <- m |>
  hideGroup(route_groups) |>
  addLegend("bottomleft", pal = stop_pal, values = c("Bus", "Rail"),
            title = "Stop type") |>
  addLayersControl(baseGroups = buf_grps,
                   overlayGroups = c("Institutions", "Stops"),
                   options = layersControlOptions(collapsed = FALSE)) |>
  addControl("<div style='background:#fff;padding:4px 8px;font-size:12px;'>
             Click an institution to show and toggle nearby routes.<br>
             Source: NFTA route and stop shapefiles</div>",
             position = "bottomright") |>
  onRender("
    function(el, x) {
      var map = this, active = [];
      function setRoute(lab, on) {
        var g = 'rt::' + lab;
        if (on) { map.layerManager.showGroup(g); }
        else    { map.layerManager.hideGroup(g); }
      }
      function clearActive() {
        active.forEach(function(l) { setRoute(l, false); });
        active = [];
      }
      map.on('popupopen', function(e) {
        var node = e.popup.getElement();
        if (!node) return;
        clearActive();
        node.querySelectorAll('.rt-toggle').forEach(function(box) {
          var lab = box.getAttribute('data-route');
          active.push(lab);
          setRoute(lab, box.checked);
          box.addEventListener('change', function() { setRoute(lab, box.checked); });
        });
      });
      map.on('popupclose', clearActive);
    }
  ")

bb <- st_bbox(st_buffer(inst_sf, max(cfg$buffer_miles) * cfg$ft_per_mi)) |>
  st_as_sfc() |> st_transform(4326) |> st_bbox()
m <- fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])


# ----------------------------------------------------------
# 6. Save
# ----------------------------------------------------------
saveRDS(m, out_map)
message("Saved map:    ", out_map)
message("Saved counts: ", out_csv)
