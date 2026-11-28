# ----------------------------------------------------------
# 1. Packages, settings, project root
# ----------------------------------------------------------

library(dplyr)
library(here)
library(sf)
library(tigris)
library(leaflet)
library(htmltools)

here::i_am("retailer_density_distance_map.R")
options(tigris_use_cache = TRUE)

buffer_miles  <- c(0.5, 1)
naics_targets <- c("445", "455", "456", "722")
naics_labels  <- c(
  "445" = "Food & beverage retailers",
  "455" = "General merchandise retailers",
  "456" = "Health & personal care retailers",
  "722" = "Food services & drinking places"
)

# Optional licensed business file with columns:
# name, naics, latitude, longitude. If missing, OSM is used.
retail_csv <- here("data", "raw", "erie_retailers.csv")

inst_path <- here("data", "processed",
                  "eriecounty_institutions_geocoded.csv")
osm_cache <- here("data", "raw", "osm_retail_erie.rds")
out_path  <- here("data", "processed", "institution_retail_map.rds")

crs_proj      <- 2261          # NAD83 / New York West (ftUS)
ft_per_mi     <- 5280
sqft_per_sqmi <- ft_per_mi^2


# ----------------------------------------------------------
# 2. Institutions (valid coordinates only)
# ----------------------------------------------------------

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
                    crs = 4326, remove = FALSE) |>
  st_transform(crs_proj)


# ----------------------------------------------------------
# 3. Erie County tracts and county boundary
# ----------------------------------------------------------

erie_tracts <- tracts(state = "NY", county = "Erie",
                      cb = TRUE, year = 2024) |>
  st_transform(crs_proj) |>
  mutate(tract_sqmi = as.numeric(st_area(geometry)) / sqft_per_sqmi) |>
  select(GEOID, NAMELSAD, tract_sqmi)

erie_county <- counties(state = "NY", cb = TRUE, year = 2024) |>
  filter(NAME == "Erie") |>
  st_transform(crs_proj)

tracts <- erie_tracts


# ----------------------------------------------------------
# 4. Retailer points tagged with NAICS group
# ----------------------------------------------------------

get_osm_retail <- function(bbox) {
  library(osmdata)
  tag_map <- tibble::tribble(
    ~key,      ~value,                                                ~naics3,
    "shop",    c("supermarket","convenience","greengrocer","butcher",
                 "bakery","deli","seafood","alcohol","beverages",
                 "confectionery"),                                     "445",
    "shop",    c("department_store","variety_store","general",
                 "wholesale"),                                         "455",
    "shop",    c("chemist","cosmetics","optician","health_food",
                 "hearing_aids","perfumery","medical_supply"),         "456",
    "amenity", c("pharmacy"),                                         "456",
    "amenity", c("restaurant","fast_food","cafe","bar","pub",
                 "food_court","ice_cream"),                            "722"
  )
  out <- lapply(seq_len(nrow(tag_map)), function(i) {
    res <- opq(bbox = bbox, timeout = 120) |>
      add_osm_feature(key = tag_map$key[i], value = tag_map$value[[i]]) |>
      osmdata_sf()
    pts <- list(res$osm_points, st_centroid(res$osm_polygons))
    pts <- pts[vapply(pts, function(x) !is.null(x) && nrow(x) > 0, TRUE)]
    if (length(pts) == 0) return(NULL)
    do.call(rbind, lapply(pts, function(x) {
      st_sf(name = if ("name" %in% names(x)) x$name else NA_character_,
            naics3 = tag_map$naics3[i],
            geometry = st_geometry(x))
    }))
  })
  do.call(rbind, out)
}

if (file.exists(retail_csv)) {
  message("Using licensed retailer file: ", retail_csv)
  retail <- read.csv(retail_csv, stringsAsFactors = FALSE,
                     colClasses = c(naics = "character")) |>
    mutate(naics3 = substr(trimws(naics), 1, 3),
           latitude = as.numeric(latitude),
           longitude = as.numeric(longitude)) |>
    filter(naics3 %in% naics_targets,
           is.finite(latitude), is.finite(longitude))
  retail <- st_as_sf(retail, coords = c("longitude", "latitude"),
                     crs = 4326) |>
    select(name, naics3)
  source_note <- "Licensed business file"
} else {
  message("No retailer CSV found; using OpenStreetMap approximation.")
  if (file.exists(osm_cache)) {
    retail <- readRDS(osm_cache)
  } else {
    bb_osm <- st_bbox(st_transform(erie_county, 4326))
    retail <- get_osm_retail(bb_osm)
    dir.create(dirname(osm_cache), showWarnings = FALSE, recursive = TRUE)
    saveRDS(retail, osm_cache)
  }
  source_note <- "OpenStreetMap (approximate NAICS crosswalk)"
}

retail <- retail |> st_transform(crs_proj)
retail <- retail[lengths(st_intersects(retail, st_union(erie_county))) > 0, ]


# ----------------------------------------------------------
# 5. Tract-level retailer density
# ----------------------------------------------------------

tract_counts <- st_join(retail, tracts["GEOID"]) |>
  st_drop_geometry() |>
  count(GEOID, name = "n_retail")

tracts <- tracts |>
  left_join(tract_counts, by = "GEOID") |>
  mutate(n_retail = coalesce(n_retail, 0L),
         density  = n_retail / tract_sqmi)


# ----------------------------------------------------------
# 6. Buffers around institutions and counts inside them
# ----------------------------------------------------------

make_buffers <- function(miles) {
  b <- st_buffer(inst_sf, dist = miles * ft_per_mi)
  b$buffer_sqmi <- as.numeric(st_area(b)) / sqft_per_sqmi
  hits <- st_intersects(b, retail)
  for (code in naics_targets) {
    idx <- retail$naics3 == code
    b[[paste0("n_", code)]] <- vapply(
      hits, function(h) sum(idx[h]), numeric(1))
  }
  b$n_total <- rowSums(st_drop_geometry(b)[paste0("n_", naics_targets)])
  b$density <- b$n_total / b$buffer_sqmi
  for (code in naics_targets) {
    b[[paste0("dens_", code)]] <- b[[paste0("n_", code)]] / b$buffer_sqmi
  }
  b$dens_all <- b$density
  b$radius  <- miles
  b
}

buffers <- lapply(buffer_miles, make_buffers)
names(buffers) <- paste(buffer_miles, "mile")

# Popup for institution markers. Holds both radii; CSS shows only the
# one matching the selected buffer layer.
inst_popup <- function(b_list) {
  vapply(seq_len(nrow(b_list[[1]])), function(i) {
    blocks <- vapply(names(b_list), function(nm) {
      b   <- b_list[[nm]]
      cls <- paste0("r-", gsub("[^0-9]", "", nm))   # r-05, r-1
      lines <- vapply(naics_targets, function(code) {
        paste0(htmlEscape(naics_labels[[code]]), " (", code, "): ",
               b[[paste0("n_", code)]][i], "<br>")
      }, character(1))
      paste0("<div class='", cls, "'><b>", htmlEscape(nm), " buffer</b><br>",
             paste(lines, collapse = ""),
             "<b>Total: ", b$n_total[i], "</b><br>",
             "Density: ", round(b$density[i], 1), " per sq mi</div>")
    }, character(1))
    paste0(
      "<div style='font-size:13px;line-height:1.35;'>",
      "<b style='font-size:14px;'>",
      toupper(htmlEscape(b_list[[1]]$institution[i])),
      "</b><br>", htmlEscape(b_list[[1]]$address[i]),
      "<hr style='margin:10px 0;border:0;border-top:1px solid #ddd;'>",
      paste(blocks, collapse = ""), "</div>")
  }, character(1))
}

#' It is important but not essential to run a diagnostic check before we
#' build the leaflet map so you can try this
#' I also like to check the visual outcome just in case
#' Script for both is below
#'
#' Check for CRS. All should return as 2261
cat("\n== CRS check ==\n")
print(c(inst = st_crs(inst_sf)$input,
        tracts = st_crs(tracts)$input,
        county = st_crs(erie_county)$input,
        retail = st_crs(retail)$input))
stopifnot(st_crs(inst_sf) == st_crs(tracts),
          st_crs(retail) == st_crs(tracts))

#' Check for institution, tract, and retail points
cat("\n== Row counts ==\n")
print(c(institutions = nrow(inst_sf),
        tracts = nrow(tracts),
        retail_points = nrow(retail)))

#' Check whether the retail points were sorted according to their NAICS categories
cat("\n== Retail points by NAICS group ==\n")
print(retail |> st_drop_geometry() |> count(naics3))

#' How many institutions are inside Erie County?
cat("\n== Institutions inside Erie County? ==\n")
inside <- lengths(st_intersects(inst_sf, st_union(erie_county))) > 0
print(table(inside))
print(inst_sf$institution[!inside])   # likely bad geocodes

#' Check retail buffers and density measurements
cat("\n== Tract density summary (per sq mi) ==\n")
print(summary(tracts$density))
print(tracts |> st_drop_geometry() |>
        arrange(desc(density)) |>
        select(GEOID, n_retail, tract_sqmi, density) |>
        head(10))
cat("Tracts with zero retailers:", sum(tracts$n_retail == 0), "\n")
cat("Retail points in tract counts:", sum(tracts$n_retail),
    "of", nrow(retail), "\n")

cat("\n== Buffer summaries ==\n")
for (nm in names(buffers)) {
  cat("\n", nm, "\n")
  print(summary(buffers[[nm]]$buffer_sqmi))   # 0.5 mi ~ 0.785; 1 mi ~ 3.14
  print(buffers[[nm]] |> st_drop_geometry() |>
          select(institution, starts_with("n_"), density) |>
          arrange(desc(density)) |>
          head(10))
}

#' Plot everything internally - This shouldn't go on the main dashboard
plot(st_geometry(tracts), col = "grey95", border = "grey80")
plot(st_geometry(erie_county), add = TRUE, lwd = 2)
plot(st_geometry(retail), add = TRUE, pch = 16, cex = 0.2, col = "#d95f02")
plot(st_geometry(buffers[[2]]), add = TRUE, border = "blue")
plot(st_geometry(inst_sf), add = TRUE, pch = 3, col = "red")

# ----------------------------------------------------------
# 7. Build the leaflet map
# ----------------------------------------------------------

pal_tr     <- colorNumeric("Blues", domain = tracts$density)
pal_tr_rev <- colorNumeric("Blues", domain = tracts$density, reverse = TRUE)

buf_cols <- c("#fff7b2", "#fdd977", "#f7a35c", "#e8636b", "#a8326e")

tracts_ll <- st_transform(tracts, 4326)
county_ll <- st_transform(erie_county, 4326)
inst_ll   <- st_transform(inst_sf, 4326)
buf_ll    <- lapply(buffers, st_transform, 4326)

# Same row order as inst_sf, so row i is the same institution in every layer
inst_ll$popup_html <- inst_popup(buf_ll)

tract_grp   <- "Tract retailer density"
county_grp  <- "County boundary"
inst_grp    <- "Institutions"
buffer_grps <- paste(names(buffers), "buffers")   # "0.5 mile buffers", ...

# Legend helper: low values at top, like the reference image
rev_labels <- labelFormat(transform = function(x) sort(x, decreasing = TRUE))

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
  .leaflet-container.sel-05 .r-1  { display: none; }
  .leaflet-container.sel-1  .r-05 { display: none; }
"))

m <- leaflet(options = leafletOptions(zoomControl = TRUE)) |>
  addMapPane("polys", zIndex = 410) |>
  addMapPane("inst",  zIndex = 640) |>          # institutions always on top
  addTiles(
    urlTemplate = "https://tile.openstreetmap.org/{z}/{x}/{y}.png",
    attribution = "&copy; OpenStreetMap contributors",
    options = tileOptions(maxZoom = 19)
  ) |>
  addPolygons(
    data = tracts_ll, group = tract_grp,
    fillColor = ~pal_tr(density), fillOpacity = 0.6,
    color = "#9aa5b1", weight = 0.6,
    options = pathOptions(pane = "polys"),
    label = ~paste0("Tract ", GEOID, ": ", n_retail, " retailers (",
                    round(density, 1), "/sq mi)")
  ) |>
  addLegend("bottomleft", pal = pal_tr_rev, values = tracts_ll$density,
            labFormat = rev_labels, title = "Tract density<br>(per sq mi)",
            group = tract_grp, opacity = 0.9) |>
  addPolygons(
    data = county_ll, group = county_grp,
    fill = FALSE, color = "#6b7280", weight = 1.5,
    options = pathOptions(pane = "polys")
  )

buf_domain <- c(0, 120)
pal_buf     <- colorNumeric(buf_cols, domain = buf_domain)
pal_buf_rev <- colorNumeric(buf_cols, domain = buf_domain, reverse = TRUE)

for (k in seq_along(buf_ll)) {
  b_ll <- buf_ll[[k]]
  vals <- b_ll$density
  cols <- pal_buf(pmin(vals, buf_domain[2]))   # values above 120 take the top color
  m <- m |>
    addPolygons(
      data = b_ll, group = buffer_grps[k],
      fillColor = cols, fillOpacity = 0.55,
      color = cols, weight = 1,
      options = pathOptions(pane = "polys"),
      label = paste0(b_ll$institution, ": ", round(vals, 1), " per sq mi")
    )
}

m <- m |>
  addLegend("bottomright", pal = pal_buf_rev, values = buf_domain,
            bins = c(0, 20, 40, 60, 80, 100, 120),
            labFormat = rev_labels,
            title = "Buffer density<br>(per sq mi)",
            opacity = 0.9)

m <- m |>
  addCircleMarkers(
    data = inst_ll, group = inst_grp,
    radius = 3, color = "#6b5b4b", weight = 1,
    fillColor = "#6b5b4b", fillOpacity = 0.8,
    options = pathOptions(pane = "inst"),
    label = ~institution,
    popup = ~popup_html,
    popupOptions = popupOptions(maxWidth = 340, maxHeight = 360)
  ) |>
  addLayersControl(
    baseGroups    = buffer_grps,
    overlayGroups = c(tract_grp, county_grp, inst_grp),
    position      = "topright",
    options       = layersControlOptions(collapsed = FALSE)
  ) |>
  hideGroup(tract_grp) |>
  addControl(
    html = paste0("<div class='src-note'>NAICS ",
                  paste(naics_targets, collapse = ", "),
                  "<br>Source: ", source_note, "</div>"),
    position = "bottomleft"
  ) |>
  prependContent(css) |>
  onRender("
    function(el, x) {
      var map = this;
      function setSel(name) {
        var key = name.indexOf('0.5') === 0 ? 'sel-05' : 'sel-1';
        el.classList.remove('sel-05', 'sel-1');
        el.classList.add(key);
      }
      map.on('baselayerchange', function(e) { setSel(e.name); });
      var radios = el.querySelectorAll('.leaflet-control-layers-base input');
      if (radios.length > 1) radios[radios.length - 1].click();  // default: 1 mile
    }
  ")

bb <- st_bbox(st_buffer(inst_sf, max(buffer_miles) * ft_per_mi)) |>
  st_as_sfc() |> st_transform(4326) |> st_bbox()
m <- fitBounds(m, bb[["xmin"]], bb[["ymin"]], bb[["xmax"]], bb[["ymax"]])


# ----------------------------------------------------------
# 8. Save
# ----------------------------------------------------------

saveRDS(m, out_path)

st_write(
  bind_rows(buffers) |> st_transform(4326),
  here("data", "processed", "institution_buffer_counts.geojson"),
  delete_dsn = TRUE, quiet = TRUE
)

message("Saved map to: ", out_path)
