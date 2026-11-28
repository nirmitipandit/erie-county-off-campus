
#' SNAP-accepting retailers in Erie County

library(tidyverse)

#' Paths
raw_dir       <- file.path("data", "raw")
processed_dir <- file.path("data", "processed")
out_dir       <- "output"
dir.create(processed_dir, recursive = TRUE, showWarnings = FALSE)
dir.create(out_dir, showWarnings = FALSE)

#' Load and filter
snap <- read_csv(
  file.path(raw_dir, "ERIE_SNAP_Retailer_Location_data.csv"),
  col_types = cols(.default = "c")
) |>
  filter(toupper(County) == "ERIE", State == "NY")

stopifnot(nrow(snap) > 0)
cat("SNAP-accepting retailers in Erie County:", nrow(snap), "\n")

#' Summaries
by_type <- snap |>
  count(Store_Type, sort = TRUE) |>
  mutate(pct = round(100 * n / sum(n), 1))
print(by_type)

by_city <- snap |>
  count(City, sort = TRUE)
print(head(by_city, 10))

#' Retailers by store type

p <- ggplot(by_type, aes(x = reorder(Store_Type, n), y = n)) +
  geom_col(fill = "#2c7fb8") +
  geom_text(aes(label = paste0(n, " (", pct, "%)")), hjust = -0.1, size = 3.5) +
  coord_flip() +
  scale_y_continuous(expand = expansion(mult = c(0, 0.2))) +
  labs(
    title    = "SNAP-accepting retailers by type, Erie County, NY",
    subtitle = paste("Total:", nrow(snap), "retailers"),
    x        = NULL,
    y        = "Number of retailers",
    caption  = "Source: USDA SNAP Retailer Locator"
  ) +
  theme_minimal(base_size = 13)

print(p)

#' Save output
ggsave(file.path(out_dir, "snap_by_type.png"), p, width = 8, height = 5, dpi = 300)
write_csv(by_type, file.path(out_dir, "snap_by_type.csv"))
write_csv(by_city, file.path(out_dir, "snap_by_city.csv"))

#' Save plot object for Quarto
saveRDS(p, file.path(processed_dir, "snap_by_type_plot.rds"))
