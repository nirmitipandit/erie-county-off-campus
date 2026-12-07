#' To do: Provide an overview of Erie County students in higher education
#'
#'Install once if you don't have these packages
#' install.packages(c("tidyverse", "echarts4r", "scales", "here"))

library(tidyverse)
library(echarts4r)
library(scales)
library(here)

#' Color palette
buf_cols <- c("#fff7b2", "#fdd977", "#f7a35c", "#e8636b", "#a8326e")

#' Categorical palette: full buffer palette (yellows included), reordered for contrast
ramp    <- colorRampPalette(buf_cols)(8)
cat_pal <- ramp[c(8, 3, 6, 1, 5, 2, 7, 4)]

theme_cfg <- list(
  font_family = "sans-serif",         # set a named font if your page loads one
  text        = "#000000",
  grid        = "rgba(128,128,128,0.25)",
  graduate    = buf_cols[5],
  undergrad   = buf_cols[3],
  status_cols = c(buf_cols[4], buf_cols[3]),   # Full time (red), Part time (orange)
  cat_pal     = cat_pal
)

#' Bar graph label
label_style <- list(color = "#000000", backgroundColor = "#ffffff",
                    padding = c(2, 6), borderRadius = 3)

#' Rosetype chart label
rm_label_style <- list(color = "#000000")

#' Treemap labels
tm_label_style <- list(color = "#ffffff")

#' Read .csv, extract data

file_path <- here("data", "raw", "ERIE_Students_Overview.csv")
stopifnot("CSV not found. Expected data/raw/ERIE_Students_Overview.csv in the project root." =
            file.exists(file_path))

raw <- read.csv(file_path, header = FALSE, stringsAsFactors = FALSE,
                colClasses = "character", fill = TRUE)
num <- function(x) as.numeric(gsub(",", "", x))

parse_block <- function(cols, level) {
  b <- raw[-(1:2), cols]
  names(b) <- c("section", "category", "full_time", "part_time", "total")
  b %>%
    mutate(section = na_if(trimws(section), ""), category = trimws(category)) %>%
    fill(section) %>%
    filter(category != "") %>%
    mutate(across(c(full_time, part_time, total), num), level = level)}

df <- bind_rows(parse_block(1:5, "Graduate"), parse_block(8:12, "Undergraduate")) %>%
  mutate(section = str_to_title(section)) %>%
  group_by(level, section) %>% mutate(pct = total / sum(total)) %>% ungroup()

totals <- bind_rows(
  raw[3, 3:5]   %>% setNames(c("full_time", "part_time", "total")) %>% mutate(level = "Graduate"),
  raw[3, 10:12] %>% setNames(c("full_time", "part_time", "total")) %>% mutate(level = "Undergraduate")) %>%
  mutate(across(c(full_time, part_time, total), num)) %>% arrange(level)

val_js <- "var v=p.value; if(Array.isArray(v)){v=(typeof v[0]==='number')?v[0]:v[1];}"

fmt_js <- function(kind = "count", tooltip = TRUE) {
  body <- switch(kind, pct = "(v*100).toFixed(1)+'%'", count = "v.toLocaleString()")
  out  <- if (tooltip) paste0("p.name+'<br/>'+p.marker+p.seriesName+': '+", body) else body
  htmlwidgets::JS(paste0("function(p){", val_js, " return ", out, ";}"))}

style_base <- function(e, title, colors) {
  e %>%
    e_color(colors, background = "rgba(0,0,0,0)") %>%
    e_text_style(color = theme_cfg$text, fontFamily = theme_cfg$font_family) %>%
    e_title(title, left = "left",
            textStyle = list(color = theme_cfg$text, fontFamily = theme_cfg$font_family,
                             fontWeight = "bold", fontSize = 18)) %>%
    e_toolbox_feature(feature = "saveAsImage")}

style_echart <- function(e, title, colors, kind = "count", legend = TRUE,
                         y_pad = FALSE, y_max = NULL, y_interval = NULL, y_name = NULL) {
  e <- e %>%
    style_base(title, colors) %>%
    e_grid(left = "3%", right = "8%", top = 60, bottom = if (legend) 50 else 20,
           containLabel = TRUE) %>%
    e_tooltip(trigger = "item", formatter = fmt_js(kind)) %>%
    e_x_axis(splitLine = list(lineStyle = list(color = theme_cfg$grid)))

  y_args <- list(splitLine = list(lineStyle = list(color = theme_cfg$grid)), name = y_name)
  if (y_pad)               y_args$max      <- htmlwidgets::JS("function(v){return Math.ceil(v.max*1.15);}")
  if (!is.null(y_max))     y_args$max      <- y_max        # fixed maximum overrides y_pad
  if (!is.null(y_interval)) y_args$interval <- y_interval
  if (kind == "count")     y_args$formatter <- htmlwidgets::JS("function(v){return v.toLocaleString();}")
  e <- do.call(e_y_axis, c(list(e), y_args))

  if (legend) e %>% e_legend(bottom = 0, textStyle = list(color = theme_cfg$text))
  else e %>% e_legend(show = FALSE)}

figs <- list()

#' 1. Total students enrolled in higher education

figs$status <- totals %>%
  e_charts(level) %>%
  e_bar(full_time, name = "Full time", stack = "s", barWidth = "45%",
        label = c(list(show = TRUE, position = "inside",
                       formatter = fmt_js("count", tooltip = FALSE)), label_style)) %>%
  e_bar(part_time, name = "Part time", stack = "s", barWidth = "45%",
        label = c(list(show = TRUE, position = "inside",
                       formatter = fmt_js("count", tooltip = FALSE)), label_style)) %>%
  # invisible line at the top of each stack, used only to print the total
  e_line(total, name = "Total", legend = FALSE, symbol = "none",
         lineStyle = list(opacity = 0), itemStyle = list(opacity = 0),
         label = c(list(show = TRUE, position = "top", fontWeight = "bold",
                        formatter = htmlwidgets::JS(
                          "function(p){var v=p.value;
                          if(Array.isArray(v)){v=v[1];} return 'Total: '+v.toLocaleString();}")),
                   label_style)) %>%
  style_echart("Total number of students", theme_cfg$status_cols,
               y_max = 60000, y_interval = 10000)

#' 2. Race & Ethnicity of all students

excluded <- c("U.S. Nonresident", "Unknown race and ethnicity")

race_df <- df %>% filter(section == "Race And Ethnicity", !category %in% excluded)
race_ord <- race_df %>% group_by(category) %>% summarise(t = sum(total), .groups = "drop") %>%
  arrange(desc(t)) %>% pull(category)            # same order and colors in both charts
race_df <- race_df %>%
  mutate(category = factor(category, race_ord)) %>%
  arrange(level, category) %>% mutate(category = as.character(category))
race_cols <- theme_cfg$cat_pal[seq_along(race_ord)]

rose_plot <- function(lvl) {
  d <- race_df %>% filter(level == lvl)
  d %>%
    e_charts(category) %>%
    e_pie(total, name = lvl, roseType = "radius", radius = c("12%", "65%"),
          itemStyle = list(borderColor = "rgba(255,255,255,0.8)", borderWidth = 1.5,
                           borderRadius = 4),
          label = c(list(formatter = htmlwidgets::JS(
            "function(p){return p.percent>=3 ? p.percent.toFixed(1)+'%' : '';}")),
            rm_label_style)) %>%
    style_base(paste(lvl, "students"), race_cols) %>%
    e_tooltip(trigger = "item", formatter = htmlwidgets::JS(
      "function(p){return p.name+'<br/>'+p.marker+' '+p.value.toLocaleString()+' ('+p.percent+'%)';}")) %>%
    e_legend(bottom = 0, textStyle = list(color = theme_cfg$text))}

figs$rose_grad <- rose_plot("Graduate")
figs$rose_ug   <- rose_plot("Undergraduate")

#' 3. Gender distribution

gender_ord  <- c("Female", "Male", "Other")
gender_cols <- c(Female = buf_cols[5],    # "#a8326e" magenta
                 Male   = buf_cols[3],    # "#f7a35c" orange
                 Other  = buf_cols[4])    # "#e8636b" red

gender_tm <- df %>%
  filter(section == "Gender") %>%
  mutate(group = if_else(category %in% c("Female", "Male"), category, "Other")) %>%
  group_by(group) %>%
  summarise(value = sum(total),
            grad  = sum(total[level == "Graduate"]),
            ug    = sum(total[level == "Undergraduate"]),
            note  = if_else(first(group) == "Other",
                            paste0("Non Binary: ", comma(sum(total[category == "Non Binary"])),
                                   "<br/>Not Provided: ",
                                   comma(sum(total[category == "Not Provided"]))),
                            ""),
            .groups = "drop") %>%
  mutate(group = factor(group, gender_ord)) %>%
  arrange(group) %>%
  mutate(pct  = value / sum(value),
         name = as.character(group),
         itemStyle = tibble(color = unname(gender_cols[name]))) %>%
  select(name, value, pct, grad, ug, note, itemStyle)

figs$gender_tree <- gender_tm %>%
  e_charts() %>%
  e_treemap(
    roam = FALSE, nodeClick = FALSE, breadcrumb = list(show = FALSE),
    label = c(list(show = TRUE, fontSize = 14, fontWeight = "bold", formatter = htmlwidgets::JS(
      "function(p){var d=p.data||{}; var pc=(d.pct!=null)?' ('+(d.pct*100).toFixed(1)+'%)':''; return p.name+'\\n'+p.value.toLocaleString()+pc;}")),
      tm_label_style),
    levels = list(
      list(
        color          = unname(gender_cols),   # Female, Male, Other, in data order
        colorMappingBy = "index",
        itemStyle      = list(borderColor = "rgba(255,255,255,0.8)",
                              borderWidth = 1, gapWidth = 3)
      )
    )
  ) %>%
  style_base("Gender distribution across graduate and undergraduate students", unname(gender_cols)) %>%
  e_tooltip(trigger = "item", formatter = htmlwidgets::JS(
    "function(p){var d=p.data||{}; return p.name+'<br/>'+p.marker+' '+p.value.toLocaleString()+' ('+(d.pct*100).toFixed(1)+'%)'+'<br/>Graduate: '+d.grad.toLocaleString()+'<br/>Undergraduate: '+d.ug.toLocaleString()+(d.note?'<br/>'+d.note:'');}"))
