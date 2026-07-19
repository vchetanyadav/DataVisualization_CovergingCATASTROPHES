# =============================================================================
# RMIT 050646 - Assignment 3 - Storytelling with Open Data
# Story: "When three slow disasters converged: the making of Australia's
#         worst marine kill"
# Datasets: SA Gov water testing, iNaturalist mortality,
#           River Murray flow (BOM), NOAA OISST anomaly
# =============================================================================

# 0. PACKAGES ------------------------------------------------------------------
library(arcgislayers)
library(dplyr)
library(lubridate)
library(sf)
library(plotly)
library(leaflet)
library(leaflet.extras)
library(scales)
library(readr)
library(tidyr)
library(forcats)
library(htmlwidgets)
# library(rerddap)   # commented out - using cached SST data instead

dir.create("data", showWarnings = FALSE)

# 1. SA GOV WATER TESTING ------------------------------------------------------
water_layer <- arc_open(
  "https://services6.arcgis.com/WS2XycMNFieWAsfS/arcgis/rest/services/HarmfulAlgalBloom_MonitoringSites/FeatureServer/0"
)
water_sites <- arc_select(water_layer, where = "1=1")

sample_layer <- arc_open(
  "https://services6.arcgis.com/WS2XycMNFieWAsfS/arcgis/rest/services/HarmfulAlgalBloom_MonitoringSites/FeatureServer/1"
)
samples <- arc_select(sample_layer, where = "1=1")

sites_clean <- water_sites %>%
  st_drop_geometry() %>%
  select(SiteNumber, SiteName, Region, Latitude, Longitude) %>%
  rename(Site_Number = SiteNumber)

samples_geo <- samples %>% left_join(sites_clean, by = "Site_Number")

karenia <- samples_geo %>%
  filter(grepl("Karenia", Result_Name, ignore.case = TRUE)) %>%
  mutate(
    species_raw   = trimws(Result_Name),
    species_group = case_when(
      grepl("mikimotoi",   species_raw, ignore.case = TRUE) ~ "K. mikimotoi",
      grepl("longicanalis",species_raw, ignore.case = TRUE) ~ "K. longicanalis",
      grepl("brevis$|brevis ", species_raw, ignore.case = TRUE) ~ "K. brevis",
      grepl("brevisulcata",species_raw, ignore.case = TRUE) ~ "K. brevisulcata",
      grepl("papilionacea",species_raw, ignore.case = TRUE) ~ "K. papilionacea",
      grepl("sp\\.|spp\\.",species_raw, ignore.case = TRUE) ~ "Karenia sp. (unidentified)",
      TRUE ~ species_raw
    ),
    date    = as.Date(Date_Sample_Collected),
    month   = as.Date(floor_date(date, "month")),
    week    = as.Date(floor_date(date, "week")),
    cells_L = as.numeric(Result_Value_Numeric),
    region_clean = case_when(
      grepl("metropolitan|metro|ad hoc - metro",
            Region, ignore.case = TRUE)             ~ "Adelaide Metro",
      grepl("Yorke",    Region, ignore.case = TRUE) ~ "Yorke Peninsula",
      grepl("Fleurieu", Region, ignore.case = TRUE) ~ "Fleurieu Peninsula",
      grepl("Kangaroo|\\bKI\\b",
            Region, ignore.case = TRUE)             ~ "Kangaroo Island",
      grepl("Eyre",     Region, ignore.case = TRUE) ~ "Eyre Peninsula",
      grepl("Coorong|South East|south east",
            Region, ignore.case = TRUE)             ~ "Coorong & South East",
      grepl("offshore", Region, ignore.case = TRUE) ~ "Offshore",
      TRUE ~ coalesce(Region, "Unknown")
    )
  ) %>%
  filter(!is.na(cells_L), cells_L > 0)

karenia_weekly <- karenia %>%
  group_by(week, region_clean) %>%
  summarise(
    peak_cells_L     = max(cells_L,    na.rm = TRUE),
    median_cells_L   = median(cells_L, na.rm = TRUE),
    n_sites_active   = n_distinct(Site_Number),
    dominant_species = species_group[which.max(cells_L)],
    .groups = "drop"
  ) %>%
  filter(!is.na(region_clean), region_clean != "Unknown") %>%
  mutate(week = as.Date(week))

saveRDS(karenia,        "data/karenia_all.rds")
saveRDS(karenia_weekly, "data/karenia_weekly.rds")

# 2. iNATURALIST MORTALITY -----------------------------------------------------
inat_raw <- read.csv("observations-745011.csv", stringsAsFactors = FALSE)

inat_clean <- inat_raw %>%
  mutate(
    date  = as.Date(observed_on),
    month = as.Date(floor_date(date, "month")),
    week  = as.Date(floor_date(date, "week")),
    lat   = as.numeric(latitude),
    lon   = as.numeric(longitude),
    taxon_group = case_when(
      taxon_class_name == "Actinopterygii"                    ~ "Bony fish",
      taxon_class_name == "Chondrichthyes"                    ~ "Sharks & rays",
      taxon_class_name %in% c("Malacostraca","Maxillopoda")   ~ "Crustaceans",
      taxon_class_name == "Gastropoda"                        ~ "Snails & slugs",
      taxon_class_name == "Bivalvia"                          ~ "Bivalves",
      taxon_class_name == "Cephalopoda"                       ~ "Octopus & squid",
      taxon_class_name == "Echinoidea"                        ~ "Sea urchins",
      taxon_class_name %in% c("Asteroidea","Holothuroidea",
                              "Ophiuroidea")                  ~ "Echinoderms",
      taxon_class_name == "Aves"                              ~ "Seabirds",
      taxon_class_name == "Mammalia"                          ~ "Marine mammals",
      !is.na(taxon_class_name)                                ~ "Other invertebrates",
      TRUE                                                    ~ "Unknown"
    )
  ) %>%
  filter(!is.na(lat), !is.na(lon), !is.na(date))

inat_monthly <- inat_clean %>%
  count(month, taxon_group) %>%
  filter(!is.na(month)) %>%
  mutate(month = as.Date(month))

saveRDS(inat_clean,   "data/inat_clean.rds")
saveRDS(inat_monthly, "data/inat_monthly.rds")

# 3. RIVER MURRAY FLOW ---------------------------------------------------------
murray_raw <- read_csv("murray_flow.csv",
                       skip = 10,
                       col_names = c("datetime","flow_MLday","quality_code"),
                       show_col_types = FALSE)

murray_monthly <- murray_raw %>%
  mutate(
    date  = as.Date(datetime),
    month = as.Date(floor_date(date, "month")),
    flow_MLday = as.numeric(flow_MLday)
  ) %>%
  filter(!is.na(flow_MLday)) %>%
  group_by(month) %>%
  summarise(
    mean_flow_MLday = mean(flow_MLday, na.rm = TRUE),
    max_flow_MLday  = max(flow_MLday,  na.rm = TRUE),
    .groups = "drop"
  )

saveRDS(murray_monthly, "data/murray_monthly.rds")

# 4. SST ANOMALY ---------------------------------------------------------------
# NOAA ERDDAP server was unresponsive during the final build. The SST anomaly
# series was downloaded earlier in development and cached locally as an .rds
# file. The original fetching code is preserved below as a comment for
# reproducibility - simply uncomment the rerddap block and remove the
# readRDS line to re-fetch from NOAA when their server is available.
#
# library(rerddap)
# sst_info <- info("ncdcOisst21Agg_LonPM180",
#                  url = "https://coastwatch.pfeg.noaa.gov/erddap/")
# sst_raw <- griddap(
#   sst_info,
#   time      = c("2020-01-01", "2026-05-01"),
#   latitude  = c(-38, -32),
#   longitude = c(133, 141),
#   fields    = "sst"
# )
# sst_df <- sst_raw$data %>%
#   as_tibble() %>%
#   mutate(date = as.Date(time),
#          month = as.Date(floor_date(date, "month"))) %>%
#   filter(!is.na(sst))
# sst_monthly <- sst_df %>%
#   group_by(month) %>%
#   summarise(mean_sst = mean(sst, na.rm = TRUE),
#             max_sst  = max(sst,  na.rm = TRUE),
#             .groups  = "drop")
# baseline <- sst_monthly %>%
#   filter(year(month) %in% 2020:2023) %>%
#   mutate(cal_month = month(month)) %>%
#   group_by(cal_month) %>%
#   summarise(baseline_sst = mean(mean_sst, na.rm = TRUE), .groups = "drop")
# sst_anomaly <- sst_monthly %>%
#   mutate(cal_month = month(month)) %>%
#   left_join(baseline, by = "cal_month") %>%
#   mutate(sst_anomaly_C = mean_sst - baseline_sst,
#          month = as.Date(month))
# saveRDS(sst_anomaly, "data/sst_anomaly.rds")

# Load cached SST anomaly data
sst_anomaly <- readRDS("data/sst_anomaly.rds")

# 5. PALETTES ------------------------------------------------------------------
region_order <- c("Adelaide Metro", "Yorke Peninsula",
                  "Fleurieu Peninsula", "Kangaroo Island",
                  "Eyre Peninsula", "Coorong & South East",
                  "Offshore")

region_colours <- c(
  "Adelaide Metro"       = "#E3000F",
  "Yorke Peninsula"      = "#F4A21B",
  "Fleurieu Peninsula"   = "#0B6E4F",
  "Kangaroo Island"      = "#1B4F72",
  "Eyre Peninsula"       = "#7D3C98",
  "Coorong & South East" = "#2E86C1",
  "Offshore"             = "#839192"
)

taxon_order <- c("Bony fish", "Echinoderms", "Sea urchins", "Crustaceans",
                 "Snails & slugs", "Bivalves", "Octopus & squid",
                 "Sharks & rays", "Seabirds", "Marine mammals",
                 "Other invertebrates", "Unknown")

taxon_colours <- c(
  "Bony fish"           = "#E3000F",
  "Echinoderms"         = "#F4A21B",
  "Sea urchins"         = "#8E44AD",
  "Crustaceans"         = "#0B6E4F",
  "Snails & slugs"      = "#1B4F72",
  "Bivalves"            = "#7D3C98",
  "Octopus & squid"     = "#2E86C1",
  "Sharks & rays"       = "#E67E22",
  "Seabirds"            = "#1ABC9C",
  "Marine mammals"      = "#2C3E50",
  "Other invertebrates" = "#95A5A6",
  "Unknown"             = "#D5D8DC"
)

# 6. CHART 1 -------------------------------------------------------------------
chart1_data <- karenia_weekly %>%
  filter(region_clean %in% region_order) %>%
  mutate(
    region_clean = factor(region_clean, levels = region_order),
    hover_text = paste0(
      "<b>", region_clean, "</b><br>",
      "Week of: ", format(week, "%d %b %Y"), "<br>",
      "Peak: ", comma(peak_cells_L), " cells/L<br>",
      "Active sites: ", n_sites_active, "<br>",
      "Dominant species: ", dominant_species
    )
  )

p1 <- plot_ly(width = 600, height = 430) %>%
  add_segments(
    x = min(chart1_data$week), xend = max(chart1_data$week),
    y = 100000, yend = 100000,
    line = list(color = "#E3000F", width = 1, dash = "dot"),
    name = "Danger threshold (100k cells/L)",
    showlegend = TRUE, hoverinfo = "none"
  )

for (reg in region_order) {
  d <- chart1_data %>% filter(region_clean == reg)
  if (nrow(d) == 0) next
  p1 <- p1 %>% add_trace(
    data = d, x = ~week, y = ~peak_cells_L,
    type = "scatter", mode = "lines+markers", name = reg,
    line   = list(color = region_colours[[reg]], width = 2),
    marker = list(color = region_colours[[reg]], size = 5),
    text = ~hover_text, hoverinfo = "text", connectgaps = FALSE
  )
}

p1 <- p1 %>%
  add_annotations(
    x = as.Date("2025-09-07"), y = 23000000,
    text = "<b>Peak: 23M cells/L</b><br>Adelaide Metro, Sep 2025",
    showarrow = TRUE, arrowhead = 2,
    arrowcolor = "#E3000F", arrowwidth = 1.5,
    ax = 70, ay = -50,
    font = list(size = 11, color = "#E3000F"),
    bgcolor = "white", bordercolor = "#E3000F", borderwidth = 1
  ) %>%
  layout(
    title = list(
      text = paste0("<b>The bloom that swallowed a coastline</b><br>",
                    "<sup>Weekly peak Karenia cell counts by SA region, ",
                    "March 2025 to June 2026</sup>"),
      font = list(size = 15, family = "Georgia, serif"), x = 0),
    xaxis = list(title = "", showgrid = FALSE, type = "date",
                 tickformat = "%b %Y", tickangle = -30, dtick = "M2"),
    yaxis = list(title = "Peak Karenia (cells per litre)",
                 showgrid = TRUE, gridcolor = "#f0f0f0",
                 tickformat = ",.0f", rangemode = "tozero"),
    legend = list(orientation = "h", x = 0, y = -0.28,
                  font = list(size = 10)),
    hovermode = "closest",
    plot_bgcolor = "white", paper_bgcolor = "white",
    margin = list(l = 70, r = 20, t = 80, b = 90),
    font = list(family = "Source Sans Pro, Arial, sans-serif", size = 12)
  ) %>%
  config(displaylogo = FALSE,
         modeBarButtonsToRemove = c("zoom2d","pan2d","select2d","lasso2d",
                                    "zoomIn2d","zoomOut2d","autoScale2d",
                                    "hoverClosestCartesian",
                                    "hoverCompareCartesian"))

p1

# 7. CHART 2 -------------------------------------------------------------------
chart2_data <- inat_monthly %>%
  filter(taxon_group %in% taxon_order,
         month >= as.Date("2025-03-01"),
         month <= as.Date("2026-06-01")) %>%
  mutate(taxon_group = factor(taxon_group, levels = taxon_order),
         hover_text  = paste0("<b>", taxon_group, "</b><br>",
                              format(month, "%B %Y"), "<br>",
                              comma(n), " observations"))

p2 <- plot_ly(width = 600, height = 450)
for (tg in taxon_order) {
  d <- chart2_data %>% filter(taxon_group == tg)
  if (nrow(d) == 0) next
  p2 <- p2 %>% add_trace(
    data = d, x = ~month, y = ~n,
    type = "scatter", mode = "none", stackgroup = "one",
    name = tg, fillcolor = taxon_colours[[tg]],
    text = ~hover_text, hoverinfo = "text"
  )
}

p2 <- p2 %>%
  add_annotations(
    x = as.Date("2025-10-15"),
    y = 21000,
    text = "<b>Peak mortality</b><br>Oct-Nov 2025:<br>9,400 kg/week<br>removed from beaches",
    showarrow = TRUE, arrowhead = 2,
    arrowcolor = "#E3000F",
    ax = 120, ay = -100,
    font = list(size = 10, color = "#333333"),
    bgcolor = "white", bordercolor = "#cccccc", borderwidth = 1
  ) %>%
  layout(
    title = list(
      text = paste0("<b>430 species. 117,000 observations. One bloom.</b><br>",
                    "<sup>Monthly citizen-science mortality records by ",
                    "taxonomic group, March 2025 to June 2026</sup>"),
      font = list(size = 15, family = "Georgia, serif"), x = 0),
    xaxis = list(title = "", showgrid = FALSE, type = "date",
                 tickformat = "%b %Y", tickangle = -30, dtick = "M1"),
    yaxis = list(title = "Monthly observations", showgrid = TRUE,
                 gridcolor = "#f0f0f0", tickformat = ",d"),
    legend = list(orientation = "h", x = 0, y = -0.30,
                  font = list(size = 10)),
    hovermode = "x unified",
    plot_bgcolor = "white", paper_bgcolor = "white",
    margin = list(l = 70, r = 20, t = 80, b = 100),
    font = list(family = "Source Sans Pro, Arial, sans-serif", size = 12)
  ) %>%
  config(displaylogo = FALSE,
         modeBarButtonsToRemove = c("zoom2d","pan2d","select2d","lasso2d",
                                    "zoomIn2d","zoomOut2d","autoScale2d",
                                    "hoverClosestCartesian",
                                    "hoverCompareCartesian"))

p2

# 8. CHART 3 -------------------------------------------------------------------
karenia_monthly <- karenia %>%
  group_by(month) %>%
  summarise(peak_cells_L = max(cells_L, na.rm = TRUE),
            .groups = "drop") %>%
  mutate(month = as.Date(month))

chart3_data <- tibble(
  month = seq(as.Date("2021-08-01"),
              as.Date("2026-06-01"), by = "month")
) %>%
  left_join(murray_monthly, by = "month") %>%
  left_join(sst_anomaly %>% select(month, sst_anomaly_C),
            by = "month") %>%
  left_join(karenia_monthly, by = "month") %>%
  mutate(karenia_log = ifelse(!is.na(peak_cells_L) & peak_cells_L > 0,
                              log10(peak_cells_L), NA_real_))

# Diagnostic
cat("Murray non-NA:",  sum(!is.na(chart3_data$mean_flow_MLday)), "\n")
cat("SST non-NA:",     sum(!is.na(chart3_data$sst_anomaly_C)),  "\n")
cat("Karenia non-NA:", sum(!is.na(chart3_data$karenia_log)),    "\n")

p3_flow <- plot_ly(chart3_data, x = ~month) %>%
  add_trace(
    y = ~mean_flow_MLday,
    type = "scatter", mode = "lines+markers",
    line = list(color = "#1B4F72", width = 2),
    marker = list(color = "#1B4F72", size = 4),
    name = "Murray flow", connectgaps = FALSE,
    text = ~ifelse(!is.na(mean_flow_MLday),
                   paste0(format(month, "%b %Y"), "<br>",
                          comma(round(mean_flow_MLday)), " ML/day"),
                   "No data"),
    hoverinfo = "text", showlegend = FALSE
  ) %>%
  layout(yaxis = list(title = "Flow (ML/day)",
                      showgrid = TRUE, gridcolor = "#f0f0f0"))

p3_sst <- plot_ly(chart3_data, x = ~month) %>%
  add_trace(
    y = ~sst_anomaly_C,
    type = "scatter", mode = "lines",
    line = list(color = "#E3000F", width = 2),
    name = "SST anomaly", connectgaps = FALSE,
    text = ~ifelse(!is.na(sst_anomaly_C),
                   paste0(format(month, "%b %Y"), "<br>",
                          round(sst_anomaly_C, 2), " degC vs baseline"),
                   "No data"),
    hoverinfo = "text", showlegend = FALSE
  ) %>%
  layout(yaxis = list(title = "SST anomaly (degC)",
                      showgrid = TRUE, gridcolor = "#f0f0f0",
                      zeroline = TRUE, zerolinecolor = "#cccccc"))

p3_karenia <- plot_ly(chart3_data, x = ~month) %>%
  add_trace(
    y = ~karenia_log,
    type = "scatter", mode = "lines+markers",
    line = list(color = "#7D3C98", width = 2),
    marker = list(color = "#7D3C98", size = 4),
    name = "Karenia", connectgaps = FALSE,
    text = ~ifelse(!is.na(karenia_log),
                   paste0(format(month, "%b %Y"), "<br>",
                          comma(round(peak_cells_L)), " cells/L"),
                   "No data"),
    hoverinfo = "text", showlegend = FALSE
  ) %>%
  layout(
    yaxis = list(title = "Karenia (log10 cells/L)",
                 showgrid = TRUE, gridcolor = "#f0f0f0"),
    xaxis = list(title = "",
                 tickformat = "%b %Y", tickangle = -30)
  )

p3 <- subplot(p3_flow, p3_sst, p3_karenia,
              nrows = 3, shareX = TRUE, titleY = TRUE,
              heights = c(0.33, 0.33, 0.34)) %>%
  layout(
    title = list(
      text = paste0("<b>Three triggers, one catastrophe</b><br>",
                    "<sup>River Murray flow, sea surface temperature anomaly, ",
                    "and Karenia cell counts, 2021 to 2026</sup>"),
      font = list(size = 15, family = "Georgia, serif"), x = 0),
    shapes = list(
      list(type = "rect", xref = "x", yref = "paper",
           x0 = as.Date("2025-03-01"), x1 = as.Date("2026-06-01"),
           y0 = 0, y1 = 1,
           fillcolor = "rgba(227,0,15,0.06)",
           line = list(width = 0))
    ),
    annotations = list(
      list(xref = "x", yref = "paper",
           x = as.Date("2025-09-01"), y = 1.04,
           text = "Bloom period",
           showarrow = FALSE,
           font = list(size = 9, color = "#E3000F"))
    ),
    hovermode = "x unified",
    plot_bgcolor = "white", paper_bgcolor = "white",
    margin = list(l = 80, r = 20, t = 90, b = 70),
    width = 600, height = 550,
    font = list(family = "Source Sans Pro, Arial, sans-serif", size = 12)
  ) %>%
  config(displaylogo = FALSE,
         modeBarButtonsToRemove = c("zoom2d","pan2d","select2d","lasso2d",
                                    "zoomIn2d","zoomOut2d","autoScale2d",
                                    "hoverClosestCartesian",
                                    "hoverCompareCartesian"))

p3

# 9. CHART 4 -------------------------------------------------------------------
set.seed(42)
inat_map <- inat_clean %>%
  filter(!is.na(lat), !is.na(lon), taxon_group != "Unknown") %>%
  group_by(taxon_group) %>%
  group_modify(~ if (nrow(.x) > 2000) slice_sample(.x, n = 2000) else .x) %>%
  ungroup()

unique_taxa <- unique(inat_map$taxon_group)
missing_taxa <- setdiff(unique_taxa, names(taxon_colours))
if (length(missing_taxa) > 0) {
  fallback <- setNames(rep("#95A5A6", length(missing_taxa)), missing_taxa)
  taxon_colours <- c(taxon_colours, fallback)
}

taxon_pal <- colorFactor(
  palette = unname(taxon_colours[unique_taxa]),
  domain  = unique_taxa
)

p4 <- leaflet(inat_map, width = 600, height = 480,
              options = leafletOptions(minZoom = 6, maxZoom = 14)) %>%
  addProviderTiles(providers$CartoDB.Positron) %>%
  setView(lng = 138.5, lat = -35.2, zoom = 7)

for (tg in unique_taxa) {
  d <- inat_map %>% filter(taxon_group == tg)
  if (nrow(d) == 0) next
  this_colour <- if (tg %in% names(taxon_colours))
    taxon_colours[[tg]] else "#95A5A6"
  p4 <- p4 %>% addCircleMarkers(
    data = d, lng = ~lon, lat = ~lat,
    radius = 4, color = this_colour, fillColor = this_colour,
    fillOpacity = 0.6, weight = 0.5, opacity = 0.8,
    popup = ~paste0("<b>", common_name, "</b><br>",
                    "<i>", scientific_name, "</i><br>",
                    "Date: ", format(date, "%d %b %Y"), "<br>",
                    "Location: ", place_guess),
    label = ~common_name,
    group = tg
  )
}

p4 <- p4 %>%
  addLayersControl(overlayGroups = unique_taxa,
                   options = layersControlOptions(collapsed = FALSE,
                                                  position = "bottomleft")) %>%
  addLegend(position = "topright", pal = taxon_pal,
            values = inat_map$taxon_group,
            title = "Taxonomic group", opacity = 0.8) %>%
  addScaleBar(position = "bottomright")

p4

# 10. CHART 5 ------------------------------------------------------------------
site_karenia <- karenia %>%
  group_by(Site_Number, Site_Description, region_clean,
           Latitude, Longitude) %>%
  summarise(peak_cells_L = max(cells_L, na.rm = TRUE),
            n_karenia_readings = n(),
            bloom_weeks = n_distinct(week),
            .groups = "drop") %>%
  filter(!is.na(Latitude), !is.na(Longitude))

radius_deg <- 0.045

site_mortality <- site_karenia %>%
  rowwise() %>%
  mutate(
    nearby_obs = sum(
      inat_clean$lat >= (Latitude  - radius_deg) &
        inat_clean$lat <= (Latitude  + radius_deg) &
        inat_clean$lon >= (Longitude - radius_deg) &
        inat_clean$lon <= (Longitude + radius_deg),
      na.rm = TRUE
    ),
    nearby_species = n_distinct(
      inat_clean$scientific_name[
        inat_clean$lat >= (Latitude  - radius_deg) &
          inat_clean$lat <= (Latitude  + radius_deg) &
          inat_clean$lon >= (Longitude - radius_deg) &
          inat_clean$lon <= (Longitude + radius_deg)
      ]
    )
  ) %>%
  ungroup() %>%
  filter(nearby_obs > 0, peak_cells_L > 0,
         region_clean %in% region_order)

p5 <- plot_ly(
  site_mortality,
  width = 600, height = 450,
  x = ~log10(peak_cells_L), y = ~nearby_obs,
  type = "scatter", mode = "markers",
  color = ~region_clean,
  colors = unname(region_colours[names(region_colours) %in%
                                   unique(site_mortality$region_clean)]),
  size = ~nearby_species, sizes = c(5, 40),
  marker = list(opacity = 0.7,
                line = list(color = "white", width = 0.5)),
  text = ~paste0("<b>", Site_Description, "</b><br>",
                 "Region: ", region_clean, "<br>",
                 "Peak Karenia: ", comma(round(peak_cells_L)), " cells/L<br>",
                 "Nearby mortality obs: ", comma(nearby_obs), "<br>",
                 "Species affected: ", nearby_species),
  hoverinfo = "text"
) %>%
  layout(
    title = list(
      text = paste0("<b>Where bloom intensity met biodiversity loss</b><br>",
                    "<sup>Peak Karenia concentration vs nearby mortality ",
                    "observations per monitoring site</sup>"),
      font = list(size = 15, family = "Georgia, serif"), x = 0),
    xaxis = list(title = "Peak Karenia intensity (log10 cells/L)",
                 range = c(0, 8),
                 showgrid = TRUE, gridcolor = "#f0f0f0", zeroline = FALSE),
    yaxis = list(title = "Nearby mortality observations (5km radius)",
                 showgrid = TRUE, gridcolor = "#f0f0f0", zeroline = FALSE),
    legend = list(title = list(text = "<b>Region</b>"),
                  orientation = "v",
                  x = 1.01, y = 0.9,
                  font = list(size = 10)),
    hovermode = "closest",
    plot_bgcolor = "white", paper_bgcolor = "white",
    margin = list(l = 70, r = 140, t = 90, b = 70),
    font = list(family = "Source Sans Pro, Arial, sans-serif", size = 12)
  ) %>%
  config(displaylogo = FALSE,
         modeBarButtonsToRemove = c("zoom2d","pan2d","select2d","lasso2d",
                                    "zoomIn2d","zoomOut2d","autoScale2d",
                                    "hoverClosestCartesian",
                                    "hoverCompareCartesian"))

p5
