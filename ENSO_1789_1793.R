
# ============================================================
# Climatology III - Poster
# The El Nino of 1789-1793
# ============================================================


# 0. Preparation ---------------------------------------------

rm(list = ls())

# Load packages
library(ggplot2)
library(maps)
library(ggrepel)
library(ncdf4)

# Check working directory
getwd()

# Create folders
dir.create("data", showWarnings = FALSE)
dir.create("figures", showWarnings = FALSE)


# 1. Historical evidence -------------------------------------

# Historical observations from Grove (1998)

historical <- data.frame(
  
  location = c(
    "Southern India",
    "Madras",
    "Java",
    "New South Wales",
    "Lake Patzcuaro",
    "Montserrat",
    "St. Vincent",
    "St. Helena",
    "Ethiopian Highlands",
    "Natal / Zululand",
    "Western Europe"
  ),
  
  lon = c(
    82.2, 80.3, 110.0, 151.2, -101.6,
    -62.2, -61.2, -5.7, 38.0, 31.0, 5.0
  ),
  
  lat = c(
    17.0, 13.1, -7.5, -33.9, 19.6,
    16.7, 13.2, -15.9, 10.0, -29.0, 48.0
  ),
  
  period = c(
    "1789-1792",
    "October 1791",
    "1791",
    "1790-1794",
    "1791-1793",
    "1791-1792",
    "1791",
    "1791-1794",
    "1790-1797",
    "1789-1799",
    "1787-1788"
  ),
  
  anomaly = c(
    "Drought",
    "Extreme rainfall",
    "Drought",
    "Drought",
    "Low water level",
    "Drought",
    "Drought",
    "Drought",
    "Reduced rainfall",
    "Drought",
    "Possible precursor"
  )
)

# Load world map

world <- map_data("world")

# Create labels

historical$label <- paste(
  historical$location,
  historical$period,
  sep = "\n"
)

# Create historical evidence map

fig1 <- ggplot() +
  
  geom_polygon(
    data = world,
    aes(x = long, y = lat, group = group),
    fill = "grey90",
    colour = "grey65",
    linewidth = 0.2
  ) +
  
  geom_point(
    data = historical,
    aes(x = lon, y = lat, colour = anomaly),
    size = 3.5
  ) +
  
  geom_text_repel(
    data = historical,
    aes(x = lon, y = lat, label = label),
    size = 3.2,
    box.padding = 0.5,
    point.padding = 0.4,
    min.segment.length = 0,
    max.overlaps = Inf,
    seed = 42
  ) +
  
  scale_colour_manual(
    values = c(
      "Drought" = "#C46A28",
      "Reduced rainfall" = "#D9A441",
      "Extreme rainfall" = "#2878B5",
      "Low water level" = "#967044",
      "Possible precursor" = "#777777"
    )
  ) +
  
  coord_quickmap(
    xlim = c(-180, 180),
    ylim = c(-60, 80),
    expand = FALSE
  ) +
  
  labs(
    title = "Historical climate anomalies, 1787-1799",
    subtitle = "Documentary evidence associated with the 1789-1793 El Nino",
    colour = "Climate anomaly",
    caption = "Source: Grove (1998), Nature, 393, 318-319."
  ) +
  
  theme_void() +
  
  theme(
    legend.position = "bottom",
    plot.title = element_text(size = 16, face = "bold"),
    plot.subtitle = element_text(size = 11),
    plot.caption = element_text(size = 9),
    plot.margin = margin(15, 15, 15, 15)
  )

# Display Figure 1

print(fig1)

# Export Figure 1

ggsave(
  "figures/Figure1_Historical_evidence.pdf",
  plot = fig1,
  width = 12,
  height = 6,
  units = "in"
)

ggsave(
  "figures/Figure1_Historical_evidence.png",
  plot = fig1,
  width = 12,
  height = 6,
  units = "in",
  dpi = 300
)


# 2. ENSO reconstruction -------------------------------------

# Download ENSO reconstruction (Li et al., 2013)

if (!file.exists("data/enso-li2013.txt")) {
  
  download.file(
    url = "https://www.ncei.noaa.gov/pub/data/paleo/treering/reconstructions/enso-li2013.txt",
    destfile = "data/enso-li2013.txt",
    mode = "wb"
  )
  
}

# Import ENSO reconstruction

enso <- read.table(
  "data/enso-li2013.txt",
  header = TRUE,
  comment.char = "#",
  fileEncoding = "UTF-8-BOM"
)

# Rename columns

colnames(enso) <- c("year", "nino34")

# Check data

head(enso)
dim(enso)

# Check values during Grove's event

subset(enso, year >= 1789 & year <= 1793)


# 3. Global precipitation anomalies --------------------------

# 3.1 Load NetCDF data ---------------------------------------

nc_prec <- nc_open(
  "data/ModE-RA_ensmean_totprec_abs_1420-2009.nc"
)

# Extract precipitation data and coordinates

prec <- ncvar_get(nc_prec, "totprec")

lon <- ncvar_get(nc_prec, "longitude")
lat <- ncvar_get(nc_prec, "latitude")
time <- ncvar_get(nc_prec, "time")

nc_close(nc_prec)


# 3.2 Data preparation ---------------------------------------

# Check dimensions

dim(prec)
range(lon)
range(lat)
head(time)
tail(time)

# Convert precipitation from kg/m2/s to mm/day

prec <- prec * 86400

# Check precipitation range

range(prec, na.rm = TRUE)

# Create monthly time axis

dates <- seq.Date(
  from = as.Date("1421-01-15"),
  by = "month",
  length.out = length(time)
)

years <- as.integer(format(dates, "%Y"))
months <- as.integer(format(dates, "%m"))

# Check time axis

head(dates)
tail(dates)

length(which(years >= 1789 & years <= 1793))


# 3.3 Data quality -------------------------------------------

# Percentage of negative precipitation values
# in the full dataset

mean(prec < 0, na.rm = TRUE) * 100

# Select study period

study_idx <- which(
  years >= 1789 & years <= 1793
)

# Check precipitation range during study period

range(prec[, , study_idx], na.rm = TRUE)

# Percentage of negative precipitation values
# during study period

mean(prec[, , study_idx] < 0, na.rm = TRUE) * 100


# 3.4 Reference climatology ----------------------------------

# JJA 1750-1850, excluding 1789-1793

ref_idx <- which(
  years >= 1750 & years <= 1850 &
    !(years %in% 1789:1793) &
    months %in% c(6, 7, 8)
)

# Check reference period

length(ref_idx)

# Percentage of negative precipitation values
# in reference period

mean(prec[, , ref_idx] < 0, na.rm = TRUE) * 100

# Calculate JJA reference climatology

prec_ref <- apply(
  prec[, , ref_idx],
  c(1, 2),
  mean,
  na.rm = TRUE
)

# Check reference climatology

dim(prec_ref)
range(prec_ref, na.rm = TRUE)


# 3.5 Calculate precipitation anomalies ----------------------

# Define event years

event_years <- 1789:1793

# Create empty array

prec_anom <- array(
  NA_real_,
  dim = c(
    length(lon),
    length(lat),
    length(event_years)
  )
)

# Calculate JJA precipitation anomalies for each year

for (i in seq_along(event_years)) {
  
  event_idx <- which(
    years == event_years[i] &
      months %in% c(6, 7, 8)
  )
  
  event_mean <- apply(
    prec[, , event_idx],
    c(1, 2),
    mean,
    na.rm = TRUE
  )
  
  prec_anom[, , i] <- event_mean - prec_ref
}

# Check results

dim(prec_anom)
range(prec_anom, na.rm = TRUE)

# Calculate quantiles

quantile(
  prec_anom,
  probs = c(0, 0.01, 0.05, 0.5, 0.95, 0.99, 1),
  na.rm = TRUE
)

# Percentage of anomalies outside colour scale

mean(abs(prec_anom) > 1.5, na.rm = TRUE) * 100


# 3.6 Prepare data for plotting ------------------------------

# Convert anomaly array into dataframe

prec_df <- expand.grid(
  lon = lon,
  lat = lat,
  year = event_years
)

prec_df$anomaly <- as.vector(prec_anom)

# Check dataframe

head(prec_df)
dim(prec_df)

# Load world coastlines without internal borders

coast <- maps::map(
  "world",
  interior = FALSE,
  plot = FALSE,
  fill = FALSE
)

coast_df <- data.frame(
  lon = coast$x,
  lat = coast$y
)

# Identify separate coastline segments

coast_df$group <- cumsum(
  is.na(coast_df$lon) | is.na(coast_df$lat)
)

coast_df <- coast_df[
  complete.cases(coast_df),
]


# 3.7 Create precipitation anomaly maps ----------------------

fig3 <- ggplot() +
  
  # Precipitation anomalies
  
  geom_tile(
    data = prec_df,
    aes(x = lon, y = lat, fill = anomaly),
    width = 1.875,
    height = 1.875
  ) +
  
  # World coastlines
  
  geom_path(
    data = coast_df,
    aes(x = lon, y = lat, group = group),
    colour = "grey35",
    linewidth = 0.15
  ) +
  
  # Diverging colour scale
  
  scale_fill_gradient2(
    low = "#8C510A",
    mid = "#FFFFFF",
    high = "#01665E",
    midpoint = 0,
    limits = c(-1.5, 1.5),
    oob = scales::squish,
    breaks = seq(-1.5, 1.5, 0.5),
    labels = c(
      "<= -1.5",
      "-1",
      "-0.5",
      "0",
      "0.5",
      "1",
      ">= 1.5"
    ),
    name = "Precipitation anomaly (mm/day)"
  ) +
  
  # Two columns and three rows
  
  facet_wrap(
    ~ year,
    ncol = 2
  ) +
  
  # Map extent
  
  coord_cartesian(
    xlim = c(-180, 180),
    ylim = c(-60, 80),
    expand = FALSE
  ) +
  
  # Title, subtitle and source
  
  labs(
    title = "Global summer precipitation anomalies",
    subtitle = paste0(
      "JJA 1789-1793 relative to 1750-1850",
      " (excluding event years)"
    ),
    caption = "Source: ModE-RA ensemble mean. Own analysis."
  ) +
  
  # Colour bar
  
  guides(
    fill = guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = grid::unit(8, "cm"),
      barheight = grid::unit(0.45, "cm")
    )
  ) +
  
  # Layout
  
  theme_void() +
  
  theme(
    aspect.ratio = 140 / 360,
    
    legend.position = "inside",
    
    legend.position.inside = c(0.76, 0.16),
    
    legend.justification.inside = c(0.5, 0.5),
    
    legend.direction = "horizontal",
    
    legend.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    legend.title = element_text(
      size = 11,
      face = "bold"
    ),
    
    legend.text = element_text(size = 9),
    
    strip.text = element_text(
      size = 13,
      face = "bold",
      margin = margin(b = 4)
    ),
    
    panel.spacing = grid::unit(0.5, "cm"),
    
    plot.title.position = "plot",
    
    plot.title = element_text(
      size = 16,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 11,
      margin = margin(b = 12)
    ),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0,
      margin = margin(t = 10)
    ),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.margin = margin(15, 15, 15, 15)
  )


# 3.8 Export Figure 3 ----------------------------------------

ggsave(
  "figures/Figure3_Precipitation_anomalies.pdf",
  plot = fig3,
  width = 12,
  height = 9,
  units = "in",
  bg = "white"
)

ggsave(
  "figures/Figure3_Precipitation_anomalies.png",
  plot = fig3,
  width = 12,
  height = 9,
  units = "in",
  dpi = 200,
  bg = "white"
)


# 4. ENSO Composite Analysis ---------------------------------

# 4.1 Identify ENSO years ------------------------------------

# ENSO year selection based on Li et al. (2013)
# Assign NDJ ENSO index to the preceding summer
# Example: NDJ 1791/1792 corresponds to JJA 1791

enso_composite <- enso

enso_composite$summer_year <- enso_composite$year - 1

# Select reference period
# Exclude the historical event from the composites

enso_composite <- subset(
  enso_composite,
  summer_year >= 1750 &
    summer_year <= 1850 &
    !(summer_year %in% 1789:1793) &
    !(year %in% 1789:1793)
)

# Select El Nino-like years

elnino_years <- enso_composite$summer_year[
  enso_composite$nino34 >= 0.5
]

# Check selected years

print(elnino_years)

length(elnino_years)


# 4.2 Select precipitation data ------------------------------

# El Nino JJA months

elnino_idx <- which(
  years %in% elnino_years &
    months %in% c(6, 7, 8)
)

# Check number of selected months

length(elnino_idx)


# 4.3 Calculate ENSO composite -------------------------------

# Mean precipitation during El Nino-like years

elnino_mean <- apply(
  prec[, , elnino_idx],
  c(1, 2),
  mean,
  na.rm = TRUE
)

# Calculate anomalies relative to JJA reference climatology
# Same reference climatology as Figure 3

elnino_anom <- elnino_mean - prec_ref

# Check results

dim(elnino_anom)

range(elnino_anom, na.rm = TRUE)


# 4.4 Prepare El Nino composite data for plotting ------------

composite_df <- expand.grid(
  lon = lon,
  lat = lat
)

composite_df$anomaly <- as.vector(elnino_anom)

# Check data

head(composite_df)
dim(composite_df)


# 4.5 Create El Nino composite map ----------------------------

fig5 <- ggplot() +
  
  # Precipitation anomalies
  
  geom_tile(
    data = composite_df,
    aes(x = lon, y = lat, fill = anomaly),
    width = 1.875,
    height = 1.875
  ) +
  
  # World coastlines
  
  geom_path(
    data = coast_df,
    aes(x = lon, y = lat, group = group),
    colour = "grey35",
    linewidth = 0.15
  ) +
  
  # Same colour scale as Figure 3
  
  scale_fill_gradient2(
    low = "#8C510A",
    mid = "#FFFFFF",
    high = "#01665E",
    midpoint = 0,
    limits = c(-1.5, 1.5),
    oob = scales::squish,
    breaks = seq(-1.5, 1.5, 0.5),
    labels = c(
      "<= -1.5",
      "-1",
      "-0.5",
      "0",
      "0.5",
      "1",
      ">= 1.5"
    ),
    name = "Precipitation anomaly (mm/day)"
  ) +
  
  # Map extent
  
  coord_cartesian(
    xlim = c(-180, 180),
    ylim = c(-60, 80),
    expand = FALSE
  ) +
  
  # Title, subtitle and source
  
  labs(
    title = paste0(
      "El Nino composite (n = ",
      length(elnino_years),
      ")"
    ),
    subtitle = "JJA precipitation anomalies preceding NDJ El Nino phases, 1750-1850",
    caption = "Source: ModE-RA ensemble mean. Own analysis."
  ) +
  
  # Colour bar
  
  guides(
    fill = guide_colourbar(
      title.position = "top",
      title.hjust = 0.5,
      barwidth = grid::unit(10, "cm"),
      barheight = grid::unit(0.4, "cm")
    )
  ) +
  
  # Layout
  
  theme_void() +
  
  theme(
    aspect.ratio = 140 / 360,
    
    legend.position = "bottom",
    
    legend.title = element_text(
      size = 11,
      face = "bold"
    ),
    
    legend.text = element_text(size = 9),
    
    plot.title.position = "plot",
    
    plot.title = element_text(
      size = 16,
      face = "bold"
    ),
    
    plot.subtitle = element_text(
      size = 11,
      margin = margin(b = 12)
    ),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0
    ),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    panel.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.margin = margin(15, 15, 15, 15)
  )


# 4.6 Export Figure 5 ----------------------------------------

ggsave(
  "figures/Figure5_El_Nino_composite.pdf",
  plot = fig5,
  width = 10,
  height = 5.5,
  units = "in",
  bg = "white"
)

ggsave(
  "figures/Figure5_El_Nino_composite.png",
  plot = fig5,
  width = 10,
  height = 5.5,
  units = "in",
  dpi = 200,
  bg = "white"
)


# 5. Indian monsoon failure - JJA ----------------------------


# 5.1 Historical rainfall observations ----------------------

# Source: Grove (1998), Table 1, page 318
# Original units: inches and twelfths of an inch

historical_jja <- data.frame(
  
  year = 1789:1792,
  
  june = c(
    6,
    1 + 8/12,
    4 + 1/12,
    5
  ),
  
  july = c(
    6 + 10/12,
    4 + 9/12,
    5 + 6/12,
    6 + 4/12
  ),
  
  august = c(
    21 + 1/12,
    3 + 8/12,
    0,
    1 + 8/12
  )
)

# Note:
# The dash in August 1791 is provisionally treated
# as zero precipitation.
# The published May-November total for 1789 is
# inconsistent with the sum of the monthly values.

# Convert inches to mm

historical_jja[, 2:4] <- historical_jja[, 2:4] * 25.4

# Calculate JJA precipitation totals

historical_jja$total <- rowSums(
  historical_jja[, 2:4]
)

# Check historical monthly and seasonal totals

print(historical_jja)

# Prepare historical rainfall dataframe

rainfall_jja <- data.frame(
  year = historical_jja$year,
  observed = historical_jja$total
)


# 5.2 Extract ModE-RA data for Samulcottah ---------------------

# Coordinates of Samulcottah (Samalkot), India

site_lon_jja <- 82.17
site_lat_jja <- 17.05

# Find nearest ModE-RA grid point

lon_idx_jja <- which.min(abs(lon - site_lon_jja))
lat_idx_jja <- which.min(abs(lat - site_lat_jja))

# Check selected coordinates

lon[lon_idx_jja]
lat[lat_idx_jja]

# Extract monthly precipitation at selected grid point
# Unit: mm/day (already converted in section 3)

site_prec_jja <- prec[lon_idx_jja, lat_idx_jja, ]


# 5.3 Convert daily rates into monthly totals ----------------

month_start_jja <- as.Date(
  format(dates, "%Y-%m-01")
)

month_boundaries_jja <- seq.Date(
  from = month_start_jja[1],
  by = "month",
  length.out = length(dates) + 1
)

days_in_month_jja <- as.numeric(
  diff(month_boundaries_jja)
)

# Convert precipitation from mm/day to mm/month

site_prec_monthly_jja <- site_prec_jja * days_in_month_jja

# Create monthly precipitation dataframe

site_data_jja <- data.frame(
  year = years,
  month = months,
  precipitation = site_prec_monthly_jja
)

# Select June-August, 1789-1792

site_period_jja <- subset(
  site_data_jja,
  year >= 1789 & year <= 1792 &
    month %in% c(6, 7, 8)
)

# Check selected data

print(site_period_jja)

# Check that three months are available per year

stopifnot(
  nrow(site_period_jja) == 12,
  all(table(site_period_jja$year) == 3),
  all(is.finite(site_period_jja$precipitation))
)


# 5.4 Calculate seasonal precipitation totals ---------------

mode_totals_jja <- aggregate(
  precipitation ~ year,
  data = site_period_jja,
  FUN = sum
)

colnames(mode_totals_jja) <- c(
  "year",
  "reconstructed"
)

# Combine historical observations and reconstruction

rainfall_jja <- merge(
  rainfall_jja,
  mode_totals_jja,
  by = "year"
)

# Calculate differences between reconstruction
# and historical observations

rainfall_jja$difference <- (
  rainfall_jja$reconstructed -
    rainfall_jja$observed
)

# Compare results

print(rainfall_jja)


# 5.5 Prepare data for plotting ------------------------------

rainfall_jja_df <- data.frame(
  
  year = rep(rainfall_jja$year, 2),
  
  precipitation = c(
    rainfall_jja$observed,
    rainfall_jja$reconstructed
  ),
  
  source = rep(
    c("Historical observations", "ModE-RA reconstruction"),
    each = nrow(rainfall_jja)
  )
)

# Set legend order

rainfall_jja_df$source <- factor(
  rainfall_jja_df$source,
  levels = c(
    "Historical observations",
    "ModE-RA reconstruction"
  )
)

# Prepare bar labels

rainfall_jja_df$label <- as.character(
  round(rainfall_jja_df$precipitation)
)

# Mark historical value for 1791 as uncertain

rainfall_jja_df$label[
  rainfall_jja_df$year == 1791 &
    rainfall_jja_df$source == "Historical observations"
] <- paste0(
  rainfall_jja_df$label[
    rainfall_jja_df$year == 1791 &
      rainfall_jja_df$source == "Historical observations"
  ],
  "*"
)

# Check plotting dataframe

print(rainfall_jja_df)


# 5.6 Create Figure 4 - JJA ----------------------------------

fig4_jja <- ggplot(
  rainfall_jja_df,
  aes(
    x = factor(year),
    y = precipitation,
    fill = source
  )
) +
  
  # Grouped bars
  
  geom_col(
    position = position_dodge(width = 0.8),
    width = 0.7
  ) +
  
  # Rainfall values above bars
  
  geom_text(
    aes(label = label),
    position = position_dodge(width = 0.8),
    vjust = -0.5,
    size = 3.3
  ) +
  
  # Colours
  
  scale_fill_manual(
    values = c(
      "Historical observations" = "#C46A28",
      "ModE-RA reconstruction" = "#2878B5"
    )
  ) +
  
  # Y-axis
  
  scale_y_continuous(
    expand = expansion(mult = c(0, 0.12))
  ) +
  
  # Labels
  
  labs(
    title = "Historical and reconstructed rainfall in Samulcottah",
    subtitle = "June-August (JJA) precipitation totals, 1789-1792",
    x = "Year",
    y = "Total precipitation (mm)",
    fill = NULL,
    caption = paste0(
      "Sources: Grove (1998), Table 1; ModE-RA ensemble mean.\n",
      "* August 1791 provisionally treated as zero rainfall."
    )
  ) +
  
  # Layout
  
  theme_minimal(base_size = 12) +
  
  theme(
    legend.position = "bottom",
    
    panel.grid.minor = element_blank(),
    
    panel.grid.major.x = element_blank(),
    
    plot.title = element_text(
      size = 15,
      face = "bold"
    ),
    
    plot.subtitle = element_text(size = 11),
    
    plot.caption = element_text(
      size = 9,
      hjust = 0
    ),
    
    plot.background = element_rect(
      fill = "white",
      colour = NA
    ),
    
    plot.margin = margin(15, 15, 15, 15)
  )


# Display Figure 4 - JJA

print(fig4_jja)


# 5.7 Export Figure 4 - JJA ----------------------------------

ggsave(
  "figures/Figure4_Indian_monsoon_failure_JJA_1789-1792.pdf",
  plot = fig4_jja,
  width = 10,
  height = 5.5,
  units = "in",
  bg = "white"
)

ggsave(
  "figures/Figure4_Indian_monsoon_failure_JJA_1789-1792.png",
  plot = fig4_jja,
  width = 10,
  height = 5.5,
  units = "in",
  dpi = 300,
  bg = "white"
)