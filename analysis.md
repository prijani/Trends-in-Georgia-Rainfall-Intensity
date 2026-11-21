Trends in Ranfall Density: Stat Capstone Project
================
Priya Jani
2026-11-20

### Imports

``` r
library(tidyverse)
```

# Data Ingestion

``` r
# Final Hourly Precipitation

prec = readRDS("data/Final_Hourly_Precip.rds") %>% 
  select(-name) %>%
  mutate(precip = replace_na(precip, 0))
head(prec)
```

    ## # A tibble: 6 × 4
    ##   dataset station date                precip
    ##   <chr>   <chr>   <dttm>               <dbl>
    ## 1 ASOS    ABY     2001-01-01 00:00:00      0
    ## 2 ASOS    ABY     2001-01-01 01:00:00      0
    ## 3 ASOS    ABY     2001-01-01 02:00:00      0
    ## 4 ASOS    ABY     2001-01-01 03:00:00      0
    ## 5 ASOS    ABY     2001-01-01 04:00:00      0
    ## 6 ASOS    ABY     2001-01-01 05:00:00      0

``` r
# Gages Regions

gages = readRDS("data/Gages_Regions.rds") %>%
  rename(
    ecoregion_l3 = 'EPA Ecoregion Level 3',
    ecoregion = 'General Ecoregions',
    num_districts = 'GDOT Districts'
  )
head(gages)
```

    ## # A tibble: 6 × 8
    ##   dataset station station_name       latitude longitude ecoregion_l3   ecoregion
    ##   <chr>   <chr>   <chr>                 <dbl>     <dbl> <chr>          <chr>    
    ## 1 ASOS    ABY     ALBANY MUNICIPAL       31.5     -84.2 Southeastern … Coastal …
    ## 2 ASOS    AMG     ALMA/BACON CO.         31.5     -82.5 Southern Coas… Coastal …
    ## 3 ASOS    AHN     ATHENS MUNICIPAL       33.9     -83.3 Piedmont       Piedmont 
    ## 4 ASOS    PDK     ATLANTA/DEKALB         33.9     -84.3 Piedmont       Piedmont 
    ## 5 ASOS    FTY     ATLANTA/FULTON CO.     33.8     -84.5 Piedmont       Piedmont 
    ## 6 ASOS    ATL     ATLANTA INTL ARPT      33.6     -84.4 Piedmont       Piedmont 
    ## # ℹ 1 more variable: num_districts <dbl>

## Composite Key

``` r
# Column Categories

prec %>%
  select(where(is.character)) %>%
  map(unique)
```

    ## $dataset
    ## [1] "ASOS"  "NOAA"  "UGAWN"
    ## 
    ## $station
    ##  [1] "ABY"         "AGS"         "AHN"         "AMG"         "ATL"        
    ##  [6] "CSG"         "FTY"         "MCN"         "PDK"         "SAV"        
    ## [11] "VLD"         "USC00011099" "USC00012377" "USC00013043" "USC00015397"
    ## [16] "USC00090044" "USC00091619" "USC00092485" "USC00092844" "USC00093028"
    ## [21] "USC00094204" "USC00094623" "USC00094671" "USC00094941" "USC00095314"
    ## [26] "USC00096879" "USC00097605" "USC00098657" "USC00099291" "USC00381277"
    ## [31] "USC00381726" "USC00381770" "USC00384581" "115"         "123"        
    ## [36] "130"         "135"         "140"         "150"         "161"        
    ## [41] "165"         "170"         "175"         "180"         "185"        
    ## [46] "190"         "195"         "200"         "210"         "220"        
    ## [51] "225"         "230"         "240"         "250"         "255"        
    ## [56] "260"         "270"         "280"         "305"         "320"        
    ## [61] "330"         "345"         "350"         "360"         "370"        
    ## [66] "380"

``` r
cat("Dataset:", unique(gages$dataset), "\n")
```

    ## Dataset: ASOS NOAA UGAWN

``` r
cat("Number of Stations:", length(unique(gages$station)), "\n")
```

    ## Number of Stations: 66

``` r
cat("Station:\n", unique(gages$station), "\n")
```

    ## Station:
    ##  ABY AMG AHN PDK FTY ATL AGS CSG MCN SAV VLD USC00090044 USC00011099 USC00381277 USC00091619 USC00094941 USC00381726 USC00381770 USC00092485 USC00012377 USC00092844 USC00093028 USC00013043 USC00094204 USC00094623 USC00094671 USC00384581 USC00095314 USC00015397 USC00096879 USC00097605 USC00098657 USC00099291 260 345 190 150 195 161 255 350 175 165 135 370 170 250 280 115 180 270 380 360 130 185 330 140 200 320 240 123 305 225 220 230 210

# Data Cleaning

### Missingness

``` r
# Factorize
prec$dataset = factor(prec$dataset)
gages$dataset = factor(gages$dataset)
gages$ecoregion = factor(gages$ecoregion)

# Missing by Column
library(naniar)
cat("Percent N/A (Zero) in Precipitation: ", mean(prec$precip == 0))
```

    ## Percent N/A (Zero) in Precipitation:  0.9486863

``` r
miss_var_summary(prec %>% select(dataset, station, date))
```

    ## # A tibble: 3 × 3
    ##   variable n_miss pct_miss
    ##   <chr>     <int>    <num>
    ## 1 dataset       0        0
    ## 2 station       0        0
    ## 3 date          0        0

``` r
miss_var_summary(gages %>% select(dataset, station, station_name, latitude, longitude, ecoregion_l3, ecoregion, num_districts))
```

    ## # A tibble: 8 × 3
    ##   variable      n_miss pct_miss
    ##   <chr>          <int>    <num>
    ## 1 dataset            0        0
    ## 2 station            0        0
    ## 3 station_name       0        0
    ## 4 latitude           0        0
    ## 5 longitude          0        0
    ## 6 ecoregion_l3       0        0
    ## 7 ecoregion          0        0
    ## 8 num_districts      0        0

# Data Visualization

``` r
# Spatial Plot

library(ggplot2)
library(dplyr)

# State boundary coordinates for Georgia
ga_map = map_data("county") %>%
  filter(region == "georgia")

# Plot stations over state outline
ggplot() +
  geom_polygon(
    data = ga_map,
    aes(x = long, y = lat, group = group),
    fill = "gray95",
    color = "black",
    linewidth = 0.5
  ) +
  geom_point(
    data = gages,
    aes(x = longitude, y = latitude, color = dataset, shape = ecoregion),
    size = 3,
    alpha = 0.85
  ) +
  coord_quickmap() +
  theme_minimal() +
  labs(
    title = "Precipitation Gage Stations Across Georgia",
    x = "Longitude",
    y = "Latitude",
    color = "Network",
    shape = "Ecoregion"
  )
```

![](analysis_files/figure-gfm/station-map-1.png)<!-- -->

## Station Availability Tile Heatmap (1990-2025)

``` r
library(lubridate)

# Hours per station per year
qc_summary = prec %>%
  mutate(year = year(date)) %>%
  group_by(dataset, station, year) %>%
  summarise(
    total_hours = n(),
    pct_complete = (total_hours / 8760) * 100, # Approx. hours per year
    .groups = "drop"
  )

# Station Availability Tile Heatmap (1990-2025)
ggplot(qc_summary, aes(x = year, 
                       y = reorder(station, desc(dataset)), 
                       fill = pct_complete)) +
  geom_tile(color = "white", linewidth = 0.15) +
  facet_grid(dataset ~ ., scales = "free_y", space = "free_y") +
  scale_fill_viridis_c(option = "mako", direction = -1, 
                       limits = c(0, 100), name = "% Year Present") +
  scale_x_continuous(breaks = seq(1990, 2025, by = 5), 
                     expand = c(0.01, 0.01)) +
  theme_minimal(base_size = 11) +
  theme(
    axis.text.y = element_text(size = 6.5),
    strip.text = element_text(face = "bold", size = 10),
    panel.grid = element_blank(),
    plot.title = element_text(face = "bold", size = 13)) +
  labs(
    title = "Station Record Coverage & QC Filtering (1990-2025)",
    subtitle = "Not including blocks below 70% seasonal/annual completeness",
    x = "Year",
    y = "Station ID")
```

![](analysis_files/figure-gfm/qc-coverage-1.png)<!-- -->

## Active Stations Over Time by Network

``` r
# Active Stations Over Time by Network
active_stations = qc_summary %>%
  group_by(dataset, year) %>%
  summarise(n_stations = n_distinct(station), .groups = "drop")

ggplot(active_stations, aes(x = year, y = n_stations, color = dataset)) +
  geom_line(linewidth = 1.2) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = seq(1990, 2025, by = 5)) +
  theme_minimal(base_size = 12) +
  theme(plot.title = element_text(face = "bold", size = 13)) +
  labs(
    title = "Active Precipitation Stations per Year by Network",
    x = "Year",
    y = "Number of Active Stations",
    color = "Network"
  )
```

![](analysis_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->
