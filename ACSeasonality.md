Seasonality/AC
================
khong
2026-11-24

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

![](ACSeasonality_files/figure-gfm/station-map-1.png)<!-- -->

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

![](ACSeasonality_files/figure-gfm/qc-coverage-1.png)<!-- -->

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

![](ACSeasonality_files/figure-gfm/unnamed-chunk-8-1.png)<!-- --> \##
Testing AC

``` r
library(forecast)
# Create new df with seasons filtered
prec_s = prec %>% filter(year(date) >= 1990, year(date) <= 2025)%>% mutate(
  month= month(date),
  season = case_when(month %in% c(12,1,2) ~ "WIN",
                    month %in% 3:5         ~ "SPRI",
                    month %in% 6:8         ~ "SUM",
                    TRUE                   ~ "FALL"),
  season = factor(season,levels = c("WIN", "SPRI","SUM","FALL")),
  s_year = if_else(month==12,year(date)+1L,year(date)),
  day = as_date(date)
)
```

``` r
#Classifications
Wet=.1
Heavy = .4
Complete = .7
```

``` r
HPS = 2190 #Hours per season 8760/4

hourly_met = prec_s %>% group_by(dataset,station,s_year,season)%>%
  summarise(
    hours_present =n(),
    total = sum(precip),
    wet_hours = sum(precip>Wet),
    n_heavy = sum(precip >Heavy),
    max_hr = max(precip),
    .groups = "drop"
    )
```

``` r
daily_met = prec_s %>%
  group_by(dataset, station, season, s_year, day) %>%
  summarise(daily = sum(precip), .groups = "drop") %>% # adding hourly rain into each day    
  group_by(dataset, station, season, s_year) %>% 
  summarise(wet_days = sum(daily > Wet), .groups = "drop") #count how many days were wet

seasonal = hourly_met %>%
  #match rows
  left_join(daily_met, by = c("dataset", "station", "season", "s_year")) %>% 
  mutate(
    completeness = hours_present / HPS, 
    SDII = if_else(wet_days  > 0, total / wet_days,  NA_real_), #Simple daily intensity
    SHII = if_else(wet_hours > 0, total / wet_hours, NA_real_) # simple hourly intensity index
  ) %>%
  #Drop seasons if missing too much data
  filter(completeness >= Complete, s_year >= 1990, s_year <= 2025)
```

``` r
met_long <- seasonal %>%
  select(dataset, station, season, s_year,
         total, wet_days, SDII, SHII, n_heavy, max_hr) %>%
  pivot_longer(total:max_hr, names_to = "metric", values_to = "value")
```

``` r
regional= function(met_long,start=1990,coverage=.8){
  n_possible = 2025-start+1
  
  valid_station=met_long%>%filter(!is.na(value))%>%
    count(dataset,station,season,metric,name="n_years")%>%
    filter(n_years >= coverage* n_possible)
  
  met_long%>%
    semi_join(valid_station,by=c("station","dataset","season","metric"))%>%
    left_join(gages,by=c("dataset","station"))%>%
    group_by(ecoregion,season,metric,s_year)%>% 
    summarise(value=mean(value,na.rm=TRUE),
              n_stations=n(),
              .groups="drop"
  )
}
```

``` r
reg_series = regional(met_long)

#Ljung-box test
acf_check = reg_series %>%
  group_by(ecoregion, season, metric) %>%
  summarise(p = Box.test(resid(lm(value ~ s_year)), lag =5,type="Ljung-Box")$p.value, .groups = "drop") %>%
  mutate(autocorrelated = p < 0.05)

acf_check %>% count(autocorrelated)
```

    ## # A tibble: 2 × 2
    ##   autocorrelated     n
    ##   <lgl>          <int>
    ## 1 FALSE             71
    ## 2 TRUE               1

``` r
acf_check %>% filter(autocorrelated)
```

    ## # A tibble: 1 × 5
    ##   ecoregion season metric      p autocorrelated
    ##   <fct>     <fct>  <chr>   <dbl> <lgl>         
    ## 1 Piedmont  FALL   max_hr 0.0346 TRUE

``` r
#lm if no autocorrelation, ARMA if there is
fit_trend= function(year, y) {
  year_c= year - mean(year)
  lm_fit= lm(y ~ year_c)
  ord= arimaorder(auto.arima(resid(lm_fit), d =0, max.p = 2, max.q =2, allowmean= FALSE))

  if (ord[["p"]] == 0 & ord[["q"]] == 0) {
    slope= coef(lm_fit)[["year_c"]]
    ci= confint(lm_fit)["year_c", ]
    model = "lm"
  } else {
    ar_fit = arima(y, order = c(ord[["p"]], 0, ord[["q"]]), xreg = year_c)
    slope= coef(ar_fit)[["year_c"]]
    ci = slope + c(-1.96, 1.96) * sqrt(ar_fit$var.coef["year_c", "year_c"])
    model= "arma"
  }
  tibble(model= model, slope_decade = slope * 10,
         lo= ci[1] * 10, hi = ci[2] * 10,
         significant= ci[1] > 0 | ci[2] < 0)
}

reg_trends= reg_series %>%
  group_by(ecoregion, season, metric) %>%
  summarise(fit_trend(s_year, value), .groups = "drop")

reg_trends %>% filter(significant)
```

    ## # A tibble: 24 × 8
    ##    ecoregion     season metric  model slope_decade      lo     hi significant
    ##    <fct>         <fct>  <chr>   <chr>        <dbl>   <dbl>  <dbl> <lgl>      
    ##  1 Coastal Plain WIN    max_hr  arma        0.0664 0.00552 0.127  TRUE       
    ##  2 Coastal Plain WIN    n_heavy lm          0.708  0.0857  1.33   TRUE       
    ##  3 Coastal Plain SPRI   SDII    arma        0.0314 0.0136  0.0493 TRUE       
    ##  4 Coastal Plain SPRI   max_hr  lm          0.102  0.0341  0.169  TRUE       
    ##  5 Coastal Plain SPRI   n_heavy lm          0.820  0.0261  1.61   TRUE       
    ##  6 Coastal Plain SPRI   total   arma        1.02   0.309   1.73   TRUE       
    ##  7 Coastal Plain SUM    max_hr  lm          0.0989 0.0291  0.169  TRUE       
    ##  8 Coastal Plain SUM    total   arma        0.786  0.362   1.21   TRUE       
    ##  9 Mountains     WIN    max_hr  lm          0.0797 0.00505 0.154  TRUE       
    ## 10 Mountains     WIN    n_heavy lm          0.839  0.0778  1.60   TRUE       
    ## # ℹ 14 more rows

``` r
#Plot
reg_series %>%
  ggplot(aes(s_year, value, colour = ecoregion)) +
  geom_line(alpha = 0.6) +
  geom_smooth(method = "lm", se = FALSE) +
  facet_grid(metric ~ season, scales = "free_y") +
  theme_bw(base_size = 8)
```

![](ACSeasonality_files/figure-gfm/unnamed-chunk-15-1.png)<!-- -->

``` r
#Seasonality check

# Kruskal-Walli
# p < 0.05 = the metric depends on season
season_test= reg_series %>%
  group_by(ecoregion, metric) %>%
  summarise(p = kruskal.test(value ~ season)$p.value, .groups = "drop") %>%
  mutate(seasonal = p < 0.05)

season_test %>% count(seasonal)
```

    ## # A tibble: 2 × 2
    ##   seasonal     n
    ##   <lgl>    <int>
    ## 1 FALSE        1
    ## 2 TRUE        17

``` r
season_test
```

    ## # A tibble: 18 × 4
    ##    ecoregion     metric          p seasonal
    ##    <fct>         <chr>       <dbl> <lgl>   
    ##  1 Coastal Plain SDII     2.14e- 1 FALSE   
    ##  2 Coastal Plain SHII     9.96e-18 TRUE    
    ##  3 Coastal Plain max_hr   1.11e-17 TRUE    
    ##  4 Coastal Plain n_heavy  3.52e-13 TRUE    
    ##  5 Coastal Plain total    1.60e- 6 TRUE    
    ##  6 Coastal Plain wet_days 5.61e-14 TRUE    
    ##  7 Mountains     SDII     1.95e- 5 TRUE    
    ##  8 Mountains     SHII     2.20e- 7 TRUE    
    ##  9 Mountains     max_hr   3.93e-13 TRUE    
    ## 10 Mountains     n_heavy  1.35e- 9 TRUE    
    ## 11 Mountains     total    1.19e- 2 TRUE    
    ## 12 Mountains     wet_days 4.78e- 8 TRUE    
    ## 13 Piedmont      SDII     1.73e- 3 TRUE    
    ## 14 Piedmont      SHII     2.14e-12 TRUE    
    ## 15 Piedmont      max_hr   2.25e-16 TRUE    
    ## 16 Piedmont      n_heavy  2.27e-12 TRUE    
    ## 17 Piedmont      total    1.08e- 2 TRUE    
    ## 18 Piedmont      wet_days 3.93e- 9 TRUE

``` r
quarterl = reg_series %>% arrange(ecoregion, metric, s_year, season)

ggplot(reg_series, aes(season, value, fill = ecoregion)) +
  geom_boxplot() +
  facet_wrap(~ metric, scales = "free_y") +
  theme_bw(base_size = 12)
```

![](ACSeasonality_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->
