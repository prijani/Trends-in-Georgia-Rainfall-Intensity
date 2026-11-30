Trends in Ranfall Density: Stat Capstone Project
================
Kyle Hong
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

![](ACSeasonality_updated_files/figure-gfm/station-map-1.png)<!-- -->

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

![](ACSeasonality_updated_files/figure-gfm/qc-coverage-1.png)<!-- -->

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

![](ACSeasonality_updated_files/figure-gfm/unnamed-chunk-8-1.png)<!-- -->

## Seasonal Metrics

``` r
library(forecast)

#Classifications
Wet = .1
Heavy = .4
Complete = .7
Coverage = .8 #station needs 80% of years

#season labels, dec goes to next years winter
add_season = function(df){
  df %>% mutate(
    month = month(date),
    season = case_when(month %in% c(12,1,2) ~ "WIN",
                       month %in% 3:5       ~ "SPRI",
                       month %in% 6:8       ~ "SUM",
                       TRUE                 ~ "FALL"),
    season = factor(season, levels = c("WIN","SPRI","SUM","FALL")),
    s_year = if_else(month == 12, year(date) + 1L, year(date)))
}
```

``` r
prec_s = prec %>% filter(year(date) >= 1990, year(date) <= 2025) %>%
  add_season() %>% mutate(day = as_date(date))

#actual hours in each season (not always 2190)
season_hours = tibble(date = seq(ymd_h("1989-12-01 00"), ymd_h("2025-11-30 23"), by = "hour")) %>%
  add_season() %>% count(s_year, season, name = "season_hours")

#hourly to daily
daily = prec_s %>% group_by(dataset,station,s_year,season,day)%>%
  summarise(
    n_hours = n(),
    daily = sum(precip),
    max_hr = max(precip),
    wet_hours = sum(precip > Wet),
    n_heavy = sum(precip > Heavy),
    .groups = "drop")

rm(prec_s)
```

``` r
#daily -> seasonal metrics
seasonal = daily %>% group_by(dataset,station,s_year,season)%>%
  summarise(
    hours_present = sum(n_hours),
    total = sum(daily),
    wet_hours = sum(wet_hours),
    n_heavy = sum(n_heavy),
    max_hr = max(max_hr),
    wet_days = sum(daily > Wet), #count how many days were wet
    .groups = "drop") %>%
  left_join(season_hours, by = c("s_year","season")) %>%
  mutate(
    completeness = hours_present / season_hours,
    SDII = if_else(wet_days > 0, total / wet_days, NA_real_), #simple daily intensity
    SHII = if_else(wet_hours > 0, total / wet_hours, NA_real_)) %>% #simple hourly intensity
  filter(completeness >= Complete, s_year >= 1990, s_year <= 2025) #drop seasons missing too much

#long format + only keep stations with enough years
met_long = seasonal %>%
  select(dataset, station, season, s_year, total, wet_days, SDII, SHII, n_heavy, max_hr) %>%
  pivot_longer(total:max_hr, names_to = "metric", values_to = "value") %>%
  filter(!is.na(value))

valid = met_long %>% count(dataset,station,season,metric, name = "n_years") %>%
  filter(n_years >= Coverage * 36)

#fill missing years with NA so the AR model sees the gap
series = met_long %>% semi_join(valid, by = c("dataset","station","season","metric")) %>%
  group_by(dataset,station,season,metric) %>%
  complete(s_year = full_seq(s_year, 1)) %>%
  ungroup() %>%
  left_join(select(gages, dataset, station, ecoregion), by = c("dataset","station"))

#stations left after QC
series %>% distinct(dataset, station) %>% count(dataset, name = "kept") %>%
  left_join(count(gages, dataset, name = "total"), by = "dataset")
```

    ## # A tibble: 3 × 3
    ##   dataset  kept total
    ##   <fct>   <int> <int>
    ## 1 ASOS        6    11
    ## 2 NOAA        3    22
    ## 3 UGAWN      26    33

## Metric Distributions

``` r
obs = series %>% filter(!is.na(value))

#shape of each metric
ggplot(obs, aes(value)) +
  geom_histogram(bins = 40, fill = "gray60", color = "white") +
  facet_wrap(~ metric, scales = "free") +
  theme_bw(base_size = 11) +
  labs(title = "Distribution of Seasonal Metrics (all stations, seasons, years)",
       x = NULL, y = "Count")
```

![](ACSeasonality_updated_files/figure-gfm/unnamed-chunk-11-1.png)<!-- -->

``` r
#summary + skew (skew > 1 = strongly right skewed)
skew = function(x) mean((x - mean(x))^3) / sd(x)^3

obs %>% group_by(metric) %>%
  summarise(n = n(),
            mean = round(mean(value), 2),
            median = round(median(value), 2),
            sd = round(sd(value), 2),
            min = round(min(value), 2),
            max = round(max(value), 2),
            skew = round(skew(value), 2))
```

    ## # A tibble: 6 × 8
    ##   metric       n  mean median    sd   min   max  skew
    ##   <chr>    <int> <dbl>  <dbl> <dbl> <dbl> <dbl> <dbl>
    ## 1 SDII      4245  0.69   0.66  0.21  0.27  2.99  2.06
    ## 2 SHII      4245  0.41   0.39  0.09  0.25  1.48  2.45
    ## 3 max_hr    4245  0.99   0.89  0.49  0.19  4.67  1.57
    ## 4 n_heavy   4245  5.46   5     3.94  0    31     1.15
    ## 5 total     4245 12.3   11.7   5.07  1.21 41.8   0.77
    ## 6 wet_days  4245 17.9   18     5.87  3    41     0.33

``` r
#biggest hourly storms on record (outlier check)
obs %>% filter(metric == "max_hr") %>%
  arrange(desc(value)) %>%
  select(dataset, station, ecoregion, season, s_year, max_hr = value) %>%
  head(10)
```

    ## # A tibble: 10 × 6
    ##    dataset station ecoregion     season s_year max_hr
    ##    <fct>   <chr>   <fct>         <fct>   <dbl>  <dbl>
    ##  1 ASOS    AGS     Coastal Plain SUM      2022   4.67
    ##  2 ASOS    CSG     Piedmont      SUM      2013   4.51
    ##  3 UGAWN   140     Coastal Plain SUM      1994   4.40
    ##  4 UGAWN   135     Coastal Plain SUM      2013   3.9 
    ##  5 ASOS    SAV     Coastal Plain SUM      2014   3.69
    ##  6 ASOS    SAV     Coastal Plain SPRI     2017   3.64
    ##  7 ASOS    MCN     Coastal Plain FALL     2009   3.59
    ##  8 ASOS    ATL     Piedmont      SUM      2005   3.58
    ##  9 UGAWN   330     Piedmont      FALL     2011   3.56
    ## 10 UGAWN   240     Coastal Plain SUM      1999   3.50

## Seasonality

``` r
#Kruskal-Wallis, p < 0.05 = metric depends on season
season_test = obs %>% group_by(ecoregion, metric) %>%
  summarise(p = kruskal.test(value ~ season)$p.value, .groups = "drop") %>%
  mutate(seasonal = p < 0.05)

season_test %>% count(seasonal)
```

    ## # A tibble: 1 × 2
    ##   seasonal     n
    ##   <lgl>    <int>
    ## 1 TRUE        18

``` r
season_test
```

    ## # A tibble: 18 × 4
    ##    ecoregion     metric           p seasonal
    ##    <fct>         <chr>        <dbl> <lgl>   
    ##  1 Coastal Plain SDII     2.05e-  5 TRUE    
    ##  2 Coastal Plain SHII     4.51e- 73 TRUE    
    ##  3 Coastal Plain max_hr   1.35e- 90 TRUE    
    ##  4 Coastal Plain n_heavy  4.23e- 93 TRUE    
    ##  5 Coastal Plain total    1.50e- 53 TRUE    
    ##  6 Coastal Plain wet_days 6.65e-125 TRUE    
    ##  7 Mountains     SDII     1.31e-  9 TRUE    
    ##  8 Mountains     SHII     5.72e- 12 TRUE    
    ##  9 Mountains     max_hr   2.71e- 24 TRUE    
    ## 10 Mountains     n_heavy  4.62e- 19 TRUE    
    ## 11 Mountains     total    1.78e-  6 TRUE    
    ## 12 Mountains     wet_days 3.85e- 19 TRUE    
    ## 13 Piedmont      SDII     1.49e- 24 TRUE    
    ## 14 Piedmont      SHII     4.00e- 76 TRUE    
    ## 15 Piedmont      max_hr   7.13e-102 TRUE    
    ## 16 Piedmont      n_heavy  1.67e-107 TRUE    
    ## 17 Piedmont      total    2.69e- 32 TRUE    
    ## 18 Piedmont      wet_days 3.74e-115 TRUE

``` r
ggplot(obs, aes(season, value, fill = ecoregion)) +
  geom_boxplot(outlier.size = 0.4) +
  facet_wrap(~ metric, scales = "free_y") +
  theme_bw(base_size = 11) +
  labs(title = "Seasonal Metrics by Season and Region", x = NULL, y = NULL)
```

![](ACSeasonality_updated_files/figure-gfm/unnamed-chunk-14-1.png)<!-- -->

## Autocorrelation

``` r
#detrend each station series, then check the residuals
ac_test = function(year, y){
  r = resid(lm(y ~ year, na.action = na.exclude))
  n = sum(!is.na(r))
  lag1 = acf(r, lag.max = 1, plot = FALSE, na.action = na.pass)$acf[2]
  tibble(n_years = n,
         lag1 = lag1,
         lag1_sig = abs(lag1) > 1.96/sqrt(n),
         lb_p = Box.test(na.omit(r), lag = 5, type = "Ljung-Box")$p.value)
}

acf_check = series %>% group_by(dataset,station,season,metric) %>%
  summarise(ac_test(s_year, value), .groups = "drop") %>%
  mutate(lb_sig = lb_p < 0.05)

#% flagged (about 5% would be flagged by chance)
acf_check %>% group_by(metric, season) %>%
  summarise(n = n(),
            pct_lag1 = round(100*mean(lag1_sig), 1),
            pct_lb = round(100*mean(lb_sig), 1),
            med_lag1 = round(median(lag1), 2),
            .groups = "drop")
```

    ## # A tibble: 24 × 6
    ##    metric season     n pct_lag1 pct_lb med_lag1
    ##    <chr>  <fct>  <int>    <dbl>  <dbl>    <dbl>
    ##  1 SDII   WIN       30     10     13.3    -0.11
    ##  2 SDII   SPRI      33      9.1    9.1    -0.14
    ##  3 SDII   SUM       35      2.9    5.7    -0.08
    ##  4 SDII   FALL      33      0      0      -0.07
    ##  5 SHII   WIN       30      3.3    3.3    -0.02
    ##  6 SHII   SPRI      33      3      6.1    -0.01
    ##  7 SHII   SUM       35      2.9    0      -0.05
    ##  8 SHII   FALL      33      6.1    0      -0.14
    ##  9 max_hr WIN       30      6.7    6.7    -0.04
    ## 10 max_hr SPRI      33      0      6.1    -0.02
    ## # ℹ 14 more rows

``` r
bound = 1.96/sqrt(median(acf_check$n_years))

ggplot(acf_check, aes(lag1)) +
  geom_histogram(bins = 30, fill = "gray60", color = "white") +
  geom_vline(xintercept = c(-bound, bound), linetype = "dashed", color = "red") +
  facet_wrap(~ metric) +
  theme_bw(base_size = 11) +
  labs(title = "Lag-1 Autocorrelation of Detrended Residuals",
       subtitle = "Dashed = 95% bounds", x = "Lag-1 autocorrelation", y = "Series")
```

![](ACSeasonality_updated_files/figure-gfm/unnamed-chunk-16-1.png)<!-- -->

## Preliminary Trends

``` r
#lm if no autocorrelation, AR(1) errors if there is
fit_trend = function(year, y){
  year_c = year - mean(year)
  lm_fit = lm(y ~ year_c, na.action = na.exclude)
  co = summary(lm_fit)$coefficients["year_c", ]
  slope = co[["Estimate"]]; se = co[["Std. Error"]]; p = co[["Pr(>|t|)"]]
  model = "lm"

  ac = ac_test(year, y)
  if (ac$lag1_sig | ac$lb_p < 0.05){
    ar_fit = tryCatch(arima(y, order = c(1,0,0), xreg = cbind(year_c), method = "ML"),
                      error = function(e) NULL)
    if (!is.null(ar_fit) && abs(coef(ar_fit)[["ar1"]]) < .95){
      slope = coef(ar_fit)[["year_c"]]
      se = max(sqrt(ar_fit$var.coef["year_c","year_c"]), se) #dont let AR shrink the se
      p = 2*pnorm(-abs(slope/se))
      model = "ar1"
    }
  }
  tibble(model = model, slope_decade = slope*10, p_value = p)
}
```

``` r
trends = series %>% group_by(dataset,station,ecoregion,season,metric) %>%
  summarise(fit_trend(s_year, value), .groups = "drop") %>%
  mutate(sig = p_value < 0.05,
         sig_fdr = p.adjust(p_value, "BH") < 0.05) 
trends %>% count(model)
```

    ## # A tibble: 2 × 2
    ##   model     n
    ##   <chr> <int>
    ## 1 ar1      59
    ## 2 lm      727

``` r
trends %>% summarise(pct_sig = round(100*mean(sig), 1), n_sig_fdr = sum(sig_fdr))
```

    ## # A tibble: 1 × 2
    ##   pct_sig n_sig_fdr
    ##     <dbl>     <int>
    ## 1    15.6         6

``` r
#station trends -> region summary
reg_trends = trends %>% group_by(ecoregion, season, metric) %>%
  summarise(n_stations = n(),
            med_slope = median(slope_decade),
            pct_pos = round(100*mean(slope_decade > 0), 1),
            pct_sig = round(100*mean(sig), 1),
            .groups = "drop")
```

``` r
ggplot(reg_trends, aes(season, metric, fill = pct_pos)) +
  geom_tile(color = "white") +
  geom_text(aes(label = paste0(pct_sig, "%")), size = 3) +
  facet_wrap(~ ecoregion) +
  scale_fill_gradient2(midpoint = 50, low = "#b2182b", mid = "white", high = "#2166ac",
                       limits = c(0,100), name = "% stations\nincreasing") +
  theme_minimal(base_size = 11) +
  labs(title = "Preliminary Trend Direction by Region, Season and Metric",
       subtitle = "Fill = % of stations increasing, label = % significant (p < 0.05)",
       x = NULL, y = NULL)
```

![](ACSeasonality_updated_files/figure-gfm/unnamed-chunk-18-1.png)<!-- -->
