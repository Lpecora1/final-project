# Final draft
Leo

``` r
library(ggplot2)
library(sf)
```

    Warning: package 'sf' was built under R version 4.5.3

    Linking to GEOS 3.14.1, GDAL 3.12.1, PROJ 9.7.1; sf_use_s2() is TRUE

``` r
###bring in geographies
tracts_sf <- tigris::tracts(state = "MD", cb = TRUE) |>
    dplyr::select(tract = GEOID, county = NAMELSADCO)
```

    Retrieving data for the year 2025

``` r
BaltoCity_Tracts <- tracts_sf |>
  dplyr::filter(county == "Baltimore city")

###join acs data
acs_data_city <- justviz::acs |>
  dplyr::filter(level == "tract") |>
  dplyr::filter(county =="Baltimore city")

BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::inner_join(acs_data_city, by = c("tract" = "name"))


###distance to water data
DisToWaterData <- read.csv(
  "https://raw.githubusercontent.com/Lpecora1/final-project/main/data/BaltoCoCity_Tracts_DisToWater.csv")

DisToWaterData <- DisToWaterData |>
  dplyr::select(GEOID, Med_Dis_Wa)
  
#had to change GEOID to character in order to join using tract from BaltoCoCity_Tracts
DisToWaterData$GEOID <- as.character(DisToWaterData$GEOID)

BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::inner_join(DisToWaterData, by = c("tract" = "GEOID"))


###OSM data
#had to save because calling from OSM everytime often failed and had trouble rendering

swim_pool_city <- readRDS("data/swim_pool_city.rds")


#need to convert OSM points to single object for mapping

swim_pool_city_points_df <- swim_pool_city$osm_points|>
  dplyr::mutate(coords = sf::st_coordinates(geometry)) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(x = coords[, "X"], y = coords[, "Y"])

swim_pool_city_points <- swim_pool_city$osm_points

#need to convert OSM points to single object for mapping

swim_pool_city_points_df <- swim_pool_city$osm_points|>
  dplyr::mutate(coords = sf::st_coordinates(geometry)) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(x = coords[, "X"], y = coords[, "Y"])

swim_pool_city_points <- swim_pool_city$osm_points

#counting pools by tract
swim_pool_city_points <- swim_pool_city_points |>
  sf::st_transform(sf::st_crs(BaltoCity_Tracts))

balt_sf <- BaltoCity_Tracts |>
  sf::st_join(swim_pool_city_points, left = TRUE) |>
  sf::st_drop_geometry() |>
  dplyr::count(tract, name = "n_swim_pools")

BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::left_join(balt_sf,by="tract")|>
  tidyr::replace_na(list(n_swim_pools = 0))|>
  dplyr::mutate(has_pools = ifelse(n_swim_pools>5,"5+ pools","<5 pools"))|>
  dplyr::mutate(pools_per_1000 = (n_swim_pools / total_pop) * 1000)
# 
```

``` r
#choropleth of pool categories - general spatial pattern of pools in Balto City

#| fig-alt:Choropleth map of Baltimore showing tracts with <5 swimming pools and 5+ swimming pools. 5+ swimming pool tracts mostly in northern part of the City.   

ggplot() +
  geom_sf(
    data = BaltoCity_Tracts,
    aes(fill = has_pools),
    linewidth = 0.3,
    colour = "grey15") +
  theme_minimal() +
  theme(axis.text = element_blank(),panel.grid = element_blank(),legend.title = element_blank(),plot.title = element_text(size = 18, face = "bold"),plot.caption = element_text(hjust = 0.5,size=8)) +
  labs(fill = "Has Swimming Pools",title = "Spatial pattern of pools in Baltimore",subtitle = "Swimming pools by census tract, 2025",caption = "Pools data retrieved from OpenStreetMap (note:no distinction between public and private and some pools may be missing). 
       Tracts retrieved from U.S. Census Bureau")+
  scale_fill_manual(
  values = c("<5 pools" = "ivory","5+ pools" = "turquoise3"))
```

![](03_final_draft_files/figure-commonmark/unnamed-chunk-1-1.png)

``` r
#Map of poverty

#| fig-alt:Choropleth map in Baltimore showing poverty rates by tract. Poverty rates greatest in central western and eastern parts of city, resembling famous "butterfly" pattern. High poverty rates also in southern part of City.    

poverty_breaks2<-BaltoCity_Tracts|>
  dplyr::mutate(value_brk2 = classInt::classify_intervals(poverty, n = 3, style = "quantile"))
```

    Warning: There was 1 warning in `stopifnot()`.
    ℹ In argument: `value_brk2 = classInt::classify_intervals(poverty, n = 3, style
      = "quantile")`.
    Caused by warning in `classIntervals()`:
    ! var has missing values, omitted in finding classes

``` r
ggplot()+
  geom_sf(data = poverty_breaks2,linewidth=0.3,colour="grey15")+
  aes(fill=value_brk2)+
  scale_fill_brewer(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()+
  theme(axis.text = element_blank(),axis.ticks = element_blank(),panel.grid = element_blank())+
  scale_fill_brewer(type = "seq",palette = "PuBuGn",direction = 1,labels = c("<14%",">14% to <25%",">25%"),name = "Poverty Rate")+
  labs(title = "Spatial pattern of poverty in Baltimore",subtitle = "Poverty by census tract, 2025",caption = "Tracts and poverty data retrieved from U.S. Census Bureau")+
  theme(axis.text = element_blank(),panel.grid = element_blank(),legend.title = element_blank(),plot.title = element_text(size = 18, face = "bold"))
```

    Scale for fill is already present.
    Adding another scale for fill, which will replace the existing scale.

![](03_final_draft_files/figure-commonmark/unnamed-chunk-2-1.png)

``` r
###Scatterplots

#| fig-alt: 2 scatterplots of median distance to water body vs. poverty and pools per 1000 people vs poverty in Baltimore tracts. Tracts with >75% black population highlighted. The tracts with greatest median distance to a water body and least pools per 1000 people tend to have high povery rates and % black population.

BaltoCity_Tracts |>
  sf::st_drop_geometry() |>
  tidyr::pivot_longer(
    cols = c(pools_per_1000, Med_Dis_Wa),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot(aes(x = poverty, y = Value,color = black > 0.75)) +
  geom_point(alpha = 0.6) +
  facet_wrap(~Variable, scales = "free_y", labeller = as_labeller(c(
    pools_per_1000 = "Pools per 1000 people",
    Med_Dis_Wa = "Median distance to waterbody"))) +
  labs(
    x = "Poverty Rate",
    y = NULL,
    title = "Less access to water-based recreation in high % black tracts, Baltimore",
    subtitle = "Tracts with greater distance to waterbodies and less pools have higher rates of poverty and % black population, 2025", 
    caption = "Pools data retrieved from OpenStreetMap (note:no distinction between public and private and some pools may be missing). 
    Tracts and demographic data retrieved from U.S. Census Bureau. 
    Distance to water calculated from NLCD and Chesapeake watershed hyper-res hydrography") +
  theme_minimal()+
  scale_color_manual(
    values = c("FALSE" = "grey60", "TRUE" = "magenta3"),
    labels = c("FALSE" = "75% or less Black", "TRUE" = "More than 75% Black"),
    name = NULL)+
  theme(plot.title = element_text(size = 14, face = "bold"),legend.position="top",plot.subtitle = element_text(size = 9),plot.caption = element_text(size=8))+
  scale_x_continuous(labels = scales::label_percent())
```

    Warning: Removed 2 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](03_final_draft_files/figure-commonmark/unnamed-chunk-3-1.png)

``` r
###Boxplots of demographic variables by pool categories

#| fig-alt:Boxplots of 4 demographic variables: poverty rate, % black, %homeownership, and % bachelors degree attainment in Baltimore tracts grouped by swimming pool prescence categories. Tracts with 5+ pools had greater % bachelors attainment and %homeownership and less %black and lower poverty rate when compared to tracts with <5 pools.  

BaltoCity_Tracts |>
  sf::st_drop_geometry() |>
  tidyr::pivot_longer(
    cols = c(poverty, black, homeownership, bachelors),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot(aes(x = has_pools, y = Value)) +
  geom_boxplot(aes(x = has_pools, y = Value, fill = has_pools)) +
  facet_wrap(~Variable, scales = "free_y") +
  labs(
    x = "Swimming Pools Category",
    y = "Percentage",
    title = "Socioeconomic disparity in pool prescence, Baltimore",
    subtitle = "Demographic characteristics by swimming pool presence in census tracts, 2025",
    caption = "Pools data retrieved from OpenStreetMap (note:no distinction between public and private and some pools may be missing). 
    Tracts and demographic data retrieved from U.S. Census Bureau.") +
  theme_minimal()+
  scale_y_continuous(labels = scales::label_percent())+
  scale_fill_manual(values = c( "<5 pools" = "ivory","5+ pools" = "turquoise3"),name=NULL)+
  theme(plot.title = element_text(size = 14, face = "bold"),plot.caption = element_text(hjust = 0.5,size=8))
```

    Warning: Removed 2 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](03_final_draft_files/figure-commonmark/unnamed-chunk-4-1.png)
