# Sketches
Leo

``` r
library(ggplot2)
library(sf)
```

    Warning: package 'sf' was built under R version 4.5.3

    Linking to GEOS 3.14.1, GDAL 3.12.1, PROJ 9.7.1; sf_use_s2() is TRUE

``` r
#joining existing tabular data to one object

tracts_sf <- tigris::tracts(state = "MD", cb = TRUE) |>
    dplyr::select(tract = GEOID, county = NAMELSADCO)
```

    Retrieving data for the year 2025

``` r
BaltoCity_Tracts <- tracts_sf |>
  dplyr::filter(county == "Baltimore city")


DisToWaterData <- read.csv(
  "https://raw.githubusercontent.com/Lpecora1/final-project/main/data/BaltoCoCity_Tracts_DisToWater.csv")

DisToWaterData <- DisToWaterData |>
  dplyr::select(GEOID, Med_Dis_Wa)

DisToWaterData$GEOID <- as.character(DisToWaterData$GEOID)

BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::inner_join(DisToWaterData, by = c("tract" = "GEOID"))

#going to see how plots look for just the City




BaltoCity_BB<-sf::st_bbox(BaltoCity_Tracts)
BaltoCity_BB <- BaltoCity_BB |>
  sf::st_transform(4326)


#swim_pool_city <- osmdata::opq(
  #bbox = BaltoCity_BB,
  #timeout = 300)|>
  #osmdata::add_osm_feature(
    #key = "leisure",
    #value = "swimming_pool")|>
  #osmdata::osmdata_sf()

swim_pool_city <- readRDS("data/swim_pool_city.rds")


#need to convert OSM points to single object for mapping

swim_pool_city_points_df <- swim_pool_city$osm_points|>
  dplyr::mutate(coords = sf::st_coordinates(geometry)) |>
    sf::st_drop_geometry() |>
    dplyr::mutate(x = coords[, "X"], y = coords[, "Y"])

swim_pool_city_points <- swim_pool_city$osm_points

ggplot(swim_pool_city_points_df) +
    geom_density_2d_filled(aes(x = x, y = y),bins=9) +
    geom_sf(data = BaltoCity_Tracts, fill = NA, color = "black") +
    scale_fill_brewer(palette = "RdPu", direction = 1) +
    coord_sf(ndiscr = 0) +
    labs(title = "Density of Swimming Pools")
```

![](02_sketches_files/figure-commonmark/setup-1.png)

``` r
acs_data_city <- justviz::acs |>
  dplyr::filter(level == "tract") |>
  dplyr::filter(county =="Baltimore city")


BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::inner_join(acs_data_city, by = c("tract" = "name"))

ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=poverty)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-1-1.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=poverty,y=Med_Dis_Wa))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-2-1.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=black,y=Med_Dis_Wa))+
  geom_point()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-2-2.png)

``` r
swim_pool_city_points <- swim_pool_city_points |>
  sf::st_transform(sf::st_crs(BaltoCity_Tracts))

balt_sf <- BaltoCity_Tracts |>
  sf::st_join(swim_pool_city_points, left = TRUE) |>
  sf::st_drop_geometry() |>
  dplyr::count(tract, name = "n_swim_pools")

BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::left_join(balt_sf,by="tract")|>
  tidyr::replace_na(list(n_swim_pools = 0))|>
  dplyr::mutate(has_pools = ifelse(n_swim_pools>5,"5+ pools","<5 pools"))
```

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=n_swim_pools)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-4-1.png)

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=has_pools)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-4-2.png)

``` r
ggplot() +
  geom_sf(
    data = BaltoCity_Tracts,
    aes(fill = has_pools),
    linewidth = 0.3,
    colour = "grey15") +
  theme_minimal() +
  theme(axis.text = element_blank(),panel.grid = element_blank(),legend.title = element_blank(),plot.title = element_text(size = 18, face = "bold")) +
  labs(fill = "Has Swimming Pools",title = "Spatial Pattern of Pools in Baltimore",subtitle = "Swimming Pools by Census Tract")+
  scale_fill_manual(
  values = c("<5 pools" = "ivory","5+ pools" = "turquoise3"))
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-4-3.png)

``` r
#turquoise reminds me of pools
```

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=Med_Dis_Wa)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-5-1.png)

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=poverty)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-6-1.png)

``` r
BaltoCity_Tracts <- BaltoCity_Tracts |>
  dplyr::mutate(pools_per_1000 = (n_swim_pools / total_pop) * 1000)|>
  dplyr::mutate(pools_pop_cat = ifelse(pools_per_1000>10,"10+ pools per 1000 pop.","<10 pools per 1000 pop."))

ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=pools_per_1000)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-7-1.png)

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=pools_pop_cat)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-8-1.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=poverty,y=pools_per_1000))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-9-1.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=poverty,y=Med_Dis_Wa))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-10-1.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=poverty,y=n_swim_pools))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-11-1.png)

``` r
#only low poverty tracts have many swimming pools
```

``` r
BaltoCity_Tracts |>
  sf::st_drop_geometry() |>
  tidyr::pivot_longer(
    cols = c(pools_per_1000, Med_Dis_Wa),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot(aes(x = poverty, y = Value)) +
  geom_point(alpha = 0.6) +
  facet_wrap(~Variable, scales = "free_y",ncol=1) +
  labs(
    x = "Poverty Rate",
    y = NULL,
    title = "Poverty, Swimming Pools, and Distance to Water") +
  theme_minimal()
```

    Warning: Removed 2 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-12-1.png)

``` r
#I think these plots are better stacked onstead of mnext to each other but it does make the labelling a little confusing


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
    title = "Less access to water-based recreation in high % black tracts",
    subtitle = "Tracts with greater distance to waterbodies and less pools have higher rates of poverty and % black population ") +
  theme_minimal()+
  scale_color_manual(
    values = c("FALSE" = "grey60", "TRUE" = "magenta3"),
    labels = c("FALSE" = "75% or less Black", "TRUE" = "More than 75% Black"),
    name = NULL)+
  theme(plot.title = element_text(size = 14, face = "bold"),legend.position="top",plot.subtitle = element_text(size = 10))+
  scale_x_continuous(labels = scales::label_percent())
```

    Warning: Removed 2 rows containing missing values or values outside the scale range
    (`geom_point()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-12-2.png)

``` r
#found labeller argument in help menu for facet
#moved legend to top so there was more room for the scatterplots to be spread out
#turn deomographic variables into % for easier interpretation
```

``` r
ggplot(data=BaltoCity_Tracts,aes(x=has_pools,y=poverty))+
  geom_boxplot()
```

    Warning: Removed 1 row containing non-finite outside the scale range
    (`stat_boxplot()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-13-1.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=has_pools,y=black))+
  geom_boxplot()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-13-2.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=has_pools,y=homeownership))+
  geom_boxplot()
```

    Warning: Removed 1 row containing non-finite outside the scale range
    (`stat_boxplot()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-13-3.png)

``` r
ggplot(data=BaltoCity_Tracts,aes(x=has_pools,y=bachelors))+
  geom_boxplot()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-13-4.png)

``` r
BaltoCity_Tracts |>
  sf::st_drop_geometry() |>
  tidyr::pivot_longer(
    cols = c(poverty, black, homeownership, bachelors),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot(aes(x = has_pools, y = Value)) +
  geom_boxplot() +
  facet_wrap(~Variable, scales = "free_y") +
  labs(
    x = "Swimming Pools Category",
    y = "Percentage",
    title = "Socioeconomic Characteristics by Swimming Pool Presence") +
  theme_minimal()
```

    Warning: Removed 2 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-13-5.png)

``` r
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
    title = "Socioeconomic disparity in pool prescence, Baltimore City",
    subtitle = "Demographic characteristics by swimming pool presence in census tracts") +
  theme_minimal()+
  scale_y_continuous(labels = scales::label_percent())+
  scale_fill_manual(values = c( "<5 pools" = "ivory","5+ pools" = "turquoise3"))+
  theme(plot.title = element_text(size = 14, face = "bold"))
```

    Warning: Removed 2 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](02_sketches_files/figure-commonmark/unnamed-chunk-14-1.png)

``` r
#keeping color scheme for pools for continuity
```

``` r
BaltoCity_Tracts |>
  tidyr::pivot_longer(
    cols = c(poverty, pools_per_1000, homeownership, black),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot() +
  geom_sf(aes(fill = Value), linewidth = 0.3, colour = "grey15") +
  scale_fill_distiller(
    type = "seq",
    palette = "PuBuGn",
    direction = 1) +
  facet_wrap(
    ~Variable,
    ncol = 2) +
  theme_minimal() +
  theme(axis.text = element_blank(),axis.ticks = element_blank(), panel.grid = element_blank()) +
  labs(
    fill = NULL,
    title = "Socioeconomic Characteristics and Swimming Pool Distribution",
    subtitle = "Baltimore City Census Tracts"
  )
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-15-1.png)

``` r
BaltoCity_Tracts |>
  tidyr::pivot_longer(
    cols = c(poverty, pools_per_1000),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot() +
  geom_sf(aes(fill = Value), linewidth = 0.3, colour = "grey15") +
  scale_fill_distiller(
    type = "seq",
    palette = "PuBuGn",
    direction = 1) +
  facet_wrap(
    ~Variable,
    ncol = 2) +
  theme_minimal() +
  theme(axis.text = element_blank(),axis.ticks = element_blank(),panel.grid = element_blank()) +
  labs(
    fill = NULL,
    title = "Socioeconomic Characteristics and Swimming Pool Distribution",
    subtitle = "Baltimore City Census Tracts"
  )
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-16-1.png)

``` r
BaltoCity_Tracts |>
  tidyr::pivot_longer(
    cols = c(poverty, homeownership, black),
    names_to = "Variable",
    values_to = "Value") |>
  ggplot() +
  geom_sf(aes(fill = Value), linewidth = 0.3, colour = "grey15") +
  scale_fill_distiller(
    type = "seq",
    palette = "PuBuGn",
    direction = 1) +
  facet_wrap(
    ~Variable,
    ncol = 2) +
  theme_minimal() +
  theme(axis.text = element_blank(),axis.ticks = element_blank(),panel.grid = element_blank()) +
  labs(
    fill = NULL,
    title = "Socioeconomic Characteristics and Swimming Pool Distribution",
    subtitle = "Baltimore City Census Tracts")
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-17-1.png)

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=poverty)+
  scale_fill_fermenter(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()+
  theme(axis.text = element_blank(),axis.ticks = element_blank(),panel.grid = element_blank())
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-18-1.png)

``` r
ggplot()+
  geom_sf(data = BaltoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=poverty)+
  scale_fill_fermenter(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()+
  theme(axis.text = element_blank(),axis.ticks = element_blank(),panel.grid = element_blank())
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-19-1.png)

``` r
poverty_breaks<-BaltoCity_Tracts|>
  dplyr::mutate(value_brk = classInt::classify_intervals(poverty, n = 3, style = "jenks"))
```

    Warning: There was 1 warning in `stopifnot()`.
    ℹ In argument: `value_brk = classInt::classify_intervals(poverty, n = 3, style
      = "jenks")`.
    Caused by warning in `classIntervals()`:
    ! var has missing values, omitted in finding classes

``` r
ggplot()+
  geom_sf(data = poverty_breaks,linewidth=0.3,colour="grey15")+
  aes(fill=value_brk)+
  scale_fill_brewer(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](02_sketches_files/figure-commonmark/unnamed-chunk-20-1.png)

``` r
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
  labs(title = "Spatial pattern of poverty in Baltimore",subtitle = "Poverty by census tract, 2025")+
  theme(axis.text = element_blank(),panel.grid = element_blank(),legend.title = element_blank(),plot.title = element_text(size = 18, face = "bold"))
```

    Scale for fill is already present.
    Adding another scale for fill, which will replace the existing scale.

![](02_sketches_files/figure-commonmark/unnamed-chunk-21-1.png)

``` r
#going with quantile class to show spatial pattern
```

\#decided to narrow geography to Baltimore city for finer detail,
dropping fishing areas because there not many mapped in OSM, especially
in the City

\#note OSM pools may be public or private, not perfect to describe
public access
