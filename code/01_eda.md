# EDA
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
BaltoCoCity_Tracts <- tracts_sf |>
  dplyr::filter(county %in% c("Baltimore County", "Baltimore city"))

ggplot(BaltoCoCity_Tracts)+
  geom_sf()
```

![](01_eda_files/figure-commonmark/setup-1.png)

``` r
DisToWaterData <- read.csv(
  "https://raw.githubusercontent.com/Lpecora1/final-project/main/data/BaltoCoCity_Tracts_DisToWater.csv")

DisToWaterData <- DisToWaterData |>
  dplyr::select(GEOID, Med_Dis_Wa)
  
#had to change GEOID to character in order to join using tract from BaltoCoCity_Tracts
DisToWaterData$GEOID <- as.character(DisToWaterData$GEOID)


BaltoCoCity_Tracts <- BaltoCoCity_Tracts |>
  dplyr::inner_join(DisToWaterData, by = c("tract" = "GEOID"))


#need to join demographic data

acs_data <- justviz::acs |>
  dplyr::filter(level == "tract") |>
  dplyr::filter(county %in% c("Baltimore County", "Baltimore city"))


BaltoCoCity_Tracts <- BaltoCoCity_Tracts |>
  dplyr::inner_join(acs_data, by = c("tract" = "name"))|>
  dplyr::filter(tract != "24005451900")
#removed 1 tract that had bad dist to water value (raster didn't extend enough, mostly water + islands)

summary(BaltoCoCity_Tracts)
```

        tract             county.x           Med_Dis_Wa        level    
     Length:415         Length:415         Min.   :   0.0   us    :  0  
     Class :character   Class :character   1st Qu.: 143.3   state :  0  
     Mode  :character   Mode  :character   Median : 219.7   county:  0  
                                           Mean   : 424.1   tract :415  
                                           3rd Qu.: 501.3               
                                           Max.   :2307.6               
                                                                        
       county.y           total_pop      ages00_17        ages18_34     
     Length:415         Min.   :  34   Min.   :0.0000   Min.   :0.0000  
     Class :character   1st Qu.:2210   1st Qu.:0.1600   1st Qu.:0.1700  
     Mode  :character   Median :3259   Median :0.2100   Median :0.2200  
                        Mean   :3424   Mean   :0.2079   Mean   :0.2416  
                        3rd Qu.:4400   3rd Qu.:0.2600   3rd Qu.:0.2800  
                        Max.   :9517   Max.   :0.4100   Max.   :0.9800  
                                                                        
       ages35_64       ages65plus         white            black       
     Min.   :0.010   Min.   :0.0000   Min.   :0.0000   Min.   :0.0000  
     1st Qu.:0.340   1st Qu.:0.1200   1st Qu.:0.1000   1st Qu.:0.1100  
     Median :0.380   Median :0.1600   Median :0.4000   Median :0.3600  
     Mean   :0.379   Mean   :0.1716   Mean   :0.4056   Mean   :0.4299  
     3rd Qu.:0.420   3rd Qu.:0.2200   3rd Qu.:0.6850   3rd Qu.:0.7550  
     Max.   :1.000   Max.   :0.8400   Max.   :1.0000   Max.   :1.0000  
                                                                       
         latino            asian           other_race     diversity_idx   
     Min.   :0.00000   Min.   :0.00000   Min.   :0.0000   Min.   :0.0000  
     1st Qu.:0.02000   1st Qu.:0.00000   1st Qu.:0.0300   1st Qu.:0.3955  
     Median :0.05000   Median :0.02000   Median :0.0400   Median :0.5624  
     Mean   :0.07475   Mean   :0.04198   Mean   :0.0481   Mean   :0.5496  
     3rd Qu.:0.10000   3rd Qu.:0.06000   3rd Qu.:0.0600   3rd Qu.:0.7036  
     Max.   :0.59000   Max.   :0.32000   Max.   :0.2700   Max.   :0.9545  
                                                                          
      foreign_born       total_hh      homeownership    total_cost_burden
     Min.   :0.0000   Min.   :   0.0   Min.   :0.0000   Min.   :0.0700   
     1st Qu.:0.0500   1st Qu.: 914.5   1st Qu.:0.4000   1st Qu.:0.2600   
     Median :0.0900   Median :1329.0   Median :0.6050   Median :0.3200   
     Mean   :0.1069   Mean   :1415.3   Mean   :0.5864   Mean   :0.3381   
     3rd Qu.:0.1500   3rd Qu.:1745.5   3rd Qu.:0.7800   3rd Qu.:0.4200   
     Max.   :0.4600   Max.   :5034.0   Max.   :1.0000   Max.   :0.6800   
                                       NA's   :1        NA's   :1        
     total_severe_cost_burden owner_cost_burden owner_severe_cost_burden
     Min.   :0.0000           Min.   :0.0000    Min.   :0.0000          
     1st Qu.:0.1100           1st Qu.:0.1600    1st Qu.:0.0600          
     Median :0.1600           Median :0.2200    Median :0.1000          
     Mean   :0.1717           Mean   :0.2424    Mean   :0.1185          
     3rd Qu.:0.2200           3rd Qu.:0.3100    3rd Qu.:0.1500          
     Max.   :0.5200           Max.   :1.0000    Max.   :1.0000          
     NA's   :1                NA's   :3         NA's   :3               
     renter_cost_burden renter_severe_cost_burden no_vehicle_hh    median_hh_income
     Min.   :0.000      Min.   :0.0000            Min.   :0.0000   Min.   :  2499  
     1st Qu.:0.370      1st Qu.:0.1400            1st Qu.:0.0500   1st Qu.: 54605  
     Median :0.480      Median :0.2400            Median :0.1100   Median : 75973  
     Mean   :0.467      Mean   :0.2479            Mean   :0.1752   Mean   : 84586  
     3rd Qu.:0.580      3rd Qu.:0.3400            3rd Qu.:0.2700   3rd Qu.:107999  
     Max.   :0.940      Max.   :0.8600            Max.   :0.8100   Max.   :250001  
     NA's   :3          NA's   :3                 NA's   :1        NA's   :4       
       ages25plus   less_than_high_school high_school_grad some_college_or_aa
     Min.   :  34   Min.   :0.000         Min.   :0.0000   Min.   :0.0600    
     1st Qu.:1541   1st Qu.:0.040         1st Qu.:0.1600   1st Qu.:0.1900    
     Median :2296   Median :0.090         Median :0.2700   Median :0.2500    
     Mean   :2383   Mean   :0.107         Mean   :0.2643   Mean   :0.2475    
     3rd Qu.:3117   3rd Qu.:0.150         3rd Qu.:0.3550   3rd Qu.:0.3000    
     Max.   :6283   Max.   :0.440         Max.   :0.6000   Max.   :1.0000    
                                                                             
       bachelors       grad_degree     pov_status_determined    poverty      
     Min.   :0.0000   Min.   :0.0000   Min.   :   0          Min.   :0.0000  
     1st Qu.:0.1200   1st Qu.:0.0700   1st Qu.:2128          1st Qu.:0.0600  
     Median :0.2000   Median :0.1500   Median :3201          Median :0.1200  
     Mean   :0.2011   Mean   :0.1799   Mean   :3330          Mean   :0.1541  
     3rd Qu.:0.2800   3rd Qu.:0.2700   3rd Qu.:4310          3rd Qu.:0.2100  
     Max.   :0.5300   Max.   :0.5900   Max.   :8633          Max.   :0.8600  
                                                             NA's   :1       
       low_income     total_housing_units total_vacant_units units_for_rent   
     Min.   :0.0200   Min.   :   0        Min.   :0.00000    Min.   :0.00000  
     1st Qu.:0.1500   1st Qu.:1064        1st Qu.:0.04000    1st Qu.:0.00000  
     Median :0.2900   Median :1461        Median :0.07000    Median :0.01000  
     Mean   :0.3086   Mean   :1553        Mean   :0.09529    Mean   :0.01862  
     3rd Qu.:0.4300   3rd Qu.:1916        3rd Qu.:0.11750    3rd Qu.:0.03000  
     Max.   :1.0000   Max.   :5660        Max.   :0.56000    Max.   :0.13000  
     NA's   :1                            NA's   :1          NA's   :1        
     units_for_sale     seasonal_units       area_sqmi         pop_density      
     Min.   :0.000000   Min.   :0.000000   Min.   : 0.05994   Min.   :   15.56  
     1st Qu.:0.000000   1st Qu.:0.000000   1st Qu.: 0.27830   1st Qu.: 3488.25  
     Median :0.000000   Median :0.000000   Median : 0.53565   Median : 6055.88  
     Mean   :0.006425   Mean   :0.002198   Mean   : 1.62100   Mean   : 7700.08  
     3rd Qu.:0.010000   3rd Qu.:0.000000   3rd Qu.: 1.03231   3rd Qu.:10616.06  
     Max.   :0.060000   Max.   :0.040000   Max.   :46.73454   Max.   :37232.04  
     NA's   :1          NA's   :1                                               
              geometry  
     MULTIPOLYGON :415  
     epsg:4269    :  0  
     +proj=long...:  0  
                        
                        
                        
                        

``` r
# a few high magnitude outliers for distance to water
# 
```

``` r
#get fishing OSM data

BaltoCoCity_BB<-sf::st_bbox(BaltoCoCity_Tracts)
BaltoCoCity_BB <- BaltoCoCity_BB |>
  sf::st_transform(4326)

BaltoCoCity_BB
```

         xmin      ymin      xmax      ymax 
    -76.89556  39.19721 -76.32143  39.72120 

``` r
fishing <- osmdata::opq(
  bbox = BaltoCoCity_BB,
  timeout = 300)|>
  osmdata::add_osm_feature(
    key = "leisure",
    value = "fishing")|>
  osmdata::osmdata_sf()
```

    Waiting 14.9997119903564 seconds

``` r
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts)+
  geom_sf(data = fishing$osm_points,color="red")+
  geom_sf(data = fishing$osm_polygons,color="red")
```

![](01_eda_files/figure-commonmark/unnamed-chunk-1-1.png)

``` r
#not a ton of fishing spot points, none in city
```

``` r
#OSM parks data
parks <- osmdata::opq(
  bbox = BaltoCoCity_BB,
  timeout = 300)|>
  osmdata::add_osm_feature(
    key = "leisure",
    value = "park")|>
  osmdata::osmdata_sf()
```

    Waiting 14.9992861747742 seconds

``` r
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts)+
  geom_sf(data = parks$osm_points,color="green")
```

![](01_eda_files/figure-commonmark/unnamed-chunk-2-1.png)

``` r
#lots of parks
```

``` r
#OSM swim area data
swim_area <- osmdata::opq(
  bbox = BaltoCoCity_BB,
  timeout = 300)|>
  osmdata::add_osm_feature(
    key = "leisure",
    value = "swimming_area")|>
  osmdata::osmdata_sf()
```

    Waiting 14.9995758533478 seconds

``` r
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts)+
  geom_sf(data = swim_area$osm_points,color="purple")
```

![](01_eda_files/figure-commonmark/unnamed-chunk-3-1.png)

``` r
#no mapped swimming areas in study area
```

``` r
#OSM pools data
swim_pool <- osmdata::opq(
  bbox = BaltoCoCity_BB,
  timeout = 300)|>
  osmdata::add_osm_feature(
    key = "leisure",
    value = "swimming_pool")|>
  osmdata::osmdata_sf()
```

    Waiting 14.9991710186005 seconds

``` r
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts)+
  geom_sf(data = swim_pool$osm_points,color="purple")
```

![](01_eda_files/figure-commonmark/unnamed-chunk-4-1.png)

``` r
#same areas with high poverty and dist to water lack swimming pools
```

\#going to look at pools and fishing areas, look at counts per tract? or
just map points?

``` r
#EDA choropleths

ggplot()+
  geom_sf(data = BaltoCoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=Med_Dis_Wa)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-5-1.png)

``` r
#need to pick a good binning algorithm
#large distances from water in a few tracts in the city


ggplot()+
  geom_sf(data = BaltoCoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=black)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-5-2.png)

``` r
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=white)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-5-3.png)

``` r
#butterfly visible in race maps
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=foreign_born)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-5-4.png)

``` r
ggplot()+
  geom_sf(data = BaltoCoCity_Tracts,linewidth=0.3,colour="grey15")+
  aes(fill=poverty)+
  scale_fill_distiller(type="seq",palette = "PuBuGn", direction = 1)+
  theme_minimal()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-5-5.png)

``` r
#seems like high poverty tracts line up with distance from water
```

``` r
#histograms

ggplot(data=BaltoCoCity_Tracts,aes(x=poverty))+
  geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

    Warning: Removed 1 row containing non-finite outside the scale range
    (`stat_bin()`).

![](01_eda_files/figure-commonmark/unnamed-chunk-6-1.png)

``` r
ggplot(data=BaltoCoCity_Tracts,aes(x=Med_Dis_Wa))+
  geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](01_eda_files/figure-commonmark/unnamed-chunk-6-2.png)

``` r
#both right skewed


ggplot(data=BaltoCoCity_Tracts,aes(x=white))+
  geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](01_eda_files/figure-commonmark/unnamed-chunk-6-3.png)

``` r
ggplot(data=BaltoCoCity_Tracts,aes(x=black))+
  geom_histogram()
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](01_eda_files/figure-commonmark/unnamed-chunk-6-4.png)

``` r
#scatterplots

ggplot(data=BaltoCoCity_Tracts,aes(x=poverty,y=Med_Dis_Wa))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](01_eda_files/figure-commonmark/unnamed-chunk-7-1.png)

``` r
#slight positve relationship between poverty and distance to water - many buried streams in city

ggplot(data=BaltoCoCity_Tracts,aes(x=white,y=Med_Dis_Wa))+
  geom_point()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-7-2.png)

``` r
ggplot(data=BaltoCoCity_Tracts,aes(x=black,y=Med_Dis_Wa))+
  geom_point()
```

![](01_eda_files/figure-commonmark/unnamed-chunk-7-3.png)

``` r
#no big discernible pattern between races and distance to water

ggplot(data=BaltoCoCity_Tracts,aes(x=white,y=poverty))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](01_eda_files/figure-commonmark/unnamed-chunk-7-4.png)

``` r
ggplot(data=BaltoCoCity_Tracts,aes(x=black,y=poverty))+
  geom_point()
```

    Warning: Removed 1 row containing missing values or values outside the scale range
    (`geom_point()`).

![](01_eda_files/figure-commonmark/unnamed-chunk-7-5.png)

``` r
#not super linear, but high poverty tracts are high % black, low poverty tracts high % white

#come up with a variable that combines fishing access and distance to water (accessibilty vs. availabilty)?, maybe do count fishing spots per pop / avg dist to water
```

# going to look at poverty, %black, %white, maybe throw in another demographic variable, median distance to water, swimming pools, and fishing areas. Goal is to take an environmental justice lens when looking at access to water recreation in Balto City and County. Seems like a few hot spot tracts

\#maybe do density map of fishing areas and pools? maybe do counts per
tract? going to explore in sketches

\#I think for non-spatial plot, do scatter polt of poverty and dis to
water, highlight points of tracts in hot spots, also have in
corresponding map, do maps of variables for other plots, explore with
different kinds of maps (see alt geography course notes)
