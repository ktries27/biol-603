#module 2 tutorial 3#
#katie riesberg
#BIOL 603
#dr. hannah carroll
#2026-12-01

library(dplyr)

setwd("~/wcu/bio603")
#set working directory

clumpeddata<- read.csv("data/clumpeddata.csv")
#load in dataset

str(clumpeddata)
#examining data structure 

clumpeddata<- rename(clumpeddata, replicate = X)
#rename X column header to replicate 

head(clumpeddata$ID)
#examining ID column
# [1] "2017-01-03 16:54 PST" "2017-03-27 21:07 PDT" "2017-10-06 14:43 PDT"
# [4] "2018-06-28 13:08 PDT" "2016-08-09 16:04 PDT" "2019-05-04 23:01 PDT"

clumpeddata$ID<- as.POSIXct(clumpeddata$ID, tz="America/Los_Angeles")
#convert date-time column to POSIX format with Pacific timezone

range(clumpeddata$ID)
#"2015-06-06 18:28:00 PDT" "2021-01-19 13:34:00 PST"

hist(clumpeddata$ID, breaks ="months")
#creates histogram of sampling dates

hist(clumpeddata$ID, breaks="years")
#creates histogram of sampling dates broken up by year, data has a much more normal distribution than when it was broken up by month

unique(clumpeddata$Analysis)
#creates list of how many unique character vectors are present
#[1] "CO2 clumpD48" "CO2 clumped"

summary(clumpeddata$Analysis)
#   Length  N.unique   N.blank Min.nchar Max.nchar 
#     477         2         0        11        12
#analysis is currently a character and need to be converted to a factor

clumpeddata$Analysis<- as.factor(clumpeddata$Analysis)
#converts analysis column from character to a factor 

summary(clumpeddata$Analysis)
#CO2 clumpD48  CO2 clumped 
#         312          165

#the previous code is the solution using base R

#dplyr solution
clumpeddata%>%
  group_by(Analysis)
#creates a tibble grouping the data by the different analysis types 

# A tibble: 477 × 12
# # Groups:   Analysis [2]
# replicate ID                  Analysis     Sample_Name   Sample_Weight Mass.Spec
# <chr>     <dttm>              <fct>        <chr>                 <dbl> <chr>    
#   1 R981      2017-01-03 16:54:00 CO2 clumpD48 Carmel Chalk             NA Chewbacca
# 2 R1152     2017-03-27 21:07:00 CO2 clumpD48 Carmel Chalk             NA Chewbacca
# 3 R1564     2017-10-06 14:43:00 CO2 clumpD48 Carmel Chalk             NA Chewbacca
# 4 R2207     2018-06-28 13:08:00 CO2 clumpD48 Caramel Chalk            NA Chewbacca
# 5 R788      2016-08-09 16:04:00 CO2 clumpD48 Carmel Chark             NA Chewbacca
# 6 R2736     2019-05-04 23:01:00 CO2 clumpD48 Charmel Chalk            NA Chewbacca
# 7 R1514     2017-09-06 22:01:00 CO2 clumpD48 carmel chalk             NA Chewbacca
# 8 R2421     2018-11-24 00:52:00 CO2 clumpD48 Carmel Chalk             NA Chewbacca
# 9 R2744     2019-05-07 13:02:00 CO2 clumpD48 Carmel Chalk             NA Chewbacca
# 10 R1370     2017-06-30 20:09:00 CO2 clumpD48 Carmel Chalk             NA Chewbacca
# # ℹ 467 more rows
# # ℹ 6 more variables: Easotope.Name <chr>, Sample.Type <chr>,
# #   d13C.VPDB..Final. <dbl>, d18O.VPDB..Final. <dbl>, d18O.VSMOW..Final. <dbl>,
# #   D47.CDES..Final. <dbl>
# # ℹ Use `print(n = ...)` to see more rows

clumpeddata %>%
  group_by(Analysis)%>%
  tally()
#counts number of observations in the analysis column 
# A tibble: 2 × 2
# Analysis         n
#   <fct>        <int>
# 1 CO2 clumpD48   312
# 2 CO2 clumped    165

clumpeddata<- clumpeddata%>%
  rename(
    Mass_Spec = Mass.Spec,
    Easotope_Name = Easotope.Name,
    Sample_Type = Sample.Type)
#changes any column headers with periods to ones with underscores

names(clumpeddata)
# [1] "replicate"          "ID"                 "Analysis"          
# [4] "Sample_Name"        "Sample_Weight"      "Mass_Spec"         
# [7] "Easotope_Name"      "Sample_Type"        "d13C.VPDB..Final." 
# [10] "d18O.VPDB..Final."  "d18O.VSMOW..Final." "D47.CDES..Final."

#seeing what column names still need to changed to replace periods with underscores

clumpeddata<- clumpeddata%>%
  rename(
    d13C_VPDB_Final = d13C.VPDB..Final.,
    d180_VPDB_Final = d18O.VPDB..Final.,
    d180_VSMOW_Final = d18O.VSMOW..Final.,
    D47_CDES_Final = D47.CDES..Final.
    )
#rename the rest of the columns that have periods present to column headers with underscores

str(clumpeddata)
#'data.frame':	477 obs. of  12 variables:
# $ replicate       : chr  "R981" "R1152" "R1564" "R2207" ...
# $ ID              : POSIXct, format: "2017-01-03 16:54:00" "2017-03-27 21:07:00" ...
# $ Analysis        : Factor w/ 2 levels "CO2 clumpD48",..: 1 1 1 1 1 1 1 1 1 1 ...
# $ Sample_Name     : chr  "Carmel Chalk" "Carmel Chalk" "Carmel Chalk" "Caramel Chalk" ...
# $ Sample_Weight   : num  NA NA NA NA NA NA NA NA NA NA ...
# $ Mass_Spec       : chr  "Chewbacca" "Chewbacca" "Chewbacca" "Chewbacca" ...
# $ Easotope_Name   : chr  "Carmel Chalk" "Carmel Chalk" "Carmel Chalk" "Carmel Chalk" ...
# $ Sample_Type     : chr  "Calcite" "Calcite" "Calcite" "Calcite" ...
# $ d13C_VPDB_Final : num  -2.15 -2.15 -2.44 -2.1 -2.16 -2.25 -2.14 -2.12 -2.19 -2.17 ...
# $ d180_VPDB_Final : num  -3.99 -3.83 -4.32 -3.83 -3.57 -4.18 -3.85 -3.87 -4.02 -3.94 ...
# $ d180_VSMOW_Final: num  26.8 27 26.5 27 27.2 ...
# $ D47_CDES_Final  : num  0.654 0.654 0.654 0.654 0.659 0.666 0.679 0.679 0.679 0.68 ...

unique(clumpeddata$Mass_Spec)
#[1] "Chewbacca"    "BB8"          "R2D2-Sar-Bel
#creating list of all unique character strings in mass spec columns

clumpeddata%>%
  group_by(Mass_Spec)%>%
  summarize(
    Mean_Weight = mean(Sample_Weight),
    Median_Weight = median(Sample_Weight),
    Min_Weight = min(Sample_Weight),
    Max_Weight = max(Sample_Weight),
    N_Obs = n()
  )
#summarizes common summary statistics like mean, median, min, max, and number of observations and produces a tibble

# A tibble: 3 × 6
# Mass_Spec    Mean_Weight Median_Weight Min_Weight Max_Weight N_Obs
# <chr>              <dbl>         <dbl>      <dbl>      <dbl> <int>
# 1 BB8                0.524           0.5       0.23       4.21   165
# 2 Chewbacca         NA              NA        NA         NA      177
# 3 R2D2-Sar-Bel       5.81            5.8       0.48       7.62   135

clumpeddata%>%
  group_by(Mass_Spec)%>%
  summarize(
    mean_d13c = mean(d13C_VPDB_Final),
    median_d13c = median(d13C_VPDB_Final),
    min_d13c = min(d13C_VPDB_Final),
    max_d13c = max(d13C_VPDB_Final),
    n_obs_d13c = n()
  )
#create summary table of mean, median, min, max, and number of observations for the measured d13c in permil between the different mass spec instruments

# A tibble: 3 × 6
#   Mass_Spec    mean_d13c median_d13c min_d13c max_d13c n_obs_d13c
#   <chr>            <dbl>       <dbl>    <dbl>    <dbl>      <int>
# 1 BB8              -4.98       -2.15    -42.1     2.44        165
# 2 Chewbacca        -3.17       -2.18    -10.5     2.78        177
# 3 R2D2-Sar-Bel     -2.73       -1.9     -10.4     2.7         135

clumpeddata<- clumpeddata%>%
  mutate(across(c(Mass_Spec,Easotope_Name,Sample_Type), factor))
#mutates mass spec, easotope name, and sample type to factors

str(clumpeddata)
#verifying those columns have been changed to factors

# 'data.frame':	477 obs. of  12 variables:
#   $ replicate       : chr  "R981" "R1152" "R1564" "R2207" ...
# $ ID              : POSIXct, format: "2017-01-03 16:54:00" "2017-03-27 21:07:00" ...
# $ Analysis        : Factor w/ 2 levels "CO2 clumpD48",..: 1 1 1 1 1 1 1 1 1 1 ...
# $ Sample_Name     : chr  "Carmel Chalk" "Carmel Chalk" "Carmel Chalk" "Caramel Chalk" ...
# $ Sample_Weight   : num  NA NA NA NA NA NA NA NA NA NA ...
# $ Mass_Spec       : Factor w/ 3 levels "BB8","Chewbacca",..: 2 2 2 2 2 2 2 2 2 2 ...
# $ Easotope_Name   : Factor w/ 23 levels "Carmel Chalk",..: 1 1 1 1 1 1 1 1 1 1 ...
# $ Sample_Type     : Factor w/ 1 level "Calcite": 1 1 1 1 1 1 1 1 1 1 ...
# $ d13C_VPDB_Final : num  -2.15 -2.15 -2.44 -2.1 -2.16 -2.25 -2.14 -2.12 -2.19 -2.17 ...
# $ d180_VPDB_Final : num  -3.99 -3.83 -4.32 -3.83 -3.57 -4.18 -3.85 -3.87 -4.02 -3.94 ...
# $ d180_VSMOW_Final: num  26.8 27 26.5 27 27.2 ...
# $ D47_CDES_Final  : num  0.654 0.654 0.654 0.654 0.659 0.666 0.679 0.679 0.679 0.68 ...

#exercise 6 responses
#1. In your own words, describe what each piece of the code above is doing.

#the function we have created is assigned to the clumpeddata dataframe using the arrow. to the right of the arrow, we tell R to use the clumpeddata dataframe, the pipe operator tells R to apply the clumpeddata to the following fucntions. mutate takes the desire column followed by how the column shoulod be mutated in this case converted to a factor. 