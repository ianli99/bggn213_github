# Lab19
Yushi Li

# 1. Investigating pertussis cases by year

Importing data from CDC

``` r
# install.packages("readr")
library(readr)
cdc <- read_csv("cdc_pertussis_latest.csv")
```

    Rows: 104 Columns: 3
    ── Column specification ────────────────────────────────────────────────────────
    Delimiter: ","
    chr (1): Data Status
    dbl (1): Year
    num (1): Number of Reported Pertussis Cases

    ℹ Use `spec()` to retrieve the full column specification for this data.
    ℹ Specify the column types or set `show_col_types = FALSE` to quiet this message.

``` r
head(cdc)
```

    # A tibble: 6 × 3
       Year `Number of Reported Pertussis Cases` `Data Status`
      <dbl>                                <dbl> <chr>        
    1  1922                               107473 Finalized    
    2  1923                               164191 Finalized    
    3  1924                               165418 Finalized    
    4  1925                               152003 Finalized    
    5  1926                               202210 Finalized    
    6  1927                               181411 Finalized    

## Q1. Using either the archival file (pertussis.csv)or the most recent data on the NNDSS assign the CDC pertussis case number data to a data frame called cdc and use ggplot to make a plot of cases numbers over time.

Tip

Plot the by-year data

``` r
library(ggplot2)

ggplot(cdc) +
  aes(Year, `Number of Reported Pertussis Cases`) +
  geom_point() +
  geom_line() +
  labs(x = "Year", y = "Case Numbers")
```

![](Lab19_files/figure-commonmark/unnamed-chunk-2-1.png)

# 2. A tale of two vaccines (wP & aP)

## Q2. Using the ggplot geom_vline() function add lines to your previous plot for the 1948 introduction of the wP vaccine (DTP) and the 1992 switch to aP vaccine (DTaP), along with the roll-out of “booster shots” in 2005 (Tdap). See example in the hint below. What do you notice?

``` r
ggplot(cdc) +
  aes(Year, `Number of Reported Pertussis Cases`) +
  geom_point() +
  geom_line() +
  labs(x = "Year", y = "Case Numbers") +
  geom_vline(xintercept = 1948, color = "blue") +
  geom_vline(xintercept = 1992, color = "red") +
  geom_vline(xintercept = 2005, color = "magenta")
```

![](Lab19_files/figure-commonmark/unnamed-chunk-3-1.png)

I have noticed that after the introduction of the aP vaccine in 1992,
there was a significant increase in the number of reported pertussis
cases. This trend could be explained by several factors, including
waning immunity from the aP vaccine compared to the wP vaccine, changes
in diagnostic practices, increased awareness and reporting of pertussis
cases, vaccine hesitancy, and/or potential changes in the pathogen
itself.

## Q3. Describe what happened after the introduction of the aP vaccine? Do you have a possible explanation for the observed trend?

After the introduction of the aP vaccine in 1992, there was a noticeable
increase in the number of reported pertussis cases. This could be due to
waning immunity from the aP vaccine, vaccine hesitancy, changes in
diagnostic depth, and evolution of the bacteria itself.

# 3. Exploring CMI-PB data

Use JsonLite to read the json data file:

``` r
library(jsonlite)
subject <- read_json("https://www.cmi-pb.org/api/subject", simplifyVector = TRUE)
head(subject)
```

      subject_id infancy_vac biological_sex              ethnicity  race
    1          1          wP         Female Not Hispanic or Latino White
    2          2          wP         Female Not Hispanic or Latino White
    3          3          wP         Female                Unknown White
    4          4          wP           Male Not Hispanic or Latino Asian
    5          5          wP           Male Not Hispanic or Latino Asian
    6          6          wP         Female Not Hispanic or Latino White
      year_of_birth date_of_boost      dataset
    1    1986-01-01    2016-09-12 2020_dataset
    2    1968-01-01    2019-01-28 2020_dataset
    3    1983-01-01    2016-10-10 2020_dataset
    4    1988-01-01    2016-08-29 2020_dataset
    5    1991-01-01    2016-08-29 2020_dataset
    6    1988-01-01    2016-10-10 2020_dataset

## Q4. How many aP and wP infancy vaccinated subjects are in the dataset?

``` r
table(subject$infancy_vac)
```


    aP wP 
    87 85 

## Q5. How many Male and Female subjects/patients are in the dataset?

``` r
table(subject$biological_sex)
```


    Female   Male 
       112     60 

## Q6. What is the breakdown of race and biological sex (e.g. number of Asian females, White males etc…)?

``` r
table(subject$biological_sex, subject$race)
```

            
             American Indian/Alaska Native Asian Black or African American
      Female                             0    32                         2
      Male                               1    12                         3
            
             More Than One Race Native Hawaiian or Other Pacific Islander
      Female                 15                                         1
      Male                    4                                         1
            
             Unknown or Not Reported White
      Female                      14    48
      Male                         7    32

Side-Note: Working with dates

``` r
# install.packages("lubridate")
library(lubridate)
```


    Attaching package: 'lubridate'

    The following objects are masked from 'package:base':

        date, intersect, setdiff, union

``` r
today()
```

    [1] "2026-12-04"

``` r
today() - ymd("1999-11-17")
```

    Time difference of 9879 days

``` r
time_length( today() - ymd("2000-01-01"),  "years")
```

    [1] 26.92402

## Q7. Using this approach determine (i) the average age of wP individuals, (ii) the average age of aP individuals; and (iii) are they significantly different?

``` r
# i)
subject$age <- time_length(today() - ymd(subject$year_of_birth), "years")
avg_age_wp <- mean(subject$age[subject$infancy_vac == "wP"], na.rm = T)
avg_age_wp
```

    [1] 37.57008

``` r
# ii)
avg_age_ap <- mean(subject$age[subject$infancy_vac == "aP"], na.rm = T)
avg_age_ap
```

    [1] 28.81937

``` r
# iii) They are different by around 9 years.
```

## Q8. Determine the age of all individuals at time of boost?

``` r
subject$age_at_boost <- time_length(ymd(subject$date_of_boost) - ymd(subject$year_of_birth), "years")
head(subject$age_at_boost)
```

    [1] 30.69678 51.07461 33.77413 28.65982 25.65914 28.77481

## Q9. With the help of a faceted boxplot or histogram (see below), do you think these two groups are significantly different?

``` r
ggplot(subject) +
  aes(time_length(age, "year"),
      fill=as.factor(infancy_vac)) +
  geom_histogram(show.legend=FALSE) +
  facet_wrap(vars(infancy_vac), nrow=2) +
  xlab("Age in years")
```

    `stat_bin()` using `bins = 30`. Pick better value `binwidth`.

![](Lab19_files/figure-commonmark/unnamed-chunk-11-1.png)

``` r
ttest <- t.test(subject$age[subject$infancy_vac == "wP"], subject$age[subject$infancy_vac == "aP"])
ttest$p.value
```

    [1] 2.372101e-23

``` r
# Yes, these two groups are significantly (p = 2.37e-23) different in age, with the aP group being younger than the wP group.
```

Complete the API URLs…

``` r
specimen <- read_json("https://www.cmi-pb.org/api/specimen", simplifyVector = TRUE) 
titer <- read_json("https://www.cmi-pb.org/api/v5_1/plasma_ab_titer", simplifyVector = TRUE) 
```

## Q10. Complete the code to join specimen and subject tables to make a new merged data frame containing all specimen records along with their associated subject details:

``` r
library(dplyr)
```


    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r
meta <- inner_join(specimen, subject)
```

    Joining with `by = join_by(subject_id)`

``` r
dim(meta)
```

    [1] 1503   15

``` r
head(meta)
```

      specimen_id subject_id actual_day_relative_to_boost
    1           1          1                           -3
    2           2          1                            1
    3           3          1                            3
    4           4          1                            7
    5           5          1                           11
    6           6          1                           32
      planned_day_relative_to_boost specimen_type visit infancy_vac biological_sex
    1                             0         Blood     1          wP         Female
    2                             1         Blood     2          wP         Female
    3                             3         Blood     3          wP         Female
    4                             7         Blood     4          wP         Female
    5                            14         Blood     5          wP         Female
    6                            30         Blood     6          wP         Female
                   ethnicity  race year_of_birth date_of_boost      dataset
    1 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    2 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    3 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    4 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    5 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    6 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
           age age_at_boost
    1 40.92266     30.69678
    2 40.92266     30.69678
    3 40.92266     30.69678
    4 40.92266     30.69678
    5 40.92266     30.69678
    6 40.92266     30.69678

``` r
# The dimensions of my dataframe is larger than the lab sheet's example because I added an additional column to subject table which is the age_at_boost. This should not affect the downstream analyses.
```

## Q11. Now using the same procedure join meta with titer data so we can further analyze this data in terms of time of visit aP/wP, male/female etc.

``` r
abdata <- inner_join(titer, meta)
```

    Joining with `by = join_by(specimen_id)`

``` r
head(abdata)
```

      specimen_id isotype is_antigen_specific antigen        MFI MFI_normalised
    1           1     IgE               FALSE   Total 1110.21154       2.493425
    2           1     IgE               FALSE   Total 2708.91616       2.493425
    3           1     IgG                TRUE      PT   68.56614       3.736992
    4           1     IgG                TRUE     PRN  332.12718       2.602350
    5           1     IgG                TRUE     FHA 1887.12263      34.050956
    6           1     IgE                TRUE     ACT    0.10000       1.000000
       unit lower_limit_of_detection subject_id actual_day_relative_to_boost
    1 UG/ML                 2.096133          1                           -3
    2 IU/ML                29.170000          1                           -3
    3 IU/ML                 0.530000          1                           -3
    4 IU/ML                 6.205949          1                           -3
    5 IU/ML                 4.679535          1                           -3
    6 IU/ML                 2.816431          1                           -3
      planned_day_relative_to_boost specimen_type visit infancy_vac biological_sex
    1                             0         Blood     1          wP         Female
    2                             0         Blood     1          wP         Female
    3                             0         Blood     1          wP         Female
    4                             0         Blood     1          wP         Female
    5                             0         Blood     1          wP         Female
    6                             0         Blood     1          wP         Female
                   ethnicity  race year_of_birth date_of_boost      dataset
    1 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    2 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    3 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    4 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    5 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    6 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
           age age_at_boost
    1 40.92266     30.69678
    2 40.92266     30.69678
    3 40.92266     30.69678
    4 40.92266     30.69678
    5 40.92266     30.69678
    6 40.92266     30.69678

``` r
dim(abdata)
```

    [1] 61956    22

## Q12. How many specimens (i.e. entries in abdata) do we have for each isotype?

``` r
table(abdata$isotype)
```


      IgE   IgG  IgG1  IgG2  IgG3  IgG4 
     6698  7265 11993 12000 12000 12000 

``` r
table(abdata$antigen)
```


        ACT   BETV1      DT   FELD1     FHA  FIM2/3   LOLP1     LOS Measles     OVA 
       1970    1970    6318    1970    6712    6318    1970    1970    1970    6318 
        PD1     PRN      PT     PTM   Total      TT 
       1970    6712    6712    1970     788    6318 

# 4. Examine IgG Ab titer levels

Now using our joined/merged/linked abdata dataset filter() for IgG
isotype.

``` r
igg <- abdata |> filter(isotype == "IgG")
head(igg)
```

      specimen_id isotype is_antigen_specific antigen        MFI MFI_normalised
    1           1     IgG                TRUE      PT   68.56614       3.736992
    2           1     IgG                TRUE     PRN  332.12718       2.602350
    3           1     IgG                TRUE     FHA 1887.12263      34.050956
    4          19     IgG                TRUE      PT   20.11607       1.096366
    5          19     IgG                TRUE     PRN  976.67419       7.652635
    6          19     IgG                TRUE     FHA   60.76626       1.096457
       unit lower_limit_of_detection subject_id actual_day_relative_to_boost
    1 IU/ML                 0.530000          1                           -3
    2 IU/ML                 6.205949          1                           -3
    3 IU/ML                 4.679535          1                           -3
    4 IU/ML                 0.530000          3                           -3
    5 IU/ML                 6.205949          3                           -3
    6 IU/ML                 4.679535          3                           -3
      planned_day_relative_to_boost specimen_type visit infancy_vac biological_sex
    1                             0         Blood     1          wP         Female
    2                             0         Blood     1          wP         Female
    3                             0         Blood     1          wP         Female
    4                             0         Blood     1          wP         Female
    5                             0         Blood     1          wP         Female
    6                             0         Blood     1          wP         Female
                   ethnicity  race year_of_birth date_of_boost      dataset
    1 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    2 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    3 Not Hispanic or Latino White    1986-01-01    2016-09-12 2020_dataset
    4                Unknown White    1983-01-01    2016-10-10 2020_dataset
    5                Unknown White    1983-01-01    2016-10-10 2020_dataset
    6                Unknown White    1983-01-01    2016-10-10 2020_dataset
           age age_at_boost
    1 40.92266     30.69678
    2 40.92266     30.69678
    3 40.92266     30.69678
    4 43.92334     33.77413
    5 43.92334     33.77413
    6 43.92334     33.77413

## Q13. Complete the following code to make a summary boxplot of Ab titer levels (MFI) for all antigens:

``` r
ggplot(igg) +
  aes(MFI_normalised, antigen) +
  geom_boxplot() + 
    xlim(0,75) +
  facet_wrap(vars(visit), nrow=2)
```

    Warning: Removed 5 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](Lab19_files/figure-commonmark/unnamed-chunk-17-1.png)

## Q14. What antigens show differences in the level of IgG antibody titers recognizing them over time? Why these and not others?

Pertussis Toxin (PT), Filamentous Hemagglutinin (FHA), and Pertactin
(PRN). These antigens are components of the pertussis bacterium and are
known to elicit strong immune responses. The differences in IgG levels
over time may be due to the waning immunity from the aP vaccine, which
contains these specific antigens, leading to variations in antibody
levels as individuals age or receive booster shots. Other antigens may
not show significant differences because they are either not included in
the vaccines or do not elicit as strong an immune response.

We can attempt to examine differences between wP and aP here by setting
color and/or facet values of the plot to include infancy_vac status:

``` r
ggplot(igg) +
  aes(MFI_normalised, antigen, col=infancy_vac ) +
  geom_boxplot(show.legend = T) + 
  facet_wrap(vars(visit), nrow=2) +
  xlim(0,75) +
  theme_bw()
```

    Warning: Removed 5 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](Lab19_files/figure-commonmark/unnamed-chunk-18-1.png)

``` r
# Alternatively: 
igg |>
ggplot() +
  aes(MFI_normalised, antigen, col=infancy_vac ) +
  geom_boxplot(show.legend = T) + 
  xlim(0,75) +
  facet_wrap(vars(infancy_vac, visit), nrow=2)
```

    Warning: Removed 5 rows containing non-finite outside the scale range
    (`stat_boxplot()`).

![](Lab19_files/figure-commonmark/unnamed-chunk-18-2.png)

## Q15. Filter to pull out only two specific antigens for analysis and create a boxplot for each. You can chose any you like.

``` r
igg |>
  filter(antigen %in% c("PT", "OVA")) |>
  filter(visit %in% c(1:8)) |>
  ggplot() +
    aes(x = MFI_normalised, y = antigen, col = infancy_vac) +
  geom_boxplot(show.legend = TRUE) +
  facet_wrap(vars(visit), nrow=2) +
  theme_bw()
```

![](Lab19_files/figure-commonmark/unnamed-chunk-19-1.png)

## Q16. What do you notice about these two antigens time courses? What other antigens follow this trend of FIM2/3 and why?

The two antigens, PT and OVA, show different time courses in terms of
IgG antibody titers. PT shows a more pronounced increase in antibody
levels over time, particularly in the aP group, while OVA shows
relatively stable levels across visits. Other antigens that follow the
trend of FIM2/3 may include FHA and PRN, as they are also components of
the pertussis bacterium and are included in the aP vaccine. The
differences in immune response to these antigens may be due to their
immunogenicity and the specific immune pathways they activate.

## Q17. Do you see any clear difference in aP vs. wP responses?

``` r
igg |>
  filter(antigen %in% c("PT", "PRN", "FIM2/3", "OVA")) |>
  filter(visit %in% c(1:8)) |>
  ggplot() +
    aes(x = MFI_normalised, y = antigen, col = infancy_vac) +
  geom_boxplot(show.legend = TRUE) +
  facet_wrap(vars(visit), nrow=2) +
  theme_bw()
```

![](Lab19_files/figure-commonmark/unnamed-chunk-20-1.png)

``` r
# The resposne to PT seems to show a distinct difference between aP and wP groups, with the aP group showing lower antibody titers compared to the wP group on visits 4-6.
```

Lets finish this section by looking at the 2021 dataset IgG PT antigen
levels time-course:

``` r
abdata |> 
  filter(dataset == "2021_dataset") |> 
  filter(isotype == "IgG") |>
  filter(antigen == "PT") |>
  ggplot() +
    aes(x=planned_day_relative_to_boost,
        y=MFI_normalised,
        col=infancy_vac,
        group=subject_id) +
    geom_point() +
    geom_line() +
    geom_vline(xintercept=0, linetype="dashed") +
    geom_vline(xintercept=14, linetype="dashed") +
    labs(title="2021 dataset IgG PT", 
         subtitle = "Dashed lines indicate day 0 (pre-boost) and 14 (apparent peak levels)") +
    geom_smooth(method = "loess", se = FALSE, aes(group=infancy_vac))
```

    `geom_smooth()` using formula = 'y ~ x'

![](Lab19_files/figure-commonmark/unnamed-chunk-21-1.png)

# 5. Obtaining CMI-PB RNASeq data

``` r
url <- "https://www.cmi-pb.org/api/v2/rnaseq?versioned_ensembl_gene_id=eq.ENSG00000211896.7"
rna <- read_json(url, simplifyVector = TRUE)
head(rna)
```

      versioned_ensembl_gene_id specimen_id raw_count      tpm
    1         ENSG00000211896.7         344     18613  929.640
    2         ENSG00000211896.7         243      2011  112.584
    3         ENSG00000211896.7         261      2161  124.759
    4         ENSG00000211896.7         282      2428  138.292
    5         ENSG00000211896.7         345     51963 2946.136
    6         ENSG00000211896.7         244     49652 2356.749

``` r
dim(rna)
```

    [1] 360   4

``` r
# meta <- inner_join(specimen, subject)
rna_with_meta <- inner_join(rna, meta)
```

    Joining with `by = join_by(specimen_id)`

``` r
head(rna_with_meta)
```

      versioned_ensembl_gene_id specimen_id raw_count      tpm subject_id
    1         ENSG00000211896.7         344     18613  929.640         44
    2         ENSG00000211896.7         243      2011  112.584         31
    3         ENSG00000211896.7         261      2161  124.759         33
    4         ENSG00000211896.7         282      2428  138.292         36
    5         ENSG00000211896.7         345     51963 2946.136         44
    6         ENSG00000211896.7         244     49652 2356.749         31
      actual_day_relative_to_boost planned_day_relative_to_boost specimen_type
    1                            3                             3         Blood
    2                            3                             3         Blood
    3                           92                           120         Blood
    4                            1                             1         Blood
    5                            7                             7         Blood
    6                            7                             7         Blood
      visit infancy_vac biological_sex              ethnicity               race
    1     3          aP         Female     Hispanic or Latino More Than One Race
    2     3          wP         Female Not Hispanic or Latino              Asian
    3     7          wP           Male     Hispanic or Latino More Than One Race
    4     2          aP         Female     Hispanic or Latino              White
    5     4          aP         Female     Hispanic or Latino More Than One Race
    6     4          wP         Female Not Hispanic or Latino              Asian
      year_of_birth date_of_boost      dataset      age age_at_boost
    1    1998-01-01    2016-11-07 2020_dataset 28.92266     18.85010
    2    1989-01-01    2016-09-26 2020_dataset 37.92197     27.73443
    3    1990-01-01    2016-10-10 2020_dataset 36.92266     26.77344
    4    1997-01-01    2016-10-24 2020_dataset 29.92197     19.81109
    5    1998-01-01    2016-11-07 2020_dataset 28.92266     18.85010
    6    1989-01-01    2016-09-26 2020_dataset 37.92197     27.73443

``` r
dim(meta)
```

    [1] 1503   15

``` r
dim(rna_with_meta)
```

    [1] 360  18

## Q18. Make a plot of the time course of gene expression for IGHG1 gene (i.e. a plot of visit vs. tpm).

``` r
ggplot(rna_with_meta) +
  aes(x = visit, y = tpm, group=subject_id) +
  geom_point() +
  geom_line(alpha=0.2)
```

![](Lab19_files/figure-commonmark/unnamed-chunk-23-1.png)

## Q19.: Change your last plot to use x axis of planned_day_relative_to_boost and filter to include only days less than 100. What do you notice about the expression of this gene (i.e. when is it at it’s maximum level)?

``` r
rna_with_meta |>
  filter(planned_day_relative_to_boost < 100) |>
  ggplot() +
    aes(x = planned_day_relative_to_boost, y = tpm, group=subject_id) +
    geom_point() +
    geom_line(alpha=0.2)
```

![](Lab19_files/figure-commonmark/unnamed-chunk-24-1.png)

``` r
# In general, the gene peaks around day 7 to 14 after the boost.
```

## Q20. Does this pattern in time match the trend of antibody titer data? If not, why not? What peaks first gene expression or antibody levels?

Yes, the pattern in time for IGHG1 gene expression does match the trend
of antibody titer data. The gene expression peaks first, around day 7 to
14 after the boost, which coincides with peak antibody titers according
to the plots for Q15. This is consistent with the biological process
where gene expression leads to the production of antibodies, and thus,
the peak in gene expression precedes the peak in antibody levels.
