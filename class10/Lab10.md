# Lab10 Candy Mini-Project
Yushi Li

## Background

## Data import

Reading the csv file

``` r
candy_file <- "candy-data.csv"

candy = read.csv(candy_file, row.names="competitorname")
head(candy)
```

                 chocolate fruity caramel peanutyalmondy nougat crispedricewafer
    100 Grand            1      0       1              0      0                1
    3 Musketeers         1      0       0              0      1                0
    One dime             0      0       0              0      0                0
    One quarter          0      0       0              0      0                0
    Air Heads            0      1       0              0      0                0
    Almond Joy           1      0       0              1      0                0
                 hard bar pluribus sugarpercent pricepercent winpercent
    100 Grand       0   1        0        0.732        0.860   66.97173
    3 Musketeers    0   1        0        0.604        0.511   67.60294
    One dime        0   0        0        0.011        0.116   32.26109
    One quarter     0   0        0        0.011        0.511   46.11650
    Air Heads       0   0        0        0.906        0.511   52.34146
    Almond Joy      0   1        0        0.465        0.767   50.34755

Q1. How many different candy types are in this dataset?

``` r
nrow(candy)
```

    [1] 85

Q2. How many fruity candy types are in the dataset?

``` r
sum(candy$fruity)
```

    [1] 38

What is your favorite?

``` r
candy["Twix",]$winpercent
```

    [1] 81.64291

``` r
library(dplyr)
```


    Attaching package: 'dplyr'

    The following objects are masked from 'package:stats':

        filter, lag

    The following objects are masked from 'package:base':

        intersect, setdiff, setequal, union

``` r
candy |> 
  filter(row.names(candy)=="Twix") |> 
  select(winpercent)
```

         winpercent
    Twix   81.64291

Q3. What is your favorite candy (other than Twix) in the dataset and
what is it’s winpercent value?

``` r
candy |>
  filter(row.names(candy)=="Haribo Sour Bears") |>
  select(winpercent)
```

                      winpercent
    Haribo Sour Bears   51.41243

Q4. What is the winpercent value for “Kit Kat”?

``` r
candy |>
  filter(row.names(candy)=="Kit Kat") |>
  select(winpercent)
```

            winpercent
    Kit Kat    76.7686

Q5. What is the winpercent value for “Tootsie Roll Snack Bars”?

``` r
candy |>
  filter(row.names(candy)=="Tootsie Roll Snack Bars") |>
  select(winpercent)
```

                            winpercent
    Tootsie Roll Snack Bars    49.6535

skim() function

``` r
# install.packages("skimr")
# skimr::skim() # use this to only install that one function from the package!
library("skimr")
skim(candy)
```

|                                                  |       |
|:-------------------------------------------------|:------|
| Name                                             | candy |
| Number of rows                                   | 85    |
| Number of columns                                | 12    |
| \_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_   |       |
| Column type frequency:                           |       |
| numeric                                          | 12    |
| \_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_\_ |       |
| Group variables                                  | None  |

Data summary

**Variable type: numeric**

| skim_variable | n_missing | complete_rate | mean | sd | p0 | p25 | p50 | p75 | p100 | hist |
|:---|---:|---:|---:|---:|---:|---:|---:|---:|---:|:---|
| chocolate | 0 | 1 | 0.44 | 0.50 | 0.00 | 0.00 | 0.00 | 1.00 | 1.00 | ▇▁▁▁▆ |
| fruity | 0 | 1 | 0.45 | 0.50 | 0.00 | 0.00 | 0.00 | 1.00 | 1.00 | ▇▁▁▁▆ |
| caramel | 0 | 1 | 0.16 | 0.37 | 0.00 | 0.00 | 0.00 | 0.00 | 1.00 | ▇▁▁▁▂ |
| peanutyalmondy | 0 | 1 | 0.16 | 0.37 | 0.00 | 0.00 | 0.00 | 0.00 | 1.00 | ▇▁▁▁▂ |
| nougat | 0 | 1 | 0.08 | 0.28 | 0.00 | 0.00 | 0.00 | 0.00 | 1.00 | ▇▁▁▁▁ |
| crispedricewafer | 0 | 1 | 0.08 | 0.28 | 0.00 | 0.00 | 0.00 | 0.00 | 1.00 | ▇▁▁▁▁ |
| hard | 0 | 1 | 0.18 | 0.38 | 0.00 | 0.00 | 0.00 | 0.00 | 1.00 | ▇▁▁▁▂ |
| bar | 0 | 1 | 0.25 | 0.43 | 0.00 | 0.00 | 0.00 | 0.00 | 1.00 | ▇▁▁▁▂ |
| pluribus | 0 | 1 | 0.52 | 0.50 | 0.00 | 0.00 | 1.00 | 1.00 | 1.00 | ▇▁▁▁▇ |
| sugarpercent | 0 | 1 | 0.48 | 0.28 | 0.01 | 0.22 | 0.47 | 0.73 | 0.99 | ▇▇▇▇▆ |
| pricepercent | 0 | 1 | 0.47 | 0.29 | 0.01 | 0.26 | 0.47 | 0.65 | 0.98 | ▇▇▇▇▆ |
| winpercent | 0 | 1 | 50.32 | 14.71 | 22.45 | 39.14 | 47.83 | 59.86 | 84.18 | ▃▇▆▅▂ |

From your use of the skim() function use the output to answer the
following:

Q6. Is there any variable/column that looks to be on a different scale
to the majority of the other columns in the dataset? “winpercent” seems
to be on a different scale.

Q7. What do you think a zero and one represent for the candy\$chocolate
column?

``` r
candy$chocolate
```

     [1] 1 1 0 0 0 1 1 0 0 0 1 0 0 0 0 0 0 0 0 0 0 0 1 1 1 1 0 1 1 0 0 0 1 1 0 1 1 1
    [39] 1 1 1 0 1 1 0 0 0 1 0 0 0 1 1 1 1 0 1 0 0 1 0 0 1 0 1 1 0 0 0 0 0 0 0 0 1 1
    [77] 1 1 0 1 0 0 0 0 1

1 means the candy is a chocolate; 0 means the candy is not a chocolate.

## Exploratory analysis

Q8. Plot a histogram of winpercent values using both base R and ggplot2.

``` r
hist(candy$winpercent) 
```

![](Lab10_files/figure-commonmark/unnamed-chunk-10-1.png)

``` r
library(ggplot2)

ggplot(candy, aes(winpercent)) +
  geom_histogram(bins=15)
```

![](Lab10_files/figure-commonmark/unnamed-chunk-10-2.png)

Q9. Is the distribution of winpercent values symmetrical? It is not very
symmetrical. It has a slight skew to the right.

Q10. Is the center of the distribution above or below 50%? The center is
below 50%.

``` r
median(candy$winpercent)
```

    [1] 47.82975

``` r
mean(candy$winpercent)
```

    [1] 50.31676

``` r
summary(candy$winpercent)
```

       Min. 1st Qu.  Median    Mean 3rd Qu.    Max. 
      22.45   39.14   47.83   50.32   59.86   84.18 

Q11. On average is chocolate candy higher or lower ranked than fruit
candy?

``` r
choco.win <- candy$winpercent[as.logical(candy$chocolate)]
fruit.win <- candy$winpercent[as.logical(candy$fruity)]
choco.mean <- mean(choco.win)
fruit.mean <- mean(fruit.win)
choco.mean
```

    [1] 60.92153

``` r
fruit.mean
```

    [1] 44.11974

``` r
choco.mean >= fruit.mean
```

    [1] TRUE

Chocolate candy is much higher ranked than fruity candy on average.

Q12. Is this difference statistically significant?

``` r
ttest <- t.test(choco.win,fruit.win)
ttest$p.value
```

    [1] 2.871378e-08

Yes, p = 2.871e-8.

## Some interesting plots

Q13. What are the five least liked candy types in this set?

``` r
head(candy[order(candy$winpercent,decreasing = F),], n=5)
```

                       chocolate fruity caramel peanutyalmondy nougat
    Nik L Nip                  0      1       0              0      0
    Boston Baked Beans         0      0       0              1      0
    Chiclets                   0      1       0              0      0
    Super Bubble               0      1       0              0      0
    Jawbusters                 0      1       0              0      0
                       crispedricewafer hard bar pluribus sugarpercent pricepercent
    Nik L Nip                         0    0   0        1        0.197        0.976
    Boston Baked Beans                0    0   0        1        0.313        0.511
    Chiclets                          0    0   0        1        0.046        0.325
    Super Bubble                      0    0   0        0        0.162        0.116
    Jawbusters                        0    1   0        1        0.093        0.511
                       winpercent
    Nik L Nip            22.44534
    Boston Baked Beans   23.41782
    Chiclets             24.52499
    Super Bubble         27.30386
    Jawbusters           28.12744

Q14. What are the top 5 all time favorite candy types out of this set?

``` r
head(candy[order(candy$winpercent,decreasing = T),], n=5)
```

                              chocolate fruity caramel peanutyalmondy nougat
    Reese's Peanut Butter cup         1      0       0              1      0
    Reese's Miniatures                1      0       0              1      0
    Twix                              1      0       1              0      0
    Kit Kat                           1      0       0              0      0
    Snickers                          1      0       1              1      1
                              crispedricewafer hard bar pluribus sugarpercent
    Reese's Peanut Butter cup                0    0   0        0        0.720
    Reese's Miniatures                       0    0   0        0        0.034
    Twix                                     1    0   1        0        0.546
    Kit Kat                                  1    0   1        0        0.313
    Snickers                                 0    0   1        0        0.546
                              pricepercent winpercent
    Reese's Peanut Butter cup        0.651   84.18029
    Reese's Miniatures               0.279   81.86626
    Twix                             0.906   81.64291
    Kit Kat                          0.511   76.76860
    Snickers                         0.651   76.67378

Q15. Make a first barplot of candy ranking based on winpercent values.

``` r
ggplot(candy) +
  aes(winpercent, rownames(candy)) +
  geom_col()
```

![](Lab10_files/figure-commonmark/unnamed-chunk-16-1.png)

Q16. This is quite ugly, use the reorder() function to get the bars
sorted by winpercent?

``` r
ggplot(candy) +
  aes(winpercent, reorder(rownames(candy),winpercent)) +
  geom_col()
```

![](Lab10_files/figure-commonmark/unnamed-chunk-17-1.png)

Adding some informative color

``` r
my_cols <- rep("black", nrow(candy))
my_cols[as.logical(candy$chocolate)] <- "chocolate"
my_cols[as.logical(candy$fruity)] <- "darkgreen"
my_cols[as.logical(candy$bar)] <- "darkred"

ggplot(candy) +
  aes(winpercent, reorder(rownames(candy),winpercent)) +
  geom_col(fill=my_cols) +
  ylab("")
```

![](Lab10_files/figure-commonmark/unnamed-chunk-18-1.png)

The y labels are too close together. Let’s make them more readable:

``` r
ggsave("candy_barplot.png", height = 15, width = 10)
```

![“Clearer bar plot of candy”](%22candy_barplot.png%22)

Now, for the first time, using this plot we can answer questions like:

Q17. What is the worst ranked chocolate candy? Sixlets

Q18. What is the best ranked fruity candy? Starburst

## Correlation analysis

Plot of winpercent vs pricepercent - what is the best bang for your
buck?

``` r
ggplot(candy) +
  aes(winpercent, pricepercent, labels=row.names(candy)) +
  geom_point(col=my_cols) +
  ggrepel::geom_text_repel(force = 10, col=my_cols)
```

![](Lab10_files/figure-commonmark/unnamed-chunk-20-1.png)

Q19. Which candy type is the highest ranked in terms of winpercent for
the least money - i.e. offers the most bang for your buck? Reese’s
Miniatures.

Q20. What are the top 5 most expensive candy types in the dataset and of
these which is the least popular?

``` r
head(candy[order(candy$pricepercent,decreasing = T),], n=5)
```

                             chocolate fruity caramel peanutyalmondy nougat
    Nik L Nip                        0      1       0              0      0
    Nestle Smarties                  1      0       0              0      0
    Ring pop                         0      1       0              0      0
    Hershey's Krackel                1      0       0              0      0
    Hershey's Milk Chocolate         1      0       0              0      0
                             crispedricewafer hard bar pluribus sugarpercent
    Nik L Nip                               0    0   0        1        0.197
    Nestle Smarties                         0    0   0        1        0.267
    Ring pop                                0    1   0        0        0.732
    Hershey's Krackel                       1    0   1        0        0.430
    Hershey's Milk Chocolate                0    0   1        0        0.430
                             pricepercent winpercent
    Nik L Nip                       0.976   22.44534
    Nestle Smarties                 0.976   37.88719
    Ring pop                        0.965   35.29076
    Hershey's Krackel               0.918   62.28448
    Hershey's Milk Chocolate        0.918   56.49050

Most expensive, least popular: Nik L Nip.

Q21. Make a barplot again with geom_col() this time using pricepercent
and then improve this step by step, first ordering the x-axis by value
and finally making a so called “dot chat” or “lollipop” chart by
swapping geom_col() for geom_point() + geom_segment().

``` r
# Make a lollipop chart of pricepercent
ggplot(candy) +
  aes(pricepercent, reorder(rownames(candy), pricepercent)) +
  geom_segment(aes(yend = reorder(rownames(candy), pricepercent), 
                   xend = 0), col="gray40") +
   geom_point(col=my_cols) +
  ylab("")
```

![](Lab10_files/figure-commonmark/unnamed-chunk-22-1.png)

Correlation analysis

``` r
library(corrplot)
```

    corrplot 0.95 loaded

``` r
cij <- cor(candy)
cij
```

                      chocolate      fruity     caramel peanutyalmondy      nougat
    chocolate         1.0000000 -0.74172106  0.24987535     0.37782357  0.25489183
    fruity           -0.7417211  1.00000000 -0.33548538    -0.39928014 -0.26936712
    caramel           0.2498753 -0.33548538  1.00000000     0.05935614  0.32849280
    peanutyalmondy    0.3778236 -0.39928014  0.05935614     1.00000000  0.21311310
    nougat            0.2548918 -0.26936712  0.32849280     0.21311310  1.00000000
    crispedricewafer  0.3412098 -0.26936712  0.21311310    -0.01764631 -0.08974359
    hard             -0.3441769  0.39067750 -0.12235513    -0.20555661 -0.13867505
    bar               0.5974211 -0.51506558  0.33396002     0.26041960  0.52297636
    pluribus         -0.3396752  0.29972522 -0.26958501    -0.20610932 -0.31033884
    sugarpercent      0.1041691 -0.03439296  0.22193335     0.08788927  0.12308135
    pricepercent      0.5046754 -0.43096853  0.25432709     0.30915323  0.15319643
    winpercent        0.6365167 -0.38093814  0.21341630     0.40619220  0.19937530
                     crispedricewafer        hard         bar    pluribus
    chocolate              0.34120978 -0.34417691  0.59742114 -0.33967519
    fruity                -0.26936712  0.39067750 -0.51506558  0.29972522
    caramel                0.21311310 -0.12235513  0.33396002 -0.26958501
    peanutyalmondy        -0.01764631 -0.20555661  0.26041960 -0.20610932
    nougat                -0.08974359 -0.13867505  0.52297636 -0.31033884
    crispedricewafer       1.00000000 -0.13867505  0.42375093 -0.22469338
    hard                  -0.13867505  1.00000000 -0.26516504  0.01453172
    bar                    0.42375093 -0.26516504  1.00000000 -0.59340892
    pluribus              -0.22469338  0.01453172 -0.59340892  1.00000000
    sugarpercent           0.06994969  0.09180975  0.09998516  0.04552282
    pricepercent           0.32826539 -0.24436534  0.51840654 -0.22079363
    winpercent             0.32467965 -0.31038158  0.42992933 -0.24744787
                     sugarpercent pricepercent winpercent
    chocolate          0.10416906    0.5046754  0.6365167
    fruity            -0.03439296   -0.4309685 -0.3809381
    caramel            0.22193335    0.2543271  0.2134163
    peanutyalmondy     0.08788927    0.3091532  0.4061922
    nougat             0.12308135    0.1531964  0.1993753
    crispedricewafer   0.06994969    0.3282654  0.3246797
    hard               0.09180975   -0.2443653 -0.3103816
    bar                0.09998516    0.5184065  0.4299293
    pluribus           0.04552282   -0.2207936 -0.2474479
    sugarpercent       1.00000000    0.3297064  0.2291507
    pricepercent       0.32970639    1.0000000  0.3453254
    winpercent         0.22915066    0.3453254  1.0000000

``` r
corrplot(cij)
```

![](Lab10_files/figure-commonmark/unnamed-chunk-23-1.png)

Q22. Examining this plot what two variables are anti-correlated
(i.e. have minus values)? Chocolate & fruity candy.

Q23. Use your corrplot result to make a prediction: which variables do
you expect will have the largest contributions (i.e. loadings) to PC1
(i.e., drive the most separation between candies along the first
principal component)? Bar.

## Principal component analysis

``` r
pca <- prcomp(candy, scale=T)
summary(pca)
```

    Importance of components:
                              PC1    PC2    PC3     PC4    PC5     PC6     PC7
    Standard deviation     2.0788 1.1378 1.1092 1.07533 0.9518 0.81923 0.81530
    Proportion of Variance 0.3601 0.1079 0.1025 0.09636 0.0755 0.05593 0.05539
    Cumulative Proportion  0.3601 0.4680 0.5705 0.66688 0.7424 0.79830 0.85369
                               PC8     PC9    PC10    PC11    PC12
    Standard deviation     0.74530 0.67824 0.62349 0.43974 0.39760
    Proportion of Variance 0.04629 0.03833 0.03239 0.01611 0.01317
    Cumulative Proportion  0.89998 0.93832 0.97071 0.98683 1.00000

A score plot of our first pca

``` r
ggplot(pca$x) +
  aes(PC1, PC2, labels = row.names(pca$x)) +
  geom_point(col=my_cols) +
  ggrepel::geom_text_repel(col=my_cols)
```

![](Lab10_files/figure-commonmark/unnamed-chunk-25-1.png)

And a nicer version of the plot

``` r
# Make a new data-frame with our PCA results and candy data
# install.packages("ggrepel")
library(ggrepel)
candy.pca <- cbind(candy, pca$x)

p <- ggplot(candy.pca) + 
        aes(x=PC1, y=PC2, labels = row.names(pca$x),
            size=candy$winpercent/100,  
            text=rownames(candy.pca),
            label=rownames(candy.pca)) +
        geom_point(col=my_cols)
p
```

![](Lab10_files/figure-commonmark/unnamed-chunk-26-1.png)

Q24. Complete the code to generate the “Halloween Candy PCA Space Map”
above. Be sure to have legable labels along with a plot title and
subtitle:

``` r
p + geom_text_repel(size=3.3, col=my_cols, max.overlaps = 7)  + 
  theme(legend.position = "none") +
  labs(title = "Halloween Candy PCA Space Map",
       subtitle = "Colored by type",
       caption = "data from 538")
```

![](Lab10_files/figure-commonmark/unnamed-chunk-27-1.png)

``` r
# install.packages("plotly")
library(plotly)
```

    Warning: package 'plotly' was built under R version 4.6.1


    Attaching package: 'plotly'

    The following object is masked from 'package:ggplot2':

        last_plot

    The following object is masked from 'package:stats':

        filter

    The following object is masked from 'package:graphics':

        layout

``` r
# ggplotly(p)
```

``` r
ggplot(pca$rotation) +
  aes(PC1, reorder(rownames(pca$rotation), PC1), fill = PC1) +
  geom_col() +
  ylab("")
```

![](Lab10_files/figure-commonmark/unnamed-chunk-29-1.png)

Q25. Complete the code to generate the loadings plot above. What
original variables are picked up strongly by PC1 in the positive
direction? Do these make sense to you? Where did you see this
relationship highlighted previously? Fruity is stronly positive. It
makes sense as it is consistent with the win percent analysis earlier.
Chocolate is closest to winpercent, fruity is furthest.

Q26. Based on your exploratory analysis, correlation findings, and PCA
results, what combination of characteristics appears to make a “winning”
candy? How do these different analyses (visualization, correlation, PCA)
support or complement each other in reaching this conclusion? Chocolate
& bar. The analyses supported each other.

## Mystery data set analysis

``` r
# Read a mystery 3D dataset - what could it be?
m <- read.csv("mystery.csv")
head(m)
```

         x    y    z
    1 40.6 28.3 -1.1
    2 40.1 30.4 -1.1
    3 40.7 31.1 -1.1
    4 42.0 30.4 -1.1
    5 43.5 28.3 -1.1
    6 37.5 28.3 14.5

``` r
library(scatterplot3d)
scatterplot3d(m)
```

![](Lab10_files/figure-commonmark/unnamed-chunk-31-1.png)

Q27. Hmm… can you tell what the mystery dataset represents from this 3D
plot? Hint: It is something that goes well with chocolate in Barry’s
opnion. A kettle of Tea? Milk? Tea with milk?

``` r
# Step 1: Compute the covariance matrix
cij <- cov(m)
cij
```

                 x           y           z
    x 2036.5727580 134.9131571  -0.2923907
    y  134.9131571 761.6970573   0.0343026
    z   -0.2923907   0.0343026 553.4070615

``` r
# Step 2: Eigen decomposition of the covariance matrix
ans <- eigen(cij)

eigenval <- ans$values   # variance captured by each PC
eigenvec <- ans$vectors  # the new axes (principal components)

# How much variance does each PC capture?
round(cumsum(eigenval) / sum(eigenval) * 100, 2)
```

    [1]  61.18  83.49 100.00

Q28. What percentage of the total variance is captured by the first two
principal components together? Does this seem like enough to get a
meaningful 2D representation of a 3D object? 83.49%

``` r
# Step 3: Project data onto the top 2 eigenvectors
scores <- as.matrix(m) %*% eigenvec[, 1:2]

# Set some colnames for easier plotting
colnames(scores) <- c("PC1", "PC2") 
```

``` r
ggplot(scores) +
  aes(PC1, PC2) +
  geom_point()
```

![](Lab10_files/figure-commonmark/unnamed-chunk-35-1.png)

Q29. What is the mystery dataset? Does it make sense that PCA was able
to recover a recognizable 2D view from 3D data? What has been “lost” in
the reduction from 3D to 2D? It is a tea pot! Yes, PCA makes a 3D
dataset interpretable at 2D. The orientation of object and the absolute
position have been lost.

``` r
# Verify with prcomp() - note no scaling needed here
p <- prcomp(m)
summary(p)
```

    Importance of components:
                               PC1     PC2     PC3
    Standard deviation     45.2846 27.3418 23.5246
    Proportion of Variance  0.6118  0.2230  0.1651
    Cumulative Proportion   0.6118  0.8349  1.0000

``` r
ggplot(p$x) +
  aes(PC1, PC2) +
  geom_point(size=2, col="steelblue", alpha=0.5) +
  labs(title="Mystery dataset: PCA projection",
       subtitle="3D structure recovered in 2D") +
  theme_bw()
```

![](Lab10_files/figure-commonmark/unnamed-chunk-37-1.png)

Q30. Do the results from prcomp() match your manual eigen decomposition?
The scores may differ in sign (direction) — this is normal and does not
affect interpretation. Why do you think this is? Yes they matched.
Because PCA is based on eigenvectors and eigenvalues.
