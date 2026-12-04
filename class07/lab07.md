# Lab07
Yushi Li

## Background

Today we will explore some unsupervised machine learning methods that
are very popular in bioinformatics, including clustering and
dimensionality reduction methods.

## K-means clustering

The main function in “base R” for K-means is called ‘kmeans()’.

First, let’s make up some data to cluster where we know what the answer
should be. We can use ‘rnorm()’ function.

``` r
hist(rnorm(n=10000, sd = 1))
```

![](lab07_files/figure-commonmark/unnamed-chunk-1-1.png)

``` r
hist(rnorm(n=10000, mean = 3))
```

![](lab07_files/figure-commonmark/unnamed-chunk-1-2.png)

``` r
hist(rnorm(n=10000, sd = 100))
```

![](lab07_files/figure-commonmark/unnamed-chunk-1-3.png)

Q. Return 30 numbers centered at +3 and another 30 centered at -3.

``` r
hist(rnorm(30, mean = 3))
```

![](lab07_files/figure-commonmark/unnamed-chunk-2-1.png)

``` r
hist(rnorm(30, mean = -3))
```

![](lab07_files/figure-commonmark/unnamed-chunk-2-2.png)

``` r
hist(c(rnorm(30, mean = 3), rnorm(30, mean = -3)))
```

![](lab07_files/figure-commonmark/unnamed-chunk-2-3.png)

``` r
x <- c(rnorm(30, mean = 3), rnorm(30, mean = -3))
y <- rev(x)
z <- cbind(x, y)
z
```

                   x          y
     [1,]  2.6753685 -2.3273169
     [2,]  3.6487940 -4.9399304
     [3,]  5.7136828 -2.7280500
     [4,]  1.8772185 -3.9223221
     [5,]  3.9895433 -3.2284733
     [6,]  3.5307365 -3.1344743
     [7,]  3.1254155 -2.2820853
     [8,]  2.5019736 -3.2647959
     [9,]  3.3121457 -2.9042726
    [10,]  2.5018967 -3.0372079
    [11,]  3.7406885 -0.5128774
    [12,]  4.4286394 -2.7274253
    [13,]  4.6182993 -0.8975246
    [14,]  2.6851682 -4.9922555
    [15,]  2.4420437 -1.8081486
    [16,]  1.3277637 -3.3008631
    [17,]  4.5009638 -1.5875449
    [18,]  1.9032679 -3.1618685
    [19,]  2.6060216 -4.4099790
    [20,]  2.6527412 -5.1242293
    [21,]  3.7884364 -2.2992003
    [22,]  3.1015838 -0.2407847
    [23,]  2.3340770 -4.0742121
    [24,]  2.5082040 -3.6043815
    [25,]  2.3261798 -3.5273220
    [26,]  2.7775637 -1.7099700
    [27,]  3.9928167 -3.8484443
    [28,]  3.2172613 -4.7623251
    [29,]  3.2414499 -3.4832924
    [30,]  3.2601830 -3.6512896
    [31,] -3.6512896  3.2601830
    [32,] -3.4832924  3.2414499
    [33,] -4.7623251  3.2172613
    [34,] -3.8484443  3.9928167
    [35,] -1.7099700  2.7775637
    [36,] -3.5273220  2.3261798
    [37,] -3.6043815  2.5082040
    [38,] -4.0742121  2.3340770
    [39,] -0.2407847  3.1015838
    [40,] -2.2992003  3.7884364
    [41,] -5.1242293  2.6527412
    [42,] -4.4099790  2.6060216
    [43,] -3.1618685  1.9032679
    [44,] -1.5875449  4.5009638
    [45,] -3.3008631  1.3277637
    [46,] -1.8081486  2.4420437
    [47,] -4.9922555  2.6851682
    [48,] -0.8975246  4.6182993
    [49,] -2.7274253  4.4286394
    [50,] -0.5128774  3.7406885
    [51,] -3.0372079  2.5018967
    [52,] -2.9042726  3.3121457
    [53,] -3.2647959  2.5019736
    [54,] -2.2820853  3.1254155
    [55,] -3.1344743  3.5307365
    [56,] -3.2284733  3.9895433
    [57,] -3.9223221  1.8772185
    [58,] -2.7280500  5.7136828
    [59,] -4.9399304  3.6487940
    [60,] -2.3273169  2.6753685

``` r
z1 <- rbind(x,y)
z1
```

           [,1]      [,2]      [,3]      [,4]      [,5]      [,6]      [,7]
    x  2.675368  3.648794  5.713683  1.877219  3.989543  3.530736  3.125416
    y -2.327317 -4.939930 -2.728050 -3.922322 -3.228473 -3.134474 -2.282085
           [,8]      [,9]     [,10]      [,11]     [,12]      [,13]     [,14]
    x  2.501974  3.312146  2.501897  3.7406885  4.428639  4.6182993  2.685168
    y -3.264796 -2.904273 -3.037208 -0.5128774 -2.727425 -0.8975246 -4.992255
          [,15]     [,16]     [,17]     [,18]     [,19]     [,20]     [,21]
    x  2.442044  1.327764  4.500964  1.903268  2.606022  2.652741  3.788436
    y -1.808149 -3.300863 -1.587545 -3.161868 -4.409979 -5.124229 -2.299200
           [,22]     [,23]     [,24]     [,25]     [,26]     [,27]     [,28]
    x  3.1015838  2.334077  2.508204  2.326180  2.777564  3.992817  3.217261
    y -0.2407847 -4.074212 -3.604382 -3.527322 -1.709970 -3.848444 -4.762325
          [,29]     [,30]     [,31]     [,32]     [,33]     [,34]     [,35]
    x  3.241450  3.260183 -3.651290 -3.483292 -4.762325 -3.848444 -1.709970
    y -3.483292 -3.651290  3.260183  3.241450  3.217261  3.992817  2.777564
          [,36]     [,37]     [,38]      [,39]     [,40]     [,41]     [,42]
    x -3.527322 -3.604382 -4.074212 -0.2407847 -2.299200 -5.124229 -4.409979
    y  2.326180  2.508204  2.334077  3.1015838  3.788436  2.652741  2.606022
          [,43]     [,44]     [,45]     [,46]     [,47]      [,48]     [,49]
    x -3.161868 -1.587545 -3.300863 -1.808149 -4.992255 -0.8975246 -2.727425
    y  1.903268  4.500964  1.327764  2.442044  2.685168  4.6182993  4.428639
           [,50]     [,51]     [,52]     [,53]     [,54]     [,55]     [,56]
    x -0.5128774 -3.037208 -2.904273 -3.264796 -2.282085 -3.134474 -3.228473
    y  3.7406885  2.501897  3.312146  2.501974  3.125416  3.530736  3.989543
          [,57]     [,58]     [,59]     [,60]
    x -3.922322 -2.728050 -4.939930 -2.327317
    y  1.877219  5.713683  3.648794  2.675368

``` r
plot(z)
```

![](lab07_files/figure-commonmark/unnamed-chunk-2-4.png)

Now we try a K-mean on z

``` r
k <- kmeans(z, 2)
k
```

    K-means clustering with 2 clusters of sizes 30, 30

    Cluster means:
              x         y
    1  3.144338 -3.049762
    2 -3.049762  3.144338

    Clustering vector:
     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

    Within cluster sum of squares by cluster:
    [1] 71.9867 71.9867
     (between_SS / total_SS =  88.9 %)

    Available components:

    [1] "cluster"      "centers"      "totss"        "withinss"     "tot.withinss"
    [6] "betweenss"    "size"         "iter"         "ifault"      

Q. How do you get at the main clustering result (i.e. the “clustering
vector” a.k.a. “membership vector”)

``` r
k$cluster
```

     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

``` r
k$centers
```

              x         y
    1  3.144338 -3.049762
    2 -3.049762  3.144338

Q. Make a results figure showing our data colored by cluster membership.
Bonus point: add the cluster centers in a different color

``` r
plot(z, col=k$cluster)
points(k$centers, col="blue", pch=15, cex=2)
```

![](lab07_files/figure-commonmark/unnamed-chunk-5-1.png)

Q. Run Kmeans and cluster into 4

``` r
k4 <- kmeans(z, 4)
k4
```

    K-means clustering with 4 clusters of sizes 15, 7, 30, 8

    Cluster means:
              x         y
    1  2.572813 -3.950418
    2  4.108000 -2.981477
    3 -3.049762  3.144338
    4  3.372741 -1.420782

    Clustering vector:
     [1] 4 1 2 1 2 2 4 1 2 1 4 2 4 1 4 1 4 1 1 1 2 4 1 1 1 4 2 1 1 1 3 3 3 3 3 3 3 3
    [39] 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3 3

    Within cluster sum of squares by cluster:
    [1] 12.410146  5.213341 71.986703  9.116770
     (between_SS / total_SS =  92.4 %)

    Available components:

    [1] "cluster"      "centers"      "totss"        "withinss"     "tot.withinss"
    [6] "betweenss"    "size"         "iter"         "ifault"      

``` r
plot(z, col=k4$cluster)
points(k4$centers, col="blue", pch=15, cex=2)
```

![](lab07_files/figure-commonmark/unnamed-chunk-6-1.png)

Q. Run kmeans with different values of ‘centers’ between 1 and 10.

``` r
ans <- NULL
for(i in 1:10){
  cat(i,"\n")
  k <- kmeans(z, centers = i)
  plot(z, col=kmeans(z, centers = i)$cluster)
  points(kmeans(z, centers = i)$centers, col="blue", pch=15, cex=2)
  ans <- c(ans,k$tot.withinss)
}
```

    1 

![](lab07_files/figure-commonmark/unnamed-chunk-7-1.png)

    2 

![](lab07_files/figure-commonmark/unnamed-chunk-7-2.png)

    3 

![](lab07_files/figure-commonmark/unnamed-chunk-7-3.png)

    4 

![](lab07_files/figure-commonmark/unnamed-chunk-7-4.png)

    5 

![](lab07_files/figure-commonmark/unnamed-chunk-7-5.png)

    6 

![](lab07_files/figure-commonmark/unnamed-chunk-7-6.png)

    7 

![](lab07_files/figure-commonmark/unnamed-chunk-7-7.png)

    8 

![](lab07_files/figure-commonmark/unnamed-chunk-7-8.png)

    9 

![](lab07_files/figure-commonmark/unnamed-chunk-7-9.png)

    10 

![](lab07_files/figure-commonmark/unnamed-chunk-7-10.png)

``` r
# elbow plot of ans:
plot(ans, type="o")
```

![](lab07_files/figure-commonmark/unnamed-chunk-7-11.png)

``` r
# The accuracy gets significantly better when going from 1 center to 2 centers, but minimal improvement after 2 centers.
```

## Hierarchical Clustering

The main function for hierarchical clustering is base R is ‘hclust()’.

This function does not take our “raw” data for clustering. Rather, you
must provide it with a “distance matrix”.

``` r
#Calculating distances
d <- dist(z) #Calculates the Euclidean distance.
hc <- hclust(d)
hc
```


    Call:
    hclust(d = d)

    Cluster method   : complete 
    Distance         : euclidean 
    Number of objects: 60 

``` r
plot(hc)
abline(h=8, col="red")
```

![](lab07_files/figure-commonmark/unnamed-chunk-8-1.png)

``` r
# notice the height indicates how different the clusters are at each level.
```

We can “cut” our dendrogram tree at a given height to yield groupings
(i.e. clusters). In R we do this w/ the ‘cutree()’ function

``` r
cutree(hc, h=8)
```

     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

We can also run ‘cutree()’ with ‘k=2’ instead of a given ‘h=’ height
value.

``` r
grps <- cutree(hc, k=2) #the input "k" specifies the desired number of groups
grps
```

     [1] 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 1 2 2 2 2 2 2 2 2
    [39] 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2 2

Q. Make a results figure of data ‘z’ colored by our hierarchical
clusters

``` r
plot(z, col=grps)
```

![](lab07_files/figure-commonmark/unnamed-chunk-11-1.png)

## PCA analysis of UK food data

Here we play w/ PCA analysis using a funny dataset to show that Northern
Irelanders are not like the Brits. \###Import data

``` r
url <- "https://tinyurl.com/UK-foods"
x <- read.csv(url, row.names = 1) # turn the 1st column into row names
```

Q1. How many rows and columns are in x?

``` r
nrow(x)
```

    [1] 17

``` r
ncol(x)
```

    [1] 4

``` r
rownames(x)
```

     [1] "Cheese"              "Carcass_meat "       "Other_meat "        
     [4] "Fish"                "Fats_and_oils "      "Sugars"             
     [7] "Fresh_potatoes "     "Fresh_Veg "          "Other_Veg "         
    [10] "Processed_potatoes " "Processed_Veg "      "Fresh_fruit "       
    [13] "Cereals "            "Beverages"           "Soft_drinks "       
    [16] "Alcoholic_drinks "   "Confectionery "     

``` r
colnames(x)
```

    [1] "England"   "Wales"     "Scotland"  "N.Ireland"

``` r
head(x,6)
```

                   England Wales Scotland N.Ireland
    Cheese             105   103      103        66
    Carcass_meat       245   227      242       267
    Other_meat         685   803      750       586
    Fish               147   160      122        93
    Fats_and_oils      193   235      184       209
    Sugars             156   175      147       139

``` r
dim(x)
```

    [1] 17  4

Q2. Which approach to solving the “row-names problem” mentioned above do
you prefer and why? It is better to define the first column as row names
because that prevents future alterations from accidentally deleting
them.

``` r
barplot(as.matrix(x), beside = T, col=rainbow(nrow(x)))
```

![](lab07_files/figure-commonmark/unnamed-chunk-14-1.png)

``` r
barplot(as.matrix(x), beside = F, col=rainbow(nrow(x)))
```

![](lab07_files/figure-commonmark/unnamed-chunk-14-2.png)

Make aplot that is somewhat “useful” for differentiating different
countries

``` r
pairs(x, col=rainbow(nrow(x)), pch=16)
```

![](lab07_files/figure-commonmark/unnamed-chunk-15-1.png)

``` r
# install.packages("pheatmap")
library(pheatmap)
pheatmap(x)
```

![](lab07_files/figure-commonmark/unnamed-chunk-16-1.png)

The heatmap is still pretty unintuitive to interpret due to the many
dimensions. PCA analysis would solve this problem.

## PCA to the rescue

The main function in base R is ‘prcomp()’. For this function, we will
need to transpose our data so we analyze the foods, not the countries.

``` r
# transpose our dataframe
xt <- t(x)
pca <- prcomp(xt)
pca
```

    Standard deviations (1, .., p=4):
    [1] 3.241502e+02 2.127478e+02 7.387622e+01 2.921348e-14

    Rotation (n x k) = (17 x 4):
                                 PC1          PC2         PC3          PC4
    Cheese              -0.056955380  0.016012850  0.02394295 -0.409382587
    Carcass_meat         0.047927628  0.013915823  0.06367111  0.729481922
    Other_meat          -0.258916658 -0.015331138 -0.55384854  0.331001134
    Fish                -0.084414983 -0.050754947  0.03906481  0.022375878
    Fats_and_oils       -0.005193623 -0.095388656 -0.12522257  0.034512161
    Sugars              -0.037620983 -0.043021699 -0.03605745  0.024943337
    Fresh_potatoes       0.401402060 -0.715017078 -0.20668248  0.021396007
    Fresh_Veg           -0.151849942 -0.144900268  0.21382237  0.001606882
    Other_Veg           -0.243593729 -0.225450923 -0.05332841  0.031153231
    Processed_potatoes  -0.026886233  0.042850761 -0.07364902 -0.017379680
    Processed_Veg       -0.036488269 -0.045451802  0.05289191  0.021250980
    Fresh_fruit         -0.632640898 -0.177740743  0.40012865  0.227657348
    Cereals             -0.047702858 -0.212599678 -0.35884921  0.100043319
    Beverages           -0.026187756 -0.030560542 -0.04135860 -0.018382072
    Soft_drinks          0.232244140  0.555124311 -0.16942648  0.222319484
    Alcoholic_drinks    -0.463968168  0.113536523 -0.49858320 -0.273126013
    Confectionery       -0.029650201  0.005949921 -0.05232164  0.001890737

We can see how well our PCs are doing

``` r
summary(pca)
```

    Importance of components:
                                PC1      PC2      PC3       PC4
    Standard deviation     324.1502 212.7478 73.87622 2.921e-14
    Proportion of Variance   0.6744   0.2905  0.03503 0.000e+00
    Cumulative Proportion    0.6744   0.9650  1.00000 1.000e+00

Let’s do some plotting

``` r
library(ggplot2)
ggplot(pca$x) +
  aes(PC1, PC2, label=rownames(pca$x)) +
  geom_point(col=c("orange","red","skyblue", "darkgreen"))
```

![](lab07_files/figure-commonmark/unnamed-chunk-19-1.png)

Finally, let’s plot the variable “loadings” to see which foods
contributed the most/least to each PC

``` r
pca$rotation
```

                                 PC1          PC2         PC3          PC4
    Cheese              -0.056955380  0.016012850  0.02394295 -0.409382587
    Carcass_meat         0.047927628  0.013915823  0.06367111  0.729481922
    Other_meat          -0.258916658 -0.015331138 -0.55384854  0.331001134
    Fish                -0.084414983 -0.050754947  0.03906481  0.022375878
    Fats_and_oils       -0.005193623 -0.095388656 -0.12522257  0.034512161
    Sugars              -0.037620983 -0.043021699 -0.03605745  0.024943337
    Fresh_potatoes       0.401402060 -0.715017078 -0.20668248  0.021396007
    Fresh_Veg           -0.151849942 -0.144900268  0.21382237  0.001606882
    Other_Veg           -0.243593729 -0.225450923 -0.05332841  0.031153231
    Processed_potatoes  -0.026886233  0.042850761 -0.07364902 -0.017379680
    Processed_Veg       -0.036488269 -0.045451802  0.05289191  0.021250980
    Fresh_fruit         -0.632640898 -0.177740743  0.40012865  0.227657348
    Cereals             -0.047702858 -0.212599678 -0.35884921  0.100043319
    Beverages           -0.026187756 -0.030560542 -0.04135860 -0.018382072
    Soft_drinks          0.232244140  0.555124311 -0.16942648  0.222319484
    Alcoholic_drinks    -0.463968168  0.113536523 -0.49858320 -0.273126013
    Confectionery       -0.029650201  0.005949921 -0.05232164  0.001890737

``` r
ggplot(pca$rotation) +
  aes(x = PC1, y = reorder(rownames(pca$rotation), PC1)) +
  geom_col(fill="skyblue") +
  xlab("PC1 Loading Score") + 
  ylab("") +
  theme_bw() +
  theme(axis.text.y = element_text(size = 9))
```

![](lab07_files/figure-commonmark/unnamed-chunk-20-1.png)
