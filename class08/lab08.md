# lab08
Yushi Li

# Breast Cancer Mini-Project

## 1. Overview

The goal of this mini-project is for you to explore a complete analysis
using the unsupervised learning techniques covered in class. You’ll
extend what you’ve learned by combining PCA as a preprocessing step to
clustering using data that consist of measurements of cell nuclei of
human breast masses. This expands on our UK food and RNA-Seq analysis
from last day.

Features measured from the digitized images include:

radius: mean of distances from nucleus center to points on the
perimeter; texture: a measure of nucleus roughness taken from the
standard deviation of gray-scale values; perimeter: total boundary
length of the nucleus, area: total area of the nucleus; smoothness:
local variation in radius lengths, i.e. how “bumpy” the edge is;
compactness: measures how circular vs. irregular the shape is;
concavity: how deeply indented, and symmetry: how symmetric the nucleus
is. The standard error (\_se i.e. variability) and most extreme
(\_worst, i.e. largest) value for each measurement is also provided
along with a pathologist’s expert evaluation of the biopsy sample
(diagnosis i.e. benign (not cancerous) and malignant (cancerous)).

## 2. Exploratory data analysis

``` r
# Save your input data file into your Project directory
fna.data <- "WisconsinCancer.csv"

# Complete the following code to input the data and store as wisc.df
wisc.df <- read.csv(fna.data, row.names=1)
```

Remove first column

``` r
wisc.data <- wisc.df[,-1]
```

Create diagnosis vector

``` r
diagnosis <- factor(wisc.df$diagnosis)
```

Q1. How many observations are in this dataset?

``` r
nrow(wisc.df)
```

    [1] 569

Q2. How many of the observations have a malignant diagnosis?

``` r
sum(wisc.df$diagnosis=="M")
```

    [1] 212

``` r
# or use table()
table(wisc.df$diagnosis)
```


      B   M 
    357 212 

Q3. How many variables/features in the data are suffixed with \_mean?

``` r
column <- colnames(wisc.data)
column_positions <- grep("_mean", column)
length(column_positions)
```

    [1] 10

## 3. Principal Component Analysis

``` r
# Check column means and standard deviations
colMeans(wisc.data)
```

                radius_mean            texture_mean          perimeter_mean 
               1.412729e+01            1.928965e+01            9.196903e+01 
                  area_mean         smoothness_mean        compactness_mean 
               6.548891e+02            9.636028e-02            1.043410e-01 
             concavity_mean     concave.points_mean           symmetry_mean 
               8.879932e-02            4.891915e-02            1.811619e-01 
     fractal_dimension_mean               radius_se              texture_se 
               6.279761e-02            4.051721e-01            1.216853e+00 
               perimeter_se                 area_se           smoothness_se 
               2.866059e+00            4.033708e+01            7.040979e-03 
             compactness_se            concavity_se       concave.points_se 
               2.547814e-02            3.189372e-02            1.179614e-02 
                symmetry_se    fractal_dimension_se            radius_worst 
               2.054230e-02            3.794904e-03            1.626919e+01 
              texture_worst         perimeter_worst              area_worst 
               2.567722e+01            1.072612e+02            8.805831e+02 
           smoothness_worst       compactness_worst         concavity_worst 
               1.323686e-01            2.542650e-01            2.721885e-01 
       concave.points_worst          symmetry_worst fractal_dimension_worst 
               1.146062e-01            2.900756e-01            8.394582e-02 

``` r
apply(wisc.data,2,sd)
```

                radius_mean            texture_mean          perimeter_mean 
               3.524049e+00            4.301036e+00            2.429898e+01 
                  area_mean         smoothness_mean        compactness_mean 
               3.519141e+02            1.406413e-02            5.281276e-02 
             concavity_mean     concave.points_mean           symmetry_mean 
               7.971981e-02            3.880284e-02            2.741428e-02 
     fractal_dimension_mean               radius_se              texture_se 
               7.060363e-03            2.773127e-01            5.516484e-01 
               perimeter_se                 area_se           smoothness_se 
               2.021855e+00            4.549101e+01            3.002518e-03 
             compactness_se            concavity_se       concave.points_se 
               1.790818e-02            3.018606e-02            6.170285e-03 
                symmetry_se    fractal_dimension_se            radius_worst 
               8.266372e-03            2.646071e-03            4.833242e+00 
              texture_worst         perimeter_worst              area_worst 
               6.146258e+00            3.360254e+01            5.693570e+02 
           smoothness_worst       compactness_worst         concavity_worst 
               2.283243e-02            1.573365e-01            2.086243e-01 
       concave.points_worst          symmetry_worst fractal_dimension_worst 
               6.573234e-02            6.186747e-02            1.806127e-02 

### Performing PCA

``` r
# Perform PCA on wisc.data by completing the following code
wisc.pr <- prcomp(wisc.data, scale = T)
# Look at summary of results
summary(wisc.pr)
```

    Importance of components:
                              PC1    PC2     PC3     PC4     PC5     PC6     PC7
    Standard deviation     3.6444 2.3857 1.67867 1.40735 1.28403 1.09880 0.82172
    Proportion of Variance 0.4427 0.1897 0.09393 0.06602 0.05496 0.04025 0.02251
    Cumulative Proportion  0.4427 0.6324 0.72636 0.79239 0.84734 0.88759 0.91010
                               PC8    PC9    PC10   PC11    PC12    PC13    PC14
    Standard deviation     0.69037 0.6457 0.59219 0.5421 0.51104 0.49128 0.39624
    Proportion of Variance 0.01589 0.0139 0.01169 0.0098 0.00871 0.00805 0.00523
    Cumulative Proportion  0.92598 0.9399 0.95157 0.9614 0.97007 0.97812 0.98335
                              PC15    PC16    PC17    PC18    PC19    PC20   PC21
    Standard deviation     0.30681 0.28260 0.24372 0.22939 0.22244 0.17652 0.1731
    Proportion of Variance 0.00314 0.00266 0.00198 0.00175 0.00165 0.00104 0.0010
    Cumulative Proportion  0.98649 0.98915 0.99113 0.99288 0.99453 0.99557 0.9966
                              PC22    PC23   PC24    PC25    PC26    PC27    PC28
    Standard deviation     0.16565 0.15602 0.1344 0.12442 0.09043 0.08307 0.03987
    Proportion of Variance 0.00091 0.00081 0.0006 0.00052 0.00027 0.00023 0.00005
    Cumulative Proportion  0.99749 0.99830 0.9989 0.99942 0.99969 0.99992 0.99997
                              PC29    PC30
    Standard deviation     0.02736 0.01153
    Proportion of Variance 0.00002 0.00000
    Cumulative Proportion  1.00000 1.00000

Q4. From your results, what proportion of the original variance is
captured by the first principal components (PC1)? 44.27%.

Q5. How many principal components (PCs) are required to describe at
least 70% of the original variance in the data? 3 PCs.

Q6. How many principal components (PCs) are required to describe at
least 90% of the original variance in the data? 7 PCs.

### Interpreting PCA results

``` r
biplot(wisc.pr)
```

![](lab08_files/figure-commonmark/unnamed-chunk-9-1.png)

Q7. What stands out to you about this plot? Is it easy or difficult to
understand? Why? This plot is too crowded. It’s difficult to understand.

``` r
# Scatter plot observations by components 1 and 2
plot(wisc.pr$x, col = diagnosis , 
     xlab = "PC1", ylab = "PC2")
```

![](lab08_files/figure-commonmark/unnamed-chunk-10-1.png)

(I was on a legacy version of the lab and was asked to plot this)

``` r
plot(wisc.pr$x[,c(1,3)], col=diagnosis, xlab="PC1", ylab="PC3")
```

![](lab08_files/figure-commonmark/unnamed-chunk-11-1.png)

``` r
# Scatter plot observations by components 1 and 2
library(ggplot2)

ggplot(wisc.pr$x) +
  aes(PC1, PC2, col=diagnosis) +
  geom_point()
```

![](lab08_files/figure-commonmark/unnamed-chunk-12-1.png)

Q8. Generate a similar plot for principal components 1 and 3. What do
you notice about these plots?

``` r
# Repeat for components 1 and 3
ggplot(wisc.pr$x) +
  aes(PC1, PC3, col=diagnosis) +
  geom_point()
```

![](lab08_files/figure-commonmark/unnamed-chunk-13-1.png)

Compared to PC2, PC3 on the PC1 vs. PC3 plot captures much less
separation between the two different diagnosis groups (B vs. M). Most of
the difference between B and M are captured by PC1.

### Variance explained

``` r
# Calculate variance of each component
pr.var <- wisc.pr$sdev^2
head(pr.var)
```

    [1] 13.281608  5.691355  2.817949  1.980640  1.648731  1.207357

``` r
# Variance explained by each principal component: pve
pve <- pr.var/ sum(pr.var)

# Plot variance explained for each principal component
plot(c(1,pve), xlab = "Principal Component", 
     ylab = "Proportion of Variance Explained", 
     ylim = c(0, 1), type = "o")
```

![](lab08_files/figure-commonmark/unnamed-chunk-15-1.png)

``` r
# Alternative scree plot of the same data, note data driven y-axis
barplot(pve, ylab = "Percent of Variance Explained",
     names.arg=paste0("PC",1:length(pve)), las=2, axes = FALSE)
axis(2, at=pve, labels=round(pve,2)*100 )
```

![](lab08_files/figure-commonmark/unnamed-chunk-16-1.png)

Optional plotting with Factoextra

``` r
## ggplot based graph
# install.packages("factoextra")
library(factoextra)
```

    Warning: package 'factoextra' was built under R version 4.6.1

    Welcome to factoextra!

    Want to learn more? See two factoextra-related books at https://www.datanovia.com/library/principal-component-methods

``` r
fviz_eig(wisc.pr, addlabels = TRUE)
```

![](lab08_files/figure-commonmark/unnamed-chunk-17-1.png)

### Communicating PCA results

Checking the loading vector

``` r
head(wisc.pr$rotation, 3)
```

                          PC1        PC2          PC3         PC4         PC5
    radius_mean    -0.2189024 0.23385713 -0.008531243  0.04140896 -0.03778635
    texture_mean   -0.1037246 0.05970609  0.064549903 -0.60305000  0.04946885
    perimeter_mean -0.2275373 0.21518136 -0.009314220  0.04198310 -0.03737466
                           PC6         PC7          PC8        PC9       PC10
    radius_mean     0.01874079 -0.12408834  0.007452296 -0.2231098 0.09548644
    texture_mean   -0.03217884  0.01139954 -0.130674825  0.1126994 0.24093407
    perimeter_mean  0.01730844 -0.11447706  0.018687258 -0.2237392 0.08638562
                          PC11       PC12       PC13        PC14        PC15
    radius_mean    -0.04147149 0.05106746 0.01196721  0.05950613 -0.05111877
    texture_mean    0.30224340 0.25489642 0.20346133 -0.02156010 -0.10792242
    perimeter_mean -0.01678264 0.03892611 0.04410950  0.04851381 -0.03990294
                         PC16        PC17        PC18       PC19        PC20
    radius_mean    -0.1505839  0.20292425  0.14671234 0.22538466 -0.04969866
    texture_mean   -0.1578420 -0.03870612 -0.04110299 0.02978864 -0.24413499
    perimeter_mean -0.1144540  0.19482131  0.15831745 0.23959528 -0.01766501
                          PC21        PC22          PC23        PC24        PC25
    radius_mean    -0.06857001 -0.07292890 -0.0985526942 -0.18257944 -0.01922650
    texture_mean    0.44836947 -0.09480063 -0.0005549975  0.09878679  0.08474593
    perimeter_mean -0.06976904 -0.07516048 -0.0402447050 -0.11664888  0.02701541
                          PC26        PC27          PC28        PC29         PC30
    radius_mean    -0.12947640 -0.13152667  2.111940e-01  0.21146046  0.702414091
    texture_mean   -0.02455666 -0.01735731 -6.581146e-05 -0.01053393  0.000273661
    perimeter_mean -0.12525595 -0.11541542  8.433827e-02  0.38382610 -0.689896968

Q9. For the first principal component, what is the component of the
loading vector (i.e. wisc.pr\$rotation\[,1\]) for the feature
concave.points_mean? This tells us how much this original feature
contributes to the first PC. Are there any features with larger
contributions than this one?

``` r
wisc.pr$rotation[,1]
```

                radius_mean            texture_mean          perimeter_mean 
                -0.21890244             -0.10372458             -0.22753729 
                  area_mean         smoothness_mean        compactness_mean 
                -0.22099499             -0.14258969             -0.23928535 
             concavity_mean     concave.points_mean           symmetry_mean 
                -0.25840048             -0.26085376             -0.13816696 
     fractal_dimension_mean               radius_se              texture_se 
                -0.06436335             -0.20597878             -0.01742803 
               perimeter_se                 area_se           smoothness_se 
                -0.21132592             -0.20286964             -0.01453145 
             compactness_se            concavity_se       concave.points_se 
                -0.17039345             -0.15358979             -0.18341740 
                symmetry_se    fractal_dimension_se            radius_worst 
                -0.04249842             -0.10256832             -0.22799663 
              texture_worst         perimeter_worst              area_worst 
                -0.10446933             -0.23663968             -0.22487053 
           smoothness_worst       compactness_worst         concavity_worst 
                -0.12795256             -0.21009588             -0.22876753 
       concave.points_worst          symmetry_worst fractal_dimension_worst 
                -0.25088597             -0.12290456             -0.13178394 

The concave.points_mean for PC1 is -0.26085376. Other major features
include area_mean, area_worst, concave.points_worst, perimeter_worst,
concavity_worst, concavity_mean, perimeter_mean, compactness_worst,
compactness_mean, radius_worst, radius_mean, etc…

``` r
ggplot(wisc.pr$rotation) +
aes(x = PC1, y = reorder(rownames(wisc.pr$rotation), PC1)) +
geom_col(fill="skyblue") +
xlab("PC1 Loading Score") +
ylab("") +
theme_bw() +
theme(axis.text.y = element_text(size = 9))
```

![](lab08_files/figure-commonmark/unnamed-chunk-20-1.png)

## 4. Hierarchical clustering

Scale the data, calculate Euclidean distance

``` r
# Scale the wisc.data data using the "scale()" function
data.scaled <- scale(wisc.data)

# Calculating Euclidean distance
data.dist <- dist(data.scaled)

# Perform hcluster
wisc.hclust <- hclust(data.dist, "complete")
```

### Results of hierarchical clustering

Q10. Using the plot() and abline() functions, what is the height at
which the clustering model has 4 clusters?

``` r
plot(wisc.hclust)
abline(h=19, col="red", lty=2)
```

![](lab08_files/figure-commonmark/unnamed-chunk-22-1.png)

### Selecting number of clusters

Cut tree into 4 clusters

``` r
wisc.hclust.clusters <- cutree(wisc.hclust, h=19)

table(wisc.hclust.clusters, diagnosis)
```

                        diagnosis
    wisc.hclust.clusters   B   M
                       1  12 165
                       2   2   5
                       3 343  40
                       4   0   2

(Skipping) Q11. OPTIONAL: Can you find a better cluster vs diagnoses
match by cutting into a different number of clusters between 2 and 6?
How do you judge the quality of your result in each case?

### Using different methods

(Skipping) Q12. Which method gives your favorite results for the same
data.dist dataset? Explain your reasoning.

## 5. Combining methods

### Clustering on PCA results

So far we have tried PCA and hierarchical clustering separately. Now
let’s combine them: cluster on the PC scores instead of the original 30
features.

Why might this help? PCA focuses on the directions of greatest
variance—potentially giving the clustering algorithm a cleaner signal to
work with.

Let’s see if PCA improves or degrades the performance of hierarchical
clustering.

Using the minimum number of principal components required to describe at
least **90%** (PC1-7) of the variability in the data, create a
hierarchical clustering model with the linkage method=“ward.D2”. We use
Ward’s criterion here because it is based on multidimensional variance
like principal components analysis. Assign the results to
wisc.pr.hclust.

``` r
d <- dist(wisc.pr$x[,1:2]) # 1:2 means we are only looking at PC1-2 for clustering. To capture 90% of variance in our dataset, we need PC1-PC7.
wisc.pr.hclust <- hclust(d, method="ward.D2")
plot(wisc.pr.hclust)
```

![](lab08_files/figure-commonmark/unnamed-chunk-24-1.png)

``` r
# We can get a "cross-table" by asking table to look at both vectors
grps <- cutree(wisc.pr.hclust, k=2)
table(grps)
```

    grps
      1   2 
    195 374 

``` r
table(grps, diagnosis)
```

        diagnosis
    grps   B   M
       1  18 177
       2 339  35

``` r
ggplot(wisc.pr$x) +
  aes(PC1, PC2) +
  geom_point(col=grps)
```

![](lab08_files/figure-commonmark/unnamed-chunk-24-2.png)

Q13. How well does the newly created hclust model with two clusters
separate out the two “M” and “B” diagnoses?

For PC1-2: TP: 177 FP: 18 TN: 339 FN: 39

Sensitivity: TP/(TP+FN) Specificity: TN/(TN+FP)

``` r
sen <- 177/(177+39)
spe <- 339/(339+18)
cat("Sensitivity", sen)
```

    Sensitivity 0.8194444

``` r
cat("Specificity", spe)
```

    Specificity 0.9495798

Q14. How well do the hierarchical clustering models you created in the
previous sections (i.e. without first doing PCA) do in terms of
separating the diagnoses? Again, use the table() function to compare the
output of each model (wisc.hclust.clusters and wisc.pr.hclust.clusters)
with the vector containing the actual diagnoses.

``` r
grps.noPC <- cutree(wisc.hclust, k=2)
table(grps.noPC, diagnosis)
```

             diagnosis
    grps.noPC   B   M
            1 357 210
            2   0   2

Based on the table, the accuracty is very poor if the hcluster is done
without PCA.

## 6. Sensitivity/Specificity

For PC1-2: TP: 177 FP: 18 TN: 339 FN: 39

Sensitivity: TP/(TP+FN) Specificity: TN/(TN+FP)

## 7. Prediction

``` r
#url <- "new_samples.csv"
url <- "https://tinyurl.com/new-samples-CSV"
new <- read.csv(url)
npc <- predict(wisc.pr, newdata=new)
npc
```

               PC1       PC2        PC3        PC4       PC5        PC6        PC7
    [1,]  2.576616 -3.135913  1.3990492 -0.7631950  2.781648 -0.8150185 -0.3959098
    [2,] -4.754928 -3.009033 -0.1660946 -0.6052952 -1.140698 -1.2189945  0.8193031
                PC8       PC9       PC10      PC11      PC12      PC13     PC14
    [1,] -0.2307350 0.1029569 -0.9272861 0.3411457  0.375921 0.1610764 1.187882
    [2,] -0.3307423 0.5281896 -0.4855301 0.7173233 -1.185917 0.5893856 0.303029
              PC15       PC16        PC17        PC18        PC19       PC20
    [1,] 0.3216974 -0.1743616 -0.07875393 -0.11207028 -0.08802955 -0.2495216
    [2,] 0.1299153  0.1448061 -0.40509706  0.06565549  0.25591230 -0.4289500
               PC21       PC22       PC23       PC24        PC25         PC26
    [1,]  0.1228233 0.09358453 0.08347651  0.1223396  0.02124121  0.078884581
    [2,] -0.1224776 0.01732146 0.06316631 -0.2338618 -0.20755948 -0.009833238
                 PC27        PC28         PC29         PC30
    [1,]  0.220199544 -0.02946023 -0.015620933  0.005269029
    [2,] -0.001134152  0.09638361  0.002795349 -0.019015820

``` r
plot(wisc.pr$x[,1:2], col=grps)
points(npc[,1], npc[,2], col="blue", pch=16, cex=3)
text(npc[,1], npc[,2], c(1,2), col="white")
```

![](lab08_files/figure-commonmark/unnamed-chunk-27-1.png)

Q16. Which of these new patients should we prioritize for follow up
based on your results? Patient 2, because it co-localizes with the known
malignant samples.
