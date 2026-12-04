# Lab17
Yushi Li

## Q13 Read this file into R and determine the sample size for each genotype and their corresponding median expression levels for each of these genotypes.

Importing the gene expression results as a table.

``` r
expr <- read.table("rs8067378_ENSG00000172057.6.txt")
head(expr)
```

       sample geno      exp
    1 HG00367  A/G 28.96038
    2 NA20768  A/G 20.24449
    3 HG00361  A/A 31.32628
    4 HG00135  A/A 34.11169
    5 NA18870  G/G 18.25141
    6 NA11993  A/A 32.89721

Examine the expression data:

``` r
nrow(expr)
```

    [1] 462

``` r
table(expr$geno)
```


    A/A A/G G/G 
    108 233 121 

``` r
round(median(expr$exp[expr$geno == "A/A"]), 2)
```

    [1] 31.25

``` r
round(median(expr$exp[expr$geno == "A/G"]), 2)
```

    [1] 25.06

``` r
round(median(expr$exp[expr$geno == "G/G"]), 2)
```

    [1] 20.07

A/A: 108 samples, median = 31.25. A/G: 233 samples, median = 25.06. G/G:
121 samples, median = 20.07.

## Q14 Generate a boxplot with a box per genotype, what could you infer from the relative expression value between A/A and G/G displayed in this plot? Does the SNP effect the expression of ORMDL3?

Boxplot:

``` r
library(ggplot2)

ggplot(expr) +
  aes(geno, exp, fill = geno) +
  geom_boxplot(notch = T, outlier.shape = NA) +
  geom_jitter(alpha = 0.3) +
  labs(x = "Genotype", y = "Expression") +
  theme(legend.position = "none")
```

![](Lab17_files/figure-commonmark/unnamed-chunk-3-1.png)

The G SNP might be associated with a dosage-dependent reduction in
ORMDL3 expression - with A/A having the highest expression, A/G having
medium expression, and G/G having the lowest expression.
